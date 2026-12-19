#' @export
aws_is_ec2 <- function(obj)
{
    return(is.list(obj) && "run_instances" %in% names(obj))
}

#' @export
aws_is_instance <- function(obj)
{
    return(is.list(obj) && "InstanceId" %in% names(obj))
}

#' @export
aws_is_network_interface <- function(obj)
{
    return(is.list(obj) && "NetworkInterfaceId" %in% names(obj))
}

#' @export
aws_is_volume <- function(obj)
{
    return(is.list(obj) && "VolumeId" %in% names(obj))
}

#' @export
aws_xtab <- function(items)
{
    tab <- table(as.character(items))
    tab <- tab[order(names(tab))]
    result <- paste(sprintf("%s:%d", names(tab), tab), collapse = ", ")
    return(result)
}

#' @export
aws_tagged_name <- function(obj)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.list(obj)
        )
    }

    if ("Tags" %in% names(obj)) {
        tags <- obj$Tags
    } else if ("TagSet" %in% names(obj)) {
        tags <- obj$TagSet
    } else {
        tags <- NULL
    }

    result <- NA_character_

    if (! is.null(tags)) {
        keys <- sapply(X = tags, FUN = "[[", "Key")
        i <- match("Name", keys)
        if (! is.na(i)) {
            result <- tags[[i]]$Value
        }
    }

    return(result)
}

#' @export
aws_update_instance <- function(ec2, instance)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_ec2(ec2),

            aws_is_instance(instance)
        )
    }

    res <- ec2$describe_instances(InstanceIds = instance$InstanceId)
    reservations <- res$Reservations
    stopifnot(is.list(reservations), length(reservations) == 1)
    instances <- res$Reservations[[1]]$Instances
    stopifnot(is.list(instances), length(instances) == 1)
    instance <- instances[[1]]
    return(instance)
}

#' @export
aws_wait_for_instance_to_run <- function(ec2, instance, sleep = 5)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_ec2(ec2),

            aws_is_instance(instance),

            is_nonnegative_int(sleep)
        )
    }

    old.state <- instance$State$Name
    logr_info("    %s", old.state)

    while (old.state != "running") {
        Sys.sleep(sleep)
        instance <- aws_update_instance(ec2 = ec2, instance = instance)
        new.state <- instance$State$Name
        if (new.state != old.state) {
            logr_info("    %s", new.state)
            old.state <- new.state
        }
    }

    return(instance)
}

#' @export
aws_update_network_interface <- function(ec2, network.interface)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_ec2(ec2),

            aws_is_network_interface(network.interface)
        )
    }

    res <- ec2$describe_network_interfaces(
        NetworkInterfaceId = network.interface$NetworkInterfaceId
    )
    stopifnot(is.list(res), length(res) == 2)
    network.interfaces <- res[[1]]
    stopifnot(is.list(network.interfaces), length(network.interfaces) == 1)
    network.interface <- network.interfaces[[1]]
    return(network.interface)
}

#' @export
aws_wait_for_network_interface <- function(ec2, network.interface, sleep = 5)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_ec2(ec2),

            aws_is_network_interface(network.interface),

            is_nonnegative_int(sleep)
        )
    }

    logr_info(
        "wait for network interface %s to be available",
        aws_tagged_name(network.interface)
    )

    old.status <- network.interface$Status

    n <- 0
    repeat {
        network.interface <- aws_update_network_interface(
            ec2               = ec2,
            network.interface = network.interface
        )
        new.status <- network.interface$Status
        if (new.status != old.status) {
            logr_info("    %s", new.status)
            old.status <- new.status
        }
        if (new.status == "available") {
            break
        }
        n <- n + 1
        Sys.sleep(time = sleep)
    }

    if (n > 0) {
        ## One extra because it seems to take a while for the new status to propigate through AWS.
        Sys.sleep(time = sleep)
    }

    return(network.interface)
}

#' @export
aws_update_volume <- function(ec2, volume)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_ec2(ec2),

            aws_is_volume(volume)
        )
    }

    res <- ec2$describe_volumes(
        VolumeIds = volume$VolumeId
    )
    stopifnot(is.list(res), length(res) == 2)
    volumes <- res[[2]]
    stopifnot(is.list(volumes), length(volumes) == 1)
    volume <- volumes[[1]]

    return(volume)
}

#' @export
aws_wait_for_volume <- function(ec2, volume, sleep = 5)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_ec2(ec2),

            aws_is_volume(volume),

            is_nonnegative_int(sleep)
        )
    }

    if (volume$State != "available") {
        logr_info("wait for volume %s to be available", aws_tagged_name(volume))
        old.state <- volume$State
        logr_info("    %s", old.state)
        while (old.state != "available") {
            Sys.sleep(time = sleep)
            volume <- aws_update_volume(ec2 = ec2, volume = volume)
            new.state <- volume$State
            if (new.state != old.state) {
                logr_info("    %s", new.state)
                old.state <- new.state
            }
        }
        ## One extra because it seems to take a while for the new status to propigate through AWS.
        Sys.sleep(time = sleep)
    }

    return(volume)
}

#' @export
aws_wait_for_instance_to_ssh <- function(instance, ssh.user = NULL, timeout = 10)
{
    if (getOption("warn") > 0) {
        stopifnot(
            aws_is_instance(instance),

            is.null(ssh.user) || is_string(ssh.user),

            is_nonnegative_int(timeout)
        )
    }

    ip.addresses <- c(instance$PrivateIpAddress, instance$PublicIpAddress)

    repeat {
        start.time <- Sys.time()
        next.time <- start.time + timeout
        is.okay <- any(sapply(
            X       = ip.addresses,
            FUN     = net_ssh_ping,
            user    = ssh.user,
            timeout = timeout
        ))
        wait.time <- next.time - Sys.time()
        if (wait.time > 0) {
            Sys.sleep(time = wait.time)
        }
        if (is.okay) {
            break
        }
    }
}

#' @export
aws_my_iid <- function(use.net = FALSE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_switch(use.net)
        )
    }

    if (use.net) {
        ## Get my instance ID from Amazon's metadata API.
        token <-
            httr2::request(base_url = "http://169.254.169.254/latest/api/token") |>
            httr2::req_headers("X-aws-ec2-metadata-token-ttl-seconds" = "21600") |>
            httr2::req_method("PUT") |>
            httr2::req_perform() |>
            httr2::resp_check_status() |>
            httr2::resp_body_string()
        result <-
            httr2::request(base_url = "http://169.254.169.254/latest/meta-data/instance-id") |>
            httr2::req_headers("X-aws-ec2-metadata-token" = token) |>
            httr2::req_perform() |>
            httr2::resp_check_status() |>
            httr2::resp_body_string()
    } else {
        ## Get my instance ID from a system file.
        result <- scan(
            file         = "/var/lib/cloud/data/instance-id",
            what         = character(0),
            n            = 1,
            quiet        = TRUE,
            comment.char = "#"
        )
    }

    return(result)
}
