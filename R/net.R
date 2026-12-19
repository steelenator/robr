#' @export
net_ping <- function(ip.address)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(ip.address)
        )
    }

    args <- list("-c 1", "-n", ip.address)

    status <- system2(
        command = "ping",
        args    = args,
        stdout  = FALSE,
        stderr  = FALSE
    )

    is.okay <- is_scalar(status) && status == 0

    return(is.okay)
}

#' @export
net_ssh_ping <- function(ip.address, user = NULL, timeout = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(ip.address),

            is.null(user) || is_string(user),

            is.null(timeout) || is_positive_int(timeout)
        )
    }

    if (is.null(user)) {
        dest <- ip.address
    } else {
        dest <- sprintf("%s@%s", user, ip.address)
    }

    args <- list("-q", "-n", "-o BatchMode=yes")

    if (! is.null(timeout)) {
        args[[length(args) + 1]] <- sprintf("-o ConnectTimeout=%d", timeout)
    }

    args[[length(args) + 1]] <- dest
    args[[length(args) + 1]] <- "true"

    status <- system2(
        command = "ssh",
        args    = args,
        stdout  = FALSE,
        stderr  = FALSE
    )

    is.okay <- is_scalar(status) && status == 0

    return(is.okay)
}
