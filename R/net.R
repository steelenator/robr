#' Can a host be reached with ping?
#'
#' Runs \code{ping -c 1 -n} on \code{ip.address}.
#'
#' @param ip.address IP address or host name, as a string.
#'
#' @return \code{TRUE} if ping exits with status 0.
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

#' Does a host accept ssh connections?
#'
#' Runs \code{ssh} in batch mode to run \code{true} on the host, without
#' prompting.
#'
#' @param ip.address IP address or host name, as a string.
#' @param user User name, or \code{NULL} to let ssh choose.
#' @param timeout Connection timeout in seconds, or \code{NULL} for the
#'   ssh default.
#'
#' @return \code{TRUE} if ssh exits with status 0.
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
