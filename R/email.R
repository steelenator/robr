#' Send an email.
#'
#' \code{email} runs \code{/bin/mailx} to send an email, passing
#' \code{body} on its standard input.
#'
#' @param to          Email address of the recipient.
#' @param as          System user to use as sender.
#'   Defaults to current user.
#' @param attachment  Name of file to attach to email.
#' @param bcc         Email address(es) to blind copy.
#' @param cc          Email address(es) to copy.
#' @param from        Email address of the sender.
#'   Defaults to current user's address.
#' @param subject     Subject of the email.
#' @param body        Body of the email, or \code{NULL} for an empty body.
#'
#' @return The exit status of \code{mailx}: 0 on success.
#' @export
email <- function(
    to,
    as         = NULL,
    attachment = NULL,
    bcc        = NULL,
    cc         = NULL,
    from       = NULL,
    subject    = NULL,
    body       = NULL)
{
    args <- character()
    if (! is.null(as)) {
        args <- append(args, paste("-A", as))
    }
    if (! is.null(attachment)) {
        args <- append(args, paste("-a", shQuote(attachment)))
    }
    if (! is.null(bcc)) {
        args <- append(args, paste("-b", paste(shQuote(bcc), collapse = ",")))
    }
    if (! is.null(cc)) {
        args <- append(args, paste("-c", paste(shQuote(cc), collapse = ",")))
    }
    if (! is.null(from)) {
        args <- append(args, paste("-r", shQuote(from)))
    }
    if (! is.null(subject)) {
        args <- append(args, paste("-s", shQuote(subject)))
    }
    args <- append(args, shQuote(to))

    if (is.null(body)) {
        body <- ""
    }

    output <- system2(
        command = "/bin/mailx",
        args    = args,
        input   = body,
        stdout  = TRUE,
        stderr  = TRUE)
    status <- attr(output, "status")
    if (is.null(status)) {
        status <- 0L
    }

    return(status)
}
