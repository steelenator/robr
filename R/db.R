#' Trim a SQL statement and end it with a newline.
#'
#' @param sql SQL statement as a string.
#'
#' @return \code{sql} without leading or trailing white space, followed
#'   by a newline.
#' @export
db_dress_query <- function(sql)
{
    ## Remove leading and trailing whitespace and add a newline to the end.
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(sql)
        )
    }

    result <- sub(
        pattern     = "^[[:space:]]*(.*)[[:space:]]*$",
        replacement = "\\1\n",
        x           = sql
    )

    return(result)
}

#' Check the result of a database query.
#'
#' A result that is a data frame is taken as success.  Anything else is
#' logged with \code{logr_error()}.
#'
#' @param result Value returned by the query, such as from
#'   \code{DBI::dbGetQuery()} or from \code{try()}.
#' @param stop.on.error If \code{TRUE}, stop with the error result.
#'
#' @return \code{FALSE} on success, invisibly.  On failure, stops if
#'   \code{stop.on.error} is \code{TRUE}, otherwise returns \code{TRUE},
#'   invisibly.
#' @export
db_check_query <- function(result, stop.on.error = TRUE)
{
    ## Check whether the result of a database query is an error.
    if (getOption("warn") > 0) {
        stopifnot(
            is_switch(stop.on.error)
        )
    }

    if (is.data.frame(result) && nrow(result) >= 0) {
        ## No error
        return(invisible(FALSE))
    } else {
        ## Error
        logr_error(result)
        if (stop.on.error) {
            stop(result)
        } else {
            return(invisible(TRUE))
        }
    }
}

#' Check the result of a database statement.
#'
#' A non-negative integer, such as the number of rows affected returned
#' by \code{DBI::dbExecute()}, is taken as success.  Anything else is
#' logged with \code{logr_error()}.
#'
#' @param result Value returned by the statement, or from \code{try()}.
#'
#' @return \code{TRUE} on success and \code{FALSE} on failure, invisibly.
#' @export
db_check_execute <- function(result)
{
    if (is.integer(result) && result >= 0) {
        ## No error
        return(invisible(TRUE))
    } else {
        ## Error
        logr_error(result)
        return(invisible(FALSE))
    }
}

#' Disconnect from a database, ignoring a connection that is NULL, missing or
#' already closed.
#'
#' Handy in \code{make_error_function(on.error = ...)} and at the end of scripts.
#'
#' @param db A DBI connection, or NULL.
#'
#' @return TRUE if a live connection was closed, FALSE otherwise (invisibly).
#' @export
db_disconnect_quietly <- function(db)
{
    is.live <- inherits(db, "DBIConnection") &&
        isTRUE(try(DBI::dbIsValid(db), silent = TRUE))
    if (is.live) {
        try(DBI::dbDisconnect(db), silent = TRUE)
    }
    return(invisible(is.live))
}
