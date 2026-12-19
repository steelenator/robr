#' @export
db_dress_query <- function(sql)
    ## Remove leading and trailing whitespace and add a newline to the end.
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(sql)
        )
    }

    sub(pattern     = "^[[:space:]]*(.*)[[:space:]]*$",
        replacement = "\\1\n",
        x           = sql)
}

#' @export
db_check_query <- function(result, stop.on.error = TRUE)
    ## Check whether the result of a database query is an error.
{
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

#' Check whether the result of a database query is an error.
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

#' Disconnect from a database, ignoring a connection that is NULL, missing or already closed.
#'
#' Handy in \code{make_error_function(on.error = ...)} and at the end of scripts.
#'
#' @param db  A DBI connection, or NULL.
#'
#' @return TRUE if a live connection was closed, FALSE otherwise (invisibly).
#' @export
db_disconnect_quietly <- function(db)
{
    is.live <- inherits(db, "DBIConnection") && isTRUE(try(DBI::dbIsValid(db), silent = TRUE))
    if (is.live) {
        try(DBI::dbDisconnect(db), silent = TRUE)
    }
    return(invisible(is.live))
}
