### logr.R
### Functions for logging.

LOGR.DEFAULT.LOG.LEVEL <- 2

#' Logging levels.
#'
#' \code{LOGR_LEVELS} maps the level names \code{"DEBUG"},
#' \code{"INFO"}, \code{"WARN"} and \code{"ERROR"} to 1, 2, 3 and 4.
#' A message is written when its level number is at least the current
#' level.  The default level is 2 (INFO).
#'
#' @format A named list of four integers.
#' @export
LOGR_LEVELS <- list("DEBUG" = 1, "INFO" = 2, "WARN" = 3, "ERROR" = 4)

.onLoad <- function(libname, pkgname)
{
    logr_setlevel(LOGR.DEFAULT.LOG.LEVEL)

    return(invisible(NULL))
}

#' Set the logging level.
#'
#' Messages below the current level are not written.
#'
#' @param level Level number, one of the values in \code{LOGR_LEVELS},
#'   or \code{NULL} for the default, 2 (INFO).
#'
#' @return The previous value of \code{options("logr.log.level")},
#'   invisibly.
#' @export
logr_setlevel <- function(level = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.null(level) || level %in% LOGR_LEVELS
        )
    }

    if (is.null(level)) {
        level <- LOGR.DEFAULT.LOG.LEVEL
    }

    result <- options(logr.log.level = level)

    return(invisible(result))
}

#' Write timestamped log messages.
#'
#' \code{logr()} writes a message if \code{level} is at least the
#' current level set by \code{logr_setlevel()}.
#' \code{logr_debug()}, \code{logr_info()}, \code{logr_warn()} and
#' \code{logr_error()} call it at the DEBUG, INFO, WARN and ERROR
#' levels.  With no arguments the message is empty; with one, it is
#' \code{as.character()} of that argument; with more, the arguments are
#' passed to \code{sprintf()}.  Each line has the form
#' \code{2026-12-19 09:15:00 INFO  message}.
#'
#' @param level Level name: \code{"DEBUG"}, \code{"INFO"},
#'   \code{"WARN"} or \code{"ERROR"}.
#' @param ... Message, or a \code{sprintf()} format string followed by
#'   its arguments.
#'
#' @return \code{NULL}, invisibly.
#' @rdname logr
#' @export
logr <- function(level, ...)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(level),
            level %in% names(LOGR_LEVELS)
        )
    }

    tmp <- getOption("logr.log.level")
    if (is.null(tmp)) {
        tmp <- LOGR.DEFAULT.LOG.LEVEL
    }

    if (LOGR_LEVELS[[level]] >= tmp) {
        args <- list(...)

        if (length(args) == 0) {
            msg <- ""
        } else if (length(args) == 1) {
            msg <- as.character(args[[1]])
        } else {
            msg <- sprintf(...)
        }

        datetime.str <- format.POSIXct(Sys.time(), format = "%Y-%m-%d %H:%M:%S")
        cat(sprintf("%s %-5s %s", datetime.str, level, msg), sep = "\n")
    }

    return(invisible(NULL))
}

#' @rdname logr
#' @export
logr_debug <- function(...)
{
    logr(level = "DEBUG", ...)

    return(invisible(NULL))
}

#' @rdname logr
#' @export
logr_info <- function(...)
{
    logr(level = "INFO", ...)

    return(invisible(NULL))
}

#' @rdname logr
#' @export
logr_warn <- function(...)
{
    logr(level = "WARN", ...)

    return(invisible(NULL))
}

#' @rdname logr
#' @export
logr_error <- function(...)
{
    logr(level = "ERROR", ...)

    return(invisible(NULL))
}

#' Log memory in use.
#'
#' Logs the memory in use and the maximum used since the last reset, as
#' reported by \code{gc()}, then resets that maximum.
#'
#' @return The matrix returned by \code{gc()}, invisibly.
#' @export
logr_memory_usage <- function()
{
    gc.stats <- gc()
    logr_info("%g MB memory in use (%g MB max)",
              sum(gc.stats[ , 2]),
              sum(gc.stats[ , 6]))
    gc(reset = TRUE)
    return(invisible(gc.stats))
}
