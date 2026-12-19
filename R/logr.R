### logr.R
### Functions for logging.

LOGR.DEFAULT.LOG.LEVEL <- 2

#' @export
LOGR_LEVELS <- list("DEBUG" = 1, "INFO" = 2, "WARN" = 3, "ERROR" = 4)

.onLoad <- function(libname, pkgname)
{
    logr_setlevel(LOGR.DEFAULT.LOG.LEVEL)
}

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

    options(logr.log.level = level)
}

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
}

#' @export
logr_debug <- function(...)
{
    logr(level = "DEBUG", ...)
}

#' @export
logr_info <- function(...)
{
    logr(level = "INFO", ...)
}

#' @export
logr_warn <- function(...)
{
    logr(level = "WARN", ...)
}

#' @export
logr_error <- function(...)
{
    logr(level = "ERROR", ...)
}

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
