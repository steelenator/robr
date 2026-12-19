#' Lag vectors and arrays by any number of steps.
#'
#' Shifts \code{x} along its first dimension (along the vector, for a
#' vector).  A positive \code{lag} moves values to later positions, and a
#' negative \code{lag} moves them to earlier positions.  Positions with
#' no source value are filled with \code{NA}, or with \code{fill}.
#'
#' @param x Vector or array.
#' @param lag Whole number of steps; 0 returns \code{x} unchanged.
#' @param fill Value for positions with no source value, of the same type
#'   as \code{x}, or \code{NULL} for \code{NA}.
#'
#' @return An object with the same type, shape and attributes as
#'   \code{x}.
#' @export
lagr <- function(x, lag = 1, fill = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.vector(x) || is.array(x),

            is_int(lag),

            is.null(fill) || identical_type(fill, x),
            is.null(fill) || length(fill) == 1
        )
    }

    if (lag == 0) {
        return(x)
    }

    if (is.vector(x)) {
        n <- length(x)
        m <- 1
    } else {
        n <- nrow(x)
        m <- prod(dim(x)[-1])
    }

    src <- rep(FALSE, n)
    dst <- src

    if (lag < 0) {
        src[seq(from = 1 - lag, to = n, by = 1)] <- TRUE
    } else {
        src[seq_len(n - lag)] <- TRUE
    }

    dst[which(src) + lag] <- TRUE

    ## Make result with the same type, shape and attributes as x.
    result <- x

    ## Make result default to either NA or the fill value.
    if (is.null(fill)) {
        is.na(result) <- TRUE
    } else {
        result[] <- fill
    }

    ## Here's where we do the heavy lifting.
    result[rep(dst, m)] <- x[rep(src, m)]

    return(result)
}
