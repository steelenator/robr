### redistribute.R
### Functions to alter distributions.

#' Replace extreme values with NA.
#'
#' For a matrix, each row is trimmed separately.  Give either \code{n}
#' or \code{p}.
#'
#' @param x Numeric vector or matrix.
#' @param n Number of smallest and of largest finite values to drop from
#'   each vector or row, at most \code{(m - 1) \%/\% 2} for \code{m}
#'   finite values.
#' @param p Fraction from 0 to 0.5; finite values below the \code{p}
#'   quantile or above the \code{1 - p} quantile are dropped.
#'
#' @return \code{x} with the dropped values set to \code{NA}.
#' @export
trim <- function(x, n = NULL, p = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),

            is.null(n) || is_nonnegative_int(n),

            is.null(p) || (is_scalar(p) && 0 <= p && p <= 0.5),

            xor(is.null(n), is.null(p))
        )
    }

    tails <- function(z)
    {
        ok <- which(is.finite(z))
        m  <- length(ok)
        if (m < 2L) {
            return(z)
        }

        if (! is.null(n)) {
            k <- as.integer(min(n, (m - 1L) %/% 2L))
            if (k < 1L) {
                return(z)
            }
            ord <- order(z[ok])
            drop <- c(ord[seq_len(k)], ord[seq.int(m - k + 1L, m)])
            is.na(z[ok[drop]]) <- TRUE
        } else {
            if (p <= 0) {
                return(z)
            }
            qs <- stats::quantile(
                x           = z[ok],
                probs       = c(p, 1 - p),
                names       = FALSE,
                na.rm       = FALSE,
                type        = 7
            )
            lo <- qs[1]
            hi <- qs[2]
            is.na(z[ok[z[ok] < lo | z[ok] > hi]]) <- TRUE
        }

        return(z)
    }

    if (is.matrix(x)) {
        result <- t(apply(X = x, MARGIN = 1, FUN = tails))
        if (! is.null(dimnames(x))) {
            dimnames(result) <- dimnames(x)
        }
        return(result)
    } else {
        result <- tails(x)
    }

    return(result)
}

#' Pull extreme values in to a limit.
#'
#' Like \code{trim()}, but extreme values are replaced by the limit
#' instead of \code{NA}.  For a matrix, each row is winsorized
#' separately.  Give either \code{n} or \code{p}.
#'
#' @param x Numeric vector or matrix.
#' @param n With finite values sorted, the limits are the values
#'   \code{n} places in from each end, with \code{n} at most
#'   \code{(m - 1) \%/\% 2} for \code{m} finite values.
#' @param p Fraction from 0 to 0.5; the limits are the \code{p} and
#'   \code{1 - p} quantiles of the finite values.
#'
#' @return \code{x} with values outside the limits moved to the limits.
#' @export
winsorize <- function(x, n = NULL, p = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),

            is.null(n) || is_nonnegative_int(n),

            is.null(p) || (is_scalar(p) && 0 <= p && p <= 0.5),

            xor(is.null(n), is.null(p))
        )
    }

    fences <- function(z)
    {
        ok <- which(is.finite(z))
        m  <- length(ok)
        if (m < 2L) {
            return(z)
        }

        if (! is.null(n)) {
            k <- as.integer(min(n, (m - 1L) %/% 2L))
            if (k < 1L) {
                return(z)
            }
            s  <- sort.int(z[ok], method = "quick")
            lo <- s[k]
            hi <- s[m - k + 1L]
        } else {
            if (p <= 0) {
                return(z)
            }
            qs <- stats::quantile(
                x           = z[ok],
                probs       = c(p, 1 - p),
                names       = FALSE,
                na.rm       = FALSE,
                type        = 7
            )
            lo <- qs[1]
            hi <- qs[2]
        }

        z[ok] <- pmin(pmax(z[ok], lo), hi)
        return(z)
    }

    if (is.matrix(x)) {
        result <- t(apply(X = x, MARGIN = 1, FUN = fences))
        if (! is.null(dimnames(x))) {
            dimnames(result) <- dimnames(x)
        }
        return(result)
    } else {
        result <- fences(x)
    }

    return(result)
}

#' Replace values by their ranks within each row, scaled to (0, 1).
#'
#' Ranks use average ties, and missing values stay missing.
#'
#' @param x Numeric matrix, rows by items.
#' @param universe Logical matrix of the same shape and names as
#'   \code{x}, or \code{NULL}.  Values where it is \code{FALSE} are set
#'   to \code{NA} before ranking.
#' @param center If \code{TRUE}, scale ranks to (-0.5, 0.5) instead.
#'
#' @return A matrix of scaled ranks: \code{rank / (n + 1)}, or
#'   \code{(rank - 1) / (n - 1) - 0.5} if centered, where \code{n} is
#'   the number of finite values in the row.
#' @export
uniformize <- function(x, universe = NULL, center = FALSE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.matrix(x),

            is.null(universe) || is.logical(universe),
            is.null(universe) || identical_shape_names(universe, x),
            is.null(universe) || ! any(is.na(universe)),

            is_switch(center)
        )
    }

    if (! is.null(universe)) {
        is.na(x[! universe]) <- TRUE
    }

    ranks <- t(apply(
        X           = x,
        MARGIN      = 1,
        FUN         = rank,
        na.last     = "keep",
        ties.method = "average"
    ))

    ns <- rowSums(is.finite(ranks))

    if (center) {
        result <- (ranks - 1) / (ns - 1) - 0.5
    } else {
        result <- ranks / (ns + 1)
    }

    is.na(result[is.infinite(result)]) <- TRUE

    return(result)
}

#' Replace values by normal scores of their ranks within each row.
#'
#' @param x Numeric matrix, rows by items.
#' @param universe Logical matrix, as for \code{uniformize()}.
#'
#' @return \code{qnorm(uniformize(x, universe))}.
#' @export
normalize <- function(x, universe = NULL)
{
    return(stats::qnorm(p = uniformize(x = x, universe = universe)))
}
