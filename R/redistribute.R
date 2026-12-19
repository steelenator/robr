### redistribute.R
### Functions to alter distributions.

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

#' @export
normalize <- function(x, universe = NULL)
{
    stats::qnorm(p = uniformize(x = x, universe = universe))
}
