### smoothr.R
### Smoothing functions.

## Absolute value of lambda below which we regard it as zero.
## Used so that we can treat lambda = -0 as the opposite of lambda = 0.
LAMBDA.THRESHOLD <- 0.0001

## Express lambda as a fraction between -1 and 1.
#' Convert between the two ways of giving lambda.
#'
#' Lambda can be a fraction, with absolute value at most 1, or a number
#' of observations, with absolute value above 1.  Values already in the
#' target form are left unchanged.  \code{convert_lambda()} turns a
#' number of observations \code{n} into \code{2 / (n + 1)}, and
#' \code{unconvert_lambda()} does the reverse.  The sign is kept, and
#' \code{-Inf} is treated as a negative lambda near zero.
#'
#' @param lambda Numeric vector of lambda values.
#'
#' @return Lambda as a fraction, or as a number of observations.
#' @rdname convert_lambda
#' @export
convert_lambda <- function(lambda)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(lambda),
            is.vector(lambda)
        )
    }

    sign.lambda <- ifelse(
        test = lambda < 0,
        yes  = -1,
        no   = 1
    )

    result <- ifelse(
        test = abs(lambda) <= 1,
        yes  = lambda,
        no   = sign.lambda * 2 / (abs(lambda) + 1)
    )

    i <- which(lambda < 0 & is.infinite(lambda))
    result[i] <- -LAMBDA.THRESHOLD

    return(result)
}

## Express lambda as a number of observations.
#' @rdname convert_lambda
#' @export
unconvert_lambda <- function(lambda)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(lambda)
        )
    }

    sign.lambda <- ifelse(
        test = lambda < 0,
        yes  = -1,
        no   = 1
    )

    result <- ifelse(
        test = abs(lambda) >= 1,
        yes  = lambda,
        no   = sign.lambda * (2 / abs(lambda) - 1)
    )

    threshold <- -(2 / LAMBDA.THRESHOLD - 1)
    i <- which(result <= threshold)
    result[i] <- -Inf

    return(result)
}

#' Number of terms holding a given share of exponential weights.
#'
#' @param lambda Lambda, as a non-negative fraction or number of
#'   observations.
#' @param min.frac Share of the total weight, from 0 to 1.
#'
#' @return The smallest number of leading weights whose share of the
#'   infinite exponential weight sum is at least \code{min.frac}.
#' @export
min_exponential_filter_length <- function(lambda, min.frac = 0.99)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_scalar(lambda),
            lambda >= 0,

            is_scalar(min.frac),
            min.frac >= 0,
            min.frac <= 1
        )
    }

    return(ceiling(log(1 - min.frac) / log(1 - convert_lambda(lambda))))
}

#' Trailing weighted moving average.
#'
#' Averages each position with the positions before it, using
#' \code{weights[1]} for the current position, \code{weights[2]} for the
#' one before, and so on.  Leading positions with incomplete windows are
#' \code{NA}.
#'
#' @param x Numeric vector or matrix; for a matrix, each column is
#'   averaged separately.
#' @param weights Weights, most recent first, such as from
#'   \code{exponential_weights()}.
#' @param na.rm Treat missing values as 0, but set the result to
#'   \code{NA} where the observed share of \code{abs(weights)} in the
#'   window is below \code{min.frac}.  Missing values are not otherwise
#'   reweighted.
#' @param inf.na Treat infinite values as missing.
#' @param min.frac Minimum observed share of \code{abs(weights)}.
#'
#' @return An object like \code{x} of trailing weighted averages.
#' @export
moving_weighted_mean <- function(x, weights, na.rm = TRUE, inf.na = TRUE, min.frac = 0.8)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x) || is.matrix(x),

            is.numeric(weights),
            is.vector(weights),
            length(weights) > 0,
            all(is.finite(weights)),

            is_switch(na.rm),

            is_switch(inf.na),

            is_scalar(min.frac),
            min.frac >= 0
        )
    }

    if (all(weights == 0)) {
        return(zeros(x))
    }

    ## Discard trailing zeros.
    weights <- weights[seq(from = 1, to = max(which(weights != 0)), by = 1)]

    if (inf.na) {
        x <- na_inf(x)
    }

    any.nax <- FALSE

    if (na.rm) {
        nax <- is.na(x)
        any.nax <- any(nax)
        if (any.nax) {
            x[nax] <- 0
            if (sum(abs(weights)) == 0) {
                bad.result <- nax
            } else {
                m <- stats::filter(
                    x      = ifelse(nax, 0, 1),
                    filter = abs(weights) / sum(abs(weights)),
                    method = "convolution",
                    sides  = 1)
                attributes(m) <- attributes(x)
                bad.result <- is.finite(m) & m < min.frac
            }
        }
    }

    result <- stats::filter(x = x, filter = weights, method = "convolution", sides = 1)

    attributes(result) <- attributes(x)

    if (na.rm && any.nax) {
        is.na(result[bad.result]) <- TRUE
    }

    return(result)
}

#' Exponentially decaying weights.
#'
#' Weight \code{i} (counting from 0, most recent first) is proportional
#' to \code{(1 - lambda)^i}.  If \code{abs(lambda)} is at most
#' \code{lambda.threshold}, or \code{lambda} is infinite, the weights
#' are uniform.  A negative \code{lambda} gives negative weights.
#'
#' @param lambda Lambda, as a fraction or a number of observations (see
#'   \code{convert_lambda()}).
#' @param n Number of weights.
#' @param lambda.threshold Lambda values this close to zero count as
#'   zero.
#' @param normalize If \code{TRUE}, divide by the sum of the absolute
#'   weights.
#'
#' @return A numeric vector of \code{n} weights.
#' @export
exponential_weights <- function(
    lambda, n,
    lambda.threshold = LAMBDA.THRESHOLD,
    normalize        = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(lambda),
            is.vector(lambda),
            length(lambda) == 1,
            ! is.na(lambda),
            ## Might be infinite so don't use is_scalar(lambda).

            is_positive_int(n),

            is_scalar(lambda.threshold),
            lambda.threshold >= 0,

            is_switch(normalize)
        )
    }

    if (abs(lambda) <= lambda.threshold || is.infinite(lambda)) {
        weights <- ifelse(lambda < 0, -1, 1) * rep(1 / n, n)
    } else {
        lambda <- convert_lambda(lambda)

        i <- seq(from = 0, by = 1, length.out = n)

        weights <- ifelse(lambda < 0, -1, 1) * abs(lambda) * (1 - abs(lambda)) ^ i
    }

    if (normalize) {
        weights <- weights / sum(abs(weights))
    }

    return(weights)
}

## Missing-value coverage of each trailing window, shared by
## moving_weighted_moments() and moving_weighted_lm().  seen is 1 where the
## value was observed and 0 where it is missing.
##   observed: share of the (signed) weight observed, for renormalizing
##   coverage: share of abs(weights) observed, for min.frac
##   n.seen, n.missed: counts of observed and missing values in the window
##   bad: windows whose coverage is below min.frac, or with fewer than
##        min.n observations
##   partial: windows with something missing that are not bad
calc.window.coverage <- function(seen, weights, min.frac, min.n)
{
    ## Share of the (signed) weight observed in each window, for
    ## renormalizing, and of abs(weights), for min.frac.
    observed <- moving_weighted_mean(x = seen, weights = weights / sum(weights),
                                     na.rm   = FALSE,
                                     inf.na  = FALSE)
    coverage <- moving_weighted_mean(x = seen, weights = abs(weights) / sum(abs(weights)),
                                     na.rm   = FALSE,
                                     inf.na  = FALSE)
    n.seen   <- moving_weighted_mean(x = seen, weights = rep(1, length(weights)),
                                     na.rm   = FALSE,
                                     inf.na  = FALSE)
    n.missed <- moving_weighted_mean(x = 1 - seen, weights = rep(1, length(weights)),
                                     na.rm   = FALSE,
                                     inf.na  = FALSE)

    bad <- is.finite(coverage) & (coverage < min.frac | coverage <= 0 | n.seen < min.n)

    partial <- is.finite(n.missed) & n.missed > 0 & ! bad

    return(list(
        observed = observed,
        coverage = coverage,
        n.seen   = n.seen,
        n.missed = n.missed,
        bad      = bad,
        partial  = partial
    ))
}

## Moving weighted first and second moments of x, skipping missing
## values.  Missing cells count as 0 in the convolution, then each window's
## sums are divided by the share of weight that was observed there, so a
## gap neither drags the mean toward 0 nor puts a fake 0 into the variance.
## Windows with nothing missing keep exactly the unrenormalized arithmetic.
## Windows whose observed share of abs(weights) is below min.frac, or with
## fewer than min.n observations, are flagged in `bad`.
moving_weighted_moments <- function(x, weights, na.rm, min.frac, min.n)
{
    nax <- is.na(x)

    if (! na.rm || ! any(nax)) {
        result <- list(
            sx  = moving_weighted_mean(
                x = x, weights = weights, na.rm = FALSE, inf.na = FALSE
            ),
            sxx = moving_weighted_mean(
                x = x ^ 2, weights = weights, na.rm = FALSE, inf.na = FALSE
            ),
            bad = NULL
        )
        return(result)
    }

    x[nax] <- 0
    seen <- ifelse(nax, 0, 1)

    sx  <- moving_weighted_mean(
        x = x, weights = weights, na.rm = FALSE, inf.na = FALSE
    )
    sxx <- moving_weighted_mean(
        x = x ^ 2, weights = weights, na.rm = FALSE, inf.na = FALSE
    )

    w <- calc.window.coverage(
        seen = seen, weights = weights, min.frac = min.frac, min.n = min.n
    )

    sx[w$partial]  <- sx[w$partial]  / w$observed[w$partial]
    sxx[w$partial] <- sxx[w$partial] / w$observed[w$partial]

    bad <- w$bad

    result <- list(sx = sx, sxx = sxx, bad = bad)

    return(result)
}

#' Trailing weighted moving standard deviation.
#'
#' Uses the same trailing windows and weights as
#' \code{moving_weighted_mean()}.  With \code{na.rm = TRUE}, missing
#' values drop out of their windows and the window is rescaled by the
#' share of weight observed; windows with too little observed weight, or
#' fewer than \code{min.n} observations, are \code{NA}.
#'
#' @param x Numeric vector or matrix.
#' @param weights Weights, most recent first.
#' @param na.rm Skip missing values, as described above.
#' @param inf.na Treat infinite values as missing.
#' @param min.frac Minimum observed share of \code{abs(weights)}.
#' @param min.n Minimum number of observations in a window.
#'
#' @return An object like \code{x} of trailing weighted standard
#'   deviations (\code{NA} throughout if fewer than two weights).
#' @export
moving_weighted_sd <- function(
    x, weights,
    na.rm    = TRUE,
    inf.na   = TRUE,
    min.frac = 0.8,
    min.n    = 2)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x) || is.matrix(x),

            is.numeric(weights),
            is.vector(weights),
            length(weights) > 0,
            all(is.finite(weights)),

            is_switch(na.rm),

            is_switch(inf.na),

            is_scalar(min.frac),
            min.frac >= 0,

            is_scalar(min.n),
            min.n >= 0
        )
    }

    if (all(weights == 0)) {
        return(zeros(x))
    }

    ## Discard trailing zeros.
    weights <- weights[seq(from = 1, to = max(which(weights != 0)), by = 1)]

    if (length(weights) < 2) {
        result <- x
        is.na(result) <- TRUE
        return(result)
    }

    if (inf.na) {
        x <- na_inf(x)
    }

    m <- moving_weighted_moments(x = x, weights = weights, na.rm = na.rm,
                                 min.frac = min.frac, min.n = min.n)

    d <- m$sxx - m$sx ^ 2
    result <- sqrt(abs(d))

    attributes(result) <- attributes(x)

    if (! is.null(m$bad)) {
        is.na(result[m$bad]) <- TRUE
    }

    return(result)
}

#' Trailing weighted moving Sharpe ratio.
#'
#' Annualized trailing weighted mean divided by the annualized trailing
#' weighted standard deviation, with missing values handled as in
#' \code{moving_weighted_sd()}.  Non-finite results become 0.
#'
#' @param x Vector or matrix of returns, 1-centered (1 means no
#'   change).
#' @param weights Weights, most recent first.
#' @param na.rm Skip missing values.
#' @param inf.na Treat infinite values as missing.
#' @param min.frac Minimum observed share of \code{abs(weights)}.
#' @param use.logs Use log returns; returns of 0 or less are treated as
#'   missing.
#' @param periods.per.year Periods per year, such as 252 for daily data.
#' @param min.n Minimum number of observations in a window.
#'
#' @return An object like \code{x} of trailing Sharpe ratios.
#' @export
moving_weighted_sharpe <- function(
    x, weights,
    na.rm            = TRUE,
    inf.na           = TRUE,
    min.frac         = 0.8,
    use.logs         = FALSE,
    periods.per.year = DAYS_PER_YEAR,
    min.n            = 2)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x) || is.matrix(x),

            is.numeric(weights),
            is.vector(weights),
            length(weights) > 0,
            all(is.finite(weights)),

            is_switch(na.rm),

            is_switch(inf.na),

            is_scalar(min.frac),
            min.frac >= 0,

            is_switch(use.logs),

            is_positive_int(periods.per.year),

            is_scalar(min.n),
            min.n >= 0
        )
    }

    ## Discard trailing zeros.
    weights <- weights[seq(from = 1, to = max(which(weights != 0)), by = 1)]

    if (length(weights) < 2) {
        result <- x
        is.na(result) <- TRUE
        return(result)
    }

    if (inf.na) {
        x <- na_inf(x)
    }

    ## x is 1-centered (gross returns).  Transform before handling missing
    ## values, so a missing return stays missing rather than becoming a 0
    ## that log() turns into -Inf (which zeroed the Sharpe for the whole
    ## window) or that x - 1 turns into a -100% return.  A gross return
    ## <= 0 has no log; treat it as missing.
    if (use.logs) {
        is.na(x[! is.na(x) & x <= 0]) <- TRUE
        x <- log(x)
    } else {
        x <- x - 1
    }

    m <- moving_weighted_moments(x = x, weights = weights, na.rm = na.rm,
                                 min.frac = min.frac, min.n = min.n)

    mu <- m$sx * periods.per.year

    d <- m$sxx - m$sx ^ 2
    sigma <- sqrt(abs(d)) * sqrt(periods.per.year)

    result <- zero_nf(mu / sigma)

    attributes(result) <- attributes(x)

    if (! is.null(m$bad)) {
        is.na(result[m$bad]) <- TRUE
    }

    return(result)
}

#' Weighted covariance and correlation.
#'
#' The covariance divides by \code{sum(w)}, not \code{sum(w) - 1}.
#'
#' @param x,y Numeric vectors of the same type and shape.
#' @param w Weights, of the same type and shape, or \code{NULL} for
#'   equal weights.
#'
#' @return The weighted covariance or correlation.
#' @rdname weighted_covariance
#' @export
weighted_covariance <- function(x, y, w = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x),

            identical_type_shape(y, x),

            is.null(w) || identical_type_shape(w, x)
        )
    }

    if (is.null(w)) {
        w <- rep(1, length(x))
    }

    result <- sum(w * (x - weighted.mean(x, w)) * (y - weighted.mean(y, w))) /
        sum(w)

    return(result)
}

#' @rdname weighted_covariance
#' @export
weighted_correlation <- function(x, y, w = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x),

            identical_type_shape(y, x),

            is.null(w) || identical_type_shape(w, x)
        )
    }

    if (is.null(w)) {
        w <- rep(1, length(x))
    }

    result <- weighted_covariance(x, y, w) /
        sqrt(weighted_covariance(x, x, w) *
             weighted_covariance(y, y, w))

    return(result)
}

#' Moving weighted linear models.
#'
#' Regress y on x over trailing windows.  Missing values are handled like
#' \code{moving_weighted_sd()}: a cell where x or
#' y is missing drops out of its windows,
#' each window's sums are divided by the share of weight observed there,
#' and windows whose observed share of \code{abs(weights)} is below \code{min.frac}, or
#' with fewer than \code{min.n} observations, are \code{NA}.  Windows with nothing
#' missing keep exactly the unrenormalized arithmetic.  \code{err} and \code{y.hat} are
#' \code{NA} where x or y is missing.
#'
#' @param x Numeric vector of explanatory values.
#' @param y Numeric vector of responses, or matrix of responses with one
#'   row per element of \code{x}.
#' @param weights Weights, most recent first, no longer than \code{x}.
#' @param center If \code{TRUE}, fit an intercept; otherwise fit through
#'   the origin, and \code{alpha} is 0.
#' @param na.rm Skip pairs where x or y is missing.
#' @param inf.na Treat infinite values as missing.
#' @param min.frac Minimum observed share of \code{abs(weights)}.
#' @param min.n Minimum number of observed (x, y) pairs in a window; windows
#'   with fewer are NA (alpha, beta and r), like those whose observed share
#'   of abs(weights) is below min.frac.  Default 2.  Only applies with
#'   na.rm = TRUE when something is missing.
#'
#' @return A list with \code{alpha}, \code{beta}, \code{r} (correlation),
#'   \code{y.hat} and \code{err}, each shaped like \code{y}.
#' @export
moving_weighted_lm <- function(
    x, y, weights,
    center   = TRUE,
    na.rm    = TRUE,
    inf.na   = TRUE,
    min.frac = 0,
    min.n    = 2)
{

    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x),

            is.numeric(y),
            is.vector(y) || is.matrix(y),
            ifelse(is.vector(y), length(y), nrow(y)) == length(x),

            is.numeric(weights),
            is.vector(weights),
            length(weights) > 0,
            length(weights) <= length(x),
            all(is.finite(weights)),
            any(weights != 0),

            is_switch(center),

            is_switch(na.rm),

            is_switch(inf.na),

            is_scalar(min.frac),
            min.frac >= 0,

            is_scalar(min.n),
            min.n >= 0
        )
    }

    ## Discard trailing zeros.
    weights <- weights[seq(from = 1, to = max(which(weights != 0)), by = 1)]

    if (inf.na) {
        x <- na_inf(x)
        y <- na_inf(y)
    }

    if (is.matrix(y)) {
        ## Convert x to the same dimension as y so one missing-value mask
        ## covers both.
        tmp <- y
        tmp[] <- x
        x <- tmp
    }

    if (length(weights) < 2) {
        result <- y
        is.na(result) <- TRUE
        result <- list(
            alpha = result,
            beta  = result,
            r     = result,
            y.hat = result,
            err   = result)
        return(result)
    }

    omit <- is.na(x) | is.na(y)

    ## Kept with their missing values for y.hat and err.
    x.raw <- x
    y.raw <- y

    bad <- NULL

    if (na.rm && any(omit)) {
        x[omit] <- 0
        y[omit] <- 0
        seen <- ifelse(omit, 0, 1)

        w <- calc.window.coverage(
            seen = seen, weights = weights, min.frac = min.frac, min.n = min.n
        )

        observed <- w$observed
        partial  <- w$partial
        bad      <- w$bad
    }

    moment <- function(z)
    {
        s <- moving_weighted_mean(x = z, weights = weights, na.rm = FALSE, inf.na = FALSE)
        if (! is.null(bad)) {
            s[partial] <- s[partial] / observed[partial]
        }
        return(s)
    }

    sxx <- moment(x ^ 2)
    syy <- moment(y ^ 2)
    sxy <- moment(x * y)

    if (center) {
        sx  <- moment(x)
        sy  <- moment(y)
        sxx <- sxx - sx ^ 2
        syy <- syy - sy ^ 2
        sxy <- sxy - sx * sy
    }

    beta  <- sxy / sxx

    if (center) {
        alpha <- (sy - beta * sx)
    } else {
        alpha <- beta
        alpha[] <- 0
    }

    r <- sxy / sqrt(pmax(sxx * syy, 0))

    if (! is.null(bad)) {
        is.na(alpha[bad]) <- TRUE
        is.na(beta[bad])  <- TRUE
        is.na(r[bad])     <- TRUE
    }

    y.hat <- alpha + beta * x.raw

    err <- y.raw - y.hat

    result <- list(alpha = alpha, beta = beta, r = r, y.hat = y.hat, err = err)

    return(result)
}
