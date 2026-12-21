### performance.R
### Utility functions for finding and reporting returns.

#' Trading days per year.
#'
#' Default number of periods per year used to annualize daily returns.
#'
#' @format A single number, 252.
#' @export
DAYS_PER_YEAR <- 252

robr_textplot <- function(mm, ...)
{
    if (requireNamespace("gplots", quietly = TRUE)) {
        gplots::textplot(mm, ...)
        return(invisible(NULL))
    }
    graphics::plot.new()
    graphics::text(
        x      = 0.5,
        y      = 0.5,
        labels = paste(capture.output(print(mm)), collapse = "\n"),
        cex    = 0.8,
        adj    = c(0.5, 0.5),
        family = "mono"
    )

    return(invisible(NULL))
}

#' Express 1-centered returns in basis points.
#'
#' @param returns Numeric returns, where 1 means no change.
#'
#' @return \code{(returns - 1) * 1e4}.
#' @export
as_bps <- function(returns)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns)
        )
    }

    return((returns - 1) * 1e4)
}

#' Keep the rows of a dated object in a date range.
#'
#' Dates come from \code{names(x)} for a vector and \code{rownames(x)}
#' for a matrix.  Rows with \code{start.date <= date < end.date} are
#' kept.
#'
#' @param x Vector or matrix with dates as names or row names.
#' @param start.date First date to keep, as a \code{Date} or
#'   \code{"YYYY-MM-DD"} string, or \code{NULL} for the first date.
#' @param end.date First date not to keep, as a \code{Date} or string,
#'   or \code{NULL} to keep through the last date.
#'
#' @return \code{x} restricted to the selected rows.
#' @export
date_trim <- function(x, start.date = NULL, end.date = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.vector(x) || is.matrix(x),

            is.null(start.date) || is_string(start.date) || is_date(start.date),

            is.null(end.date) || is_string(end.date) || is_date(end.date)
        )
    }

    if (is.vector(x)) {
        dates.str <- names(x)
    } else {
        dates.str <- rownames(x)
    }

    dates <- as.Date(dates.str)

    if (is.null(start.date)) {
        start.date <- dates[1]
    } else {
        start.date <- as.Date(start.date)
    }

    if (is.null(end.date)) {
        end.date <- tail(dates, 1) + 1
    } else {
        end.date <- as.Date(end.date)
    }

    i <- which(dates >= start.date & dates < end.date)

    if (is.vector(x)) {
        result <- x[i]
    } else {
        result <- x[i, ]
    }

    return(result)
}

#' Portfolio returns from holdings and asset returns.
#'
#' @param portfolio Matrix of portfolio weights, dates by assets.
#' @param returns Matrix of asset returns, 1-centered, with the same
#'   type and shape as \code{portfolio}.
#' @param na.rm Passed to \code{rowSums()}.
#'
#' @return A vector of portfolio returns, one per row:
#'   \code{1 + rowSums(portfolio * (returns - 1))}.
#' @export
portfolio_returns <- function(portfolio, returns, na.rm = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(portfolio),
            is.matrix(portfolio),

            identical_type_shape(returns, portfolio),

            is_switch(na.rm)
        )
    }

    return(rowSums(portfolio * (returns - 1), na.rm = na.rm) + 1)
}

#' Total return over a series of returns.
#'
#' @param returns Numeric vector of returns, 1-centered (1 means no
#'   change).
#' @param is.compounding If \code{TRUE}, compound the returns
#'   (\code{prod(returns)}); otherwise add them
#'   (\code{1 + sum(returns - 1)}).
#' @param na.rm Drop missing returns.
#'
#' @return The total return, 1-centered.
#' @export
total_return <- function(returns, is.compounding = FALSE, na.rm = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),
            length(returns) >= 0,

            is_switch(is.compounding),

            is_switch(na.rm)
        )
    }

    if (is.compounding) {
        result <- prod(returns, na.rm = na.rm)
    } else {
        result <- sum(returns - 1, na.rm = na.rm) + 1
    }

    return(result)
}

#' Annualized return.
#'
#' With compounding, the total return raised to
#' \code{periods.per.year / n}, where \code{n} is the number of returns.
#' Without compounding, \code{1 + (mean(returns) - 1) * periods.per.year}.
#'
#' @param returns Numeric vector of returns, 1-centered.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param periods.per.year Periods per year, such as 252 for daily data.
#' @param na.rm Drop missing returns.
#'
#' @return The annualized return, 1-centered.
#' @export
annual_return <- function(
    returns,
    is.compounding   = FALSE,
    periods.per.year = DAYS_PER_YEAR,
    na.rm            = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),
            length(returns) > 0,

            is_switch(is.compounding),

            is_positive_int(periods.per.year),

            is_switch(na.rm)
        )
    }

    if (is.compounding) {
        if (na.rm) {
            n <- sum(! is.na(returns))
        } else {
            n <- length(returns)
        }
        tr <- total_return(
            returns        = returns,
            is.compounding = is.compounding,
            na.rm          = na.rm
        )
        ar <- exp(log(tr) / n) ^ periods.per.year
    } else {
        ar <- (mean(returns, na.rm = na.rm) - 1) * periods.per.year + 1
    }

    return(ar)
}

#' Annualized standard deviation of returns.
#'
#' The standard deviation of the returns (of their logs, if
#' compounding), times \code{sqrt(periods.per.year)}.  Fewer than two
#' returns gives 0.
#'
#' @param returns Numeric vector of returns, 1-centered.
#' @param is.compounding If \code{TRUE}, use log returns.
#' @param periods.per.year Periods per year, such as 252 for daily data.
#' @param na.rm Drop missing returns.
#'
#' @return The annualized standard deviation.
#' @export
annual_sd <- function(
    returns,
    is.compounding   = FALSE,
    periods.per.year = DAYS_PER_YEAR,
    na.rm            = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),

            is_switch(is.compounding),

            is_positive_int(periods.per.year),

            is_switch(na.rm)
        )
    }

    if (length(returns) < 2) {
        return(0)
    }

    if (is.compounding) {
        x <- log(returns)
    } else {
        x <- returns
    }

    sigma <- sd(x = x, na.rm = na.rm) * sqrt(periods.per.year)

    return(sigma)
}

#' Sharpe ratio.
#'
#' \code{(annual_return - 1) / annual_sd}, with a risk-free rate of
#' zero.  Non-finite results become 0.
#'
#' @param returns Numeric vector of returns, 1-centered.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param periods.per.year Periods per year, such as 252 for daily data.
#' @param na.rm Drop missing returns.
#'
#' @return The Sharpe ratio.
#' @export
sharpe_ratio <- function(
    returns,
    is.compounding   = FALSE,
    periods.per.year = DAYS_PER_YEAR,
    na.rm            = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),
            is_switch(is.compounding),
            is_positive_int(periods.per.year),
            is_switch(na.rm)
        )
        if (is.compounding) {
            stopifnot(all(returns > 0, na.rm = TRUE))
        }
    }

    mu <- annual_return(
        returns          = returns,
        is.compounding   = is.compounding,
        periods.per.year = periods.per.year,
        na.rm            = na.rm)

    sigma <- annual_sd(
        returns          = returns,
        is.compounding   = is.compounding,
        periods.per.year = periods.per.year,
        na.rm            = na.rm)

    sr <- zero_nf((mu - 1) / sigma)

    return(sr)
}

#' Sortino ratio.
#'
#' Like \code{sharpe_ratio()}, but the denominator is the annualized
#' standard deviation of only the returns below 1.  Non-finite results
#' become 0.
#'
#' @param returns Numeric vector of returns, 1-centered.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param periods.per.year Periods per year, such as 252 for daily data.
#' @param na.rm Drop missing returns.
#'
#' @return The Sortino ratio.
#' @export
sortino_ratio <- function(
    returns,
    is.compounding   = FALSE,
    periods.per.year = DAYS_PER_YEAR,
    na.rm            = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),
            is_switch(is.compounding),
            is_positive_int(periods.per.year),
            is_switch(na.rm)
        )
        if (is.compounding) {
            stopifnot(all(returns > 0, na.rm = TRUE))
        }
    }

    mu <- annual_return(
        returns          = returns,
        is.compounding   = is.compounding,
        periods.per.year = periods.per.year,
        na.rm            = na.rm
    )

    down <- returns[is.finite(returns) & returns < 1]
    sigma <- annual_sd(
        returns          = down,
        is.compounding   = is.compounding,
        periods.per.year = periods.per.year,
        na.rm            = na.rm
    )

    sr <- zero_nf((mu - 1) / sigma)

    return(sr)
}

#' Cumulative returns.
#'
#' @param returns Numeric vector of returns, 1-centered.
#' @param is.compounding If \code{TRUE}, \code{cumprod(returns)};
#'   otherwise \code{1 + cumsum(returns - 1)}.
#' @param na.rm Treat missing returns as 1 (no change).  If
#'   \code{FALSE}, missing returns propagate.
#'
#' @return A vector of cumulative returns, 1-centered.
#' @export
cumulative_return <- function(
    returns,
    is.compounding = FALSE,
    na.rm          = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),
            length(returns) >= 0,

            is_switch(is.compounding),

            is_switch(na.rm)
        )
    }

    if (na.rm) {
        returns[is.na(returns)] <- 1
    }

    if (is.compounding) {
        result <- cumprod(returns)
    } else {
        result <- cumsum(returns - 1) + 1
    }

    return(result)
}

#' Drawdown series.
#'
#' How far the cumulative return is below its running peak, starting
#' from 1 before the first return.
#'
#' @param returns Numeric vector of returns, 1-centered.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param na.rm Passed to \code{cumulative_return()}.
#'
#' @return A vector of drawdowns, one per return, as non-negative
#'   fractions of the peak for compounding returns.
#' @export
draw_down <- function(
    returns,
    is.compounding = FALSE,
    na.rm          = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),

            is_switch(is.compounding),

            is_switch(na.rm)
        )
    }

    cr <- cumulative_return(
        returns        = c(1, returns),
        is.compounding = is.compounding,
        na.rm          = na.rm)

    draw.down <- (cummax(cr) - cr) [-1]

    return(draw.down)
}

#' Find the maximum draw down in a series of returns.
#'
#' @param returns Numeric vector of 1-centered returns.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param na.rm Passed to \code{draw_down()}.
#'
#' @return Maximum draw down, a scalar.
#' @export
max_draw_down <- function(
    returns,
    is.compounding = FALSE,
    na.rm          = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns),
            length(returns) >= 0,

            is_switch(is.compounding),

            is_switch(na.rm)
        )
    }

    result <- max(draw_down(
        returns        = returns,
        is.compounding = is.compounding,
        na.rm          = na.rm))

    return(result)
}

#' Date axis settings for plotting dated series.
#'
#' Chooses tick spacing and label format from the length of the date
#' range: days, weeks, months, quarters, years or five years.
#'
#' @param dates Dates, as \code{Date}s or \code{"YYYY-MM-DD"} strings.
#' @param start.date,end.date Range to plot, as \code{Date}s or strings,
#'   or \code{NULL} for the first and last of \code{dates}.
#'
#' @return A list with \code{i} (indexes of the dates in range),
#'   \code{xlim}, \code{tics}, \code{fmt}, \code{vertical.grid.lines},
#'   \code{datetimes} (the dates as \code{POSIXct}, with a leading date
#'   for the axis), \code{plot.axes} (a function that draws the axes and
#'   grid) and \code{plot.points}.
#' @export
get_date_axis_params <- function(dates, start.date = NULL, end.date = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.character(dates) || inherits(dates, "Date"),

            is.null(start.date) || is_string(start.date) || is_date(start.date),

            is.null(end.date) || is_string(end.date) || is_date(end.date)
        )
    }

    find.first.monday <- function(date)
    {
        if (getOption("warn") > 0) {
            stopifnot(
                is_date(date)
            )
        }

        d <- seq(from = trunc(x = date, units = "day"), by = "days", length.out = 7)
        i <- which(weekdays(d) == "Monday")

        return(d[i])
    }

    dates <- as.Date(dates)

    if (is.null(start.date)) {
        start.date <- head(dates, 1)
    }
    start.date <- as.Date(start.date)

    if (is.null(end.date)) {
        end.date <- tail(dates, 1)
    }
    end.date <- as.Date(end.date)

    i <- which(start.date <= dates & dates <= end.date)

    use.dates <- dates[i]

    first.date <- head(use.dates, 1)
    last.date  <- tail(use.dates, 1)
    prev.date  <- first.date - 1
    next.date  <- last.date + 1

    ndays <- difftime(last.date, first.date, units = "days")
    attributes(ndays) <- NULL

    first.monday <- find.first.monday(first.date)

    this.first <- trunc.Date(first.date, units = "month")
    last.first <- trunc.Date(last.date,  units = "month")
    next.first <- seq.Date(from = last.first, by = "month", length.out = 2) [2]

    initial.date <- prev.date
    if (ndays <= 20) {
        vertical.grid.lines <- seq.Date(from = first.date, to = last.date, by = "day")
        tics <- vertical.grid.lines[
            ! (weekdays(vertical.grid.lines) %in% c("Sunday", "Saturday"))
        ]
        fmt <- "%b %d"
    } else if (ndays < 50) {
        vertical.grid.lines <- seq.Date(from = first.monday, to = last.date, by = "week")
        tics <- vertical.grid.lines[
            ! (weekdays(vertical.grid.lines) %in% c("Sunday", "Saturday"))
        ]
        fmt <- "%b %d"
    } else if (ndays <= 60) {
        vertical.grid.lines <- seq.Date(from = first.monday, to = last.date, by = "week")
        tics <- vertical.grid.lines
        fmt <- "%b %d"
    } else if (ndays < 365) {
        vertical.grid.lines <- seq.Date(from = this.first, to = next.first, by = "month")
        tics <- vertical.grid.lines
        fmt <- "%b"
        initial.date <- this.first
    } else if (ndays < 2 * 365) {
        vertical.grid.lines <- seq.Date(
            from = this.first, to = next.first, by = "3 months"
        )
        tics <- vertical.grid.lines
        fmt <- "%b'%02y"
        initial.date <- this.first
    } else if (ndays < 12 * 365) {
        vertical.grid.lines <- seq.Date(from = this.first, to = next.first, by = "year")
        tics <- vertical.grid.lines
        fmt <- "%Y"
        initial.date <- this.first
    } else {
        vertical.grid.lines <- seq.Date(
            from = this.first, to = next.first, by = "5 years"
        )
        tics <- vertical.grid.lines
        fmt <- "%Y"
        initial.date <- this.first
    }
    plot.axes <- function()
    {
        box()
        abline(h = axTicks(side = 2), lty = "dotted", col = "lightgrey")
        abline(h = 0, col = "lightgrey")
        abline(v = vertical.grid.lines, lty = "dotted", col = "lightgrey")
        axis.POSIXct(side = 1, at = tics, format = fmt)
        axis(side = 2)
    }

    if (start.date < head(use.dates, 1)) {
        augmented.dates <- as.POSIXct(c(start.date, use.dates))
    } else {
        augmented.dates <- as.POSIXct(c(initial.date, use.dates))
    }
    xlim <- range(augmented.dates)

    vertical.grid.lines <- as.POSIXct(vertical.grid.lines)
    datetimes           <- as.POSIXct(augmented.dates)

    result <- list(
        i                   = i,
        xlim                = xlim,
        tics                = tics,
        fmt                 = fmt,
        vertical.grid.lines = vertical.grid.lines,
        datetimes           = augmented.dates,
        plot.axes           = plot.axes,
        plot.points         = ndays <= 20
    )

    return(result)
}

## Split the device into a plot on top and a table of statistics below,
## sized for n.rows rows of statistics, and set the margins for the plot.
setup.two.panel.layout <- function(n.rows)
{
    f <- strheight("", units = "figure", cex = 1) * (n.rows * 1.55 + 4)
    layout(mat = cbind(c(1, 2)), heights = c(1 - f, f))

    ## First plot is the curve(s).
    par(mar = c(1, 4, 3, 2) + 0.1)

    return(invisible(NULL))
}

## Drop green3 from the palette, and fill in default colors and line styles
## for n.series series.
series.styles <- function(n.series, col = NULL, lty = NULL, lwd = NULL)
{
    palette(Filter(f = function(x) x != "green3", x = palette()))

    if (is.null(col)) {
        col <- seq_len(n.series)
    }
    if (is.null(lty)) {
        lty <- rep(1, n.series)
    }
    if (is.null(lwd)) {
        lwd <- rep(1, n.series)
    }

    return(list(col = col, lty = lty, lwd = lwd))
}

## Draw one line per column of series against datetimes, with the date axes
## and, for more than one series, a legend.
draw.dated.series <- function(
    datetimes,
    series,
    date.axis.params,
    styles,
    legend.x     = "topleft",
    legend.title = NULL,
    log          = "",
    na.rm        = FALSE)
{
    plot(range(datetimes), range(series, na.rm = na.rm),
         type = "n", log = log, ann = FALSE, axes = FALSE)
    date.axis.params$plot.axes()

    if (! is.null(legend.x) && ncol(series) > 1) {
        legend(x = legend.x, inset = 0.03,
               legend = colnames(series), col = styles$col,
               lty = styles$lty, lwd = styles$lwd,
               title = legend.title)
    }

    for (i in seq_len(ncol(series))) {
        lines(datetimes, series[ , i],
              col = styles$col[i], lty = styles$lty[i], lwd = styles$lwd[i])
    }

    return(invisible(NULL))
}

#' Plot cumulative returns with a table of statistics.
#'
#' Plots the cumulative return of each column against dates taken from
#' the row names, on a log scale, with a table below showing total
#' return (TR), annualized return (AR), Sharpe ratio (SR) and maximum
#' drawdown (MDD).  The graphics parameters are restored afterwards.
#'
#' @param returns Vector, matrix or data frame of returns, 1-centered,
#'   with dates as names or row names.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param periods.per.year Periods per year for annualized statistics.
#' @param show.stats If \code{FALSE}, omit the table of statistics.
#' @param start.date,end.date Range to plot, as \code{Date}s or strings,
#'   or \code{NULL} for the whole range.
#' @param main Title, or \code{NULL} for \code{"Return"}.
#' @param legend.x Legend position, or \code{NULL} for no legend.
#' @param legend.title Legend title.
#' @param subtitle Subtitle, or \code{NULL}.
#' @param col,lty,lwd Colors, line types and line widths, one per
#'   column, or \code{NULL} for defaults.
#'
#' @return \code{NULL}, invisibly.  Called for the plot.
#' @export
plot_returns <- function(
    returns,
    is.compounding   = FALSE,
    periods.per.year = DAYS_PER_YEAR,
    show.stats       = TRUE,
    start.date       = NULL,
    end.date         = NULL,
    main             = NULL,
    legend.x         = "topleft",
    legend.title     = NULL,
    subtitle         = NULL,
    col              = NULL,
    lty              = NULL,
    lwd              = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(returns),
            is.vector(returns) || is.matrix(returns) || is.data.frame(returns),

            is_switch(is.compounding),

            is_int(periods.per.year),

            is_switch(show.stats),

            is.null(start.date) || is_string(start.date) || is_date(start.date),

            is.null(end.date  ) || is_string(end.date  ) || is_date(end.date  ),

            is.null(main) || is_string(main)
        )
    }

    if (is.vector(returns)) {
        returns <- cbind("Return" = returns)
    }

    if (is.null(main)) {
        main <- "Return"
    }

    opar <- par(no.readonly = TRUE)
    on.exit(par(opar))

    if (show.stats) {
        setup.two.panel.layout(ncol(returns))
    }

    styles <- series.styles(ncol(returns), col = col, lty = lty, lwd = lwd)

    date.axis.params <- get_date_axis_params(
        dates      = rownames(returns),
        start.date = start.date,
        end.date   = end.date)
    datetimes <- date.axis.params$datetimes

    returns <- rbind(1, returns[date.axis.params$i, , drop = FALSE])

    r <- apply(
        X              = returns,
        MARGIN         = 2,
        FUN            = cumulative_return,
        is.compounding = is.compounding,
        na.rm          = TRUE)

    is.na(r[r <= 0]) <- TRUE
    draw.dated.series(
        datetimes        = datetimes,
        series           = r,
        date.axis.params = date.axis.params,
        styles           = styles,
        legend.x         = legend.x,
        legend.title     = legend.title,
        log              = "y",
        na.rm            = TRUE)

    add.plot.titles(main = main, ylab = "Return", subtitle = subtitle)

    if (show.stats) {
        ## Second plot is a table of performance statistics.
        par(mar = c(1, 1, 1, 1) + 0.1)

        trs <- apply(
            X              = returns,
            MARGIN         = 2,
            FUN            = total_return,
            is.compounding = is.compounding)

        ars <- apply(
            X                = returns,
            MARGIN           = 2,
            FUN              = annual_return,
            is.compounding   = is.compounding,
            periods.per.year = periods.per.year)

        srs <- apply(
            X                = returns,
            MARGIN           = 2,
            FUN              = sharpe_ratio,
            is.compounding   = is.compounding,
            periods.per.year = periods.per.year)

        mdds <- apply(
            X              = returns,
            MARGIN         = 2,
            FUN            = max_draw_down,
            is.compounding = is.compounding)

        mm <- matrix(data = "", nrow = ncol(returns), ncol = 4,
                     dimnames = list(colnames(returns),
                                     c("TR", "AR", "SR", "MDD")))

        mm[ , "TR"]  <- sprintf("%7.2f%%", (trs - 1) * 100)
        mm[ , "AR"]  <- sprintf("%7.2f%%", (ars - 1) * 100)
        mm[ , "SR"]  <- sprintf("%7.2f",   srs)
        mm[ , "MDD"] <- sprintf("%7.2f%%", mdds * 100)

        robr_textplot(mm, cex = 1, valign = "bottom", mar = c(0.1, 0.1, 0.1, 0.1))
    }

    return(invisible(NULL))
}

## Add the main title and, if given, a subtitle.
add.plot.titles <- function(main, ylab, subtitle = NULL)
{
    title(main = main, ylab = ylab)

    if (! is.null(subtitle)) {
        mtext(subtitle)
    }

    return(invisible(NULL))
}

#' Plot cumulative profit with a table of totals.
#'
#' Plots the cumulative sum of each column of \code{profit} against
#' dates taken from the row names, with a table below showing the total
#' profit and the maximum drawdown in dollars.
#'
#' @param profit Vector, matrix or data frame of profits per period,
#'   with dates as names or row names.
#' @param start.date,end.date Range to plot, as \code{Date}s or strings,
#'   or \code{NULL} for the whole range.
#' @param main Title, or \code{NULL} for \code{"Profit"}.
#' @param legend.x Legend position, or \code{NULL} for no legend.
#' @param legend.title Legend title.
#' @param subtitle Subtitle, or \code{NULL}.
#' @param col,lty,lwd Colors, line types and line widths, one per
#'   column, or \code{NULL} for defaults.
#'
#' @return \code{NULL}, invisibly.  Called for the plot.
#' @export
plot_profit <- function(
    profit,
    start.date   = NULL,
    end.date     = NULL,
    main         = NULL,
    legend.x     = "topleft",
    legend.title = NULL,
    subtitle     = NULL,
    col          = NULL,
    lty          = NULL,
    lwd          = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(profit),
            is.vector(profit) || is.matrix(profit) || is.data.frame(profit),

            is.null(start.date) || is_string(start.date) || is_date(start.date),

            is.null(end.date  ) || is_string(end.date  ) || is_date(end.date  ),

            is.null(main) || is_string(main)
        )
    }

    if (is.vector(profit)) {
        profit <- cbind("Profit" = profit)
    }

    if (is.null(main)) {
        main <- "Profit"
    }

    opar <- par(no.readonly = TRUE)
    on.exit(par(opar))

    setup.two.panel.layout(ncol(profit))

    styles <- series.styles(ncol(profit), col = col, lty = lty, lwd = lwd)

    date.axis.params <- get_date_axis_params(
        dates      = rownames(profit),
        start.date = start.date,
        end.date   = end.date)
    datetimes <- date.axis.params$datetimes

    profits <- rbind(0, profit[date.axis.params$i, , drop = FALSE])

    total <- apply(profits, 2, sum)
    cp    <- apply(profits, 2, cumsum)
    dd    <- apply(cp, 2, cummax) - cp
    mdd   <- apply(dd, 2, max)
    draw.dated.series(
        datetimes        = datetimes,
        series           = cp,
        date.axis.params = date.axis.params,
        styles           = styles,
        legend.x         = legend.x,
        legend.title     = legend.title)

    add.plot.titles(main = main, ylab = "Profit ($)", subtitle = subtitle)

    ## Second plot is a table of performance statistics.
    par(mar = c(1, 1, 1, 1) + 0.1)

    mm <- matrix(data = "", nrow = ncol(profits), ncol = 2,
                 dimnames = list(colnames(profits), c("Total", "MDD")))

    mm[ , "Total"] <- paste("$", comma_sep(total), sep = "")
    mm[ , "MDD"]   <- paste("$", comma_sep(mdd), sep = "")

    robr_textplot(mm, cex = 1, valign = "bottom", mar = c(0.1, 0.1, 0.1, 0.1))

    return(invisible(NULL))
}

#' Plot performance from profits and a fixed allocation.
#'
#' Converts profits to returns as \code{profit / allocation + 1} and
#' plots their cumulative return on a log scale, with a table below
#' showing profit, maximum drawdown in dollars (MDD), total return (TR),
#' annualized return (AR), Sharpe ratio (SR) and maximum drawdown in
#' percent.
#'
#' @param profit Vector, matrix or data frame of profits per period,
#'   with dates as names or row names, none missing or infinite.
#' @param allocation Capital allocated, a positive number.
#' @param is.compounding If \code{TRUE}, returns compound.
#' @param start.date,end.date Range to plot, as \code{Date}s or strings,
#'   or \code{NULL} for the whole range.
#' @param main Title, or \code{NULL} for \code{"Performance"}.
#' @param legend.x Legend position, or \code{NULL} for no legend.
#' @param legend.title Legend title.
#' @param subtitle Subtitle, or \code{NULL}.
#' @param col,lty,lwd Colors, line types and line widths, one per
#'   column, or \code{NULL} for defaults.
#'
#' @return \code{NULL}, invisibly.  Called for the plot.
#' @export
plot_performance <- function(
    profit, allocation,
    is.compounding = FALSE,
    start.date     = NULL,
    end.date       = NULL,
    main           = NULL,
    legend.x       = "topleft",
    legend.title   = NULL,
    subtitle       = NULL,
    col            = NULL,
    lty            = NULL,
    lwd            = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(profit),
            is.vector(profit) || is.matrix(profit) || is.data.frame(profit),
            is_all_good(profit),

            is_scalar(allocation),
            allocation > 0,

            is_switch(is.compounding),

            is.null(start.date) || is_string(start.date) || is_date(start.date),

            is.null(end.date  ) || is_string(end.date  ) || is_date(end.date  ),

            is.null(main) || is_string(main)
        )
    }

    if (is.vector(profit)) {
        profit <- cbind("Profit" = profit)
    }

    returns <- profit / allocation + 1

    if (is.null(main)) {
        main <- "Performance"
    }

    opar <- par(no.readonly = TRUE)
    on.exit(par(opar))

    setup.two.panel.layout(ncol(profit))

    styles <- series.styles(ncol(profit), col = col, lty = lty, lwd = lwd)

    date.axis.params <- get_date_axis_params(
        dates      = rownames(profit),
        start.date = start.date,
        end.date   = end.date)
    datetimes <- date.axis.params$datetimes

    returns <- rbind(1, returns[date.axis.params$i, , drop = FALSE])
    profit  <- rbind(0, profit [date.axis.params$i, , drop = FALSE])
    pnl  <- apply(profit, 2, sum)
    cp   <- apply(profit, 2, cumsum)
    dd   <- apply(cp, 2, cummax) - cp
    mddd <- apply(dd, 2, max)

    trs <- apply(
        X              = returns,
        MARGIN         = 2,
        FUN            = total_return,
        is.compounding = is.compounding)

    ars <- apply(
        X              = returns,
        MARGIN         = 2,
        FUN            = annual_return,
        is.compounding = is.compounding)

    srs <- apply(
        X              = returns,
        MARGIN         = 2,
        FUN            = sharpe_ratio,
        is.compounding = is.compounding)

    mdds <- apply(
        X              = returns,
        MARGIN         = 2,
        FUN            = max_draw_down,
        is.compounding = is.compounding)

    r <- apply(
        X              = returns,
        MARGIN         = 2,
        FUN            = cumulative_return,
        is.compounding = is.compounding)

    draw.dated.series(
        datetimes        = datetimes,
        series           = r,
        date.axis.params = date.axis.params,
        styles           = styles,
        legend.x         = legend.x,
        legend.title     = legend.title,
        log              = "y")

    add.plot.titles(main = main, ylab = "Return", subtitle = subtitle)

    ## Second plot is a table of performance statistics.
    par(mar = c(1, 1, 1, 1) + 0.1)

    mm <- matrix(data = "", nrow = ncol(returns), ncol = 6,
                 dimnames = list(colnames(returns),
                     c("Profit", "MDD", "TR", "AR", "SR", "%MDD")))

    mm[ , "Profit"] <- paste("$", comma_sep(pnl), sep = "")
    mm[ , "MDD"]    <- paste("$", comma_sep(mddd), sep = "")
    mm[ , "TR"]     <- sprintf("%7.2f%%", (trs - 1) * 100)
    mm[ , "AR"]     <- sprintf("%7.2f%%", (ars - 1) * 100)
    mm[ , "SR"]     <- sprintf("%7.2f",   srs)
    mm[ , "%MDD"]   <- sprintf("%7.2f%%", mdds * 100)

    robr_textplot(mm, cex = 1, valign = "bottom", mar = c(0.1, 0.1, 0.1, 0.1))

    return(invisible(NULL))
}
