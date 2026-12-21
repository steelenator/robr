### Functions for querying the calendar database.
###

calendar_sql_table <- function(table)
{
    return(sprintf("calendar.%s", table))
}

is_weekend_date <- function(date)
{
    return(as.POSIXlt(date, tz = "UTC")$wday %in% c(0L, 6L))
}

#' Dates listed in the calendar database.
#'
#' Read the \code{Date} column of \code{calendar.half_day},
#' \code{calendar.holiday} or \code{calendar.option_expiration}.
#'
#' @param db Connection to a database server that has a \code{calendar}
#'   database.
#'
#' @return A \code{Date} vector.
#' @rdname calendar_dates
#' @export
calendar_halfdays <- function(db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    sql <- sprintf("SELECT Date FROM %s", calendar_sql_table("half_day"))
    d <- DBI::dbGetQuery(db, sql)
    result <- as.Date(strptime(x = d$Date, format = "%Y-%m-%d"))
    return(result)
}

#' @rdname calendar_dates
#' @export
calendar_holidays <- function(db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    sql <- sprintf("SELECT Date FROM %s", calendar_sql_table("holiday"))
    d <- DBI::dbGetQuery(db, sql)
    result <- as.Date(strptime(x = d$Date, format = "%Y-%m-%d"))
    return(result)
}

#' @rdname calendar_dates
#' @export
calendar_option_expiration_dates <- function(db)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db))
    }

    sql <- sprintf("SELECT Date FROM %s", calendar_sql_table("option_expiration"))
    d <- DBI::dbGetQuery(db, sql)
    result <- as.Date(strptime(x = d$Date, format = "%Y-%m-%d"))
    return(result)
}

#' Trading dates in a date range.
#'
#' Every date from \code{start.date} through \code{end.date}, inclusive,
#' except weekends and the holidays in \code{calendar.holiday}.
#'
#' @param db Connection to a database server that has a \code{calendar}
#'   database.
#' @param start.date,end.date First and last \code{Date} to consider,
#'   with \code{end.date >= start.date}.
#'
#' @return A \code{Date} vector of trading dates, in order.
#' @export
calendar_trading_dates <- function(db, start.date, end.date)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),
            is_date(start.date),
            is_date(end.date),
            end.date >= start.date
        )
    }

    if (start.date == end.date) {
        dates <- start.date
    } else {
        dates <- seq.Date(from = start.date, to = end.date, by = "day")
    }

    holidays <- calendar_holidays(db = db)

    dates <- dates[is.na(match(dates, holidays))]
    dates <- dates[!is_weekend_date(dates)]

    ## Don't pass back integer dates.
    dates <- as.Date(as.double(dates))

    return(dates)
}

#' Is a date a half day or a holiday?
#'
#' Look the date up in \code{calendar.half_day} or
#' \code{calendar.holiday}.
#'
#' @param db Connection to a database server that has a \code{calendar}
#'   database.
#' @param date A single \code{Date}.
#'
#' @return \code{TRUE} or \code{FALSE}.
#' @rdname calendar_is
#' @export
calendar_is_halfday <- function(db, date)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db), is_date(date))
    }

    sql <- sprintf(
        'SELECT Date FROM %s WHERE Date = "%s"',
        calendar_sql_table("half_day"),
        as.character(date)
    )
    d <- DBI::dbGetQuery(db, sql)
    return(nrow(d) > 0)
}

#' @rdname calendar_is
#' @export
calendar_is_holiday <- function(db, date)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db), is_date(date))
    }

    sql <- sprintf(
        'SELECT Date FROM %s WHERE Date = "%s"',
        calendar_sql_table("holiday"),
        as.character(date)
    )
    d <- DBI::dbGetQuery(db, sql)
    return(nrow(d) > 0)
}

#' Is a date a Saturday or Sunday?
#'
#' @param date A \code{Date} or vector of \code{Date}s, none missing.
#'
#' @return A logical vector, one element per date.
#' @export
calendar_is_weekend <- function(date)
{
    if (getOption("warn") > 0) {
        stopifnot(inherits(date, "Date"), length(date) >= 1, all(!is.na(date)))
    }

    return(is_weekend_date(date))
}

#' Is a date a trading date?
#'
#' A trading date is neither a weekend nor a holiday in
#' \code{calendar.holiday}.
#'
#' @param db Connection to a database server that has a \code{calendar}
#'   database.
#' @param date A single \code{Date}.
#'
#' @return \code{TRUE} or \code{FALSE}.
#' @export
calendar_is_trading_date <- function(db, date)
{
    if (getOption("warn") > 0) {
        stopifnot(is_database(db), is_date(date))
    }

    is.weekend <- calendar_is_weekend(date = date)
    is.holiday <- calendar_is_holiday(db = db, date = date)

    return(!is.weekend && !is.holiday)
}

#' Trading date before or after a date.
#'
#' \code{calendar_prev_trading_date()} returns the latest trading date
#' before \code{date}, and \code{calendar_next_trading_date()} the
#' earliest trading date after \code{date}.  \code{date} itself is never
#' returned.  Both stop if there is no trading date within
#' \code{max.days} days.
#'
#' @param db Connection to a database server that has a \code{calendar}
#'   database.
#' @param date A single \code{Date}.
#' @param max.days Largest number of days to search.
#'
#' @return A single \code{Date}.
#' @rdname calendar_adjacent_trading_date
#' @export
calendar_prev_trading_date <- function(db, date, max.days = 30L)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),
            is_date(date),
            is_positive_int(max.days)
        )
    }

    prev.date <- date - 1
    n <- 0L
    while (!calendar_is_trading_date(db = db, date = prev.date)) {
        n <- n + 1L
        if (n > max.days) {
            stop(sprintf(
                "no trading date within %d days before %s",
                max.days,
                as.character(date)
            ), call. = FALSE)
        }
        prev.date <- prev.date - 1
    }

    return(prev.date)
}

#' @rdname calendar_adjacent_trading_date
#' @export
calendar_next_trading_date <- function(db, date, max.days = 30L)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_database(db),
            is_date(date),
            is_positive_int(max.days)
        )
    }

    next.date <- date + 1
    n <- 0L
    while (!calendar_is_trading_date(db, next.date)) {
        n <- n + 1L
        if (n > max.days) {
            stop(sprintf(
                "no trading date within %d days after %s",
                max.days,
                as.character(date)
            ), call. = FALSE)
        }
        next.date <- next.date + 1
    }

    return(next.date)
}
