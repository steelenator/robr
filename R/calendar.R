### Functions for querying the calendar database.
###

calendar_sql_table <- function(table)
{
    sprintf("calendar.%s", table)
}

is_weekend_date <- function(date)
{
    as.POSIXlt(date, tz = "UTC")$wday %in% c(0L, 6L)
}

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

#' @export
calendar_is_weekend <- function(date)
{
    if (getOption("warn") > 0) {
        stopifnot(inherits(date, "Date"), length(date) >= 1, all(!is.na(date)))
    }

    is_weekend_date(date)
}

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
