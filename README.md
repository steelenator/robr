# robr

Small utility functions for R scripts and data pipelines: logging,
precondition checks, database helpers, script error handling, EC2 and
system helpers, trading calendars, rolling statistics, and return and
performance summaries and plots.

## Installation

From GitHub:

```r
remotes::install_github("steelenator/robr")
```

From a checkout:

```sh
R CMD INSTALL robr
```

robr needs R (>= 4.1) and imports DBI, graphics, httr2, parallel and
stats.  RMariaDB and gplots are suggested: `is_database()` recognizes
RMariaDB connections, and the `plot_*()` functions draw their tables of
statistics with gplots when it is installed (otherwise in plain text).
`email()` needs the `mailx` program.

Then load it with `library(robr)`.

## Examples

### Script logging and error handling

```r
library(robr)

program.name <- "example"
args <- commandArgs(trailingOnly = TRUE)
logr_info("%s %s", program.name, paste(args, collapse = " "))
logr_info("release %s", release_version("version.txt"))

options(error = make_error_function(
    program.name = program.name,
    args         = args,
    is.alert     = FALSE,
    on.error     = function() db_disconnect_quietly(db)
))

logr_setlevel(LOGR_LEVELS$DEBUG)   # also show DEBUG messages
logr_debug("starting")
logr_memory_usage()
logr_setlevel()                    # back to the default, INFO

logr_info("success\n")
```

Each message is written with a timestamp and its level.  Messages below
the current level are dropped.  If the script fails, the handler from
`make_error_function()` logs the error and any pending warnings, runs
`on.error` if given, and quits with status 1.  With `is.alert = TRUE` it
also emails the error to the current user.

### Precondition checks

The `is_*()` and `identical_*()` predicates are meant for `stopifnot()`
blocks at the top of functions.  Most functions run their checks only
when `getOption("warn") > 0` (the default is 0), so set
`options(warn = 1)` to turn them on.

```r
scale_returns <- function(returns, weights, label)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_string(label),
            is.numeric(returns),
            is.matrix(returns),
            identical_shape(weights, returns),
            is_positive_int(ncol(returns))
        )
    }
    returns * weights
}
```

Other useful predicates: `is_scalar()`, `is_int()`,
`is_nonnegative_int()`, `is_switch()` (a single TRUE or FALSE),
`is_date()`, `is_file()`, `is_dir()`, `identical_type_shape()` and
`is_all_good()` (no missing or infinite values).

### Database helpers

```r
db <- DBI::dbConnect(RMariaDB::MariaDB(), dbname = "calendar")

result <- try(DBI::dbGetQuery(db, "SELECT Date FROM calendar.holiday"))
db_check_query(result)             # stops and logs if result is an error
holidays <- as.Date(result$Date)

n <- try(DBI::dbExecute(db, "DELETE FROM calendar.half_day WHERE 0"))
db_check_execute(n)                # TRUE if n is a non-negative integer

db_disconnect_quietly(db)          # safe even if db is NULL or closed
```

`db_dress_query()` trims a SQL string and ends it with a newline.

### Rolling and exponentially weighted statistics

```r
x <- 1 + rnorm(500, sd = 0.01)     # 1-centered daily returns

w <- exponential_weights(lambda = 60, n = 250)   # 60-observation span
m <- moving_weighted_mean(x = x, weights = w)
s <- moving_weighted_sd(x = x, weights = w)
sr <- moving_weighted_sharpe(x = x, weights = w)

market <- 1 + rnorm(500, sd = 0.01)
fit <- moving_weighted_lm(x = market, y = x, weights = w)
head(fit$beta)

convert_lambda(60)                 # 60 observations as a fraction
unconvert_lambda(convert_lambda(60))
```

`lambda` can be given as a fraction (absolute value at most 1) or as a
number of observations (above 1); `convert_lambda()` and
`unconvert_lambda()` convert between the two.  Weights are listed most
recent first.  With `na.rm = TRUE`, windows with too little observed
weight become `NA`.

### Returns and performance

```r
dates <- seq(as.Date("2026-01-02"), by = "day", length.out = 400)
dates <- dates[!calendar_is_weekend(dates)]
returns <- setNames(1 + rnorm(length(dates), 0.0003, 0.01), as.character(dates))

total_return(returns)
annual_return(returns)
annual_sd(returns)
sharpe_ratio(returns)
sortino_ratio(returns)
max_draw_down(returns)

plot_returns(returns)
profit <- (returns - 1) * 1e6       # profit on a $1,000,000 allocation
plot_performance(profit = profit, allocation = 1e6)
```

Returns are 1-centered throughout: 1 means no change, 1.01 is a 1%
gain.  Pass `is.compounding = TRUE` for returns that compound.

## Index

- `R/aws.R` (EC2 clients, instances, volumes, network interfaces):
  `aws_is_ec2()`, `aws_is_instance()`, `aws_is_network_interface()`, `aws_is_volume()`,
  `aws_tagged_name()`, `aws_xtab()`, `aws_update_instance()`, `aws_update_volume()`,
  `aws_update_network_interface()`, `aws_wait_for_instance_to_run()`,
  `aws_wait_for_instance_to_ssh()`, `aws_wait_for_volume()`,
  `aws_wait_for_network_interface()`, `aws_my_iid()`

- `R/calendar.R` (Trading calendars from a `calendar` database):
  `calendar_holidays()`, `calendar_halfdays()`, `calendar_option_expiration_dates()`,
  `calendar_trading_dates()`, `calendar_is_holiday()`, `calendar_is_halfday()`,
  `calendar_is_weekend()`, `calendar_is_trading_date()`, `calendar_prev_trading_date()`,
  `calendar_next_trading_date()`

- `R/checkr.R` (Predicates for precondition checks):
  `is_switch()`, `is_scalar()`, `is_int()`, `is_positive_int()`, `is_nonnegative_int()`,
  `is_string()`, `is_file()`, `is_dir()`, `is_date()`, `is_database()`, `is_between()`,
  `is_all_good()`, `is_all_identical()`, `identical_type()`, `identical_shape()`,
  `identical_names()`, `identical_type_shape()`, `identical_shape_names()`,
  `identical_type_shape_names()`

- `R/db.R` (Database helpers):
  `db_check_query()`, `db_check_execute()`, `db_dress_query()`,
  `db_disconnect_quietly()`

- `R/email.R` (Sending email with `mailx`):
  `email()`

- `R/lagr.R` (Lagging vectors and arrays):
  `lagr()`

- `R/logr.R` (Leveled, timestamped logging):
  `LOGR_LEVELS`, `logr_setlevel()`, `logr()`, `logr_debug()`, `logr_info()`,
  `logr_warn()`, `logr_error()`, `logr_memory_usage()`

- `R/net.R` (Reachability checks):
  `net_ping()`, `net_ssh_ping()`

- `R/performance.R` (Returns, risk statistics, performance plots):
  `DAYS_PER_YEAR`, `as_bps()`, `date_trim()`, `portfolio_returns()`, `total_return()`,
  `annual_return()`, `annual_sd()`, `sharpe_ratio()`, `sortino_ratio()`,
  `cumulative_return()`, `draw_down()`, `max_draw_down()`, `get_date_axis_params()`,
  `plot_returns()`, `plot_profit()`, `plot_performance()`

- `R/redistribute.R` (Trimming, winsorizing, rank transforms):
  `trim()`, `winsorize()`, `uniformize()`, `normalize()`

- `R/smoothr.R` (Weighted and rolling statistics):
  `convert_lambda()`, `unconvert_lambda()`, `exponential_weights()`,
  `min_exponential_filter_length()`, `moving_weighted_mean()`, `moving_weighted_sd()`,
  `moving_weighted_sharpe()`, `moving_weighted_lm()`, `weighted_covariance()`,
  `weighted_correlation()`

- `R/sys.R` (Linux memory and block devices):
  `sys_meminfo()`, `sys_lsblk()`

- `R/utility.R` (General helpers and script support):
  `zeros()`, `ones()`, `nas()`, `ifna()`, `zero_nas()`, `zero_nf()`, `na_inf()`,
  `timing()`, `moving_sum()`, `moving_all()`, `scale_zero_to_one()`, `mb()`,
  `ls_largest()`, `meminfo()`, `gigs_free_memory()`, `mc_cores()`, `panel_hist()`,
  `ends_with()`, `eng()`, `comma_sep()`, `capwords()`, `xdr_file_contents()`,
  `plot_universe_size()`, `plot_universes()`, `parse_datetime()`, `enlist()`,
  `regularize_list()`, `transpose_list()`, `make_error_function()`, `read_key_file()`,
  `release_version()`

## Naming

Exported functions use `snake_case`, and exported constants use
`UPPER_SNAKE_CASE` (`DAYS_PER_YEAR`, `LOGR_LEVELS`).  Parameters, local
variables and internal functions use `dot.case`.

## License

MIT.  See `LICENSE`.
