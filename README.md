# robr

Small utility functions for R scripts and data pipelines.

## What's in it

- **Logging:** `logr_setlevel()`, `logr_debug()`, `logr_info()`,
  `logr_warn()`, `logr_error()` and `logr_memory_usage()` write
  timestamped, leveled messages.
- **Precondition and type checks:** predicates such as `is_string()`,
  `is_scalar()`, `is_int()`, `is_positive_int()`, `is_date()`,
  `is_file()`, `is_dir()`, `is_database()`, `identical_shape()` and
  `identical_type_shape()`, meant for `stopifnot()` blocks at the top of
  functions.
- **Database helpers:** `db_check_query()`, `db_check_execute()`,
  `db_dress_query()` and `db_disconnect_quietly()`.
- **Scripts:** `read_key_file()` reads an API key or token from a file,
  `release_version()` reads the release number from a `version.txt`
  change log, and `make_error_function()` builds an error handler that
  logs and optionally emails (`email()`, which calls `mailx`).
- **EC2:** `aws_my_iid()` and helpers that wait for instances, volumes
  and network interfaces, using the EC2 APIs and instance metadata.
- **Calendars:** `calendar_trading_dates()`, `calendar_holidays()`,
  `calendar_halfdays()` and friends, which read a `calendar` database.
- **Statistics and plots:** moving and exponentially weighted means,
  standard deviations and linear models (`moving_weighted_lm()`),
  returns, Sharpe and Sortino ratios, drawdowns, and performance plots.

Exported functions use `snake_case`.

## Installation

From a checkout:

```sh
R CMD INSTALL robr
```

From GitHub:

```r
remotes::install_github("steelenator/robr")
```

Dependencies: R (>= 4.1), DBI, graphics, httr2, parallel and stats;
RMariaDB and gplots are suggested. `email()` needs the `mailx` program.

## License

MIT. See `LICENSE`.
