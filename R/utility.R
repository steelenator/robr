### utility.R
### Utility functions.  Duh.

#' Objects of zeros, ones or missing values shaped like x.
#'
#' The result has the same type and attributes as \code{x}.
#' \code{ones()} uses \code{1L} for integer \code{x}.
#'
#' @param x Vector or matrix.
#'
#' @return An object like \code{x} filled with 0, 1 or \code{NA}.
#' @rdname zeros
#' @export
zeros <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.vector(x) || is.matrix(x))
    }

    result <- vector(mode = typeof(x), length = length(x))
    attributes(result) <- attributes(x)

    return(result)
}

#' @rdname zeros
#' @export
ones <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.vector(x) || is.matrix(x))
    }

    if (is.integer(x)) {
        one <- 1L
    } else {
        one <- 1
    }

    result <- zeros(x)
    result[] <- one

    return(result)
}

#' @rdname zeros
#' @export
nas <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.vector(x) || is.matrix(x))
    }

    result <- vector(mode = typeof(x), length = length(x))
    attributes(result) <- attributes(x)
    is.na(result) <- TRUE

    return(result)
}

#' Replace missing values with fallbacks.
#'
#' Like \code{ifelse(is.na(a), b, a)}, then repeats with each further
#' argument for values that are still missing.
#'
#' @param a Vector.
#' @param b Replacement for missing values of \code{a}.
#' @param ... Further replacements, used in order.
#'
#' @return A vector with missing values replaced where a replacement is
#'   available.
#' @export
ifna <- function(a, b, ...)
{
    result <- ifelse(is.na(a), b, a)
    for (x in list(...)) {
        result <- ifelse(is.na(result), x, result)
    }
    return(result)
}

#' Replace missing or non-finite values.
#'
#' \code{zero_nas()} replaces \code{NA} with 0, \code{zero_nf()}
#' replaces every non-finite value (\code{NA}, \code{NaN}, \code{Inf})
#' with 0, and \code{na_inf()} replaces infinite values with \code{NA}.
#'
#' @param x Numeric object.
#'
#' @return \code{x} with those values replaced.
#' @rdname zero_nas
#' @export
zero_nas <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x))
    }

    i <- which(is.na(x))
    if (length(i) > 0) {
        x[i] <- 0
    }

    return(x)
}

#' @rdname zero_nas
#' @export
zero_nf <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x))
    }

    i <- which(! is.finite(x))
    if (length(i) > 0) {
        x[i] <- 0
    }

    return(x)
}

#' @rdname zero_nas
#' @export
na_inf <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x))
    }

    i <- which(is.infinite(x))
    if (length(i) > 0) {
        is.na(x[i]) <- TRUE
    }

    return(x)
}

#' Time an expression and log how long it took.
#'
#' @param expr Expression to evaluate in the calling environment.
#'
#' @return The result of \code{system.time()}, invisibly.  The elapsed
#'   time is logged in seconds, minutes or hours.
#' @export
timing <- function(expr)
{
    tmp <- system.time(expr = eval.parent(substitute(expr)))
    sec <- tmp["elapsed"]
    min <- sec / 60
    hours <- min / 60
    if (hours > 1) {
        logr_info("%.2f hours", hours)
    } else if (min > 1) {
        logr_info("%.2f min", min)
    } else {
        logr_info("%.2f sec", sec)
    }

    return(invisible(tmp))
}

#' Trailing moving sums.
#'
#' The sum of each element and up to \code{window.size - 1} elements
#' before it.
#'
#' @param x Numeric or logical vector.
#' @param window.size Window length.
#' @param na.rm Treat missing values as 0; otherwise they propagate.
#'
#' @return A numeric vector of trailing sums.
#' @export
moving_sum <- function(x, window.size, na.rm = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x) || is.logical(x),
            is.vector(x),
            length(x) > 0,

            is_positive_int(window.size),

            is_switch(na.rm))
    }

    if (na.rm) {
        x <- zero_nas(x)
    }

    result <- cumsum(x)

    n <- length(x)

    if (n > window.size) {
        affectedIndexes <- seq(from = window.size + 1, to = n, by = 1)
        result[affectedIndexes] <-
            result[affectedIndexes] - result[affectedIndexes - window.size]
    }

    return(result)
}

#' Is every value in each trailing window TRUE?
#'
#' Missing values count as \code{FALSE}.  Windows at the start are
#' shorter than \code{window.size}, so they are \code{FALSE} unless the
#' window is full.
#'
#' @param x Logical vector.
#' @param window.size Window length.
#'
#' @return A logical vector.
#' @export
moving_all <- function(x, window.size)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.logical(x),
            is.vector(x),
            length(x) > 0,

            is_positive_int(window.size))
    }

    x[is.na(x)] <- FALSE

    result <- cumsum(x)

    n <- length(x)

    if (n > window.size) {
        affectedIndexes <- seq(from = window.size + 1, to = n, by = 1)
        result[affectedIndexes] <-
            result[affectedIndexes] - result[affectedIndexes - window.size]
    }

    return(result == window.size)
}

#' Rescale values to the range 0 to 1.
#'
#' @param x Numeric object.
#' @param na.rm Ignore missing values when finding the range.
#'
#' @return \code{(x - min(x)) / (max(x) - min(x))}, or all zeros if the
#'   range is zero.
#' @export
scale_zero_to_one <- function(x, na.rm = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),

            is_switch(na.rm))
    }

    if (length(x) > 0) {
        r <- range(x, na.rm = na.rm)
        rr <- r[2] - r[1]
        if (rr > 0) {
            y <- (x - r[1]) / rr
        } else {
            y <- x
            y[] <- 0
        }
        return(y)
    } else {
        return(x)
    }
}

#' Size of an object in megabytes.
#'
#' @param x Any object.
#'
#' @return \code{object.size(x) / 1024^2}.
#' @export
mb <- function(x)
{
    return(object.size(x) / 1024 ^ 2)
}

#' Largest objects in an environment.
#'
#' @param env Environment to inspect.
#' @param min.size Smallest size to report, in bytes.
#'
#' @return A one-column matrix of sizes in MB, named by object and
#'   sorted from largest to smallest.
#' @export
ls_largest <- function(env = parent.frame(), min.size = 1024 ^ 2)
{
    sizes <- sapply(ls(envir = env), function(x) object.size(get(x = x, envir = env)))

    sizes <- rev(sort(sizes[sizes >= min.size]))

    sizes <- round(as.matrix(sizes / 1024 ^ 2), 2)

    colnames(sizes) <- "MB"

    return(sizes)
}

#' Histogram panel for the diagonal of a pairs plot.
#'
#' Used in \code{pairs(...)} plots to draw histograms on the diagonal.
#'
#' @param x Values to histogram.
#' @param ... Passed to \code{rect()}.
#'
#' @return \code{NULL}, invisibly.  Called for the drawing.
#' @export
panel_hist <- function(x, ...)
{
    usr <- par("usr")
    on.exit(par(usr = usr))

    par(usr = c(usr[1 : 2], 0, 1.5))
    h <- hist(x, plot = FALSE)
    breaks <- h$breaks
    nB <- length(breaks)
    y <- h$counts
    y <- y / max(y)
    rect(breaks[-nB], 0, breaks[-1], y, col = "light grey", ...)

    return(invisible(NULL))
}

#' Which strings end with a suffix?
#'
#' @param suffix Suffix, as a string.
#' @param x Character vector.
#'
#' @return A logical vector.
#' @export
ends_with <- function(suffix, x)
{
    stopifnot(is_string(suffix),

              is.character(x))

    lengths <- sapply(x, nchar)

    endings <- substring(text = x, first = pmax(lengths - nchar(suffix) + 1, 1))

    return(endings == suffix)
}

#' Format numbers in engineering notation.
#'
#' @param x Numeric vector.
#' @param digits Digits after the decimal point.
#'
#' @return A character vector with exponents that are multiples of
#'   three, such as \code{"1.2e+6"}.
#' @export
eng <- function(x, digits = 1)
{
    ## Render numeric values in scientific notation with exponents that are
    ## multiples of three.
    exponent <- ifelse(x == 0, 0, trunc(log10(abs(x)))) %/% 3 * 3
    mantissa <- x * 10 ^ -exponent
    mantissa.format <- sprintf("%%.%df", digits)
    string <- paste(sprintf(mantissa.format, mantissa),
                    ifelse(exponent == 0, "",
                           sprintf("e%s%d", ifelse(exponent < 0, "-", "+"),
                                   abs(exponent))),
                    sep = "")
    return(string)
}

#' Render numeric values with commas separating thousands.
#'
#' \code{integer64} values are converted to double first.
#'
#' @param x Numeric vector or matrix.
#' @param digits Digits after the decimal point.
#'
#' @return A character vector, or a character matrix shaped like
#'   \code{x}.
#' @export
comma_sep <- function(x, digits = 0)
{
    ## integer64 (e.g. COUNT(*) from RMariaDB) is a double underneath;
    ## formatC() would print its bit pattern, which formats as 0.
    if (inherits(x, "integer64")) {
        x <- as.double(x)
    }

    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            is.vector(x) || is.matrix(x))
    }

    if (length(x) == 0) {
        result <- character(0)
    } else {
        result <- formatC(x = x, digits = digits, format = "f", big.mark = ",")
    }

    return(result)
}

#' Capitalize the first letter of each word.
#'
#' Words are separated by spaces.
#'
#' @param s Character vector.
#' @param strict If \code{TRUE}, lower-case the rest of each word.
#'
#' @return A character vector.
#' @export
capwords <- function(s, strict = FALSE)
{
    cap <- function(s)
    {
        ics <- toupper(substring(s, 1, 1))
        rest <- substring(s, 2)
        if (strict) {
            rest <- tolower(rest)
        }
        return(paste(ics, rest, sep = "", collapse = " "))
    }

    words <- strsplit(s, split = " ", fixed = TRUE)

    cw <- sapply(words, cap, USE.NAMES = ! is.null(names(s)))

    return(cw)
}

#' Objects stored in an R data file.
#'
#' @param filename Path to a file written by \code{save()}.
#'
#' @return A named list of the objects in the file.
#' @export
xdr_file_contents <- function(filename)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is_file(filename))
    }

    e <- new.env()
    what <- load(file = filename, envir = e)
    result <- mget(x = what, envir = e)
    return(result)
}

#' Plot the number of stocks in a universe over time.
#'
#' @param universe Logical matrix, dates by stocks, with dates as row
#'   names.
#' @param main Title.
#' @param ylab Y axis label.
#'
#' @return \code{NULL}, invisibly.  Called for the plot.
#' @export
plot_universe_size <- function(
    universe,
    main = "Universe Size",
    ylab = "Number Of Stocks")
{
    stopifnot(is.logical(universe),
              is.matrix(universe))

    date.axis.params <- get_date_axis_params(dates = rownames(universe))

    datetimes <- tail(date.axis.params$datetimes, -1)

    ## plot(as.Date(rownames(universe)), rowSums(universe), type = 'l', ann = FALSE)
    plot(datetimes, rowSums(universe), type = "l", ann = FALSE, axes = FALSE)
    date.axis.params$plot.axes()

    title(main = main, ylab = ylab)

    return(invisible(NULL))
}

#' Plot the sizes of several universes over time.
#'
#' @param universes List of logical matrices of the same type, shape and
#'   names.  If the list is named, a legend is drawn.
#' @param main Title.
#' @param ylab Y axis label.
#'
#' @return \code{NULL}, invisibly.  Called for the plot.
#' @export
plot_universes <- function(universes, main = "Universe Sizes", ylab = "Number Of Stocks")
{
    stopifnot(is.list(universes),
              length(universes) > 0,
              is.logical(universes[[1]]),
              is.matrix(universes[[1]]),
              all(sapply(X   = universes,
                         FUN = identical_type_shape_names,
                         b   = universes[[1]])))

    date.axis.params <- get_date_axis_params(dates = rownames(universes[[1]]))

    datetimes <- tail(date.axis.params$datetimes, -1)

    ## plot(as.Date(rownames(universe)), rowSums(universe), type = 'l', ann = FALSE)
    u <- Reduce(f = "|", x = universes)
    plot(datetimes, rowSums(u), type = "n", ann = FALSE, axes = FALSE)
    for (i in seq_along(universes)) {
        lines(datetimes, rowSums(universes[[i]]), col = i)
    }
    date.axis.params$plot.axes()
    if (! is.null(names(universes))) {
        legend(x = "bottom", inset = 0.03,
               legend = names(universes),
               lty = 1,
               col = seq_along(universes))
    }

    title(main = main, ylab = ylab)

    return(invisible(NULL))
}

#' Memory information from /proc/meminfo, as a list.
#'
#' @return A named list of numbers, one per line of
#'   \code{/proc/meminfo}, in the units given there (kB).
#' @export
meminfo <- function()
{
    txt = system2(command = "/bin/cat", args = "/proc/meminfo", stdout = TRUE)
    s <- strsplit(x = txt, split = ":? +")
    sizes <- as.list(as.numeric(sapply(X = s, FUN = "[", 2)))
    names(sizes) <- sapply(X = s, FUN = "[", 1)
    return(sizes)
}

#' Free memory in gigabytes.
#'
#' @return \code{MemFree} from \code{/proc/meminfo}, divided by
#'   \code{1024^2}.
#' @export
gigs_free_memory <- function()
{
    return(meminfo()$MemFree / 1024 ^ 2)
}

#' Number of cores to use for parallel work.
#'
#' Starts from \code{parallel::detectCores()} (1 if that is unknown),
#' caps it at \code{max.cores}, and, if memory limits are given, at the
#' number of cores that free memory can support.  Never less than 1.
#'
#' @param max.cores Largest number of cores to return, or \code{NULL}.
#' @param gigs.free.memory.per.core Free memory needed per core, in
#'   gigabytes, or \code{NULL} for no memory limit.
#'
#' @return A whole number of cores, at least 1.
#' @export
mc_cores <- function(max.cores = NULL, gigs.free.memory.per.core = NULL)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.null(max.cores) || is_positive_int(max.cores),

            is.null(gigs.free.memory.per.core) ||
            (is_scalar(gigs.free.memory.per.core) &&
             gigs.free.memory.per.core > 0))
    }

    result <- parallel::detectCores()
    if (is.na(result)) {
        result <- 1
    }

    if (! is.null(max.cores)) {
        result <- min(max.cores, result)
    }

    if (result > 1 && ! is.null(gigs.free.memory.per.core)) {
        result <- min(result, trunc(gigs_free_memory() / gigs.free.memory.per.core))
    }

    result <- max(result, 1)

    return(result)
}

#' Parse date-times written as "YYYY-MM-DD HH:MM:SS".
#'
#' @param str Character vector of date-times.
#'
#' @return A \code{POSIXct} vector, in the local time zone.
#' @export
parse_datetime <- function(str)
{
    return(as.POSIXct(strptime(x = str, format = "%Y-%m-%d %H:%M:%S")))
}

#' Split a matrix or data frame into a list of columns or rows.
#'
#' @param m Matrix or data frame.
#' @param byrow If \code{TRUE}, split into rows instead of columns.
#'
#' @return A list named with the column names, or row names if
#'   \code{byrow}.
#' @export
enlist <- function(m, byrow = FALSE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.matrix(m) || is.data.frame(m),

            is_switch(byrow))
    }

    if (byrow) {
        n <- nrow(m)
        f <- function(i) m[i, ]
        names <- rownames(m)
    } else {
        n <- ncol(m)
        f <- function(i) m[ , i]
        names <- colnames(m)
    }

    result <- lapply(X = seq_len(n), FUN = f)

    names(result) <- names

    return(result)
}

#' Give every element of a list of named lists the same names.
#'
#' Each inner list must have named items.  Missing items are added as
#' \code{NULL}, and items are put in the same order in every element.
#'
#' @param lis List of named lists.
#'
#' @return A list like \code{lis} whose elements all have the same
#'   names, in the same order.
#' @export
regularize_list <- function(lis)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.list(lis),
            all(sapply(X = lis, FUN = is.list))
        )
    }

    num.fields  <- sapply(X = lis, FUN = length)
    field.names <- lapply(X = lis, FUN = names )

    all.field.names <- unique(unlist(field.names))

    if (getOption("warn") > 0) {
        stopifnot(
            all(nchar(all.field.names) > 0)
        )
    }

    common.field.names <- Reduce(f = intersect, x = field.names)
    uncommon.field.names <- setdiff(x = all.field.names, y = common.field.names)

    result <- lapply(
        X   = lis,
        FUN = function(entry)
        {
            missing.fields.i <- which(is.na(match(uncommon.field.names, names(entry))))
            for (i in missing.fields.i) {
                name <- uncommon.field.names[i]
                values <- list(NULL)
                names(values) <- name
                entry <- append(x = entry, values = values)
            }
            ## Put fields in order.
            entry <- entry[all.field.names]
            return(entry)
        }
    )

    return(result)
}

#' Return a function that logs errors and optionally sends an email alert.
#'
#' \code{make_error_function} builds a handler for \code{options(error = ...)}
#' in non-interactive scripts.  The handler logs the error (and any pending
#' warnings) with \code{logr_error}, optionally emails it to the current user,
#' optionally saves a dump, runs an optional cleanup function, and quits with
#' status 1.
#'
#' Top-level \code{on.exit()} calls never run in an Rscript, so pass any
#' cleanup (for example disconnecting from a database) as \code{on.error}.
#'
#' @param program.name  Subject line of email alert.
#' @param args          Append to subject of email alert.
#' @param is.alert      Send an email if TRUE.
#' @param is.dump       Save the global environment to \code{<program.name>.dump} if TRUE.
#' @param on.error      Optional function of no arguments, called just before quitting.
#'   Errors it raises are ignored.
#'
#' @return A function of no parameters.
#' @export
make_error_function <- function(
    program.name,
    args     = NULL,
    is.alert = FALSE,
    is.dump  = FALSE,
    on.error = NULL)
{
    ## Don't check for warn level because it won't have been set yet.
    stopifnot(
        is_string(program.name),

        is.null(args) || is.character(args),

        is_switch(is.alert),

        is_switch(is.dump),

        is.null(on.error) || is.function(on.error)
    )

    error.function <- function()
    {
        subject <- program.name
        if (is.character(args) && length(args) > 0) {
            subject <- paste(subject, paste(args, collapse = " "))
        }

        ## last.warning is a list whose names are the warning messages.
        msg <- character()
        if (exists("last.warning") && length(last.warning) > 0) {
            msg <- c(msg, names(last.warning))
        }
        msg <- c(msg, geterrmessage())

        msg <- gsub(pattern = "^Error: ", replacement = "", x = msg)
        msg <- gsub(pattern = "\n$", replacement = "", x = msg)
        msg <- unlist(strsplit(x = msg, split = "\n", fixed = TRUE))

        logr_error(msg)

        if (is.alert) {
            user <- Sys.info()["user"]
            email(to = user, subject = subject, body = msg)
            logr_info("alert sent")
        }

        if (is.dump) {
            dump.frames()
            dump.file <- paste(program.name, ".dump", sep = "")
            save.image(file = dump.file, compress = TRUE)
            logr_info("dump saved to %s", dump.file)
        }

        if (is.function(on.error)) {
            try(on.error(), silent = TRUE)
        }

        logr_info("failure\n")
        quit(save = "no", status = 1)
    }

    return(error.function)
}

#' Turn a list of named lists inside out.
#'
#' For example, a list of records becomes a list of fields.
#'
#' @param lis List of lists.
#' @param regularize First call \code{regularize_list()} so every
#'   element has the same names.
#'
#' @return A list with one element per name; \code{NULL} and empty
#'   values become \code{NA}.
#' @export
transpose_list <- function(lis, regularize = TRUE)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.list(lis),
            all(sapply(X = lis, FUN = is.list)),

            is_switch(regularize)
        )
    }

    if (length(lis) == 0) {
        return(lis)
    }

    if (regularize) {
        lis <- regularize_list(lis)
    }

    field.names <- unique(unlist(lapply(X = lis, FUN = names)))

    fields <- lapply(
        X   = field.names,
        FUN = function(field.name)
        {
            values <- lapply(X = lis, "[[", field.name)
            j <- which(
                sapply(
                    X   = values,
                    FUN = function(x)
                        is.null(x) || is.list(x) && length(x) == 0
                )
            )
            is.na(values[j]) <- TRUE
            result <- unlist(x = values, recursive = FALSE, use.names = FALSE)
            return(result)
        }
    )

    names(fields) <- field.names

    return(fields)
}

#' Read a secret (API key, token) from a file.
#'
#' Returns the first line that is neither blank nor a \code{#} comment,
#' with surrounding white space removed.  Stops if the file is missing
#' or holds no such line.  The value is never logged.
#'
#' @param filename  Path to the key file, e.g. \code{"~/.api-key"}.
#'
#' @return The key as a string.
#' @export
read_key_file <- function(filename)
{
    stopifnot(is_string(filename))

    filename <- path.expand(filename)

    if (! file.exists(filename)) {
        stop(sprintf("missing %s", filename), call. = FALSE)
    }

    lines <- trimws(readLines(filename, warn = FALSE))
    lines <- lines[nzchar(lines) & ! startsWith(lines, "#")]

    if (length(lines) == 0) {
        stop(sprintf("%s is empty", filename), call. = FALSE)
    }

    return(lines[1])
}

#' Release number from a version.txt change log.
#'
#' The release number is the first non-commented token in the file,
#' e.g. \code{"robr-0.0.2.12"}.
#'
#' @param filename  Path to version.txt.
#'
#' @return The release number as a string.
#' @export
release_version <- function(filename)
{
    stopifnot(is_file(filename))

    result <- scan(
        file         = filename,
        what         = character(0),
        n            = 1,
        quiet        = TRUE,
        comment.char = "#"
    )

    return(result)
}
