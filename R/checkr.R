### checkr.R
### Functions to use in pre- and post-condition checks.

#' @export
identical_type <- function(a, b)
{
    return(identical(typeof(a), typeof(b)))
}

#' @export
identical_shape <- function(a, b)
{
    return((is.vector(a) && is.vector(b) && length(a) == length(b))
           || (is.array(a) && is.array(b) && identical(dim(a), dim(b))))
}

#' @export
identical_type_shape <- function(a, b)
{
    return(identical_type(a, b) && identical_shape(a, b))
}

#' @export
identical_names <- function(a, b)
{
    return((   is.vector(a) && identical(names(a),    names(b))
            || is.array(a)  && identical(dimnames(a), dimnames(b))))
}

#' @export
identical_type_shape_names <- function(a, b)
{
    return(identical_type_shape(a, b) && identical_names(a, b))
}

#' @export
identical_shape_names <- function(a, b)
{
    return(identical_shape(a, b) && identical_names(a, b))
}

#' @export
is_all_good <- function(a)
{
    return(all(! is.na(a) & is.finite(a)))
}

#' @export
is_all_identical <- function(x)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.list(x) || is.vector(x)
        )
    }

    if (length(x) < 2) {
        return(TRUE)
    }

    result <- all(sapply(X = x[-1], FUN = identical, x[[1]] ))

    return(result)
}

#' @export
is_switch <- function(a)
{
    return(is.logical(a) && length(a) == 1 && ! is.na(a))
}

#' @export
is_scalar <- function(a)
{
    return(is.numeric(a) && is.vector(a) && length(a) == 1
           && ! is.na(a) && is.finite(a))
}

#' @export
is_int <- function(a)
{
    return(is_scalar(a) && a == trunc(a))
}

#' @export
is_positive_int <- function(a)
{
    return(is_int(a) && a > 0)
}

#' @export
is_nonnegative_int <- function(a)
{
    return(is_int(a) && a >= 0)
}

#' @export
is_string <- function(a)
{
    return(is.character(a) && length(a) == 1 && ! is.na(a))
}

#' @export
is_file <- function(a)
{
    return(is_string(a) && file.exists(a) && ! dir.exists(a))
}

#' @export
is_dir <- function(a)
{
    return(is_string(a) && dir.exists(a))
}

#' @export
is_date <- function(a)
{
    return(is.object(a) && inherits(a, "Date") && length(a) == 1 && ! is.na(a) && is.finite(a))
}

#' @export
is_database <- function(a)
{
    return(
        is.object(a) &&
            length(a) == 1 &&
                (inherits(a, "MySQLConnection") || inherits(a, "MariaDBConnection")))
}

#' @export
is_between <- function(x, lower.bound, upper.bound)
{
    if (getOption("warn") > 0) {
        stopifnot(
            is.numeric(x),
            
            is_scalar(lower.bound),

            is_scalar(upper.bound),
            upper.bound >= lower.bound
        )
    }

    return(lower.bound <= x & x < upper.bound)
}
