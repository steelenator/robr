### checkr.R
### Functions to use in pre- and post-condition checks.

#' Compare the type, shape and names of two objects.
#'
#' \code{identical_type()} compares \code{typeof()}.
#' \code{identical_shape()} is true when both objects are vectors of the
#' same length, or both arrays with the same \code{dim()}.
#' \code{identical_names()} compares \code{names()} for vectors and
#' \code{dimnames()} for arrays.  The other three combine these tests,
#' as their names say.
#'
#' @param a,b Objects to compare.
#'
#' @return \code{TRUE} or \code{FALSE}.
#' @rdname identical_checks
#' @export
identical_type <- function(a, b)
{
    return(identical(typeof(a), typeof(b)))
}

#' @rdname identical_checks
#' @export
identical_shape <- function(a, b)
{
    return((is.vector(a) && is.vector(b) && length(a) == length(b))
           || (is.array(a) && is.array(b) && identical(dim(a), dim(b))))
}

#' @rdname identical_checks
#' @export
identical_type_shape <- function(a, b)
{
    return(identical_type(a, b) && identical_shape(a, b))
}

#' @rdname identical_checks
#' @export
identical_names <- function(a, b)
{
    return((   is.vector(a) && identical(names(a),    names(b))
            || is.array(a)  && identical(dimnames(a), dimnames(b))))
}

#' @rdname identical_checks
#' @export
identical_type_shape_names <- function(a, b)
{
    return(identical_type_shape(a, b) && identical_names(a, b))
}

#' @rdname identical_checks
#' @export
identical_shape_names <- function(a, b)
{
    return(identical_shape(a, b) && identical_names(a, b))
}

#' Are all values present and finite?
#'
#' @param a Vector, matrix or array.
#'
#' @return \code{TRUE} if no element of \code{a} is \code{NA},
#'   \code{NaN}, \code{Inf} or \code{-Inf}.
#' @export
is_all_good <- function(a)
{
    return(all(! is.na(a) & is.finite(a)))
}

#' Are all elements of a vector or list identical?
#'
#' @param x Vector or list.
#'
#' @return \code{TRUE} if every element is \code{identical()} to the
#'   first, and for lengths below 2.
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

#' Predicates for checking function arguments.
#'
#' These return \code{TRUE} or \code{FALSE} and are meant for
#' \code{stopifnot()} blocks at the top of functions:
#' \describe{
#'   \item{\code{is_switch(a)}}{a single non-missing logical.}
#'   \item{\code{is_scalar(a)}}{a single finite, non-missing number.}
#'   \item{\code{is_int(a)}}{a scalar equal to a whole number.}
#'   \item{\code{is_positive_int(a)}}{an integer greater than 0.}
#'   \item{\code{is_nonnegative_int(a)}}{an integer of 0 or more.}
#'   \item{\code{is_string(a)}}{a single non-missing character string.}
#'   \item{\code{is_file(a)}}{a string naming an existing file that is
#'     not a directory.}
#'   \item{\code{is_dir(a)}}{a string naming an existing directory.}
#'   \item{\code{is_date(a)}}{a single finite, non-missing \code{Date}.}
#'   \item{\code{is_database(a)}}{a single MySQL or MariaDB connection.}
#' }
#'
#' @param a Object to test.
#'
#' @return \code{TRUE} or \code{FALSE}.
#' @rdname is_checks
#' @export
is_switch <- function(a)
{
    return(is.logical(a) && length(a) == 1 && ! is.na(a))
}

#' @rdname is_checks
#' @export
is_scalar <- function(a)
{
    return(is.numeric(a) && is.vector(a) && length(a) == 1
           && ! is.na(a) && is.finite(a))
}

#' @rdname is_checks
#' @export
is_int <- function(a)
{
    return(is_scalar(a) && a == trunc(a))
}

#' @rdname is_checks
#' @export
is_positive_int <- function(a)
{
    return(is_int(a) && a > 0)
}

#' @rdname is_checks
#' @export
is_nonnegative_int <- function(a)
{
    return(is_int(a) && a >= 0)
}

#' @rdname is_checks
#' @export
is_string <- function(a)
{
    return(is.character(a) && length(a) == 1 && ! is.na(a))
}

#' @rdname is_checks
#' @export
is_file <- function(a)
{
    return(is_string(a) && file.exists(a) && ! dir.exists(a))
}

#' @rdname is_checks
#' @export
is_dir <- function(a)
{
    return(is_string(a) && dir.exists(a))
}

#' @rdname is_checks
#' @export
is_date <- function(a)
{
    return(
        is.object(a) && inherits(a, "Date") && length(a) == 1 && ! is.na(a) &&
            is.finite(a)
    )
}

#' @rdname is_checks
#' @export
is_database <- function(a)
{
    return(
        is.object(a) &&
            length(a) == 1 &&
                (inherits(a, "MySQLConnection") || inherits(a, "MariaDBConnection")))
}

#' Which values lie in a half-open interval?
#'
#' @param x Numeric vector.
#' @param lower.bound,upper.bound Bounds, with
#'   \code{upper.bound >= lower.bound}.
#'
#' @return A logical vector, \code{lower.bound <= x & x < upper.bound}.
#'   The lower bound is included and the upper bound is not.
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
