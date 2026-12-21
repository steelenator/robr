#' Memory information from /proc/meminfo.
#'
#' @return A data frame with columns \code{name}, \code{value} and
#'   \code{units}, one row per line of \code{/proc/meminfo}.
#' @export
sys_meminfo <- function()
{
    txt <- readLines("/proc/meminfo")

    s <- strsplit(x = txt, split = ":? +")

    result <- data.frame(
        name  = sapply(X = s, FUN = "[", 1),
        value = as.numeric(sapply(X = s, FUN = "[", 2)),
        units = sapply(X = s, FUN = "[", 3)
    )

    return(result)
}

#' Block devices, from lsblk.
#'
#' Runs \code{lsblk --output-all --nodeps --pairs} and adds a column
#' \code{aws.volume.id} made from \code{SERIAL}, with a dash after
#' \code{vol}.
#'
#' @return A data frame with one row per device and one column per
#'   lsblk field.
#' @export
sys_lsblk <- function()
{
    res <- system2(
        command = "lsblk",
        args    = list("--output-all", "--nodeps", "--pairs"),
        stdout  = TRUE,
        stderr  = FALSE
    )

    ## Parse lines into fields.
    line.pattern <- "([^=]+=\"[^\"]*\") ?"

    ## Parse fields into names and values.
    field.pattern <- "^([^=]+)=\"([^\"]*)\"$"

    aux <- lapply(
        X   = res,
        FUN = function(x)
        {
            tmp <- gsub(pattern = line.pattern, replacement = "\\1\t", x = x)
            fields <- as.list(strsplit(x = tmp, split = "\t", fixed = TRUE) [[1]])
            values <- lapply(
                X   = fields,
                FUN = function(field)
                    sub(pattern = field.pattern, replacement = "\\2", x = field)
            )
            names(values) <- sapply(
                X   = fields,
                FUN = function(field)
                    sub(pattern = field.pattern, replacement = "\\1", x = field)
            )
            return(values)
        }
    )

    tl <- transpose_list(aux)

    result <- as.data.frame(tl)

    result$aws.volume.id <- sub(
        pattern     = "^vol(.*)$",
        replacement = "vol-\\1",
        x           = result$SERIAL
    )

    return(result)
}
