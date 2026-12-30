# /*
# R-Code for patching S3 generics
# S3 atomic 64bit integers for R
# (c) 2011 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
# Created: 2011-12-11
# Last changed:  2011-12-11
# */

#' Turning base R functions into S3 generics for bit64
#'
#' Turn those base functions S3 generic which are used in bit64
#'
#' @usage
#' from:to
#' is.double(x)
#' match(x, table, ...)
#' x \%in\% table
#' rank(x, ...)
#' order(...)
#' @aliases bit64S3 : :.default :.integer64 is.double is.double.default
#' @aliases is.double.integer64 match match.default %in% %in%.default rank
#' @aliases rank.default order order.default
#  @aliases table
#' @param x integer64 vector: the values to be matched, optionally carrying a
#'   cache created with [hashcache()]
#' @param table integer64 vector: the values to be matched against, optionally
#'   carrying a cache created with [hashcache()] or [sortordercache()]
#' @param from scalar denoting first element of sequence
#' @param to scalar denoting last element of sequence
#' @param ... ignored
#'
#' @details
#' The following functions are turned into S3 generics in order to dispatch
#'   methods for [integer64()]:
#'
#'  - [`:`]
#'  - [is.double()]
#'  - [match()]
#'  - \code{\link[=match]{\%in\%}}
#   - [table()]
#'  - [rank()]
#'  - [order()]
#'
#' @return [invisible()]
#' @note
#'  - [is.double()] returns `FALSE` for [`integer64`]
#'  - [`:`] dispatches to [`integer64`] when either argument is [`integer64`],
#'    so both `as.integer64(1):9` and `1:as.integer64(9)` work when `bit64` is attached
#'  - [match()] currently only dispatches at its first argument and expects
#'    its second argument also to be integer64, otherwise throws an error.
#'    Beware of something like `match(2, as.integer64(0:3))`
#'  - \code{\link[=match]{\%in\%}} currently only dispatches at its first argument and expects
#'    its second argument also to be integer64, otherwise throws an error.
#'    Beware of something like `2 %in% as.integer64(0:3)`
#'  - [order()] currently only orders a single argument, trying more than
#'    one raises an error
#'
#' @seealso [bit64()], [S3]
#'
#' @examples
#' is.double(as.integer64(1))
#' as.integer64(1):9
#' 1:as.integer64(9)
#' match(as.integer64(2), as.integer64(0:3))
#' as.integer64(2) %in% as.integer64(0:3)
#'
#' unique(as.integer64(c(1,1,2)))
#' rank(as.integer64(c(1,1,2)))
#'
#   %table(as.integer64(c(1,1,2)))
#   %table(as.integer64(c(1,1,2)),as.integer64(c(3,4,4)))
#   %table(as.integer64(c(1,1,2)),c(3,4,4))
#   %table(c(1,1,2),as.integer64(c(3,4,4)))
#'
#' order(as.integer64(c(1,NA,2)))
#' @keywords methods
#' @name bit64S3
NULL

# OCT 2013: bit64S3() at wish of CRAN maintainers replaced by direct conversion to S3 generics
# in order to avoid assigning to globalenv

`:` <- function(from, to) UseMethod(":")
#' @export
`:.default` <- function(from, to) {
  if (is.object(to) && is.integer64(to)) {
    withCallingHandlers_and_choose_call(`:.integer64`(from, to), c(":", ":.default"))
  } else {
    base::`:`(from, to)
  }
}

is.double <- function(x) UseMethod("is.double")
#' @rdname bit64S3
#' @export
is.double.default <- function(x) base::is.double(x)

#' @rdname bit64S3
#' @export
is.double.integer64 <- function(x) FALSE

# TODO(R>=4.2.0): Remove workarounds for match(). Needed for #85 and #111.
#' @rdname bit64S3
#' @rawNamespace if (getRversion() >= "4.2.0") S3method(mtfrm,integer64)
#' @exportS3Method NULL
mtfrm.integer64 = function(x) as.character(x)

match <- function(x, table, ...) UseMethod("match")
#' @rdname bit64S3
#' @export
match.default <- function(x, table, ...) {
  if (!exists("mtfrm", baseenv()) && is.integer64(table)) base::match(as.character(x), as.character(table), ...) # nocov
  else base::match(x, table, ...)
}

`%in%` <- function(x, table) UseMethod("%in%")
#' @rdname bit64S3
#' @export
`%in%.default` <- function(x, table) base::`%in%`(x, table)

rank <- function(x, ...) UseMethod("rank")
#' @rdname bit64S3
#' @export
rank.default <- function(x, ...) base::rank(x, ...)

# not yet able to combinewith other column types - better leave table() as is and hope for as.factor.integer64
#if (!exists("table.default")) {
#    "table" <- function(...) UseMethod("table")
#    "table.default" <- function(...) base::"table"(...)
#}

order <- function(...) UseMethod("order")
#' @rdname bit64S3
#' @export
order.default <- function(...) base::order(...)

#' @rdname matrix64
#' @export matrix
matrix = function(data=NA, nrow=1L, ncol=1L, byrow=FALSE, dimnames=NULL) UseMethod("matrix")
#' @exportS3Method matrix default
matrix.default = function(...) {
  withCallingHandlers_and_choose_call(
    base::matrix(...),
    c("matrix", "matrix.default")
  )
}

#' @rdname matrix64
#' @export array
array = function(data=NA, dim=length(data), dimnames=NULL) UseMethod("array")
#' @exportS3Method array default
array.default = function(...) {
  withCallingHandlers_and_choose_call(
    base::array(...),
    c("array", "array.default")
  )
}

#' @rdname matrix64
#' @export
colSums = function(x, na.rm=FALSE, dims=1L) UseMethod("colSums")
#' @rdname matrix64
#' @export
colSums.default = function(x, na.rm=FALSE, dims=1L) {
  withCallingHandlers_and_choose_call(
    base::colSums(x=x, na.rm=na.rm, dims=dims),
    c("colSums", "colSums.default")
  )
}

#' @rdname matrix64
#' @export
rowSums = function(x, na.rm=FALSE, dims=1L) UseMethod("rowSums")
#' @rdname matrix64
#' @export
rowSums.default = function(x, na.rm=FALSE, dims=1L) {
  withCallingHandlers_and_choose_call(
    base::rowSums(x=x, na.rm=na.rm, dims=dims),
    c("rowSums", "rowSums.default")
  )
}

.na_proxy_integer64 = function(x) {
  out = logical(length(x))
  if (anyNA(x)) out[is.na(x)] = NA
  dim(out) = dim(x)
  out
}

#' Find Complete Cases
#'
#' Return a logical vector indicating which cases are complete, i.e., have no
#'   missing values, with support for [`integer64`] vectors, matrices, arrays,
#'   lists, and `data.frame` columns.
#'
#' @param ... A sequence of vectors, matrices, lists, and data frames.
#' @return A logical vector specifying which observations/rows have no missing
#'   values across the entire sequence.
#' @seealso [stats::complete.cases()]
#' @examples
#' complete.cases(as.integer64(c(1, NA, 3)))
#' complete.cases(data.frame(a = as.integer64(c(1, NA, 3)), b = c(1, 2, NA)))
#' @export
complete.cases = function(...) {
  dots = list(...)
  has_i64 = FALSE
  for (j in seq_along(dots)) {
    dot = dots[[j]]
    if (is.integer64(dot)) {
      dots[[j]] = .na_proxy_integer64(dot)
      has_i64 = TRUE
    } else if (is.list(dot)) {
      is_i64 = vapply(dot, is.integer64, logical(1L))
      if (any(is_i64)) {
        dot = unclass(dot)
        for (i in which(is_i64)) dot[[i]] = .na_proxy_integer64(dot[[i]])
        dots[[j]] = dot
        has_i64 = TRUE
      }
    }
  }
  if (!has_i64) return(stats::complete.cases(...))
  withCallingHandlers_and_choose_call(
    do.call(stats::complete.cases, dots),
    "complete.cases"
  )
}
