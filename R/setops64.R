# /*
# R-Code
# S3 atomic 64bit integers for R
# (c) 2026 Michael Chirico
# Licence: GPL2
# Provided 'as is', use at your own risk
# Created: 2026-01-14
#*/

coerce_for_setop = function(x, target_class) {
  class_x = class(x)[1L]
  if (class_x == target_class) return(x)
  # TODO(#44): remove this special coercion for factor and ordered once
  # bit64.promoteInteger64ToCharacter=FALSE is removed.
  if (target_class == "integer64" && class_x %in% c("factor", "ordered"))
    x = as.character(x)
  as(x, target_class)
}

#' @title Set Operations
#' @description Performs set union, intersection, (asymmetric!) difference, equality and membership on two vectors.
#'   As soon as an integer64 vector is involved, the operations are performed using integer64 semantics. Otherwise
#'   the \code{base} package functions are called.
#' @inheritParams base::union
#' @return
#' For union, a vector of a common mode or class.
#'
#' For intersect, a vector of a common mode or class, or NULL if x or y is NULL.
#'
#' For setdiff, a vector of the same mode or class as x.
#'
#' A logical scalar for setequal and a logical of the same length as x for is.element.
#' @seealso [base::union]
#' @examples
#' x <- as.integer64(1:5)
#' y <- c(1L, 3L, 5L, 7L)
#' union(x, y)
#' intersect(x, y)
#' setdiff(x, y)
#' setequal(x, y)
#' is.element(x, y)
#'
#' @export
#' @rdname sets
union = function(x, y) {
  if (!(is.integer64(x) || is.integer64(y)))
    return(base::union(x, y))

  target_class = target_class(list(x, y), forSetOps=TRUE)
  # try using the benefit of integer64 caching, if possible. I.e. call unique() before as().
  x = coerce_for_setop(unique(x), target_class)
  y = coerce_for_setop(unique(y), target_class)

  unique(c(x, y))
}

#' @export
#' @rdname sets
intersect = function(x, y) {
  if (is.null(x) || is.null(y)) return(NULL)
  if (!(is.integer64(x) || is.integer64(y)))
    return(base::intersect(x, y))

  target_class = target_class(list(x, y), forSetOps=TRUE)
  x = coerce_for_setop(unique(x), target_class)
  y = coerce_for_setop(unique(y), target_class)

  x[match(x, y, 0L) > 0L]
}

#' @export
#' @rdname sets
setequal = function(x, y) {
  if (!(is.integer64(x) || is.integer64(y)))
    return(base::setequal(x, y))

  x = unique(x)
  y = unique(y)
  length_x = length(x)
  length_y = length(y)
  if (length_x != length_y) return(FALSE)
  if (length_x + length_y == 0L) return(TRUE)

  target_class = target_class(list(x, y), forSetOps=TRUE)
  x = coerce_for_setop(x, target_class)
  y = coerce_for_setop(y, target_class)

  !anyNA(match(x, y))
}

#' @export
#' @rdname sets
setdiff = function(x, y) {
  if (!(is.integer64(x) || is.integer64(y)))
    return(base::setdiff(x, y))

  class_x = class(x)[1L]
  if (class_x %in% c("POSIXct", "Date"))
    x = unclass(x)
  if (class_x %in% c("factor", "ordered"))
    x = as.character(x)
  target_class = target_class(list(x, y), forSetOps=TRUE)
  x = unique(x)
  x_match = coerce_for_setop(x, target_class)
  y = coerce_for_setop(unique(y), target_class)

  x[match(x_match, y, 0L) == 0L]
}

#' @export
#' @rdname sets
is.element = function(el, set) {
  if (!(is.integer64(el) || is.integer64(set)))
    return(base::is.element(el, set))

  target_class = target_class(list(el, set), forSetOps=TRUE)
  el = coerce_for_setop(el, target_class)
  set = coerce_for_setop(unique(set), target_class)

  match(el, set, 0L) > 0L
}
