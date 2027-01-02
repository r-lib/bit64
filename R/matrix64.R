# Copyright (c) 2024-2026 Michael Chirico
# SPDX-License-Identifier: GPL-2.0-only OR GPL-3.0-only

#' Working with integer64 arrays and matrices
#'
#' These functions and methods facilitate working with integer64
#'   objects stored in matrices. As ever, the primary motivation
#'   for having tailor-made functions here is that R's methods
#'   often receive input from bit64 and treat the vectors as doubles,
#'   leading to unexpected and/or incorrect results.
#'
#' As of now, the `colSums()` and `rowSums()` methods are implemented
#'   as wrappers around equivalent `apply()` approaches, because
#'   re-using the default routine (and then applying integer64 to the
#'   result) does not work for objects with missing elements. Ideally
#'   this would eventually get its own dedicated C routine mimicking
#'   that of `colSums()` for integers; feature requests and PRs welcome.
#'
#' `aperm()` is required for `apply()` to work, in general, otherwise
#'    `FUN` gets applied to a class-stripped version of the input.
#'
#' @param x An array of integer64 numbers.
#' @param na.rm,dims Same interpretation as in [colSums()].
#' @param ... Passed on to subsequent methods.
#' @param data,nrow,ncol,byrow,dimnames,dim Arguments for `matrix()` and `array()`.
#' @examples
#' A = matrix(as.integer64(1:6), 3)
#'
#' colSums(A)
#' rowSums(A)
#' rowsum(A, c("a", "b", "a"))
#' aperm(A, 2:1)
#' @name matrix64
#' @return A matrix of integer64 values with the appropriate dimension
NULL


#' @rdname matrix64
#' @exportS3Method matrix integer64
matrix.integer64 = function(data=NA_integer64_, ...) {
  if (!length(data)) data = NA_integer64_
  ret = withCallingHandlers_and_choose_call(
      base::matrix(data=data, ...),
      c("matrix", "matrix.integer64")
    )
  class(ret) = class(data)
  ret
}

#' @rdname matrix64
#' @exportS3Method array integer64
array.integer64 = function(data=NA_integer64_, ...) {
  if (!length(data)) data = NA_integer64_
  ret = withCallingHandlers_and_choose_call(
      base::array(data=data, ...),
      c("array", "array.integer64")
    )
  class(ret) = class(data)
  ret
}

# base::apply() strips the integer64 class when reshaping >=2D margin slices via base::array()
sum_apply_slice_integer64 = function(v, na.rm) {
  oldClass(v) = "integer64"
  sum(v, na.rm=na.rm)
}

#' @rdname matrix64
#' @export
colSums.integer64 = function(x, na.rm=FALSE, dims=1L) {
  dn = dim(x)
  if (!is.array(x) || length(dn) < 2L)
    stop(errorCondition(
      gettext("'x' must be an array of at least two dimensions", domain="R-base"),
      call=choose_sys_call(c("colSums", "colSums.integer64"))
    ))
  if (length(dims) != 1L || dims < 1L || dims > length(dn) - 1L)
    stop(errorCondition(
      gettext("invalid 'dims'", domain="R-base"),
      call=choose_sys_call(c("colSums", "colSums.integer64"))
    ))

  ret = apply(x, seq_along(dn)[-seq_len(dims)], sum_apply_slice_integer64, na.rm=na.rm)
  class(ret) = class(x)
  ret
}

#' @rdname matrix64
#' @export
rowSums.integer64 = function(x, na.rm=FALSE, dims=1L) {
  dn = dim(x)
  if (!is.array(x) || length(dn) < 2L)
    stop(errorCondition(
      gettext("'x' must be an array of at least two dimensions", domain="R-base"),
      call=choose_sys_call(c("rowSums", "rowSums.integer64"))
    ))
  if (length(dims) != 1L || dims < 1L || dims > length(dn) - 1L)
    stop(errorCondition(
      gettext("invalid 'dims'", domain="R-base"),
      call=choose_sys_call(c("rowSums", "rowSums.integer64"))
    ))

  ret = apply(x, seq_len(dims), sum_apply_slice_integer64, na.rm=na.rm)
  class(ret) = class(x)
  ret
}

#' @rdname matrix64
#' @param group,reorder Arguments for [rowsum()].
#' @exportS3Method rowsum integer64
rowsum.integer64 = function(x, group, reorder=TRUE, na.rm=FALSE, ...) {
  if (length(dim(x)) > 2L)
    stop("invalid 'x'", domain="R-base")
  nr = NROW(x)
  nc = NCOL(x)
  if (length(group) != nr)
    stop("incorrect length for 'group'", domain="R-base")
  if (!is.logical(na.rm) || length(na.rm) != 1L || is.na(na.rm))
    stop("'na.rm' must be TRUE or FALSE", domain="R-base")
  if (anyNA(group))
    warning("missing values for 'group'", domain="R-base")

  ugroup = unique(group)
  if (reorder)
    ugroup = sort(ugroup, na.last=TRUE, method="quick")
  ng = length(ugroup)
  g_idx = match(group, ugroup)

  ret = .Call(C_rowsum_integer64, x, nr, nc, g_idx, ng, na.rm, double(ng * nc))
  dim(ret) = c(ng, nc)
  dimnames(ret) = list(as.character(ugroup), if (is.matrix(x)) colnames(x))
  oldClass(ret) = "integer64"
  ret
}

#' @rdname matrix64
#' @param a,perm Passed on to [aperm()].
#' @exportS3Method aperm integer64
aperm.integer64 = function(a, perm, ...) {
  ret = NextMethod()
  class(ret) = class(a)
  ret
}

#' @exportS3Method `%*%` integer64
`%*%.integer64` = function(x, y) {
  if (!is.integer64(x) && !is.integer64(y)) {
    stop("internal error in %*%.integer64: neither x nor y is integer64") # nocov
  }

  target_class = target_class_for_Ops(x, y)
  if (target_class %in% c("character", "factor")) {
    stop(errorCondition(
      gettext("requires numeric/complex matrix/vector arguments", domain="R"),
      call=sys.call(sys.nframe() - 1L)
    ))
  }
  if (target_class != "integer64") {
    if (is.integer64(x)) {
      for (cc in class(y)) {
        f = getS3method("%*%", cc, optional=TRUE)
        if (!is.null(f))
          return(f(.as_double_integer64(x, keep.attributes=TRUE), y))
      }
      x = .as_double_integer64(x, keep.attributes=TRUE)
    } else {
      y = .as_double_integer64(y, keep.attributes=TRUE)
    }
    return(x%*%y)
  }

  dx = dim(x)
  dy = dim(y)
  if (length(dx) > 2L || length(dy) > 2L)
    stop("non-conformable arguments", domain="R")
  if (length(dx) <= 1L && length(dy) <= 1L) {
    dx = c(1L, length(x))
    if (length(x) == length(y)) {
      dy = c(length(y), 1L)
    } else {
      dy = c(1L, length(y))
    }
  }
  if (length(dx) <= 1L)
    dx = c(1L, dy[1L])
  if (length(dy) <= 1L)
    dy = c(dx[2L], 1L)
  if (dx[2L] != dy[1L])
    stop("non-conformable arguments", domain="R")
  dim(x) = dx
  dim(y) = dy

  # nolint start: undesirable_function_linter.
  if (is.double(x)) {
    ret = .Call(C_matmult_double_integer64, x, structure(as.integer64(y), dim=dy), double(dx[1L]*dy[2L]))
  } else if (is.double(y)) {
    ret = .Call(C_matmult_integer64_double, structure(as.integer64(x), dim=dx), y, double(dx[1L]*dy[2L]))
  } else {
    ret = .Call(
      C_matmult_integer64_integer64,
      structure(as.integer64(x), dim=dx),
      structure(as.integer64(y), dim=dy),
      double(dx[1L]*dy[2L])
    )
  }
  # nolint end: undesirable_function_linter.
  dim(ret) = c(dx[1L], dy[2L])
  oldClass(ret) = "integer64"
  ret
}

#' @exportS3Method as.matrix integer64
as.matrix.integer64 = function(x, ...) {
  if (is.matrix(x)) {
    x
  } else {
    array(x, c(length(x), 1L), if (!is.null(names(x))) list(names(x), NULL))
  }
}
