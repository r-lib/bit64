# /*
# R-Code for searching and merging
# S3 atomic 64bit integers for R
# (c) 2011-2024 Jens Oehlschägel
# (c) 2024-2026 Michael Chirico
# Licence: GPL2
# Provided 'as is', use at your own risk
# Created: 2011-12-11
# Last changed:  2011-12-11
# */

#' Searching and other uses of sorting for 64bit integers
#'
#' This is roughly an implementation of hash functionality but based on sorting
#'   instead on a hashmap. Since sorting is more informative than hashing we
#'   can do some more interesting things.
#'
#' @param sorted a sorted [`integer64`] vector
#' @param ... further arguments, passed from generics, ignored in methods
#' @param method see Details
#'
#' @details
#'
# nolint start: line_length_linter.
#' | **sortfun** | **orderfun** | **sortorderfun** | **see also**       | **description** |
#' |------------:|-------------:|-----------------:|-------------------:|:----------------|
#' |   `sortnut` |   `ordernut` |                  |                    | return number of tied and of unique values |
#' |   `sortfin` |   `orderfin` |                  | \code{\link[=match.integer64]{\%in\%.integer64}} | return logical whether `x` is in `table` |
#' |             |   `orderpos` |   `sortorderpos` | [`match()`][match.integer64] | return positions of `x` in `table` |
#' |             |   `orderdup` |   `sortorderdup` | [`duplicated()`][duplicated.integer64] | return logical whether values are duplicated |
#' |   `sortuni` |   `orderuni` |   `sortorderuni` | [`unique()`][unique.integer64] | return unique values (=dimensiontable) |
#' |             |   `orderupo` |   `sortorderupo` | [`unique()`][unique.integer64] | return positions of unique values |
#' |             |   `ordertie` |   `sortordertie` |                    | return positions of tied values |
#' |             |   `orderkey` |   `sortorderkey` |                    | positions of values in vector of unique values (match in dimensiontable) |
#' |   `sorttab` |   `ordertab` |   `sortordertab` | [`table()`][table] | tabulate frequency of values  |
#' |             |   `orderrnk` |   `sortorderrnk` |                    | rank averaging ties |
#' |   `sortqtl` |   `orderqtl` |                  |                    | return quantiles given probabilities |
# nolint end: line_length_linter.
#'
#' The functions `sortfin`, `orderfin`, `orderpos` and `sortorderpos` each
#'   offer three algorithms for finding `x` in `table`.
#'
#' With `method=1L` each value of `x` is searched independently using
#'   _binary search_, this is fastest for small `table`s.
#'
#' With `method=2L` the values of `x` are first sorted and then searched using
#'   _doubly exponential search_, this is the best all-around method.
#'
#' With `method=3L` the values of `x` are first sorted and then searched using
#'   simple merging, this is the fastest method if `table` is huge and `x` has
#'   similar size and distribution of values.
#'
#' With `method=NULL` the functions use a heuristic to determine the fastest
#'   algorithm.
#'
#' The functions `orderdup` and `sortorderdup` each offer two algorithms for
#'   setting the truth values in the return vector.
#'
#' With `method=1L` the return values are set directly which causes random
#'   write access on a possibly large return vector.
#'
#' With `method=2L` the return values are first set in a smaller bit-vector --
#'   random access limited to a smaller memory region -- and finally written
#'   sequentially to the logical output  vector.
#'
#' With `method=NULL` the functions use a heuristic to determine the fastest
#'   algorithm.
#'
#' @return see details
#' @keywords programming manip
#' @seealso [`match()`][match.integer64]
#' @examples
#'  message("check the code of 'optimizer64' for examples:")
#'  print(optimizer64)
#' @export
sortnut = function(sorted, ...) UseMethod("sortnut")

#' @rdname sortnut
#' @export
sortnut.integer64 = function(sorted, ...) {
  ret = .Call(C_r_ram_integer64_sortnut, x=sorted)
  names(ret) = c("nunique", "nties")
  ret
}

#' @rdname sortnut
#' @param table the original data with original order under the sorted vector
#' @param order an [`integer`] order vector that turns 'table' into 'sorted'
#' @export
ordernut = function(table, order, ...) UseMethod("ordernut")

#' @rdname sortnut
#' @export
ordernut.integer64 = function(table, order, ...) {
  ret = .Call(C_r_ram_integer64_ordernut, table=as.integer64(table), order=as.integer(order))
  names(ret) = c("nunique", "nties")
  ret
}

#' @rdname sortnut
#' @param x an [`integer64`] vector
#' @export
sortfin = function(sorted, x, ...) UseMethod("sortfin")

#' @rdname sortnut
#' @export
sortfin.integer64 = function(sorted, x, method=NULL, ...) {
  n = length(x)
  if (is.null(method)) {
    if (n < 2048L) {
      method = 1L
    } else if (n < length(sorted) / 128L) {
      method = 2L
    } else {
      method = 3L
    }
  } else {
    method = as.integer(method)
  }
  if (method == 1L) {
    .Call(C_r_ram_integer64_sortfin_asc
    , x=as.integer64(x)
    , sorted=as.integer64(sorted)
    , method=method
    , ret=logical(n)
    )
  } else {
    sx = clone(as.integer64(x))
    o = init_order_index(x)
    ramsortorder(sx, o, na.last=FALSE, ...)
    ret = logical(n)
    ret[o] = .Call(C_r_ram_integer64_sortfin_asc
      , x=sx
      , sorted=as.integer64(sorted)
      , method=method
      , ret=ret
      )
    ret
  }
}

#' @rdname sortnut
#' @export
orderfin = function(table, order, x, ...) UseMethod("orderfin")

#' @rdname sortnut
#' @export
orderfin.integer64 = function(table, order, x, method=NULL, ...) {
  n = length(x)
  if (is.null(method)) {
    if (n < 4096L) {
      method = 1L
    } else if (n < length(table) / 8L) {
      method = 2L
    } else {
      method = 3L
    }
  } else {
    method = as.integer(method)
  }
  if (method == 1L) {
      .Call(C_r_ram_integer64_orderfin_asc
      , x=as.integer64(x)
      , table=as.integer64(table)
      , order=as.integer(order)
      , method=as.integer(method)
      , ret=logical(n)
      )
  } else {
    x = as.integer64(x)
    o = init_order_index(x)
    ramorder(x, o, na.last=FALSE, ...)
    ret = logical(n)
    ret[o] = .Call(C_r_ram_integer64_orderfin_asc
      , x=x[o]
      , table=as.integer64(table)
      , order=as.integer(order)
      , method=as.integer(method)
      , ret=ret
      )
      ret
  }
}

#' @rdname sortnut
#' @export
orderpos = function(table, order, x, ...) UseMethod("orderpos")

#' @rdname sortnut
#' @param nomatch the value to be returned if an element is not found in the hashmap
#' @export
orderpos.integer64 = function(table, order, x, nomatch=NA, method=NULL, ...) {
  n = length(x)
  if (is.null(method)) {
    if (n < 4096L) {
      method = 1L
    } else if (n < length(table) / 8L) {
      method = 2L
    } else {
      method = 3L
    }
  } else {
    method = as.integer(method)
  }
  if (method == 1L) {
      .Call(C_r_ram_integer64_orderpos_asc
      , x=as.integer64(x)
      , table=as.integer64(table)
      , order=as.integer(order)
      , nomatch=as.integer(nomatch)
      , method=as.integer(method)
      , ret=integer(n)
      )
  } else {
    x = as.integer64(x)
    o = init_order_index(x)
    ramorder(x, o, na.last=FALSE, ...)
    ret = integer(n)
    ret[o] = .Call(C_r_ram_integer64_orderpos_asc
      , x=x[o]
      , table=as.integer64(table)
      , order=as.integer(order)
      , nomatch=as.integer(nomatch)
      , method=as.integer(method)
      , ret=ret
      )
      ret
  }
}

#' @rdname sortnut
#' @export
sortorderpos = function(sorted, order, x, ...) UseMethod("sortorderpos")

#' @rdname sortnut
#' @export
sortorderpos.integer64 = function(sorted, order, x, nomatch=NA, method=NULL, ...) {
  n = length(x)
  if (is.null(method)) {
    if (n < 2048L) {
      method = 1L
    } else if (n < length(sorted) / 128L) {
      method = 2L
    } else {
      method = 3L
    }
  } else {
    method = as.integer(method)
  }
  if (method == 1L) {
      .Call(C_r_ram_integer64_sortorderpos_asc
      , x=as.integer64(x)
      , sorted=as.integer64(sorted)
      , order=as.integer(order)
      , nomatch=as.integer(nomatch)
      , method=as.integer(method)
      , ret=integer(n)
      )
  } else {
    sx = clone(as.integer64(x))
    o = init_order_index(x)
    ramsortorder(sx, o, na.last=FALSE, ...)
    ret = integer(n)
    ret[o] = .Call(C_r_ram_integer64_sortorderpos_asc
      , x=sx
      , sorted=as.integer64(sorted)
      , order=as.integer(order)
      , nomatch=as.integer(nomatch)
      , method=as.integer(method)
      , ret=ret
      )
      ret
  }
}

#' @rdname sortnut
#' @export
orderdup = function(table, order, ...) UseMethod("orderdup")

#' @rdname sortnut
#' @export
orderdup.integer64 = function(table, order, method=NULL, ...) {
  if (is.null(method)) {
    if (length(table) < 4194304L)
        method = 1L
      else
        method = 2L
  } else {
    method = as.integer(method)
  }
  .Call(C_r_ram_integer64_orderdup_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , method=method
  , ret=logical(length(table))
  )
}

#' @rdname sortnut
#' @export
sortorderdup = function(sorted, order, ...) UseMethod("sortorderdup")

#' @rdname sortnut
#' @export
sortorderdup.integer64 = function(sorted, order, method=NULL, ...) {
  if (is.null(method)) {
    if (length(sorted) < 4194304L)
        method = 1L
      else
        method = 2L
  } else {
    method = as.integer(method)
  }
  .Call(C_r_ram_integer64_sortorderdup_asc
  , sorted=as.integer64(sorted)
  , order=as.integer(order)
  , method=method
  , ret=logical(length(sorted))
  )
}

#' @rdname sortnut
#' @param nunique number of unique elements, usually we get this from cache
#'   or call `sortnut` or `ordernut`
#' @export
sortuni = function(sorted, nunique, ...) UseMethod("sortuni")

#' @rdname sortnut
#' @export
sortuni.integer64 = function(sorted, nunique, ...) {
  .Call(C_r_ram_integer64_sortuni_asc
  , sorted=as.integer64(sorted)
  , ret=integer64(nunique)
  )
}

#' @rdname sortnut
#' @export
orderuni = function(table, order, nunique, ...) UseMethod("orderuni")

#' @rdname sortnut
#' @param keep.order determines order of results and speed: `FALSE` (the default)
#'   is faster and returns in sorted order, `TRUE` returns in the order of first
#'   appearance in the original data, but this requires extra work
#' @export
orderuni.integer64 = function(table, order, nunique, keep.order=FALSE, ...) {
  .Call(C_r_ram_integer64_orderuni_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , keep.order=as.logical(keep.order)
  , ret=integer64(nunique)
  )
}

#' @rdname sortnut
#' @export
sortorderuni = function(table, sorted, order, nunique, ...) UseMethod("sortorderuni")

#' @rdname sortnut
#' @export
sortorderuni.integer64 = function(table, sorted, order, nunique, ...) {
  .Call(C_r_ram_integer64_sortorderuni_asc
  , table=as.integer64(table)
  , sorted=as.integer64(sorted)
  , order=as.integer(order)
  , ret=integer64(nunique)
  )
}

#' @rdname sortnut
#' @export
orderupo = function(table, order, nunique, ...) UseMethod("orderupo")

#' @rdname sortnut
#' @export
orderupo.integer64 = function(table, order, nunique, keep.order=FALSE, ...) {
  .Call(C_r_ram_integer64_orderupo_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , keep.order=as.logical(keep.order)
  , ret=integer(nunique)
  )
}

#' @rdname sortnut
#' @export
sortorderupo = function(sorted, order, nunique, keep.order=FALSE, ...) UseMethod("sortorderupo")

#' @rdname sortnut
#' @export
sortorderupo.integer64 = function(sorted, order, nunique, keep.order=FALSE, ...) {
  .Call(C_r_ram_integer64_sortorderupo_asc
    , sorted=as.integer64(sorted)
    , order=as.integer(order)
    , keep.order=as.logical(keep.order)
    , ret=integer(nunique)
    )
}

#' @rdname sortnut
#' @param nties number of tied values, usually we get this from cache or
#'   call `sortnut` or `ordernut`
#' @export
ordertie = function(table, order, nties, ...) UseMethod("ordertie")

#' @rdname sortnut
#' @export
ordertie.integer64 = function(table, order, nties, ...) {
  .Call(C_r_ram_integer64_ordertie_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , ret=integer(nties)
  )
}

#' @rdname sortnut
#' @export
sortordertie = function(sorted, order, nties, ...) UseMethod("sortordertie")

#' @rdname sortnut
#' @export
sortordertie.integer64 = function(sorted, order, nties, ...) {
  .Call(C_r_ram_integer64_sortordertie_asc
  , sorted=as.integer64(sorted)
  , order=as.integer(order)
  , ret=integer(nties)
  )
}

#' @rdname sortnut
#' @export
sorttab = function(sorted, nunique, ...) UseMethod("sorttab")

#' @rdname sortnut
#' @export
sorttab.integer64 = function(sorted, nunique, ...) {
  .Call(C_r_ram_integer64_sorttab_asc
  , sorted=as.integer64(sorted)
  , ret=integer(nunique)
  )
}

#' @rdname sortnut
#' @export
ordertab = function(table, order, nunique, ...) UseMethod("ordertab")

#' @rdname sortnut
#' @param denormalize FALSE returns counts of unique values, TRUE returns each
#'   value with its counts
#' @export
ordertab.integer64 = function(table, order, nunique, denormalize=FALSE, keep.order=FALSE, ...) {
  denormalize = as.logical(denormalize)
  keep.order = as.logical(keep.order)
  .Call(C_r_ram_integer64_ordertab_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , denormalize=denormalize
  , keep.order=keep.order
  , ret=integer(if (denormalize || keep.order) length(table) else nunique)
  )
}

#' @rdname sortnut
#' @export
sortordertab = function(sorted, order, ...) UseMethod("sortordertab")

#' @rdname sortnut
#' @export
sortordertab.integer64 = function(sorted, order, denormalize=FALSE, ...) {
  .Call(C_r_ram_integer64_sortordertab_asc
  , sorted=as.integer64(sorted)
  , order=as.integer(order)
  , denormalize=as.logical(denormalize)
  , ret=integer(length(sorted))
  )
}

#' @rdname sortnut
#' @param na.skip.num 0 or the number of `NA`s. With 0, `NA`s are coded with 1L,
#'   with the number of `NA`s, these are coded with `NA`
#' @export
orderkey = function(table, order, na.skip.num=0L, ...) UseMethod("orderkey")

#' @rdname sortnut
#' @export
orderkey.integer64 = function(table, order, na.skip.num=0L, ...) {
  .Call(C_r_ram_integer64_orderkey_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , na.skip.num=na.skip.num
  , ret=integer(length(table))
  )
}

#' @rdname sortnut
#' @export
sortorderkey = function(sorted, order, na.skip.num=0L, ...) UseMethod("sortorderkey")

#' @rdname sortnut
#' @export
sortorderkey.integer64 = function(sorted, order, na.skip.num=0L, ...) {
    .Call(C_r_ram_integer64_sortorderkey_asc
    , sorted=as.integer64(sorted)
    , order=as.integer(order)
    , na.skip.num=na.skip.num
    , ret=integer(length(sorted))
    )
}

#' @rdname sortnut
#' @param na.count the number of `NA`s, needed for this low-level function algorithm
#' @export
orderrnk = function(table, order, na.count, ...) UseMethod("orderrnk")

#' @rdname sortnut
#' @export
orderrnk.integer64 = function(table, order, na.count, ...) {
  .Call(C_r_ram_integer64_orderrnk_asc
  , table=as.integer64(table)
  , order=as.integer(order)
  , na.count=as.integer(na.count)
  , ret=double(length(table))
  )
}

#' @rdname sortnut
#' @export
sortorderrnk = function(sorted, order, na.count, ...) UseMethod("sortorderrnk")
#' @rdname sortnut
#' @export
sortorderrnk.integer64 = function(sorted, order, na.count, ...) {
  .Call(C_r_ram_integer64_sortorderrnk_asc
  , sorted=as.integer64(sorted)
  , order=as.integer(order)
  , na.count=as.integer(na.count)
  , ret=double(length(sorted))
  )
}

validate_qtl_type = function(type) {
  if (length(type) != 1L || is.na(type) || !is.numeric(type) || !(type %in% 0:9))
    stop("'type' must be an integer in 0..9")
  as.integer(type)
}

validate_qtl_probs = function(probs) {
  if (!is.null(probs) && !is.numeric(probs) && !is.logical(probs) && !is.complex(probs))
    stop("non-numeric argument to binary operator", domain="R")
  eps = 100.0 * .Machine$double.eps
  p_ok = !is.na(probs)
  if (any(p_ok & (probs < -eps | probs > 1.0 + eps)))
    stop("'probs' outside [0,1]", domain="R-stats")
  pmax(0.0, pmin(1.0, probs))
}

validate_qtl_na_count = function(na.count, nx) {
  if (length(na.count) != 1L || !is.numeric(na.count) || !is.finite(na.count) ||
      na.count < 0L || na.count > nx || trunc(na.count) != na.count)
    stop("'na.count' must be an integer in 0..length(x)")
  as.integer(na.count)
}

# Use a subset as the class prototype: `[` keeps S3 subclasses and S4 classes
# whose methods preserve them (e.g. nanotime), while oldClass() on an S4
# integer64 object is only "integer64".
qtl_class_prototype = function(x) {
  if (length(x))
    x[1L]
  else
    x[integer()]
}

restore_qtl_class = function(ret, class_proto) {
  # `ret` may be a raw REALSXP payload from C; set integer64 without as.integer64()
  oldClass(ret) = "integer64"
  if (isS4(class_proto))
    return(as(ret, class(class_proto)[1L]))
  oldClass(ret) = oldClass(class_proto)
  ret
}

compute_qtl = function(x, na.count, probs, type=7L, order=NULL) {
  type = validate_qtl_type(type)
  probs = validate_qtl_probs(probs)
  nx = length(x)
  na.count = validate_qtl_na_count(na.count, nx)
  if (!is.null(order) && (!is.numeric(order) || is.object(order) || length(order) != nx))
    stop("'order' must be an integer vector of length length(x)")
  class_proto = qtl_class_prototype(x)
  np = length(probs)
  if (!np)
    return(restore_qtl_class(integer64(), class_proto))
  n = nx - na.count # nvalid
  if (n <= 0L)
    return(restore_qtl_class(rep(NA_integer64_, np), class_proto))
  fetch = function(idx) {
    pos = na.count + idx
    if (!is.null(order)) {
      pos = order[pos]
      if (any(pos < 1L | pos > nx, na.rm=TRUE))
        stop("'order' must contain valid 1-based indices")
    }
    sampled = x[pos]
    restore_qtl_class(as.integer64(sampled), sampled)
  }
  if (type == 0L) {
    return(fetch(round(1L + probs * (n - 1L))))
  }
  if (type <= 3L) {
    fuzz = 4.0 * .Machine$double.eps
    nppm = if (type == 3L) n * probs - 0.5 else n * probs
    j = floor(nppm * (1.0 + fuzz))
    if (type == 1L) {
      return(fetch(pmin(pmax(j + as.integer(nppm > j), 1L), n)))
    }
    if (type == 3L) {
      return(fetch(pmin(pmax(j + as.integer(nppm != j | (j %% 2L) == 1L), 1L), n)))
    }
    above_j = nppm > j
    lo_idx = pmin(pmax(j + as.integer(above_j), 1L), n)
    hi_idx = pmin(pmax(j + 1L, 1L), n)
    h = rep(0.5, np)
    h[which(above_j)] = 0.0
    h[is.na(probs)] = NA_real_
  } else {
    fuzz = if (type == 7L) 0.0 else 4.0 * .Machine$double.eps
    a = c(0.0, 0.5, 0.0, 1.0, 1.0 / 3.0, 3.0 / 8.0)[type - 3L]
    b = c(1.0, 0.5, 0.0, 1.0, 1.0 / 3.0, 3.0 / 8.0)[type - 3L]
    nppm = a + probs * (n + 1.0 - (a + b))
    j = floor(nppm * (1.0 + fuzz))
    h = nppm - j
    if (fuzz > 0.0)
      # Clamp negative h (when n * fuzz pushes j > nppm) as well as tiny positive h before C uint64_t conversion.
      h[which(h < fuzz)] = 0.0
    lo_idx = pmin(pmax(j, 1L), n)
    hi_idx = pmin(pmax(j + 1L, 1L), n)
  }
  ret = .Call(C_interp_integer64, as.integer64(fetch(lo_idx)), as.integer64(fetch(hi_idx)), h)
  restore_qtl_class(ret, class_proto)
}

#' @rdname sortnut
#' @param probs vector of probabilities in `[0..1]` for which we seek quantiles
#' @export
sortqtl = function(sorted, na.count, probs, ...) UseMethod("sortqtl")

#' @rdname sortnut
#' @param type An integer between `0` and `9` selecting the quantile algorithm:
#'   `1` through `9` match [stats::quantile()] (with default `7`, rounding
#'   non-integer interpolated values to even `integer64`), and `0` selects the
#'   legacy non-interpolating index rounding.
#' @export
sortqtl.integer64 = function(sorted, na.count, probs, type=7L, ...) {
  withCallingHandlers_and_choose_call(
    compute_qtl(sorted, na.count, probs, type=type),
    c("sortqtl", "sortqtl.integer64")
  )
}

#' @rdname sortnut
#' @export
orderqtl = function(table, order, na.count, probs, ...) UseMethod("orderqtl")

#' @rdname sortnut
#' @export
orderqtl.integer64 = function(table, order, na.count, probs, type=7L, ...) {
  withCallingHandlers_and_choose_call(
    compute_qtl(table, na.count, probs, type=type, order=order),
    c("orderqtl", "orderqtl.integer64")
  )
}
