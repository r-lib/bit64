test_that("is.sorted works", {
  expect_true(bit::is.sorted(integer64()))
  expect_true(bit::is.sorted(as.integer64(1:10)))
  expect_false(bit::is.sorted(as.integer64(10:1)))
})

test_that("na-last works", {
  x_32 = c(1L, NA, 2L)
  x_64 = as.integer64(x_32)

  sortcache(x_64, na.last=FALSE)
  expect_identical(cache(x_64)$sort, as.integer64(sort(x_32, na.last=FALSE)))
  remcache(x_64)
  sortcache(x_64, na.last=TRUE)
  expect_identical(cache(x_64)$sort, as.integer64(sort(x_32, na.last=TRUE)))
  remcache(x_64)

  sortordercache(x_64, na.last=FALSE)
  expect_identical(cache(x_64)$sort, as.integer64(sort(x_32, na.last=FALSE)))
  expect_identical(cache(x_64)$order, order(x_32, na.last=FALSE))
  remcache(x_64)
  sortordercache(x_64, na.last=TRUE)
  expect_identical(cache(x_64)$sort, as.integer64(sort(x_32, na.last=TRUE)))
  expect_identical(cache(x_64)$order, order(x_32, na.last=TRUE))
  remcache(x_64)

  ordercache(x_64, na.last=FALSE)
  expect_identical(cache(x_64)$order, order(x_32, na.last=FALSE))
  remcache(x_64)
  ordercache(x_64, na.last=TRUE)
  expect_identical(cache(x_64)$order, order(x_32, na.last=TRUE))
  remcache(x_64)
})

test_that("basic cache operations and outdating", {
  x = as.integer64(1:3)

  # newcache
  cn = newcache(x)
  expect_s3_class(cn, "cache_integer64")
  expect_true(bit::still.identical(x, cn$x))

  # jamcache (creates new cache)
  x2 = as.integer64(1:3)
  cj = jamcache(x2)
  expect_s3_class(cj, "cache_integer64")
  expect_identical(attr(x2, "cache"), cj)

  # jamcache (returns existing cache if still identical)
  cj2 = jamcache(x2)
  expect_identical(cj, cj2)

  # Outdate the cache by modifying x2
  x2_old_cache = attr(x2, "cache")
  x2[1L] = 4L
  expect_warning({
    cj3 <- jamcache(x2)
  }, "replaced outdated cache")
  expect_false(identical(x2_old_cache, cj3))
  expect_identical(attr(x2, "cache"), cj3)

  # cache() returns NULL and warns if outdated
  x3 = as.integer64(1:3)
  jamcache(x3)
  x3[1L] = 4L
  expect_warning({
    c_out <- cache(x3)
  }, "removed outdated cache")
  expect_null(c_out)
  expect_null(attr(x3, "cache"))

  # setcache and getcache
  x4 = as.integer64(1:3)
  setcache(x4, "testkey", "testval")
  expect_identical(getcache(x4, "testkey"), "testval")
  expect_null(getcache(x4, "nonexistent"))

  # getcache on outdated cache
  x4[1L] = 4L
  expect_warning({
    g_out <- getcache(x4, "testkey")
  }, "removed outdated cache")
  expect_null(g_out)

  # remcache
  x5 = as.integer64(1:3)
  jamcache(x5)
  expect_false(is.null(attr(x5, "cache")))
  remcache(x5)
  expect_null(attr(x5, "cache"))
})

test_that("print.cache works", {
  x = as.integer64(1:3)
  ch = jamcache(x)
  setcache(x, "a", 1L)
  setcache(x, "b", 2L)

  expect_output(print(ch), "cache_integer64: a - b - x")
})

test_that("hashcache works", {
  x = as.integer64(c(1:3, 2:1))
  hashcache(x)
  ch = cache(x)
  expect_false(is.null(ch))
  expect_true(exists("hashmap", envir=ch, inherits=FALSE))
  expect_true(exists("na.count", envir=ch, inherits=FALSE))

  expect_true(exists("nunique", envir=ch, inherits=FALSE))
  expect_identical(getcache(x, "nunique"), 3L)
})

test_that("S3 methods benefit from cache", {
  x = as.integer64(c(3L, 1L, 2L, 2L, NA))

  # Without cache
  expect_identical(bit::na.count(x), 1L)
  expect_identical(bit::nvalid(x), 4L)
  expect_false(bit::is.sorted(x))
  expect_identical(bit::nunique(x), 4L)
  expect_identical(bit::nties(x), 2L)

  # With cache (empty) - use fresh x to avoid side effects
  x_cached = as.integer64(c(3L, 1L, 2L, 2L, NA))
  jamcache(x_cached)
  ch = cache(x_cached)
  expect_false(is.null(ch))
  expect_false(exists("na.count", envir=ch, inherits=FALSE))
  expect_false(exists("is.sorted", envir=ch, inherits=FALSE))
  expect_false(exists("nunique", envir=ch, inherits=FALSE))

  # Calling them should populate cache
  expect_identical(bit::na.count(x_cached), 1L)
  expect_true(exists("na.count", envir=ch, inherits=FALSE))
  expect_identical(getcache(x_cached, "na.count"), 1L)

  expect_false(bit::is.sorted(x_cached))
  expect_true(exists("is.sorted", envir=ch, inherits=FALSE))

  expect_false(exists("nunique", envir=ch, inherits=FALSE))
  expect_identical(bit::nunique(x_cached), 4L)
  expect_true(exists("nunique", envir=ch, inherits=FALSE))

  expect_null(getcache(x_cached, "nties"))
  expect_identical(bit::nties(x_cached), 2L)
})

test_that("S3 methods with sorted x", {
  x = as.integer64(c(1L, 2L, 2L, 3L))
  jamcache(x)
  ch = cache(x)

  expect_true(bit::is.sorted(x))
  expect_identical(bit::nunique(x), 3L)
  expect_identical(getcache(x, "nunique"), 3L)
  expect_identical(getcache(x, "nties"), 2L)
})
test_that("bit::clone() clears copied outdated cache on integer64", {
  # Uncached integer64
  x_plain = as.integer64(c(3L, 1L, 2L))
  y_plain = bit::clone(x_plain)
  expect_false(bit::still.identical(x_plain, y_plain))
  expect_identical(y_plain, x_plain)
  expect_no_warning({
    c_plain = cache(y_plain)
  })
  expect_null(c_plain)

  # Cached integer64: clone drops outdated cache while original keeps its cache
  x = as.integer64(c(3L, 1L, 2L))
  sortcache(x)
  y = bit::clone(x)
  expect_false(bit::still.identical(x, y))
  expect_null(attr(y, "cache"))
  expect_no_warning({
    c_y = cache(y)
  })
  expect_null(c_y)
  expect_no_warning({
    c_x = cache(x)
  })
  expect_false(is.null(c_x))
  expect_identical(y, as.integer64(c(3L, 1L, 2L)))

  # Preserves other attributes (names, dim, S3 subclass) while clearing cache
  m = matrix(as.integer64(c(3L, 1L, 2L, 4L)), nrow=2L, ncol=2L)
  class(m) = c("my64", "integer64")
  sortcache(m)
  m_clone = bit::clone(m)
  expect_false(bit::still.identical(m, m_clone))
  expect_null(attr(m_clone, "cache"))
  expect_shape(m_clone, dim = c(2L, 2L))
  expect_s3_class(m_clone, c("my64", "integer64"), exact = TRUE)
  expect_no_warning({
    c_m = cache(m)
  })
  expect_false(is.null(c_m))
})

test_that("cache handling when converting to integer64", {
  # Plain cached integer64: zero-copy and cache preserved
  x = as.integer64(c(3L, 1L, 2L))
  sortcache(x, na.last=FALSE)
  x_converted = as.integer64(x)
  expect_true(bit::still.identical(x, x_converted))
  expect_no_warning(expect_identical(cache(x_converted), cache(x)))

  # Functions that internally clone(as.integer64(x)) do not warn on outdated cache
  expect_no_warning(expect_identical(sortfin(cache(x)$sort, x, method=3L), c(TRUE, TRUE, TRUE)))

  # Cached integer64 with names (keep.names=FALSE): strips names & cache on copy, leaves caller's x intact
  x_named = as.integer64(c(3L, 1L, 2L))
  names(x_named) = c("c", "a", "b")
  sortcache(x_named, na.last=FALSE)
  y_unnamed = as.integer64(x_named)
  expect_false(bit::still.identical(x_named, y_unnamed))
  expect_named(y_unnamed, NULL)
  expect_no_warning(expect_null(cache(y_unnamed)))
  expect_no_warning(expect_false(is.null(cache(x_named))))
  expect_named(sort(y_unnamed, na.last=FALSE), NULL)

  # Cached integer64 with names (keep.names=TRUE): warns deprecated, zero-copy, keeps names & cache
  expect_warning({
    y_named = as.integer64(x_named, keep.names=TRUE)
  }, "keep.names will be removed in a future version", fixed = TRUE)
  expect_true(bit::still.identical(x_named, y_named))
  expect_named(y_named, c("c", "a", "b"))
  expect_no_warning(expect_identical(cache(y_named), cache(x_named)))

  # Cached matrix / S3 subclass: strips dim, subclass, and cache without leaking into sort()
  m = matrix(as.integer64(c(3L, 1L, 2L, 4L)), 2L, 2L)
  class(m) = c("my64", "integer64")
  sortcache(m, na.last=FALSE)
  m_plain = as.integer64(m)
  expect_false(bit::still.identical(m, m_plain))
  expect_null(dim(m_plain))
  expect_s3_class(m_plain, "integer64", exact = TRUE)
  expect_no_warning(expect_null(cache(m_plain)))
  expect_no_warning(expect_false(is.null(cache(m))))
  m_sorted = sort(m_plain, na.last=FALSE)
  expect_null(dim(m_sorted))
  expect_s3_class(m_sorted, "integer64", exact = TRUE)
})
