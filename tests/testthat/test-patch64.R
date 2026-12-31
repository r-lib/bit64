test_that("base generic overwrites work", {
  x = c(2L, 4L, 3L)
  expect_identical(rank(x), c(1.0, 3.0, 2.0))
  expect_identical(order(x), c(1L, 3L, 2L))
})

# These tests were previously kept as tests under \examples{\dontshow{...}}.
#   Converted to "proper" unit tests for clarity, after making them more
#   canonical within {testthat}, e.g. better capturing expected warnings,
#   changing stopifnot(identical(...)) to expect_identical(...).
test_that("Old \\dontshow{} tests continue working", {
  expect_identical(match(as.integer64(2L), as.integer64(0:3)), match(2L, 0:3))
  expect_identical(as.integer64(2L) %in% as.integer64(0:3), 2L %in% 0:3)

  xi = c(1L, 1L, 2L)
  xi64 = as.integer64(xi)
  yi = c(3L, 4L, 4L)
  yi64 = as.integer64(yi)
  zi = c(1L, NA_integer_, 2L)
  zi64 = as.integer64(zi)

  expect_identical(unique(xi64), as.integer64(unique(xi)))
  expect_identical(rank(xi64), rank(xi))

  expect_identical(table(x=xi64), table(x=xi))
  expect_identical(table(x=xi64, y=yi64), table(x=xi, y=yi))
  expect_identical(table(x=xi64, y=yi), table(x=xi, y=yi))
  expect_identical(table(x=xi, y=yi64), table(x=xi, y=yi))

  expect_identical(order(zi64), order(zi))
  expect_identical(order(zi64, decreasing=TRUE), order(zi, decreasing=TRUE))
})

test_that(": dispatches to integer64 when only the second argument is integer64", {
  expect_identical(1L:as.integer64(5L), as.integer64(1:5))
  expect_identical(5L:as.integer64(1L), as.integer64(5:1))
  expect_identical(1.0:as.integer64(5L), as.integer64(1:5))
  expect_identical("1":as.integer64(5L), as.integer64(1:5))
  expect_warning(
    expect_identical(1.5:as.integer64(3L), as.integer64(1:3)),
    "argument 'from' is coerced to integer64",
    fixed=TRUE
  )
  expect_warning(
    expect_identical(c(1L, 99L):as.integer64(3L), as.integer64(1:3)),
    "numerical expression has 2 elements: only the first used",
    fixed=TRUE
  )
  expect_warning(
    expect_identical(as.Date("1970-01-01"):as.integer64(3L), as.integer64(0:3)),
    "argument 'from' is coerced to integer64",
    fixed=TRUE
  )
  expect_same_error(NA:as.integer64(5L), NA:5L)
  expect_same_error(integer():as.integer64(5L), integer():5L)

  # Non-integer64 default dispatch stays intact
  expect_identical(1L:5L, base::`:`(1L, 5L))
  expect_identical(factor("a"):factor("b"), base::`:`(factor("a"), factor("b")))
})
