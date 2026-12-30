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

test_that("complete.cases() handles integer64 vectors, matrices, arrays, lists, and data.frames", {
  x32 = c(1L, NA_integer_, 3L, 4L)
  x64 = as.integer64(x32)
  y = c(10L, 20L, NA_integer_, 40L)

  expect_identical(complete.cases(x64), complete.cases(x32))
  expect_identical(complete.cases(as.integer64(1:4)), rep(TRUE, 4L))
  expect_identical(complete.cases(x64, y), complete.cases(x32, y))
  expect_identical(complete.cases(y, x64), complete.cases(y, x32))
  expect_identical(complete.cases(a=x64, b=y), complete.cases(a=x32, b=y))
  expect_identical(complete.cases(x64, NULL), complete.cases(x32, NULL))

  # Matrices and higher-dimensional arrays
  m32 = matrix(c(1L, NA_integer_, 3L, 4L, 5L, 6L), nrow=3L, ncol=2L)
  m64 = matrix64(m32)
  expect_identical(complete.cases(m64), complete.cases(m32))

  a3_32 = array(c(1L, NA_integer_, 3:8), dim=c(2L, 2L, 2L))
  a3_64 = array64(c(1L, NA_integer_, 3:8), dim=c(2L, 2L, 2L))
  expect_identical(complete.cases(a3_64), complete.cases(a3_32))

  # data.frame (including AsIs scalar/matrix columns) and plain list
  df32 = data.frame(a=x32, b=y)
  df64 = data.frame(a=x64, b=y)
  expect_identical(complete.cases(df64), complete.cases(df32))
  expect_identical(complete.cases(list(a=x64, b=y)), complete.cases(list(a=x32, b=y)))

  df_mat32 = data.frame(a=I(m32), b=c(1L, 2L, NA_integer_))
  df_mat64 = data.frame(a=I(m64), b=c(1L, 2L, NA_integer_))
  expect_identical(complete.cases(df_mat64), complete.cases(df_mat32))

  # Non-integer64 inputs pass through unchanged without double-evaluating ...
  expect_identical(complete.cases(data.frame(row.names=1:3)), stats::complete.cases(data.frame(row.names=1:3)))
  expect_identical(complete.cases(c(1L, NA_integer_, 3L)), stats::complete.cases(c(1L, NA_integer_, 3L)))
  expect_identical(
    withr::with_seed(1L, complete.cases(sample(c(1L, NA_integer_, 3L)))),
    withr::with_seed(1L, stats::complete.cases(sample(c(1L, NA_integer_, 3L))))
  )
})

test_that("complete.cases() handles empty inputs and error parity with stats::complete.cases()", {
  expect_identical(complete.cases(integer64()), logical())
  expect_identical(complete.cases(matrix64(integer64(), nrow=0L, ncol=2L)), logical())
  expect_identical(complete.cases(matrix64(integer64(), nrow=3L, ncol=0L)), c(TRUE, TRUE, TRUE))
  expect_identical(complete.cases(data.frame(a=integer64())), logical())

  expect_same_error(complete.cases(), stats::complete.cases())
  expect_same_error(complete.cases(NULL), stats::complete.cases(NULL))
  expect_same_error(complete.cases(as.integer64(1:3), 1:2), stats::complete.cases(1:3, 1:2))
  expect_same_error(complete.cases(new.env()), stats::complete.cases(new.env()))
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
