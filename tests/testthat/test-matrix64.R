with_parameters_test_that(
  "matrix() wrapper works for {type}",
  {
    M = matrix(x)

    expect_true(is.matrix(M))
    if (type == "integer64") expect_s3_class(M, "integer64")
    expect_identical(M[seq_along(x)], x)
    expect_shape(M, dim=c(10L, 1L))
    expect_identical(matrix(x, byrow=TRUE)[seq_along(x)], x)
    expect_shape(matrix(x, byrow=TRUE), dim=c(10L, 1L))

    expect_identical(matrix(x, nrow=2L)[seq_along(x)], x)
    expect_shape(matrix(x, nrow=2L), dim=c(2L, 5L))
    expect_identical(matrix(x, nrow=2L, byrow=TRUE)[seq_along(x)], x[c(1L, 6L, 2L, 7L, 3L, 8L, 4L, 9L, 5L, 10L)])
    expect_shape(matrix(x, nrow=2L, byrow=TRUE), dim=c(2L, 5L))

    if (type == "integer64") {
      missing = NA_integer64_
      empty = integer64()
    } else {
      missing = NA_integer_
      empty = integer()
    }

    expect_identical(matrix(missing, nrow=2L, ncol=1L)[1:2], c(missing, missing))
    expect_shape(matrix(missing, nrow=2L, ncol=1L), dim=c(2L, 1L))
    expect_identical(matrix(empty, nrow=2L, ncol=1L)[1:2], c(missing, missing))
    expect_shape(matrix(empty, nrow=2L, ncol=1L), dim=c(2L, 1L))

    expect_identical(
      dimnames(matrix(x, 2L, dimnames=list(NULL, letters[1:5]))),
      list(NULL, letters[1:5])
    )
    expect_identical(
      dimnames(matrix(x, 2L, dimnames=list(LETTERS[1:2]))),
      list(LETTERS[1:2], NULL)
    )
    expect_identical(
      dimnames(matrix(x, 2L, dimnames=list(LETTERS[1:2], letters[1:5]))),
      list(LETTERS[1:2], letters[1:5])
    )

    warning_stub = "data length [10] is not a sub-multiple or multiple of the number of"
    expect_warning(
      expect_identical(matrix(x, nrow=2L, ncol=6L)[seq_len(2L*6L)], c(x, x[1:2])),
      paste(warning_stub, "columns [6]"), fixed=TRUE
    )
    expect_warning(
      # nolint next: expect_shape_linter. https://github.com/r-lib/testthat/issues/2345.
      expect_identical(dim(matrix(x, nrow=2L, ncol=6L)), c(2L, 6L)),
      paste(warning_stub, "columns [6]"), fixed=TRUE
    )
    expect_warning(
      expect_identical(matrix(x, nrow=2L, ncol=3L)[seq_len(2L*3L)], x[seq_len(2L*3L)]),
      paste(warning_stub, "columns [3]"), fixed=TRUE
    )
    expect_warning(
      # nolint next: expect_shape_linter. https://github.com/r-lib/testthat/issues/2345.
      expect_identical(dim(matrix(x, nrow=2L, ncol=3L)), c(2L, 3L)),
      paste(warning_stub, "columns [3]"), fixed=TRUE
    )
    expect_warning(
      expect_identical(matrix(x, nrow=3L, ncol=2L)[seq_len(3L*2L)], x[seq_len(3L*2L)]),
      paste(warning_stub, "rows [3]"), fixed=TRUE
    )
    expect_error(
      matrix(x, nrow=-1L),
      "invalid 'nrow' value", fixed=TRUE
    )
    expect_error(
      matrix(x, ncol=-1L),
      "invalid 'ncol' value", fixed=TRUE
    )
  },
  .cases=data.frame(
    x=I(list(1:10, as.integer64(1:10))),
    type=c("integer", "integer64"),
    stringsAsFactors=FALSE
  )
)

with_parameters_test_that(
  "array() wrapper works for {type}",
  {
    A = array(x)

    expect_true(is.array(A))
    if (type == "integer64") expect_s3_class(A, "integer64")
    expect_identical(A[seq_along(x)], array(x, length(x)))
    expect_shape(A, dim=10L)
    expect_identical(array(x, c(2L, 5L))[seq_along(x)], x)
    expect_shape(array(x, c(2L, 5L)), dim=c(2L, 5L))
    # TODO(R>=4.0.0): use rep_len(x, 1*2*3) over the ugly versions with seq_len()
    expect_identical(array(x, c(1L, 2L, 3L))[seq_len(1L*2L*3L)], x[seq_len(1L*2L*3L)])
    expect_shape(array(x, c(1L, 2L, 3L)), dim=c(1L, 2L, 3L))
    expect_identical(array(x, c(3L, 2L, 3L))[seq_len(3L*2L*3L)], x[(seq_len(3L*2L*3L)-1L) %% length(x) + 1L])

    if (type == "integer64") {
      missing = NA_integer64_
      empty = integer64()
    } else {
      missing = NA_integer_
      empty = integer()
    }

    expect_identical(array(missing, c(2L, 1L))[1:2], c(missing, missing))
    expect_identical(array(empty, c(2L, 1L))[1:2], c(missing, missing))

    expect_identical(
      dimnames(array(x, c(2L, 5L), dimnames=list(NULL, letters[1:5]))),
      list(NULL, letters[1:5])
    )
    expect_identical(
      dimnames(array(x, c(2L, 5L), dimnames=list(LETTERS[1:2]))),
      list(LETTERS[1:2], NULL)
    )
    expect_identical(
      dimnames(array(x, c(2L, 5L), dimnames=list(LETTERS[1:2], letters[1:5]))),
      list(LETTERS[1:2], letters[1:5])
    )

    expect_error(
      array(x, dim=NULL),
      "'dims?' cannot be of length 0"
    )
    expect_error(
      array(x, dim=-1L),
      "negative length vectors are not allowed|dims contain negative values"
    )

    expect_identical(array(x, dim=0L),  array(empty, dim = 0L))
  },
  .cases=data.frame(
    x=I(list(1:10, as.integer64(1:10))),
    type=c("integer", "integer64"),
    stringsAsFactors=FALSE
  )
)

test_that("colSums and rowSums work on simple integer64 input", {
  A = array(seq_len(120L), dim = 2:5)
  A64 = array64(A, dim=dim(A))

  # matches the behavior of sum.integer64 to not become numeric
  expect_s3_class(rowSums(A64), "integer64")
  expect_s3_class(colSums(A64), "integer64")

  expect_int_32_64_equivalent(rowSums(A))
  expect_int_32_64_equivalent(rowSums(A, dims=2L))
  expect_int_32_64_equivalent(rowSums(A, dims=3L))

  expect_int_32_64_equivalent(colSums(A))
  expect_int_32_64_equivalent(colSums(A, dims=2L))
  expect_int_32_64_equivalent(colSums(A, dims=3L))

  skip_unless_r(">= 4.0.0") # named args in stopifnot() unsupported -> different error
  expect_error(
    rowSums(A64, dims=4L),
    "invalid 'dims'",
    fixed = TRUE
  )
  expect_error(
    colSums(A64, dims=4L),
    "invalid 'dims'",
    fixed = TRUE
  )
  expect_error(
    rowSums(as.integer64(1:10)),
    "'x' must be an array of at least two dimensions",
    fixed = TRUE
  )
  expect_error(
    colSums(as.integer64(1:10)),
    "'x' must be an array of at least two dimensions",
    fixed = TRUE
  )
})

test_that("colSums and rowSums work in presence of missing", {
  A = array(seq_len(120L), dim = 2:5)
  A[1L, 1L, 1L, 1L] = NA_integer_

  expect_int_32_64_equivalent(rowSums(A))
  expect_int_32_64_equivalent(rowSums(A, dims=2L))
  expect_int_32_64_equivalent(rowSums(A, dims=3L))

  expect_int_32_64_equivalent(colSums(A))
  expect_int_32_64_equivalent(colSums(A, dims=2L))
  expect_int_32_64_equivalent(colSums(A, dims=3L))

  expect_int_32_64_equivalent(rowSums(A, na.rm=TRUE))
  expect_int_32_64_equivalent(rowSums(A, na.rm=TRUE, dims=2L))
  expect_int_32_64_equivalent(rowSums(A, na.rm=TRUE, dims=3L))

  expect_int_32_64_equivalent(colSums(A, na.rm=TRUE))
  expect_int_32_64_equivalent(colSums(A, na.rm=TRUE, dims=2L))
  expect_int_32_64_equivalent(colSums(A, na.rm=TRUE, dims=3L))
})

test_that("All-missing inputs are handled correctly by colSums and rowSums", {
  A64 = matrix64(rep(NA_integer64_, 6L), nrow=3L, ncol=2L)

  expect_identical(rowSums(A64), rep(NA_integer64_, 3L))
  expect_identical(colSums(A64), rep(NA_integer64_, 2L))
})

test_that("out-of-integer-range inputs are handled correctly", {
  A64 = matrix64(2.0^(30:35), nrow=3L, ncol=2L)

  expect_identical(rowSums(A64), as.integer64(2L^30L*c(1L+8L, 2L+16L, 4L+32L)))
  expect_identical(colSums(A64), as.integer64(2L^30L*c(1L+2L+4L, 8L+16L+32L)))
})

test_that("dimnames with colSums and rowSums", {
  M32 = matrix(1:(3L*2L), nrow=3L, ncol=2L, dimnames=list(LETTERS[1:3], letters[1:2]))
  A32 = array(1:(2L*5L*3L), dim=c(2L, 5L, 3L), dimnames=list(LETTERS[1:2], letters[1:5], rev(LETTERS)[1:3]))
  M64 = matrix(as.integer64(1:(3L*2L)), nrow=3L, ncol=2L, dimnames=list(LETTERS[1:3], letters[1:2]))
  A64 = array(
    as.integer64(1:(2L*5L*3L)),
    dim = c(2L, 5L, 3L),
    dimnames = list(LETTERS[1:2], letters[1:5], rev(LETTERS)[1:3])
  )

  expect_identical(dimnames(colSums(M32)), dimnames(colSums(M64)))
  expect_identical(dimnames(colSums(A32)), dimnames(colSums(A64)))
  expect_identical(dimnames(colSums(A32, dims=2L)), dimnames(colSums(A64, dims=2L)))
  expect_identical(dimnames(rowSums(M32)), dimnames(rowSums(M64)))
  expect_identical(dimnames(rowSums(A32)), dimnames(rowSums(A64)))
  expect_identical(dimnames(rowSums(A32, dims=2L)), dimnames(rowSums(A64, dims=2L)))
})

test_that("aperm works in simple cases", {
  # example from ?aperm
  A = array64(1:24, 2:4)
  B = aperm(A, c(2L, 1L, 3L))
  # ignore class: t() gives 'array', not easy to delete it/add it to A[...]
  expect_identical(t(B[, , 2L]), A[, , 2L], ignore_attr="class")
  expect_identical(t(B[, , 3L]), A[, , 3L], ignore_attr="class")
  expect_identical(t(B[, , 4L]), A[, , 4L], ignore_attr="class")
})

test_that("matrix multiplication", {
  skip_unless_r(">= 4.0.0") # it does not work with ubuntu-latest (3.6), because a double vector is returned
  m32 = matrix(1:10, 2L)
  m64 = matrix(as.integer64(m32), nrow(m32))
  mDo = matrix(as.numeric(m32), nrow(m32))
  mCo = matrix(as.complex(m32), nrow(m32))
  expect_error(m32%*%m32, "non-conformable arguments")
  expect_error(m64%*%m64, "non-conformable arguments")
  expect_identical(m64%*%t(m64), matrix(as.integer64(m32%*%t(m32)), nrow=nrow(m32)))
  expect_identical(t(m64)%*%m64, matrix(as.integer64(t(m32)%*%m32), ncol=ncol(m32)))
  expect_identical((1:2)%*%m64, matrix(as.integer64((1:2)%*%m32), ncol=ncol(m32)))
  expect_identical(m64 %*% (1:5), matrix(as.integer64(m32 %*% (1:5)), nrow=nrow(m32)))
  expect_error((1:2)%*%3L, "non-conformable arguments")
  expect_error(as.integer64(1:2)%*%as.integer64(3L), "non-conformable arguments")
  expect_identical(as.integer64(1L) %*% (3:4), matrix(as.integer64(3:4), nrow=1L))
  expect_identical(as.integer64(1:2) %*% (3:4), matrix(as.integer64(11L), nrow=1L))

  expect_identical(m64%*%t(m32), matrix(as.integer64(m32%*%t(m32)), nrow=nrow(m32)))
  expect_identical(m32%*%t(m64), matrix(as.integer64(m32%*%t(m32)), nrow=nrow(m32)))
  expect_identical(m64%*%t(mDo), matrix(as.integer64(m32%*%t(m32)), nrow=nrow(m32)))
  expect_identical(mDo%*%t(m64), matrix(as.integer64(m32%*%t(m32)), nrow=nrow(m32)))
  expect_identical(m64%*%t(mCo), matrix(as.complex(m32%*%t(m32)), nrow=nrow(m32)))
  expect_identical(mCo%*%t(m64), matrix(as.complex(m32%*%t(m32)), nrow=nrow(m32)))

  expect_same_error(m64 %*% LETTERS[1:5], m32 %*% LETTERS[1:5])
  expect_same_error(m64 %*% as.factor(LETTERS[1:5]), m32 %*% as.factor(LETTERS[1:5]))
  expect_error(m64%*%as.raw(1:5), "non-numeric argument to binary operator", fixed=TRUE)

  # warning in multiplication part
  x = as.integer64("4000000000") # x**2 > 2^63
  expect_warning(
    expect_identical(matrix(x, 1L)%*%matrix(x, ncol=1L), matrix(NA_integer64_, 1L, 1L)),
    "NAs produced by integer64 overflow"
  )
  expect_warning(
    expect_identical(matrix(4e9, 1L, 1L)%*%matrix(x, ncol=1L), matrix(NA_integer64_, 1L, 1L)),
    "NAs produced by integer64 overflow"
  )
  expect_warning(
    expect_identical(matrix(x, 1L)%*%matrix(4e9, ncol=1L), matrix(NA_integer64_, 1L, 1L)),
    "NAs produced by integer64 overflow"
  )

  # warning in summation part
  x = rep_len(as.integer64("3000000000"), 2L) # x**2 < 2^63, but 2 * x**2 > 2^63
  expect_warning(
    expect_identical(matrix(x, 1L)%*%matrix(x, ncol=1L), matrix(NA_integer64_, 1L, 1L)),
    "NAs produced by integer64 overflow"
  )
  expect_warning(
    expect_identical(matrix(c(3e9, 3e9), 1L, 2L)%*%matrix(x, ncol=1L), matrix(NA_integer64_, 1L, 1L)),
    "NAs produced by integer64 overflow"
  )
  expect_warning(
    expect_identical(matrix(x, 1L)%*%matrix(c(3e9, 3e9), ncol=1L), matrix(NA_integer64_, 1L, 1L)),
    "NAs produced by integer64 overflow"
  )

  # NA propagation in matrix multiplication
  m_na64 = matrix(c(as.integer64(1L), NA_integer64_), 1L, 2L)
  m_val64 = matrix(as.integer64(c(1L, 1L)), 2L, 1L)
  m_na_dbl = matrix(c(1.0, NA_real_), 1L, 2L)
  m_val_dbl = matrix(c(1.0, 1.0), 2L, 1L)

  expect_no_warning(expect_identical(m_na64 %*% m_val64, matrix(NA_integer64_, 1L, 1L)))
  expect_no_warning(expect_identical(m_na_dbl %*% m_val64, matrix(NA_integer64_, 1L, 1L)))
  expect_no_warning(expect_identical(m_na64 %*% m_val_dbl, matrix(NA_integer64_, 1L, 1L)))
  expect_no_warning(
    expect_identical(t(m_val_dbl) %*% matrix(c(as.integer64(1L), NA_integer64_), 2L, 1L), matrix(NA_integer64_, 1L, 1L))
  )
  expect_no_warning(expect_identical(t(m_val64) %*% matrix(c(1.0, NA_real_), 2L, 1L), matrix(NA_integer64_, 1L, 1L)))

})


test_that("coercion to matrix and array", {

  i32 = 1:10
  i64 = as.integer64(i32)
  m64 = matrix(as.integer64(i32), 2L)

  expect_identical(
    as.matrix(i64),
    matrix(i64, length(i64), 1L),
    ignore_attr = if (getRversion() < "4.0.0") "class" else FALSE
  )
  expect_identical(as.matrix(m64), m64)

  expect_identical(
    as.array(i64),
    array(i64, dim = c(length(i64))),
    ignore_attr = if (getRversion() < "4.0.0") "class" else FALSE
  )
  expect_identical(as.array(m64), m64)
})

test_that("rowsum() works on integer64 vectors, 1D arrays, and matrices", {
  as_mat64 = function(m) {
    matrix(as.integer64(m), nrow=nrow(m), ncol=ncol(m), dimnames=dimnames(m))
  }

  v = 1:10
  v64 = as.integer64(v)
  g = gl(2L, 5L)
  expect_identical(rowsum(v64, g), as_mat64(rowsum(v, g)))
  expect_identical(rowsum(v64, g, reorder=FALSE), as_mat64(rowsum(v, g, reorder=FALSE)))

  v_named = stats::setNames(1:4, letters[1:4])
  v64_named = stats::setNames(as.integer64(1:4), letters[1:4])
  expect_identical(
    rowsum(v64_named, c("b", "a", "b", "a")),
    as_mat64(rowsum(v_named, c("b", "a", "b", "a")))
  )

  a1 = array(1:4, dim=4L, dimnames=list(letters[1:4]))
  a1_64 = array(as.integer64(1:4), dim=4L, dimnames=list(letters[1:4]))
  expect_identical(
    rowsum(a1_64, c(2L, 1L, 2L, 1L)),
    as_mat64(rowsum(a1, c(2L, 1L, 2L, 1L)))
  )

  m = matrix(1:12, nrow=4L, ncol=3L, dimnames=list(rows=letters[1:4], cols=LETTERS[1:3]))
  m64 = matrix(as.integer64(1:12), nrow=4L, ncol=3L, dimnames=list(rows=letters[1:4], cols=LETTERS[1:3]))
  expect_identical(
    rowsum(m64, c("b", "a", "b", "a")),
    as_mat64(rowsum(m, c("b", "a", "b", "a")))
  )
  expect_identical(
    rowsum(m64, c("b", "a", "b", "a"), reorder=FALSE),
    as_mat64(rowsum(m, c("b", "a", "b", "a"), reorder=FALSE))
  )

  m_unnamed = matrix(1:6, nrow=3L, ncol=2L)
  m64_unnamed = matrix(as.integer64(1:6), nrow=3L, ncol=2L)
  expect_identical(
    rowsum(m64_unnamed, c(2L, 1L, 2L)),
    as_mat64(rowsum(m_unnamed, c(2L, 1L, 2L)))
  )
})

test_that("rowsum() handles empty integer64 vectors and matrices", {
  v0 = integer64()
  expect_identical(
    rowsum(v0, integer()),
    matrix(integer64(), nrow=0L, ncol=1L, dimnames=list(NULL, NULL))
  )
  expect_identical(
    rowsum(v0, factor(character(), levels=c("a", "b"))),
    matrix(integer64(), nrow=0L, ncol=1L, dimnames=list(NULL, NULL))
  )

  m0r = matrix(integer64(), nrow=0L, ncol=2L, dimnames=list(NULL, c("A", "B")))
  expect_identical(rowsum(m0r, integer()), m0r)

  m0c = matrix(integer64(), nrow=3L, ncol=0L)
  expect_identical(
    rowsum(m0c, c("b", "a", "b")),
    matrix(integer64(), nrow=2L, ncol=0L, dimnames=list(c("a", "b"), NULL))
  )
})

test_that("rowsum() handles varied group types including factors and integer64", {
  as_mat64 = function(m) {
    matrix(as.integer64(m), nrow=nrow(m), ncol=ncol(m), dimnames=dimnames(m))
  }

  v = 1:4
  v64 = as.integer64(v)
  f = factor(c("a", "b", "a", "b"), levels=c("c", "b", "a"))
  expect_identical(rowsum(v64, f, reorder=TRUE), as_mat64(rowsum(v, f, reorder=TRUE)))
  expect_identical(rowsum(v64, f, reorder=FALSE), as_mat64(rowsum(v, f, reorder=FALSE)))
  expect_identical(rowsum(v64, c(TRUE, FALSE, TRUE, FALSE)), as_mat64(rowsum(v, c(TRUE, FALSE, TRUE, FALSE))))

  dates = as.Date(c("2020-01-02", "2020-01-01", "2020-01-02", "2020-01-01"))
  expect_identical(rowsum(v64, dates), as_mat64(rowsum(v, dates)))

  g64 = as.integer64(c("9000000000000", "1000000000000", "9000000000000", "1000000000000"))
  expected = matrix(
    as.integer64(c(6L, 4L)),
    nrow = 2L,
    ncol = 1L,
    dimnames = list(c("1000000000000", "9000000000000"), NULL)
  )
  expect_identical(rowsum(v64, g64), expected)
})

test_that("rowsum() handles NA in x and group with na.rm and overflow", {
  as_mat64 = function(m) {
    matrix(as.integer64(m), nrow=nrow(m), ncol=ncol(m), dimnames=dimnames(m))
  }

  x_na = c(1L, NA_integer_, NA_integer_, 4L, 5L)
  x64_na = as.integer64(x_na)
  g = c("a", "b", "b", "a", "b")
  expect_identical(rowsum(x64_na, g, na.rm=FALSE), as_mat64(rowsum(x_na, g, na.rm=FALSE)))
  expect_identical(rowsum(x64_na, g, na.rm=TRUE), as_mat64(rowsum(x_na, g, na.rm=TRUE)))

  # All-NA group returns 0 under na.rm = TRUE
  x_all_na = c(1L, NA_integer_, NA_integer_, 4L)
  x64_all_na = as.integer64(x_all_na)
  g_all_na = c("a", "b", "b", "a")
  expect_identical(rowsum(x64_all_na, g_all_na, na.rm=FALSE), as_mat64(rowsum(x_all_na, g_all_na, na.rm=FALSE)))
  expect_identical(rowsum(x64_all_na, g_all_na, na.rm=TRUE), as_mat64(rowsum(x_all_na, g_all_na, na.rm=TRUE)))

  # NA in group warns and preserves NA_character_ rowname
  g_na = c("b", NA_character_, "a", NA_character_)
  expect_warning(
    { res64 = rowsum(as.integer64(1:4), g_na) },
    "missing values for 'group'",
    fixed = TRUE
  )
  expect_warning(
    { res32 = rowsum(1:4, g_na) },
    "missing values for 'group'",
    fixed = TRUE
  )
  expect_identical(res64, as_mat64(res32))

  # Out-of-32-bit-range sums
  big = as.integer64(2.0^(30:33))
  expect_identical(
    rowsum(big, c("a", "b", "a", "b")),
    matrix(as.integer64(c(2.0^30.0 + 2.0^32.0, 2.0^31.0 + 2.0^33.0)), nrow=2L, dimnames=list(c("a", "b"), NULL))
  )

  # Overflow in one group sets only that cell to NA_integer64_ and warns once
  x_ovf = c(lim.integer64()[2L], as.integer64(c(1L, 5L, 7L)))
  expect_warning(
    expect_identical(
      rowsum(x_ovf, c("a", "a", "a", "b")),
      matrix(c(NA_integer64_, as.integer64(7L)), nrow=2L, dimnames=list(c("a", "b"), NULL))
    ),
    "NAs produced by integer64 overflow",
    fixed = TRUE
  )
})

test_that("rowsum() error conditions match base::rowsum()", {
  a3_32 = array(1:8, dim=c(2L, 2L, 2L))
  a3_64 = array64(1:8, dim=c(2L, 2L, 2L))
  expect_same_error(rowsum(a3_64, 1:2), rowsum(a3_32, 1:2))
  expect_same_error(rowsum(as.integer64(1:4), 1:3), rowsum(1:4, 1:3))
  expect_same_error(rowsum(as.integer64(1:4), c(1L, 1L, 2L, 2L), na.rm=NA), rowsum(1:4, c(1L, 1L, 2L, 2L), na.rm=NA))
  expect_same_error(
    rowsum(as.integer64(1:4), c(1L, 1L, 2L, 2L), reorder=NA),
    rowsum(1:4, c(1L, 1L, 2L, 2L), reorder=NA)
  )
})
