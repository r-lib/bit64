with_parameters_test_that("sortfin works", method=1:3, {
  x = as.integer64(1:10)
  r = sample(x)
  expect_identical(sortfin(integer64(), 1:10, method=method), rep(FALSE, 10L))
  expect_identical(sortfin(x, integer64(), method=method), logical())

  expect_true(all(sortfin(x, r, method=method)))

  expect_true(sortfin(x, 1L, method=method))
  expect_true(all(sortfin(x, c(1.0, 4.0), method=method)))
  expect_identical(sortfin(x, as.integer64(0:1), method=method), c(FALSE, TRUE))
  # only 'x' need be sorted
  expect_identical(sortfin(x, as.integer64(1:0), method=method), c(TRUE, FALSE))
})

with_parameters_test_that("orderfin and orderpos work", method=1:3, {
  x = as.integer64(1:10)
  idx = seq_along(x)

  expect_identical(orderfin(x, idx, 0:1, method=method), c(FALSE, TRUE))
  expect_identical(orderfin(x, idx, as.integer64(0:1), method=method), c(FALSE, TRUE))

  expect_identical(orderpos(x, idx, 0:1, method=method), c(NA_integer_, 1L))
  expect_identical(orderpos(x, idx, as.integer64(0:1), method=method), c(NA_integer_, 1L))

  # These were segfaulting due to length(order) < length(table)
  table = as.integer64(c(10L, 20L, 30L, 5L, 15L, 25L))
  order = c(4L, 1L, 5L, 2L, 6L, 3L) # order of table is 5, 10, 15, 20, 25, 30

  partial_order = c(4L, 1L, 5L, 2L) # order of subset of table is 5, 10, 15, 20

  x_search = as.integer64(c(5L, 10L, 15L, 20L, 25L, 30L, 99L))

  # reference with full order
  full_fin = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)
  full_pos = c(4L, 1L, 5L, 2L, 6L, 3L, NA_integer_)
  expect_identical(orderfin(table, order, x_search, method=method), full_fin)
  expect_identical(orderpos(table, order, x_search, method=method), full_pos)

  # with partial order, we search in a subset
  partial_fin = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  partial_pos = c(4L, 1L, 5L, 2L, NA_integer_, NA_integer_, NA_integer_)
  expect_identical(orderfin(table, partial_order, x_search, method=method), partial_fin)
  expect_identical(orderpos(table, partial_order, x_search, method=method), partial_pos)

  expect_error(
    orderfin(as.integer64(10:1), 1:3, 8:11, method=method),
    "'table' is not sorted by 'order'",
    fixed = TRUE
  )
  expect_error(
    orderpos(as.integer64(10:1), 1:3, 8:11, method=method),
    "'table' is not sorted by 'order'",
    fixed = TRUE
  )
})

test_that("ordertab and orderdup work", {
  x = as.integer64(1:10)
  x = c(x, x[1:8], x[1:6])
  idx = order(x)

  expect_identical(ordertab(x, idx, 10L), rep(3:1, c(6L, 2L, 2L)))
  expect_identical(orderdup(x, idx), rep(c(FALSE, TRUE), c(10L, 14L)))
  expect_identical(orderdup(x, idx, method=2L), rep(c(FALSE, TRUE), c(10L, 14L)))
})

test_that("ordertab handles nunique smaller than actual", {
  x = as.integer64(1:10)
  x = c(x, x[1:8], x[1:6])
  o = order(x)

  # makes operation quite slow, but in my test, this segfaulted on the first invocation every time.
  #   do this inside 'local' because doing so inside 'expect_identical' causes gctorture to apply
  #   to _every_ allocation induced by testthat as well as rep(). This isolated form is much faster.
  res = local({
    on.exit(gctorture(FALSE)); gctorture(TRUE)
    ordertab(x, o, 4L)
  })
  expect_identical(res, rep(3L, 4L))
})

test_that("sortorderdup works with both methods", {
  # sortorderdup requires a sorted vector and an order vector
  # Case 1: Simple duplicates
  x = as.integer64(c(1L, 1L, 2L, 3L, 3L, 3L))
  o = seq_along(x)

  # FALSE for the first occurrence, TRUE for subsequent
  expected = c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE)

  # Method 1 (Direct set, default for small N)
  expect_identical(sortorderdup(x, o, method=1L), expected)

  # Method 2 (Bitflags, usually for large N, but we force it here for coverage)
  expect_identical(sortorderdup(x, o, method=2L), expected)

  # Case 2: All duplicates
  x_all = as.integer64(c(1L, 1L, 1L))
  o_all = seq_along(x_all)
  expect_identical(sortorderdup(x_all, o_all, method=2L), c(FALSE, TRUE, TRUE))

  # Case 3: No duplicates
  x_none = as.integer64(c(1L, 2L, 3L))
  o_none = seq_along(x_none)
  expect_identical(sortorderdup(x_none, o_none, method=2L), c(FALSE, FALSE, FALSE))
})

test_that("sortordertab works with normalization options", {
  # sortordertab calculates frequencies based on a sorted vector
  x = as.integer64(c(1L, 1L, 2L, 3L, 3L, 3L))
  o = seq_along(x)

  # denormalize = FALSE: Returns counts for unique values
  # Unique values are 1, 2, 3. Counts are 2, 1, 3.
  expect_identical(sortordertab(x, o, denormalize=FALSE), c(2L, 1L, 3L))

  # denormalize = TRUE: Returns counts expanded to the original vector positions
  # Positions 1,2 (val 1) -> count 2
  # Position 3 (val 2) -> count 1
  # Positions 4,5,6 (val 3) -> count 3
  expect_identical(sortordertab(x, o, denormalize=TRUE), c(2L, 2L, 1L, 3L, 3L, 3L))

  # Edge case: Single element
  x_single = as.integer64(1L)
  o_single = 1L
  expect_identical(sortordertab(x_single, o_single, denormalize=FALSE), 1L)
  expect_identical(sortordertab(x_single, o_single, denormalize=TRUE), 1L)
})

test_that("sortorderuni and sortorderupo work", {
  # These functions allow retrieving unique values or their positions from sorted inputs
  # They share similar bitflag logic in C that needs covering

  # Data setup:
  # original: 3, 1, 2, 1, 3
  # sorted:   1, 1, 2, 3, 3
  # order:    2, 4, 3, 1, 5
  val = as.integer64(c(3L, 1L, 2L, 1L, 3L))
  o = order(val)
  s = val[o]

  # sortorderuni: extract unique values using the table, sorted, and order
  # It should return unique(val) but usually in the order of appearance or sorted depending on method
  # The C implementation uses bitflags to filter duplicates.
  # The R wrapper allocates 'nunique' size.

  # We need 'nunique' for the call.
  nu = 3L

  # sortorderuni returns the unique values
  expect_identical(sortorderuni(val, s, o, nunique=nu), as.integer64(c(3L, 1L, 2L)))

  # sortorderupo returns the positions (indices) of the unique values
  # indices in 'val': 1 (3), 2 (1), 3 (2) -> c(1, 2, 3)
  # (Note: it picks the first occurrence in the original vector if keep.order=TRUE implicit logic matches)
  expect_identical(sortorderupo(s, o, nunique=nu, keep.order=TRUE), 1:3)
})

test_that("sortorderkey works", {
  # This targets r_ram_integer64_sortorderkey_asc
  x = as.integer64(c(10L, 10L, 20L, 30L, 30L))
  o = seq_along(x)

  # Keys should be assigned sequentially: 1, 1, 2, 3, 3
  expect_identical(sortorderkey(x, o), c(1L, 1L, 2L, 3L, 3L))

  # With NA skipping (na.skip.num)
  x_na = as.integer64(c(NA, NA, 10L, 20L))
  o_na = seq_along(x_na)

  # If we skip 2 NAs: NA, NA, 1, 2
  # Note: NA_integer_ is used for NAs in the key vector
  expect_identical(sortorderkey(x_na, o_na, na.skip.num=2L), c(NA_integer_, NA_integer_, 1L, 2L))
})

with_parameters_test_that("sortorderpos works", method=1:3, {
  table = as.integer64(c(10L, 20L, 30L, 5L, 15L, 25L))
  sorted = bit::clone(table)
  order = seq_along(sorted)[]
  bit::ramsortorder(sorted, order, na.last=FALSE)

  x_search = as.integer64(c(5L, 10L, 15L, 20L, 25L, 30L, 99L))
  expected_pos = c(4L, 1L, 5L, 2L, 6L, 3L, NA_integer_)

  expect_identical(sortorderpos(sorted, order, x_search, method=method), expected_pos)
})

test_that("orderdup and sortorderdup edge cases", {
  table = as.integer64(c(1L, 2L, 1L, 3L, 2L))
  order = order(table)

  # orderdup method=1L
  expect_identical(orderdup(table, order, method=1L), c(FALSE, FALSE, TRUE, FALSE, TRUE))

  # sortorderdup method=NULL (heuristic)
  sorted = table[order]
  expect_identical(sortorderdup(sorted, seq_along(sorted)), c(FALSE, TRUE, FALSE, TRUE, FALSE))
})

with_parameters_test_that(
  "quantile, median, sortqtl, and orderqtl match base R type=7 rounded to even",
  {
    x32 = as.integer(x)
    x64 = as.integer64(x32)
    q_expected = stats::quantile(x32, probs=probs, na.rm=TRUE, type=7L)
    q_expected = setNames(as.integer64(round(q_expected)), names(q_expected))
    m_expected = as.integer64(round(stats::median(x32, na.rm=TRUE)))

    expect_identical(quantile(x64, probs=probs, na.rm=TRUE), q_expected)
    expect_identical(median(x64, na.rm=TRUE), m_expected)

    s = bit::clone(x64)
    na_cnt = bit::ramsort(s, na.last=FALSE)
    expect_identical(sortqtl(s, na_cnt, probs), unname(q_expected))

    o = seq_along(x64)[]
    na_cnt_o = bit::ramorder(x64, o, na.last=FALSE)
    expect_identical(orderqtl(x64, o, na_cnt_o, probs), unname(q_expected))
  },
  .cases = expand.grid(
    x = I(list(
      c(1L, 5L, 7L, NA_integer_, 1L),
      1:2,
      2:3,
      -2:-1,
      -3:-2,
      1:3,
      c(1L, 3L),
      c(-5L, -2L, 0L, 2L),
      42L
    )),
    probs = I(list(c(0.0, 0.25, 0.5, 0.75, 1.0), c(0.1, 0.6, 0.9), c(0.5, NA_real_)))
  )
)

test_that("median and quantile maintain 64-bit precision and avoid overflow", {
  # 2^60 and 2^60 + 256: exact midpoint is 2^60 + 128 (lost in double)
  expect_identical(
    median(as.integer64(c("1152921504606846976", "1152921504606847232"))),
    as.integer64("1152921504606847104")
  )
  # Large diff > 2^53 must stay exact even on 53-bit long double platforms (ARM64/MSVC)
  expect_identical(
    median(as.integer64(c("0", "9000000000000000002"))),
    as.integer64("4500000000000000001")
  )
  # Exact round-to-even tie-breaking for h != 0.5 (1.5 -> 2, 2.5 -> 2)
  expect_identical(quantile(as.integer64(c(1L, 3L)), probs=0.25, names=FALSE), as.integer64(2L))
  expect_identical(quantile(as.integer64(c(2L, 4L)), probs=0.25, names=FALSE), as.integer64(2L))
  # Full 64-bit span [-2^63 + 1, 2^63 - 1] must not overflow diff = hi - lo.
  lim = lim.integer64()
  expect_identical(median(lim), as.integer64(0L))
  # Note (double) diff rounds 2^64 - 2 up to 2^64 on 53-bit IEEE doubles, shifting 25%/75% by +1 from +/-2^62.
  skip_if(.Machine$double.digits != 53L, "requires 53-bit IEEE double")
  expect_identical(
    quantile(lim, names=FALSE),
    as.integer64(c(lim[1L], "-4611686018427387903", 0L, "4611686018427387905", lim[2L]))
  )
})

test_that("sortqtl and orderqtl handle type=0, empty inputs, and invalid arguments", {
  x = as.integer64(c(1L, 3L))
  expect_identical(sortqtl(x, 0L, 0.5, type=0L), as.integer64(3L))
  expect_identical(orderqtl(x, 1:2, 0L, 0.5, type=0L), as.integer64(3L))
  expect_identical(sortqtl(x, 0L, numeric()), integer64())
  expect_identical(sortqtl(integer64(), 0L, c(0.0, 0.5, 1.0)), rep(NA_integer64_, 3L))
  expect_identical(orderqtl(NA_integer64_, 1L, 1L, c(0.0, 0.5)), rep(NA_integer64_, 2L))
  expect_error(sortqtl(x, 0L, 0.5, type=10L), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_error(sortqtl(x, 0L, 0.5, type=-1L), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_error(sortqtl(x, 0L, 0.5, type=7.5), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_error(sortqtl(x, 0L, 0.5, type=NA_integer_), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_error(sortqtl(x, 0L, 0.5, type="7"), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_error(sortqtl(x, 0L, 0.5, type=TRUE), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_error(sortqtl(x, 0L, 0.5, type=c(0L, 7L)), "'type' must be an integer in 0..9", fixed=TRUE)
  expect_same_error(sortqtl(x, 0L, -0.1), quantile(1:3, probs=-0.1))
  expect_same_error(orderqtl(x, 1:2, 0L, 1.1), quantile(1:3, probs=1.1))
  expect_identical(sortqtl(x, 0L, c(-1e-16, 1.0 + 1e-16)), x)

  # Non-numeric probs error even on empty/all-NA inputs
  expect_same_error(quantile(integer64(), probs="0.5"), quantile(integer(), probs="0.5"))
  expect_error(quantile(integer64(), probs=character()), "non-numeric argument", fixed=TRUE)
  expect_error(quantile(integer64(), probs=NA_character_), "non-numeric argument", fixed=TRUE)
  expect_error(quantile(x, probs=factor("0.5")), "non-numeric argument", fixed=TRUE)
  expect_same_error(quantile(x, probs=1.0 + 0i), quantile(1:2, probs=1.0 + 0i))

  # na.count validation (including integer64 coercion)
  expect_identical(
    sortqtl(as.integer64(c(NA, 10L, 20L, 30L)), as.integer64(1L), 0.5),
    as.integer64(20L)
  )
  expect_error(sortqtl(x, -1L, 0.5), "'na.count' must be an integer in 0..length(x)", fixed=TRUE)
  expect_error(sortqtl(x, 3L, 0.5), "'na.count' must be an integer in 0..length(x)", fixed=TRUE)
  expect_error(sortqtl(x, 0.5, 0.5), "'na.count' must be an integer in 0..length(x)", fixed=TRUE)
  expect_error(sortqtl(x, NA_integer_, 0.5), "'na.count' must be an integer in 0..length(x)", fixed=TRUE)
  expect_error(sortqtl(x, c(0L, 1L), 0.5), "'na.count' must be an integer in 0..length(x)", fixed=TRUE)

  # order validation prevents out-of-bounds reads in C
  expect_error(orderqtl(x, c(0L, 1L), 0L, 0.5), "'order' must contain valid 1-based indices", fixed=TRUE)
  expect_error(orderqtl(x, c(-1L, 2L), 0L, 0.5), "'order' must contain valid 1-based indices", fixed=TRUE)
  expect_error(orderqtl(x, c(1L, 5L), 0L, 0.5), "'order' must contain valid 1-based indices", fixed=TRUE)
  expect_error(orderqtl(x, c(TRUE, FALSE), 0L, 0.5), "'order' must be an integer vector", fixed=TRUE)
  expect_error(orderqtl(x, integer(), 0L, 0.5), "'order' must be an integer vector", fixed=TRUE)

  # NA endpoints and unsorted endpoints in interpolation
  expect_identical(sortqtl(as.integer64(c(1L, NA)), 0L, 0.0), as.integer64(1L))
  expect_identical(sortqtl(as.integer64(c(NA, 1L, 2L)), 0L, 0.25), NA_integer64_)
  expect_identical(sortqtl(as.integer64(c(1L, 2L, NA)), 0L, 0.75), NA_integer64_)
  expect_error(sortqtl(as.integer64(c(10L, 0L)), 0L, 0.5), "endpoints must be sorted (lo <= hi)", fixed=TRUE)
  expect_error(orderqtl(as.integer64(1:2), 2:1, 0L, 0.5), "endpoints must be sorted (lo <= hi)", fixed=TRUE)
})

test_that("non-numeric empty/NA probs match stats::quantile() errors on R >= 4.0.3", {
  # Before R 4.0.3 (PR#17899), stats::quantile() skipped arithmetic when n == 0 or np == 0.
  skip_unless_r(">= 4.0.3")
  expect_same_error(quantile(integer64(), probs=character()), quantile(integer(), probs=character()))
  expect_same_error(quantile(integer64(), probs=NA_character_), quantile(integer(), probs=NA_character_))
})

test_that("qtile, quantile, and median preserve S3 integer64 subclasses", {
  mk_s3 = function(v) {
    ret = as.integer64(v)
    class(ret) = c("my64", "integer64")
    ret
  }
  x = mk_s3(1:5)

  expect_identical(quantile(x, names=FALSE), mk_s3(1:5))
  expect_identical(quantile(x), setNames(mk_s3(1:5), c("0%", "25%", "50%", "75%", "100%")))
  expect_identical(quantile(x, probs=numeric()), mk_s3(integer()))
  expect_identical(quantile(x, probs=c(0.5, NA_real_), names=FALSE), mk_s3(c(3L, NA_integer_)))
  expect_identical(median(x), mk_s3(3L))
  expect_identical(median(mk_s3(integer())), mk_s3(NA_integer_))
  expect_identical(median(mk_s3(c(1:5, NA_integer_))), mk_s3(NA_integer_))
  expect_identical(quantile(mk_s3(rep(NA_integer_, 3L)), na.rm=TRUE, names=FALSE), mk_s3(rep(NA_integer_, 5L)))
  expect_identical(quantile(mk_s3(integer()), names=FALSE), mk_s3(rep(NA_integer_, 5L)))
  expect_identical(qtile(x, method="orderqtl", names=FALSE), mk_s3(1:5))
})

test_that("summary preserves S3 integer64 subclasses with a c() method", {
  mk_s3 = function(v) {
    ret = as.integer64(v)
    class(ret) = c("my64_c", "integer64")
    ret
  }
  registerS3method("c", "my64_c", function(...) {
    ret = c(integer64(), ...)
    class(ret) = c("my64_c", "integer64")
    ret
  })

  s = summary(mk_s3(1:5))
  expect_identical(
    s,
    setNames(mk_s3(c(1L, 2L, 3L, 3L, 4L, 5L)), c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max."))
  )

  s_na = summary(mk_s3(c(1:5, NA_integer_)))
  expect_identical(
    s_na,
    setNames(mk_s3(c(1L, 2L, 3L, 3L, 4L, 5L, 1L)), c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.", "NA's"))
  )

  # Without a subclass c() method, summary() falls back to plain integer64
  x_plain = as.integer64(1:5)
  class(x_plain) = c("my64_noc", "integer64")
  expect_s3_class(summary(x_plain), "integer64", exact=TRUE)
})

test_that("qtile, quantile, and median preserve S4 integer64 subclasses and slots", {
  s4_env = new.env(parent=globalenv())
  className = "bit64_qtl_s4_test"
  cls = methods::setClass(className, contains="integer64", slots=c(tz="character"), where=s4_env)
  withr::defer(methods::removeClass(className, where=s4_env))

  x_s4 = cls(as.integer64(1:5), tz="UTC")
  expect_identical(quantile(x_s4, c(0.25, 0.75), names=FALSE, type=0L), cls(as.integer64(c(2L, 4L)), tz="UTC"))
  expect_identical(quantile(x_s4, c(0.25, 0.75), names=FALSE, type=7L), cls(as.integer64(c(2L, 4L)), tz="UTC"))
  expect_identical(qtile(x_s4, c(0.25, 0.75), names=FALSE, method="orderqtl"), cls(as.integer64(c(2L, 4L)), tz="UTC"))
  expect_identical(quantile(x_s4, probs=numeric()), cls(integer64(), tz="UTC"))
  expect_identical(quantile(x_s4, probs=c(0.5, NA_real_), names=FALSE), cls(as.integer64(c(3L, NA_integer_)), tz="UTC"))
  expect_identical(median(x_s4), cls(as.integer64(3L), tz="UTC"))
  expect_identical(median(cls(integer64(), tz="UTC")), cls(NA_integer64_, tz="UTC"))
  expect_identical(median(cls(as.integer64(c(1:5, NA_integer_)), tz="UTC")), cls(NA_integer64_, tz="UTC"))
  expect_identical(
    quantile(cls(as.integer64(rep(NA_integer_, 3L)), tz="UTC"), na.rm=TRUE, names=FALSE),
    cls(rep(NA_integer64_, 5L), tz="UTC")
  )

  # Names on input are stripped when names=FALSE, and quantile names are kept when names=TRUE
  x_s4_named = x_s4
  names(x_s4_named) = letters[1:5]
  expect_identical(quantile(x_s4_named, c(0.25, 0.75), names=FALSE, type=0L), cls(as.integer64(c(2L, 4L)), tz="UTC"))
  expect_identical(quantile(x_s4_named, c(0.25, 0.75), names=FALSE, type=7L), cls(as.integer64(c(2L, 4L)), tz="UTC"))
  q_named = quantile(x_s4_named, c(0.25, 0.75))
  expect_true(isS4(q_named))
  expect_named(q_named, c("25%", "75%"))
  expect_identical(q_named@tz, "UTC")
})

test_that("summary preserves S4 integer64 subclasses with [ and c methods", {
  s4_env = new.env(parent=globalenv())
  className = "bit64_qtl_s4_summary_test"
  cls = methods::setClass(className, contains="integer64", where=s4_env)
  methods::setMethod("[", c(className, "numeric"), function(x, i, j, ..., drop=FALSE) {
    methods::new(class(x), methods::S3Part(x, strictS3=TRUE)[i])
  }, where=s4_env)
  withr::defer({
    methods::removeMethod("[", c(className, "numeric"), where=s4_env)
    methods::removeClass(className, where=s4_env)
  })
  registerS3method("c", className, function(...) methods::new(class(..1), c(integer64(), ...)))

  expected = cls(as.integer64(c(1L, 2L, 3L, 3L, 4L, 5L)))
  names(expected) = c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.")
  expect_identical(summary(cls(as.integer64(1:5))), expected)

  expected_na = cls(as.integer64(c(1L, 2L, 3L, 3L, 4L, 5L, 1L)))
  names(expected_na) = c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.", "NA's")
  expect_identical(summary(cls(as.integer64(c(1:5, NA_integer_)))), expected_na)
})

test_that("quantile, median, qtile, sortqtl, and orderqtl attribute conditions to the public call", {
  x = as.integer64(1:3)
  err_q = tryCatch(quantile(x, type=10L), error=identity)
  expect_identical(conditionCall(err_q)[[1L]], as.name("quantile"))
  err_qt = tryCatch(qtile(x, type=10L), error=identity)
  expect_identical(conditionCall(err_qt)[[1L]], as.name("qtile"))
  err_qm = tryCatch(qtile(x, method="_unknown_"), error=identity)
  expect_identical(conditionCall(err_qm)[[1L]], as.name("qtile"))
  err_sq = tryCatch(sortqtl(x, 0L, 0.5, type=10L), error=identity)
  expect_identical(conditionCall(err_sq)[[1L]], as.name("sortqtl"))
  err_oq = tryCatch(orderqtl(x, 1:3, 0L, 0.5, type=10L), error=identity)
  expect_identical(conditionCall(err_oq)[[1L]], as.name("orderqtl"))

  # Outdated cache warnings attribute to qtile() and median()
  xc = as.integer64(1:3)
  sortcache(xc)
  xc_copy = bit::clone(as.double(xc))
  attributes(xc_copy) = attributes(xc)
  warn_qt = tryCatch(qtile(xc_copy, names=FALSE), warning=identity)
  expect_identical(conditionCall(warn_qt)[[1L]], as.name("qtile"))
  attributes(xc_copy) = attributes(xc)
  warn_med = tryCatch(median(xc_copy, na.rm=TRUE), warning=identity)
  expect_identical(conditionCall(warn_med)[[1L]], as.name("median"))
  remcache(xc)
})

with_parameters_test_that(
  "quantile, sortqtl, and orderqtl match stats::quantile() across type=1:9",
  {
    x32 = as.integer(x)
    x64 = as.integer64(x32)
    probs = c(0.0, 0.1, 0.25, 0.375, 0.5, 0.625, 0.75, 0.9, 1.0, NA_real_)
    expected = stats::quantile(x32, probs=probs, na.rm=TRUE, type=type)
    # stats::quantile(..., type = 8) evaluates n + 1 - a - b, drifting ~1e-16 off exact half-integers (e.g. 1.5, 2.5)
    if (type == 8L)
      expected = round(expected, 12L)
    expected = setNames(as.integer64(round(expected)), names(expected))

    expect_identical(quantile(x64, probs=probs, na.rm=TRUE, type=type), expected)
    expect_identical(qtile(x64, probs=probs, method="orderqtl", type=type), expected)
  },
  .cases = expand.grid(
    type = 1:9,
    x = I(list(
      42L,
      1:2,
      1:4,
      c(-5L, -2L, 0L, 2L, 7L, NA_integer_, 2L),
      100L * (1:100)
    ))
  )
)

test_that("quantile handles relative fuzz and negative h clamping", {
  # nppm * (1 + fuzz) rounds up past nppm so h = nppm - j < 0 and must clamp to 0
  expect_identical(quantile(as.integer64(1:50), probs=0.58, type=4L, names=FALSE), as.integer64(29L))
  expect_identical(quantile(as.integer64(1:45), probs=0.7, type=5L, names=FALSE), as.integer64(32L))
  # Relative fuzz for discontinuous types 1..3 (matching R >= 4.5 stats::quantile)
  expect_identical(quantile(as.integer64(10L * (1:90)), probs=0.7, type=1L, names=FALSE), as.integer64(630L))
  expect_identical(quantile(as.integer64(10L * (1:90)), probs=0.7, type=2L, names=FALSE), as.integer64(635L))
  expect_identical(quantile(as.integer64(1:45), probs=0.7, type=3L, names=FALSE), as.integer64(32L))
  # Exact hit at lo with h == 0 is not poisoned by NA at hi
  expect_identical(sortqtl(as.integer64(c(1L, NA)), 0L, 0.5, type=4L), as.integer64(1L))
})

with_parameters_test_that(
  "quantile handles 64-bit wide spans without overflow and NA upper endpoints for type={type}",
  {
    lim = lim.integer64()
    q = quantile(lim, probs=c(0.0, 0.25, 0.5, 0.75, 1.0), names=FALSE, type=type)
    expect_false(anyNA(q))
    expect_identical(q[1L], lim[1L])
    expect_identical(q[5L], lim[2L])
    if (type %in% c(2L, 5L, 6L, 7L, 8L, 9L)) {
      expect_identical(q[3L], as.integer64(0L))
    } else {
      expect_identical(q[3L], lim[1L])
    }
    expect_identical(sortqtl(as.integer64(c(1L, NA)), 0L, 0.0, type=type), as.integer64(1L))
  },
  type = 1:9
)

with_parameters_test_that(
  "quantile, qtile, sortqtl, and orderqtl strip names and dim and preserve S3 subclasses across type={type}",
  {
    if (type == 0L) {
      q_expected = as.integer64(1:5)
    } else {
      q_expected = as.integer64(round(stats::quantile(1:5, names=FALSE, type=type)))
    }
    x_named = setNames(as.integer64(1:5), letters[1:5])
    expect_identical(quantile(x_named, names=FALSE, type=type), q_expected)
    expect_identical(qtile(x_named, names=FALSE, type=type), q_expected)
    expect_identical(sortqtl(x_named, 0L, seq(0.0, 1.0, 0.25), type=type), q_expected)
    expect_identical(orderqtl(x_named, 1:5, 0L, seq(0.0, 1.0, 0.25), type=type), q_expected)

    x1d = array64(1:5, dim=5L)
    expect_identical(quantile(x1d, names=FALSE, type=type), q_expected)
    expect_identical(
      quantile(x1d, type=type),
      setNames(q_expected, c("0%", "25%", "50%", "75%", "100%"))
    )

    x_s3 = as.integer64(1:5)
    class(x_s3) = c("my64", "integer64")
    q_s3 = q_expected
    class(q_s3) = c("my64", "integer64")
    expect_identical(quantile(x_s3, names=FALSE, type=type), q_s3)
    expect_identical(qtile(x_s3, names=FALSE, type=type), q_s3)
    expect_identical(sortqtl(x_s3, 0L, seq(0.0, 1.0, 0.25), type=type), q_s3)
    expect_identical(orderqtl(x_s3, 1:5, 0L, seq(0.0, 1.0, 0.25), type=type), q_s3)
    expect_identical(quantile(setNames(x_s3, letters[1:5]), names=FALSE, type=type), q_s3)
  },
  type = 0:9
)
