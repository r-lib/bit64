matrix64 = function(x, nrow=NROW(x), ncol=NCOL(x), byrow=FALSE, dimnames=if (is.matrix(x)) base::dimnames(x)) {
  matrix(as.integer64(x), nrow=nrow, ncol=ncol, byrow=byrow, dimnames=dimnames)
}

array64 = function(x, dim) {
  array(as.integer64(x), dim=dim)
}

# Derived integer / IEEE-754 double / integer64 boundary constants (parallel to .Machine)
.Machine64 = local({
  dbl_contiguous_max = .Machine$double.base^.Machine$double.digits
  dbl_ulp63 = .Machine$double.base^(63L - .Machine$double.digits)
  int64_lim = lim.integer64()
  list(
    # Largest representable 32-bit signed integer (typically 2^31 - 1 = 2147483647).
    int32_max = .Machine$integer.max,
    # Smallest representable 64-bit signed integer (typically -(2^63 - 1) = -9223372036854775807).
    int64_min = int64_lim[1L],
    # Largest representable 64-bit signed integer (typically 2^63 - 1 = 9223372036854775807).
    int64_max = int64_lim[2L],
    # Largest contiguous exact integer in double as double (typically 2^53 = 9007199254740992).
    dbl_contiguous_max = dbl_contiguous_max,
    # Largest contiguous exact integer in double as integer64 (typically 2^53 = 9007199254740992).
    int64_contiguous_max = as.integer64(dbl_contiguous_max),
    # Spacing (ULP) between consecutive doubles just below 2^63 (typically 2^10 = 1024).
    dbl_ulp63 = dbl_ulp63,
    # Half-ULP rounding threshold for doubles just below 2^63 (typically 2^9 = 512).
    dbl_half_ulp63 = dbl_ulp63 / 2.0,
    # Largest finite double strictly below 2^63 as double (typically 2^63 - 1024 = 9223372036854774784).
    dbl_max_in_int64 = 2.0^63.0 * (1.0 - .Machine$double.neg.eps),
    # Largest finite double strictly below 2^63 as integer64 (typically 2^63 - 1024 = 9223372036854774784).
    int64_max_in_dbl = int64_lim[2L] - as.integer64(dbl_ulp63 - 1.0)
  )
})

# Test that 'expr' gives the same result whether
#   the input is integer or integer64, in the sense
#   of equivalence after casting between the types.
# expr gets integer names converted to integer64,
#   retaining attributes (esp. for arrays), and
#   we test that the result of evaluating expr
#   is equivalent (after converting back to integer)
# Starting with integer and casting to integer64
#   guarantees representation, where casting integer64
#   to integer might have to stipulate inputs must be
#   representable as integer.
expect_int_32_64_equivalent = function(expr) {
  # Capture the unevaluated expression
  esub = substitute(expr)
  evar = all.vars(esub)

  # replace all integer values in expr with integer64 equivalents
  #   in a tailored environment
  parent_ = parent.frame()
  int64_env = new.env(parent = parent_)
  for (key in evar) {
    val = get(key, parent_)
    if (!is.integer(val)) next
    val64 = as.integer64(val)
    attributes(val64) = c(attributes(val), list(class="integer64"))
    assign(key, val64, envir=int64_env)
  }

  int_result = eval(esub, parent_)
  int64_result = eval(esub, int64_env)
  int64_result_as_int = methods::as(int64_result, typeof(int_result))
  # ignore class (which includes integer64)
  a64 = attributes(int64_result)
  for (a in setdiff(names(a64), "class"))
    attr(int64_result_as_int, a) = a64[[a]]

  expect_identical(int64_result_as_int, int_result)
}

expect_same_error = function(expr1, expr2) {
  err1 = tryCatch(expr1, error=identity)
  if (!inherits(err1, "error")) return(fail("'expr1' did not produce an error"))

  err2 = tryCatch(expr2, error=identity)
  if (!inherits(err2, "error")) return(fail("'expr2' did not produce an error"))

  msg1 = conditionMessage(err1)
  msg2 = conditionMessage(err2)

  if (msg1 == msg2) return(pass())
  fail(sprintf("Error messages differ.\n'expr1' failed as %s\n'expr2' failed as %s", msg1, msg2))
}
