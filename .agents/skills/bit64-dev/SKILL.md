---
name: bit64-dev
description: >-
  Guides development, debugging, testing, and code review in the r-lib/bit64 R
  package, covering integer64 memory layout, cache invalidation, ALTREP
  in-place sorting hazards, R 3.6.0 ancient-suite shims, ARM64 53-bit long
  double portability, and internal helper conventions. Use when editing R or C
  code, writing or running tests, diagnosing CI failures, or reviewing PRs in
  r-lib/bit64. Don't use for unrelated R packages or general CRAN packaging
  questions outside bit64.
---

# `bit64` Development Guide

## Core Representation & C Invariants (`src/integer64.h`)

- **Storage layout**: `integer64` vectors are `REALSXP` (`double`) atomic
  vectors whose 64-bit payloads hold signed `long long` (`int64_t`) values via
  `memcpy()` / pointer reinterpretation.
- **Sentinel & range**: `NA_INTEGER64` is `LLONG_MIN` (`-2^63`), leaving valid
  values in `[MIN_INTEGER64, MAX_INTEGER64] = [-2^63 + 1, 2^63 - 1]`. Always
  check `is_na64(x)` rather than `ISNA()` / `ISNAN()`, and check signed
  overflow with `add64_overflow()` (or unsigned `uint64_t` differences when
  computing `hi - lo` across the full signed 64-bit span).
- **No `long double` > 53-bit assumptions**: ARM64 macOS and Windows MSVC map
  `long double` to 64-bit IEEE `double` (53-bit significand). Never rely on
  80-bit extended precision in C for 64-bit integer exactness.

## Caching Semantics (`R/cache.R`)

- **Pointer-identity validation**: `attr(x, "cache")` is an environment storing
  `env$x <- x`. `cache(x)` and `getcache(x, ...)` verify identity with
  `bit::still.identical(x, env$x)` and emit `"removed outdated cache"` if `x`
  was copied or modified in place.
- **`cache$sort` preserves attributes**: `sortcache(x)` stores
  `ramsort(clone(x))` in `cache$sort`, retaining `names`, `dim`, and S3/S4
  subclasses from `x`. `sort.integer64(x, na.last = FALSE)` returns
  `cache_env$sort` directly without copying, so functions stripping attributes
  (e.g., `as.integer64()`) must not leak stale caches or attributes.

## In-Place Sorting & ALTREP Hazard (`R/sort64.R`)

- **Order indices are mutated in place**: All 10 `*order()` / `*sortorder()` S3
  methods (`ram*`, `shell*`, `merge*`, `quick*`, `radix*`) implement `{bit}`
  generics and mutate the integer index vector `i` in C (`src/sort64.c`,
  `src/sortuse64.c`).
- **Never initialize `i` with `seq_along(x)` or `1:n`**: Compact ALTREP
  sequences continue to serialize as `1:n` even after their expanded buffer is
  permuted in place. Inside `bit64`, always allocate an ordinary `INTSXP` with
  `init_order_index(x)` (backed by `C_r_init_order_index`); public entry points
  validate user-supplied indices with `validate_order_index()` /
  `warn_if_altrep_index()`.

## Subtle R & Platform Pitfalls

- **`[.integer64` inside `lapply()`**: `lapply(cols, `[`, idx)` silently fails
  to subset `integer64` elements because `[.integer64` inspects `sys.call()`
  via `position_args_with_int64_to_int_coercion()` (`R/integer64.R`). Always
  write `lapply(cols, function(col) col[idx])`.
- **`.Machine` precision limits**: Derive double precision bounds from
  `.Machine` (e.g., `.Machine$double.base^.Machine$double.digits`) in R code
  rather than hard-coding `2^53`. In tests that depend on double precision
  assumptions, guard with `skip_if()` against `.Machine`. In user-facing docs,
  keep prose readable (e.g., `` `2^53` (consult [`.Machine`] for exact machine
  values) ``).
- **`trunc(x) == x` over `x %% 1.0 == 0.0`**: On R 3.6.0 and ARM64 macOS
  (53-bit `long double`), `(2^53) %% 1.0` emits
  `"probable complete loss of accuracy in modulus"`. Use `trunc(x) == x` for
  integrality checks on large doubles.
- **R 3.6.0 compatibility (`Depends: R (>= 3.6.0)`)**:
  - Do not use R >= 4.0/4.1/4.4 syntax or helpers: no `\()`, `|>`,
    `deparse1()`, or `sort_by()`.
  - Always pass `stringsAsFactors = FALSE` to `data.frame()` when creating
    character columns (including in test `.cases` tables).

## Reusable Internal Helpers

- **Call-stack condition forwarding (`R/zzz.R`)**: Use
  `withCallingHandlers_and_choose_call()` / `choose_sys_call()` to attribute
  warnings and errors from internal helpers to the public caller rather than
  hand-rolling `sys.call(-1L)`.
- **Common type resolution & missingness (`R/zzz.R`)**: Check `target_class()`
  and `missing_or_dots()` before writing ad-hoc promotion or `missing()` logic.
- **Test helpers (`tests/testthat/helper.R`)**: Reuse `matrix64()`,
  `array64()`, `expect_int_32_64_equivalent()`, and `expect_same_error()` for
  base-R parity tests.

## Running Tests & Simulating `test-ancient`

### Standard Test Suite

`tests/testthat.R` attaches `patrick` before running `test_check()`. When
running `test_dir()` or `test_file()` directly, load `patrick` first:

```bash
Rscript -e 'pkgload::load_all(compile = TRUE); library(patrick); testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'
```

### Simulating the R 3.6.0 `test-ancient` CI Job

`.github/workflows/R-CMD-check.yaml` runs `test-ancient` on R 3.6.0 without
`testthat`, `patrick`, or `withr` installed, using the minimal shim in
`.devcontainer/r-360/.Rprofile` after stripping `(patrick|withr)::` with `sed`.

- **Shim completeness**: If you add a newer `testthat` expectation or argument
  (e.g., `expect_all_true()` or `expect_s3_class(..., exact = TRUE)`), check
  `.devcontainer/r-360/.Rprofile` and update the shim if missing.
- **Accurate local simulation**: Pass `attach_testthat = FALSE` to
  `pkgload::load_all()` before sourcing `.devcontainer/r-360/.Rprofile`,
  otherwise real `testthat` shadows the shim:

```bash
Rscript -e '
pkgload::load_all(quiet = TRUE, attach_testthat = FALSE)
source(".devcontainer/r-360/.Rprofile")
getRversion <- function() numeric_version("3.6.0")
source("tests/testthat/helper.R")
for (f in Sys.glob("tests/testthat/test-*.R")) {
  tmp <- tempfile(fileext = ".R")
  writeLines(gsub("(patrick|withr)::", "", readLines(f)), tmp)
  source(tmp, local = new.env(parent = globalenv()))
}
'
```
