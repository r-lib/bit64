# (Q)uan(Tile)s

Function
[`prank.integer64()`](https://bit64.r-lib.org/reference/prank.md)
projects the values `[min..max]` via ranks `[1..n]` to `[0..1]`.

## Usage

``` r
qtile(x, probs = seq(0, 1, 0.25), ...)

# S3 method for class 'integer64'
qtile(
  x,
  probs = seq(0, 1, 0.25),
  names = TRUE,
  method = NULL,
  type = 7L,
  digits = 7L,
  ...
)

# S3 method for class 'integer64'
quantile(
  x,
  probs = seq(0, 1, 0.25),
  na.rm = FALSE,
  names = TRUE,
  type = 7L,
  digits = 7L,
  ...
)

# S3 method for class 'integer64'
median(x, na.rm = FALSE, ...)

# S3 method for class 'integer64'
mean(x, na.rm = FALSE, ...)

# S3 method for class 'integer64'
summary(object, ...)
```

## Arguments

- x:

  a integer64 vector

- probs:

  numeric vector of probabilities with values in `[0, 1]` - possibly
  containing `NA`s

- ...:

  ignored

- names:

  logical; if `TRUE`, the result has a `names` attribute. Set to `FALSE`
  for speedup with many probs.

- method:

  NULL for automatic method selection or a suitable low-level method,
  see details

- type:

  An integer between `0` and `9` selecting the quantile algorithm: `1`
  through `9` match
  [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html) (default
  `7`, rounding non-integer interpolated results to even `integer64`),
  and `0` selects the legacy non-interpolating index rounding.

- digits:

  Used only when `names` is `TRUE`: the precision to use when formatting
  the percentages (matching
  [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html)).

- na.rm:

  logical; if `TRUE`, any `NA` and `NaN`'s are removed from `x` before
  the quantiles are computed.

- object:

  a integer64 vector

## Value

`prank` returns a numeric vector of the same length as `x`.

`qtile` returns an `integer64` vector of quantiles at the relative
positions specified by `probs`.

## Details

`qtile.integer64` is the inverse function of 'prank.integer64' and
projects `[0..1]` to `[min..max]` (pass `type=0` for exact inversion
when values span more than `2^53`, since `prank` returns
double-precision ranks).

Functions `quantile.integer64` and `median.integer64` are convenience
wrappers to `qtile`.

By default (`type=7`), `qtile`, `quantile.integer64`, and
`median.integer64` linearly interpolate between adjacent order
statistics like
[`stats::quantile()`](https://rdrr.io/r/stats/quantile.html)'s default
`type=7`, rounding non-integer results to the nearest `integer64` using
IEC 60559 round-to-even (matching
[`round()`](https://rdrr.io/r/base/Round.html)). All nine Hyndman & Fan
algorithms (`type=1` through `type=9`) from
[`stats::quantile()`](https://rdrr.io/r/stats/quantile.html) are
supported.

Pass `type=0` to `qtile()`, `quantile.integer64()`,
[`sortqtl()`](https://bit64.r-lib.org/reference/sortnut.md), or
[`orderqtl()`](https://bit64.r-lib.org/reference/sortnut.md) for the
legacy non-interpolating algorithm, which selects existing elements from
`x` at `round(1 + probs * (n - 1))`. `median.integer64()` and
`summary.integer64()` always use `type=7`.

Midpoint interpolation (including `median.integer64`) is exact across
the full 64-bit range. Other fractional weights scale the gap between
adjacent order statistics in double precision, admitting up to ~1 ULP of
double rounding error on the step (relative error at most `2^-52` on the
gap) when the scaled step exceeds `2^52` or adjacent order statistics
differ by more than `2^53` (consult
[`.Machine`](https://rdrr.io/r/base/zMachine.html) for exact machine
values).

This function automatically chooses from several low-level functions
considering the size of `x` and the availability of a cache.

Suitable methods are

- [`sortqtl`](https://bit64.r-lib.org/reference/sortnut.md) (fast
  sorting)

- [`orderqtl`](https://bit64.r-lib.org/reference/sortnut.md) (memory
  saving ordering).

## See also

[`rank.integer64()`](https://bit64.r-lib.org/reference/rank.integer64.md)
for simple ranks and
[`quantile()`](https://rdrr.io/r/stats/quantile.html) for quantiles.

## Examples

``` r
x <- as.integer64(sample(c(rep(NA, 9), 1:9), 32, TRUE))
qtile(x, probs=seq(0, 1, 0.25))
#> integer64
#>   0%  25%  50%  75% 100% 
#>    1    3    5    7    9 
quantile(x, probs=seq(0, 1, 0.25), na.rm=TRUE)
#> integer64
#>   0%  25%  50%  75% 100% 
#>    1    3    5    7    9 
median(x, na.rm=TRUE)
#> integer64
#> [1] 5
summary(x)
#> integer64
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
#>       1       3       5       4       7       9      17 

x <- x[!is.na(x)]
stopifnot(identical(x,  unname(qtile(x, probs=prank(x)))))
```
