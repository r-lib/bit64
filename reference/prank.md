# (P)ercent (Rank)s

Function `prank.integer64` projects the values `[min..max]` via ranks
`[1..n]` to `[0..1]`.
[`qtile.integer64()`](https://bit64.r-lib.org/reference/qtile.md) is the
inverse function of 'prank.integer64' and projects `[0..1]` to
`[min..max]` (pass `type=0` for exact inversion when values span more
than `2^53`, since `prank` returns double-precision ranks).

## Usage

``` r
prank(x, ...)

# S3 method for class 'integer64'
prank(x, method = NULL, ...)
```

## Arguments

- x:

  a integer64 vector

- ...:

  ignored

- method:

  NULL for automatic method selection or a suitable low-level method,
  see details

## Value

`prank` returns a numeric vector of the same length as `x`.

## Details

Function `prank.integer64` is based on
[`rank.integer64()`](https://bit64.r-lib.org/reference/rank.integer64.md).

## See also

[`rank.integer64()`](https://bit64.r-lib.org/reference/rank.integer64.md)
for simple ranks and
[`qtile()`](https://bit64.r-lib.org/reference/qtile.md) for the inverse
function quantiles.

## Examples

``` r
x <- as.integer64(sample(c(rep(NA, 9), 1:9), 32, TRUE))
prank(x)
#>  [1] 0.1666667 0.1666667        NA        NA        NA        NA
#>  [7]        NA        NA        NA 0.7222222        NA 0.3333333
#> [13]        NA 0.5000000 0.9444444        NA        NA        NA
#> [19]        NA 0.0000000        NA 0.7222222 0.5000000        NA
#> [25]        NA        NA        NA        NA        NA        NA
#> [31] 0.9444444        NA

x <- x[!is.na(x)]
stopifnot(identical(x,  unname(qtile(x, probs=prank(x)))))
```
