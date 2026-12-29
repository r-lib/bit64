# Find Complete Cases

Return a logical vector indicating which cases are complete, i.e., have
no missing values, with support for
[`integer64`](https://bit64.r-lib.org/reference/bit64-package.md)
vectors, matrices, arrays, lists, and `data.frame` columns.

## Usage

``` r
complete.cases(...)
```

## Arguments

- ...:

  A sequence of vectors, matrices, lists, and data frames.

## Value

A logical vector specifying which observations/rows have no missing
values across the entire sequence.

## See also

[`stats::complete.cases()`](https://rdrr.io/r/stats/complete.cases.html)

## Examples

``` r
complete.cases(as.integer64(c(1, NA, 3)))
#> [1]  TRUE FALSE  TRUE
complete.cases(data.frame(a = as.integer64(c(1, NA, 3)), b = c(1, 2, NA)))
#> [1]  TRUE FALSE FALSE
```
