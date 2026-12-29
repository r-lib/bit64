# integer64: random numbers

Create uniform random 64-bit integers within defined range

## Usage

``` r
runif64(
  n,
  min = lim.integer64()[1L],
  max = lim.integer64()[2L],
  replace = TRUE
)
```

## Arguments

- n:

  length of return vector

- min:

  lower inclusive bound for random numbers

- max:

  upper inclusive bound for random numbers

- replace:

  set to FALSE for sampleing from a finite pool, see
  [`sample()`](https://rdrr.io/r/base/sample.html)

## Value

a integer64 vector

## Details

For each random integer we call R's internal C interface `unif_rand()`
twice. Each call is mapped to 2^32 unsigned integers. The two 32-bit
patterns are concatenated to form the new integer64. This process is
repeated until the result is not a `NA_INTEGER64_`.

## See also

[`runif()`](https://rdrr.io/r/stats/Uniform.html),
[`hashfun()`](https://bit64.r-lib.org/reference/hashmap.md)

## Examples

``` r
  runif64(12)
#> integer64
#>  [1] 6930439848787987553  -1673121863762803103 3263725940340826914 
#>  [4] 8367112005646200355  1838632110028589330  2945057309375602097 
#>  [7] 5467128178642853956  19378352712332449    -2659185346807621507
#> [10] 4652159963111364143  -4676679218233715712 4559063252456312243 
  runif64(12, -16, 16)
#> integer64
#>  [1] 15  -8  1   4   11  4   5   -7  -10 12  -1  -2 
  runif64(12, 0, as.integer64(2^60)-1)  # not 2^60-1 !
#> integer64
#>  [1] 106191005670371899 858836329288204150 580368086132698466
#>  [4] 543626855687068221 288717163653421651 174689385151246674
#>  [7] 765633609879842297 443550861201457283 843857966536080427
#> [10] 324285970750145435 199726759825534579 938426316117265104
  var(runif(1e4))
#> [1] 0.08328713
  var(as.double(runif64(1e4, 0, 2^40))/2^40)  # ~ = 1/12 = .08333
#> [1] 0.0829407

  table(sample.int(16, replace=FALSE))
#> 
#>  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 
#>  1  1  1  1  1  1  1  1  1  1  1  1  1  1  1  1 
  table(runif64(16, 1, 16, replace=FALSE))
#> 
#>  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 
#>  1  1  1  1  1  1  1  1  1  1  1  1  1  1  1  1 
  table(sample.int(16, replace=TRUE))
#> 
#>  2  4  8  9 10 11 12 13 14 15 16 
#>  1  1  1  1  1  2  1  3  3  1  1 
  table(runif64(16, 1, 16, replace=TRUE))
#> 
#>  2  3  4  5  7 10 11 12 13 15 16 
#>  2  1  1  1  1  2  2  2  1  1  2 
```
