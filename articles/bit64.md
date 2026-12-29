# Introduction to bit64

Package **bit64** provides fast, serializable S3 atomic 64-bit signed
integers (`integer64`) that can be used in vectors, matrices, arrays,
and data frames. Methods are available for coercion from and to
logicals, integers, doubles, characters, factors, dates/times, complex
numbers, and raw vectors, as well as many elementwise, summary, and
algorithmic operations.

> **Note:** `integer64` vectors are useful for handling database keys
> and exact counting in $`\pm 2^{63}`$. Do not use them as a replacement
> for 32-bit integers: `integer64` is not supported for subscripting by
> R-core, and it behaves differently when combined with `double`
> (e.g. `integer64 + double` returns `integer64`, not `double`).

## Getting started

``` r

library(bit64)
#> *************************************************
#> R-core is collecting use cases for 64-bit integers as they explore native support for these vectors.
#> 
#> See https://stat.ethz.ch/pipermail/r-devel/2026-July/084631.html and reach out to Luke Tierney (luke-tierney@uiowa.edu).
#> *************************************************
#> 
#> Attaching package: 'bit64'
#> The following object is masked from 'package:stats':
#> 
#>     complete.cases
#> The following object is masked from 'package:utils':
#> 
#>     hashtab
#> The following objects are masked from 'package:base':
#> 
#>     :, %in%, array, as.factor, as.ordered, bitwAnd, bitwNot,
#>     bitwOr, bitwShiftL, bitwShiftR, bitwXor, colSums, factor,
#>     intersect, is.double, is.element, match, matrix, order,
#>     rank, rowSums, setdiff, setequal, table, union

x <- integer64(8L)
x
#> integer64
#> [1] 0 0 0 0 0 0 0 0
is.atomic(x)
#> [1] TRUE
is.integer64(x)
#> [1] TRUE
is.numeric(x)
#> [1] TRUE
is.integer(x)
#> [1] FALSE
is.double(x)
#> [1] FALSE

x[] <- 1:2
x[1:6]
#> integer64
#> [1] 1 2 1 2 1 2
length(x) <- 13L
x
#> integer64
#>  [1] 1 2 1 2 1 2 1 2 0 0 0 0 0
rep(x, 2L)
#> integer64
#>  [1] 1 2 1 2 1 2 1 2 0 0 0 0 0 1 2 1 2 1 2 1 2 0 0 0 0 0
seq(as.integer64(1L), 10L)
#> integer64
#>  [1] 1  2  3  4  5  6  7  8  9  10
seq(to = as.integer64(10L), from = 2L)
#> integer64
#> [1] 2  3  4  5  6  7  8  9  10
```

[`c.integer64()`](https://bit64.r-lib.org/reference/c.integer64.md)
dispatches when the first argument is `integer64`, coercing numeric
arguments to `integer64`:

``` r

x <- c(x, seq_along(x))
names(x) <- letters[seq_along(x)]
x
#> integer64
#>  a  b  c  d  e  f  g  h  i  j  k  l  m  n  o  p  q  r  s  t  u  v  w 
#>  1  2  1  2  1  2  1  2  0  0  0  0  0  1  2  3  4  5  6  7  8  9 10 
#>  x  y  z 
#> 11 12 13
```

Using `integer64` in matrices and data frames:

``` r

y <- matrix(as.integer64(1:12), nrow = 3L, ncol = 4L, dimnames = list(letters[1:3], LETTERS[1:4]))
y["a", ] <- 1:2
y
#> integer64
#>   A B C D 
#> a 1 2 1 2 
#> b 2 5 8 11
#> c 3 6 9 12
y[1:2, -4L]
#> integer64
#>      [,1] [,2] [,3]
#> [1,] 1    2    1   
#> [2,] 2    5    8

cbind(E = 1:3, F = c(10.0, 20.0, 30.0), G = c("-1", "0", "1"), y)
#>   E   F    G    A   B   C   D   
#> a "1" "10" "-1" "1" "2" "1" "2" 
#> b "2" "20" "0"  "2" "5" "8" "11"
#> c "3" "30" "1"  "3" "6" "9" "12"

d <- data.frame(x = as.integer64(1:5), y = seq(0.5, 2.5, by = 0.5))
d
#>   x   y
#> 1 1 0.5
#> 2 2 1.0
#> 3 3 1.5
#> 4 4 2.0
#> 5 5 2.5
str(d)
#> 'data.frame':    5 obs. of  2 variables:
#>  $ x:integer64  1 2 3 4 5 
#>  $ y: num  0.5 1 1.5 2 2.5
```

Reading, writing, and serializing `integer64` objects:

``` r

fi64 <- tempfile()
write.csv(d, file = fi64, row.names = FALSE)
e <- read.csv(fi64, colClasses = c("integer64", NA))
identical.integer64(d$x, e$x)
#> [1] TRUE

dput(d, fi64)
identical.integer64(d$x, dget(fi64)$x)
#> [1] TRUE

save(d, file = fi64)
rm(d)
load(file = fi64)
unlink(fi64)
str(d)
#> 'data.frame':    5 obs. of  2 variables:
#>  $ x:integer64  1 2 3 4 5 
#>  $ y: num  0.5 1 1.5 2 2.5
```

## Design considerations

64-bit integers are mainly used for large data where 32-bit addresses or
keys are too small, so memory footprint and speed matter. In the S
language (designed in 1975), atomic objects were defined as vectors for
simplicity, implicit parallelization, and cache locality.
Column-oriented databases such as MonetDB, Sybase IQ, Vertica, Exasol,
and Ingres Vectorwise follow the same model. Like Base R’s atomic types,
**bit64** represents `integer64` as a contiguous atomic vector in memory
using S3 rather than S4.

To keep `integer64` vectors serializable with Base R’s
[`serialize()`](https://rdrr.io/r/base/serialize.html),
[`save()`](https://rdrr.io/r/base/save.html), and
[`load()`](https://rdrr.io/r/base/load.html), **bit64** stores the
64-bit integer bits inside R’s only 64-bit atomic vector type: `double`
(`REALSXP`), with S3 class `"integer64"`. Building on atomic doubles
lets `integer64` inherit
[`is.atomic()`](https://rdrr.io/r/base/is.recursive.html),
[`length()`](https://rdrr.io/r/base/length.html),
[`names()`](https://rdrr.io/r/base/names.html),
[`dim()`](https://rdrr.io/r/base/dim.html), and
[`dimnames()`](https://rdrr.io/r/base/dimnames.html).

R-level functions in **bit64** do not modify their arguments in place.
Internally, C functions write into pre-allocated output vectors to avoid
extra allocations and copies, and
[`bit::setattr()`](https://rdrr.io/pkg/bit/man/getsetattr.html) is only
used for cache management and a few internal helpers.

## Arithmetic precision and coercion

Unlike 32-bit `integer`, which is a subset of IEEE-754 `double`, neither
`integer64` nor `double` is a subset of the other:

- Converting `integer64` to `double` loses integer precision beyond
  $`2^{53}`$ (cannot distinguish $`x`$ from $`x + 1`$).
- Converting `double` to `integer64` truncates fractional parts and
  overflows beyond $`\pm(2^{63} - 1)`$.

Since the main point of `integer64` is exact 64-bit integer arithmetic,
**bit64** generally returns `integer64` when combining `integer64` with
`double`, `integer`, or `logical` (for example, `as.integer64(1L) + 0.5`
returns `as.integer64(1L)`, not `1.5`).

- `+`, `-`, `%/%`, and `%%` coerce `integer`, `double`, and `logical`
  operands to `integer64` and return `integer64`; with other classes
  (such as `complex`), the `integer64` operand is coerced to `double`
  and dispatched to the other class’s method.
- `*` and `^` coerce their first argument to `integer64`, compute using
  `long double` when the second argument is `double` (and `integer64`
  otherwise), and return `integer64` (under
  `options(integer64_semantics = "new")`, `double * integer64` also uses
  `long double`).
- `/` computes in `long double` precision and returns `double` (under
  default semantics, `double / integer64` coerces its first argument to
  `integer64` first; under `options(integer64_semantics = "new")`, it
  preserves the `double` numerator).
- `%*%` computes in `long double` precision when either operand is
  `double` (and in `integer64` otherwise) and returns `integer64`; with
  other classes such as `complex`, `integer64` is coerced to `double`.
- [`sqrt()`](https://rdrr.io/r/base/MathFun.html),
  [`log()`](https://rdrr.io/r/base/Log.html),
  [`log2()`](https://rdrr.io/r/base/Log.html), and
  [`log10()`](https://rdrr.io/r/base/Log.html) return `double`.

The table below summarizes mixed-type coercion under default semantics:

| argument1 |  op   | argument2 |  coerced1   |  op   |  coerced2   |  result   |
|:---------:|:-----:|:---------:|:-----------:|:-----:|:-----------:|:---------:|
| integer64 |  `+`  |  double   |  integer64  |  `+`  |  integer64  | integer64 |
|  double   |  `+`  | integer64 |  integer64  |  `+`  |  integer64  | integer64 |
| integer64 |  `+`  |  complex  |   double    |  `+`  |   complex   |  complex  |
|  complex  |  `+`  | integer64 |   complex   |  `+`  |   double    |  complex  |
| integer64 |  `-`  |  double   |  integer64  |  `-`  |  integer64  | integer64 |
|  double   |  `-`  | integer64 |  integer64  |  `-`  |  integer64  | integer64 |
| integer64 |  `-`  |  complex  |   double    |  `-`  |   complex   |  complex  |
|  complex  |  `-`  | integer64 |   complex   |  `-`  |   double    |  complex  |
| integer64 | `%/%` |  double   |  integer64  | `%/%` |  integer64  | integer64 |
|  double   | `%/%` | integer64 |  integer64  | `%/%` |  integer64  | integer64 |
| integer64 | `%/%` |  complex  |   double    | `%/%` |   complex   |   error   |
|  complex  | `%/%` | integer64 |   complex   | `%/%` |   double    |   error   |
| integer64 | `%%`  |  double   |  integer64  | `%%`  |  integer64  | integer64 |
|  double   | `%%`  | integer64 |  integer64  | `%%`  |  integer64  | integer64 |
| integer64 | `%%`  |  complex  |   double    | `%%`  |   complex   |   error   |
|  complex  | `%%`  | integer64 |   complex   | `%%`  |   double    |   error   |
| integer64 |  `*`  |  double   |  integer64  |  `*`  | long double | integer64 |
|  double   |  `*`  | integer64 |  integer64  |  `*`  |  integer64  | integer64 |
| integer64 |  `*`  |  complex  |   double    |  `*`  |   complex   |  complex  |
|  complex  |  `*`  | integer64 |   complex   |  `*`  |   double    |  complex  |
| integer64 |  `/`  |  double   |  integer64  |  `/`  | long double |  double   |
|  double   |  `/`  | integer64 |  integer64  |  `/`  |  integer64  |  double   |
| integer64 |  `/`  |  complex  |   double    |  `/`  |   complex   |  complex  |
|  complex  |  `/`  | integer64 |   complex   |  `/`  |   double    |  complex  |
| integer64 |  `^`  |  double   |  integer64  |  `^`  | long double | integer64 |
|  double   |  `^`  | integer64 |  integer64  |  `^`  |  integer64  | integer64 |
| integer64 |  `^`  |  complex  |   double    |  `^`  |   complex   |  complex  |
|  complex  |  `^`  | integer64 |   complex   |  `^`  |   double    |  complex  |
| integer64 | `%*%` |  double   |  integer64  | `%*%` | long double | integer64 |
|  double   | `%*%` | integer64 | long double | `%*%` |  integer64  | integer64 |
| integer64 | `%*%` |  complex  |   double    | `%*%` |   complex   |  complex  |
|  complex  | `%*%` | integer64 |   complex   | `%*%` |   double    |  complex  |

## Creating and testing `integer64` vectors

`integer64(length)` allocates an atomic `double` vector of zeros with
class `"integer64"`, tested with
[`is.integer64()`](https://bit64.r-lib.org/reference/bit64-package.md).

- [`is.double()`](https://bit64.r-lib.org/reference/bit64S3.md) is
  patched as an S3 generic in **bit64** and returns `FALSE` for
  `integer64`, though code should still check
  [`is.integer64()`](https://bit64.r-lib.org/reference/bit64-package.md)
  before [`is.double()`](https://bit64.r-lib.org/reference/bit64S3.md)
  if **bit64** may not be attached.
- [`storage.mode()`](https://rdrr.io/r/base/mode.html) and
  [`typeof()`](https://rdrr.io/r/base/typeof.html) are not patched and
  continue returning `"double"`. Like 32-bit `integer`,
  [`mode()`](https://rdrr.io/r/base/mode.html) returns `"numeric"`.
- [`lim.integer64()`](https://bit64.r-lib.org/reference/sum.integer64.md)
  returns the representable range
  `c(-9223372036854775807, 9223372036854775807)`, whereas
  `range(integer64())` warns and returns the reversed bounds
  `c(9223372036854775807, -9223372036854775807)` (analogous to
  `c(Inf, -Inf)` for `double`).

## Index of implemented methods

### Creating, testing, and printing

| bit64 function / method | Base R counterpart | Notes |
|---:|:---|:---|
| `NA_integer64_` | `NA_integer_` | Missing-value sentinel (`-2^63`) |
| [`integer64()`](https://bit64.r-lib.org/reference/bit64-package.md) | [`integer()`](https://rdrr.io/r/base/integer.html) | Create zero-initialized vector |
| [`lim.integer64()`](https://bit64.r-lib.org/reference/sum.integer64.md) | `.Machine$integer.max` | Representable min/max bounds |
| [`runif64()`](https://bit64.r-lib.org/reference/runif64.md) | [`runif()`](https://rdrr.io/r/stats/Uniform.html) / [`sample()`](https://rdrr.io/r/base/sample.html) | Draw random `integer64` values |
| [`rep()`](https://rdrr.io/r/base/rep.html) | [`rep()`](https://rdrr.io/r/base/rep.html) | Replicate elements |
| [`seq()`](https://rdrr.io/r/base/seq.html), `:` | [`seq()`](https://rdrr.io/r/base/seq.html), `:` | Regular sequences |
| [`is.integer64()`](https://bit64.r-lib.org/reference/bit64-package.md) | [`is.integer()`](https://rdrr.io/r/base/integer.html) | Type predicate |
| [`is.double()`](https://bit64.r-lib.org/reference/bit64S3.md) | [`is.double()`](https://bit64.r-lib.org/reference/bit64S3.md) | Returns `FALSE` for `integer64` |
| [`identical.integer64()`](https://bit64.r-lib.org/reference/identical.integer64.md) | [`identical()`](https://rdrr.io/r/base/identical.html) | Bit-exact comparison |
| `length<-` | `length<-` | Preserves `"integer64"` class and zero-fills |
| [`print()`](https://rdrr.io/r/base/print.html), [`format()`](https://rdrr.io/r/base/format.html), [`str()`](https://rdrr.io/r/utils/str.html) | [`print()`](https://rdrr.io/r/base/print.html), [`format()`](https://rdrr.io/r/base/format.html), [`str()`](https://rdrr.io/r/utils/str.html) | Print and format values |

### Coercion

- **To `integer64`:**
  [`as.integer64()`](https://bit64.r-lib.org/reference/as.integer64.character.md)
  methods for `character` (including `"0x"` / `"0X"`-prefixed
  hexadecimal), `double`, `integer`, `logical`, `factor`, `bitstring`,
  `Date`, `POSIXct`, `POSIXlt`, `difftime`, `complex`, `raw`,
  `integer64`, and `NULL`.
- **From `integer64`:**
  [`as.character()`](https://rdrr.io/r/base/character.html),
  [`as.double()`](https://rdrr.io/r/base/double.html),
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html),
  [`as.integer()`](https://rdrr.io/r/base/integer.html),
  [`as.logical()`](https://rdrr.io/r/base/logical.html),
  [`as.list()`](https://rdrr.io/r/base/list.html),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
  [`as.matrix()`](https://rdrr.io/r/base/matrix.html),
  [`as.bitstring()`](https://bit64.r-lib.org/reference/as.character.integer64.md),
  [`as.factor()`](https://bit64.r-lib.org/reference/as.character.integer64.md),
  [`as.ordered()`](https://bit64.r-lib.org/reference/as.character.integer64.md),
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html),
  [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html),
  [`as.POSIXlt()`](https://rdrr.io/r/base/as.POSIXlt.html),
  [`as.complex()`](https://rdrr.io/r/base/complex.html), and
  [`as.raw()`](https://rdrr.io/r/base/raw.html).

### Data structures, subscripting, and operators

- **Data structures:** [`c()`](https://rdrr.io/r/base/c.html),
  [`cbind()`](https://rdrr.io/r/base/cbind.html),
  [`rbind()`](https://rdrr.io/r/base/cbind.html),
  [`matrix()`](https://bit64.r-lib.org/reference/matrix64.md),
  [`array()`](https://bit64.r-lib.org/reference/matrix64.md),
  [`aperm()`](https://rdrr.io/r/base/aperm.html),
  [`colSums()`](https://bit64.r-lib.org/reference/matrix64.md),
  [`rowSums()`](https://bit64.r-lib.org/reference/matrix64.md),
  [`rowsum()`](https://rdrr.io/r/base/rowsum.html),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).
- **Subscripting:** `[`, `[<-`, `[[`, `[[<-`.
- **Arithmetic & matrix:** `+`, `-`, `*`, `/`, `^`, `%/%`, `%%`, `%*%`.
- **Comparison & logic:** `==`, `!=`, `<`, `<=`, `>`, `>=`, `!`, `&`,
  `|`.
- **Bitwise:**
  [`bitwNot()`](https://bit64.r-lib.org/reference/bitwise.md),
  [`bitwAnd()`](https://bit64.r-lib.org/reference/bitwise.md),
  [`bitwOr()`](https://bit64.r-lib.org/reference/bitwise.md),
  [`bitwXor()`](https://bit64.r-lib.org/reference/bitwise.md),
  [`bitwShiftL()`](https://bit64.r-lib.org/reference/bitwise.md),
  [`bitwShiftR()`](https://bit64.r-lib.org/reference/bitwise.md).
- **Set operations:**
  [`union()`](https://bit64.r-lib.org/reference/sets.md),
  [`intersect()`](https://bit64.r-lib.org/reference/sets.md),
  [`setdiff()`](https://bit64.r-lib.org/reference/sets.md),
  [`setequal()`](https://bit64.r-lib.org/reference/sets.md),
  [`is.element()`](https://bit64.r-lib.org/reference/sets.md).
- **Math, missingness, & cumulative:**
  [`is.na()`](https://rdrr.io/r/base/NA.html),
  [`anyNA()`](https://rdrr.io/r/base/NA.html),
  [`complete.cases()`](https://bit64.r-lib.org/reference/complete.cases.md),
  [`is.finite()`](https://rdrr.io/r/base/is.finite.html),
  [`is.infinite()`](https://rdrr.io/r/base/is.finite.html),
  [`is.nan()`](https://rdrr.io/r/base/is.finite.html),
  [`abs()`](https://rdrr.io/r/base/MathFun.html),
  [`sign()`](https://rdrr.io/r/base/sign.html),
  [`log()`](https://rdrr.io/r/base/Log.html),
  [`log10()`](https://rdrr.io/r/base/Log.html),
  [`log2()`](https://rdrr.io/r/base/Log.html),
  [`sqrt()`](https://rdrr.io/r/base/MathFun.html),
  [`ceiling()`](https://rdrr.io/r/base/Round.html),
  [`floor()`](https://rdrr.io/r/base/Round.html),
  [`trunc()`](https://rdrr.io/r/base/Round.html),
  [`round()`](https://rdrr.io/r/base/Round.html),
  [`signif()`](https://rdrr.io/r/base/Round.html),
  [`cummin()`](https://rdrr.io/r/base/cumsum.html),
  [`cummax()`](https://rdrr.io/r/base/cumsum.html),
  [`cumsum()`](https://rdrr.io/r/base/cumsum.html),
  [`cumprod()`](https://rdrr.io/r/base/cumsum.html),
  [`diff()`](https://rdrr.io/r/base/diff.html).
- **Summary:** [`range()`](https://rdrr.io/r/base/range.html),
  [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html),
  [`sum()`](https://rdrr.io/r/base/sum.html),
  [`mean()`](https://rdrr.io/r/base/mean.html),
  [`prod()`](https://rdrr.io/r/base/prod.html),
  [`all()`](https://rdrr.io/r/base/all.html),
  [`any()`](https://rdrr.io/r/base/any.html),
  [`scale()`](https://rdrr.io/r/base/scale.html).

### Fast algorithmic functions and caching

Many univariate operations use heuristic optimizers with hashing (`h`),
sorting (`s`), ordering (`o`), or sort-ordering (`so`), and optionally
reuse attached caches
([`hashcache()`](https://bit64.r-lib.org/reference/hashcache.md),
[`sortcache()`](https://bit64.r-lib.org/reference/hashcache.md),
[`ordercache()`](https://bit64.r-lib.org/reference/hashcache.md),
[`sortordercache()`](https://bit64.r-lib.org/reference/hashcache.md)):

| Function | Description | Caching |
|---:|:---|:---|
| [`match()`](https://bit64.r-lib.org/reference/bit64S3.md), `%in%` | Position / membership of `x` in `table` | `h` / `o` / `so` |
| [`duplicated()`](https://rdrr.io/r/base/duplicated.html) | Duplicate indicator | `h` / `o` / `so` |
| [`unique()`](https://rdrr.io/r/base/unique.html) | Unique values | `h` / `s` / `o` / `so` |
| [`unipos()`](https://bit64.r-lib.org/reference/unipos.md) | Positions of unique values | `h` / `s` / `o` / `so` |
| [`tiepos()`](https://bit64.r-lib.org/reference/tiepos.md) | Positions of tied values | `o` / `so` |
| [`keypos()`](https://bit64.r-lib.org/reference/keypos.md) | Positions of foreign keys in a sorted table | `o` / `so` |
| [`table()`](https://bit64.r-lib.org/reference/table.md) | Unique values and frequencies | `h` / `s` / `o` / `so` |
| [`sort()`](https://rdrr.io/r/base/sort.html) | Sorted vector | `s` / `o` / `so` |
| [`order()`](https://bit64.r-lib.org/reference/bit64S3.md) | Ordering permutation | `o` / `so` |
| [`rank()`](https://bit64.r-lib.org/reference/bit64S3.md) | Average ranks of non-NAs | `s` / `o` / `so` |
| [`quantile()`](https://rdrr.io/r/stats/quantile.html), [`median()`](https://rdrr.io/r/stats/median.html) | Sample quantiles and median | `s` / `o` / `so` |
| [`summary()`](https://rdrr.io/r/base/summary.html) | Summary statistics | `s` / `o` / `so` |
| [`all.equal()`](https://rdrr.io/r/base/all.equal.html) | Near-equality test | `s` / `o` / `so` |

## Known limitations

### Inherited from external-package implementation

- **Literals:** R has no native `123LL` literal syntax, so values
  outside 32-bit integer or 53-bit exact double range must be
  constructed from strings, e.g. `as.integer64("9223372036854775807")`.
- **Subscripting with `integer64`:** R-core does not accept `integer64`
  vectors directly as index arguments to base `[` on other vector types.

### Inherited from Base R

- **[`identical()`](https://rdrr.io/r/base/identical.html):** Default
  [`base::identical()`](https://rdrr.io/r/base/identical.html) may not
  distinguish every raw 64-bit pattern stored inside doubles (e.g. `NaN`
  payloads). Use
  [`identical.integer64()`](https://bit64.r-lib.org/reference/identical.integer64.md)
  for bit-exact comparison.
- **[`c()`](https://rdrr.io/r/base/c.html) and
  [`unlist()`](https://rdrr.io/r/base/unlist.html):**
  [`c.integer64()`](https://bit64.r-lib.org/reference/c.integer64.md)
  only dispatches when the first argument is `integer64` (prepend
  [`integer64()`](https://bit64.r-lib.org/reference/bit64-package.md)
  when combining lists recursively,
  e.g. `c(integer64(), list(a, b), recursive = TRUE)`).
  [`unlist()`](https://rdrr.io/r/base/unlist.html) is not generic and
  strips the `"integer64"` class.
- **`for` loops:** Iterating directly with `for (v in x)` over an
  `integer64` vector strips its class (just as it does for `Date`
  vectors); iterate over indices with `for (i in seq_along(x))` instead.
- **[`is.vector()`](https://rdrr.io/r/base/vector.html):** Base R’s
  [`is.vector()`](https://rdrr.io/r/base/vector.html) is not S3-generic
  and does not dispatch to
  [`is.vector.integer64()`](https://bit64.r-lib.org/reference/bit64-package.md),
  so `is.vector(integer64(1L))` returns `FALSE` because `"integer64"`
  carries a `class` attribute.
- **[`vector()`](https://rdrr.io/r/base/vector.html),
  [`as.vector()`](https://rdrr.io/r/base/vector.html), `mode<-`,
  `storage.mode<-`:** Base R storage mode helpers do not recognize
  `"integer64"` as a native mode (and CRAN policy disallows
  [`as.vector()`](https://rdrr.io/r/base/vector.html) methods that
  return classed objects).

## History and performance

**bit64** was developed in two early stages:

- **Version 0.8:** Stored 64-bit integers in contiguous atomic `double`
  vectors with S3 class `"integer64"` instead of S4 objects, cutting
  memory use and speeding up creation, coercion, arithmetic, and
  serialization.
- **Version 0.9:** Added single-threaded C hashing and sorting methods
  ([`match()`](https://bit64.r-lib.org/reference/bit64S3.md), `%in%`,
  [`duplicated()`](https://rdrr.io/r/base/duplicated.html),
  [`unique()`](https://rdrr.io/r/base/unique.html),
  [`table()`](https://bit64.r-lib.org/reference/table.md),
  [`sort()`](https://rdrr.io/r/base/sort.html),
  [`order()`](https://bit64.r-lib.org/reference/bit64S3.md),
  [`rank()`](https://bit64.r-lib.org/reference/bit64S3.md),
  [`quantile()`](https://rdrr.io/r/stats/quantile.html),
  [`median()`](https://rdrr.io/r/stats/median.html),
  [`summary()`](https://rdrr.io/r/base/summary.html)) along with
  optional caches
  ([`hashcache()`](https://bit64.r-lib.org/reference/hashcache.md),
  [`sortcache()`](https://bit64.r-lib.org/reference/hashcache.md),
  [`ordercache()`](https://bit64.r-lib.org/reference/hashcache.md),
  [`sortordercache()`](https://bit64.r-lib.org/reference/hashcache.md)).
  See [`?benchmark64`](https://bit64.r-lib.org/reference/benchmark64.md)
  for benchmarking utilities.
