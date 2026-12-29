#' A S3 class for vectors of 64bit integers
#'
#' @description
#' Package 'bit64' provides fast serializable S3 atomic 64bit (signed) integers
#' that can be used in vectors, matrices, arrays and data.frames. Methods are
#' available for coercion from and to logicals, integers, doubles, characters,
#' factors, dates/times, complex numbers, and raw vectors as well as many
#' elementwise, summary, and algorithmic functions.
#'
#' For a full overview of design considerations, mixed-type arithmetic and
#' coercion rules, implemented methods, caching, and known limitations, see the
#' package introduction article at
#' <https://bit64.r-lib.org/articles/bit64.html>.
#'
#' @note `integer64` vectors are useful for handling database keys and exact
#'   counting in +-2^63. Do not use them as a replacement for 32-bit integers:
#'   `integer64` is not supported for subscripting by R-core, and it has
#'   different semantics when combined with `double` (e.g.,
#'   `as.integer64(1) + 0.5` returns `as.integer64(1)`, not `1.5`).
#'
#' @seealso [integer()] in base R, [as.integer64()], [lim.integer64()],
#'   [bit64S3], [cache()]
#' @examples
#' x <- integer64(8L)
#' x
#' is.atomic(x)
#' is.integer64(x)
#' is.numeric(x)
#' is.double(x)
#'
#' x[] <- 1:2
#' x[1:6]
#' length(x) <- 10L
#' x
#'
#' y <- matrix(as.integer64(1:6), nrow = 2L, ncol = 3L)
#' y
#'
#' d <- data.frame(x = as.integer64(1:4), y = seq(0.5, 2.0, by = 0.5))
#' str(d)
#' @aliases bit64 is.integer.integer64 is.vector.integer64
#' @keywords package classes manip
#' @useDynLib bit64, .registration = TRUE, .fixes = "C_"
"_PACKAGE"

## usethis namespace: start
#' @importFrom bit clone is.sorted keyorder keysort keysortorder mergeorder
#' @importFrom bit mergesort mergesortorder na.count nties nunique nvalid quickorder
#' @importFrom bit quicksort quicksortorder radixorder radixsort radixsortorder ramorder
#' @importFrom bit ramsort ramsortorder repeat.time setattr shellorder shellsort
#' @importFrom bit shellsortorder still.identical
#' @importFrom graphics barplot par title
#' @importFrom methods as is
#' @importFrom stats cor median quantile
#' @importFrom utils head packageDescription strOptions tail getS3method
#' @export : %in% is.double match order print.cache rank
## usethis namespace: end
NULL
