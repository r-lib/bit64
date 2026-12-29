/*
 * Public C API for bit64::integer64 vectors.
 *
 * Downstream packages can add `LinkingTo: bit64` in DESCRIPTION and
 * `#include <bit64.h>` to access 64-bit integer vector data directly.
 */

#ifndef BIT64_API_H_
#define BIT64_API_H_

#include <stdint.h>
#include <Rinternals.h>

/*
 * Mutable and read-only int64_t* accessors for an `integer64` vector.
 *
 * `integer64` vectors use an atomic `REALSXP` backing store; callers must
 * ensure `x` is an `integer64` vector (not a plain double or other SEXP).
 * Prefer `INTEGER64_RO(x)` for read-only access (const-safe and ALTREP-aware).
 */
#define INTEGER64(x) ((int64_t *) (void *) REAL(x))
#define INTEGER64_RO(x) ((const int64_t *) (const void *) REAL_RO(x))

/* Missing-value sentinel (-2^63) and predicate for `integer64` elements. */
#ifndef NA_INTEGER64
#define NA_INTEGER64 INT64_MIN
#endif

#define ISNA_INTEGER64(x) ((x) == NA_INTEGER64)

#endif /* BIT64_API_H_ */
