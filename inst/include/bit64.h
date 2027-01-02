/*
 * Copyright (c) 2026 Michael Chirico
 * SPDX-License-Identifier: GPL-2.0-only OR GPL-3.0-only
 *
 * Public C API for bit64::integer64 vectors.
 */

#ifndef BIT64_API_H_
#define BIT64_API_H_

#include <stdint.h>
#include <Rinternals.h>

/*
 * Mutable and read-only (_RO) int64_t* accessor macros for an `integer64` vector.
 *
 * Callers must ensure `x` is an `integer64` vector (not a plain double or other SEXP).
 */
#define INTEGER64(x) ((int64_t *) (void *) REAL(x))
#define INTEGER64_RO(x) ((const int64_t *) (const void *) REAL_RO(x))

/* Missing-value sentinel and tester for `integer64` elements. */
#ifndef NA_INTEGER64
#define NA_INTEGER64 INT64_MIN
#endif

#define ISNA_INTEGER64(x) ((x) == NA_INTEGER64)

#endif /* BIT64_API_H_ */
