/*
# C-Code
# S3 atomic 64bit integers for R
# (c) 2011-2024 Jens Oehlschägel
# (c) 2025-2026 Michael Chirico
# Licence: GPL2
# Provided 'as is', use at your own risk
#*/

// this define before stdio.h removes the warnings
// warning: unknown conversion type character 'l' in format [-Wformat]
// warning: too many arguments for format [-Wformat-extra-args]
#define __USE_MINGW_ANSI_STDIO 1

#include <ctype.h>
#include <stdio.h>
#include <math.h> // floor, frexp, ldexp
#include <stdint.h>
#include <stdlib.h> // strtoll
#include <string.h> // memcpy
#include <errno.h> // ERANGE

#include <R.h>
#include <R_ext/Arith.h> // NA_LOGICAL
#include <R_ext/Error.h>
#include <R_ext/Random.h> // unif_rand
#include <Rinternals.h>

#include "integer64.h"

// Type pun to enable drawing 'long long' at random -- unif_rand() is only
//   suitable for drawing 32-bit values, so we take the approach of drawing
//   two such values and concatenating them. The way this works is that the
//   LongLongRepr is exactly 2^32*high + low.
typedef union {
  struct {
    unsigned int low;
    unsigned int high;
  } U32x2Repr;
  long long LongLongRepr;
} PunnedU32x2AndLongLong;

SEXP as_integer64_double(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(x_);
  long long * ret = (long long *) REAL(ret_);
  const double * x = REAL_RO(x_);
  double imin = (double) MIN_INTEGER64;
  double imax = (double) MAX_INTEGER64;
  Rboolean naflag = FALSE;
  for (i = 0; i < n; i++) {
    if (ISNAN(x[i]))
      ret[i] = NA_INTEGER64;
    else {
      if (x[i] <= imin || x[i] >= imax) {
        ret[i] = NA_INTEGER64;
        naflag = TRUE;
      } else
        ret[i] = (long long) x[i];
    }
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP as_integer64_integer(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(x_);
  long long * ret = (long long *) REAL(ret_);
  int * x = INTEGER(x_);
  for (i = 0; i < n; i++) {
    if (x[i]==NA_INTEGER)
      ret[i] = NA_INTEGER64;
    else
      ret[i] = (long long) x[i];
  }
  return ret_;
}

SEXP as_double_integer64(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(x_);
  const long long * x = (const long long *) REAL_RO(x_);
  double * ret = REAL(ret_);
  double imin = (double) MIN_INTEGER64;
  double imax = (double) MAX_INTEGER64;
  Rboolean naflag = FALSE;
  for (i = 0; i < n; i++) {
    if (is_na64(x[i]))
      ret[i] = NA_REAL;
    else {
      double d = (double) x[i];
      ret[i] = d;
      // Check against +/-2^63 before casting back so (long long) d avoids UB.
      if (!naflag && (d <= imin || d >= imax || (long long) d != x[i]))
        naflag = TRUE;
    }
  }
  if (naflag) warning(INTEGER64_TODOUBLE_WARNING);
  return ret_;
}

SEXP as_integer_integer64(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(x_);
  long long * x = (long long *) REAL(x_);
  int * ret = INTEGER(ret_);
  Rboolean naflag = FALSE;
  for (i = 0; i < n; i++) {
    if (is_na64(x[i]))
      ret[i] = NA_INTEGER;
    else{
      if (x[i]<MIN_INTEGER32 || x[i]>MAX_INTEGER32) {
        ret[i] = NA_INTEGER;
        naflag = TRUE;
      } else
        ret[i] = (int) x[i];
    }
  }
  if (naflag) warning(INTEGER32_OVERFLOW_WARNING);
  return ret_;
}

SEXP as_logical_integer64(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(x_);
  long long * x = (long long *) REAL(x_);
  int * ret = INTEGER(ret_);
  for (i = 0; i < n; i++) {
    if (is_na64(x[i]))
      ret[i] = NA_INTEGER;
    else{
      ret[i] = x[i]==0 ? 0: 1;
    }
  }
  return ret_;
}


SEXP as_character_integer64(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(ret_);
  long long * x = (long long *) REAL(x_);
  // max width 20 before null terminator: -9223372036854775808
  static char buff[21];
  for (i = 0; i < n; i++) {
    if (is_na64(x[i])) {
      SET_STRING_ELT(ret_, i, NA_STRING);
    } else{
      snprintf(buff, 21, "%lli", x[i]);
      SET_STRING_ELT(ret_, i, mkChar(buff));
    }
  }
  return ret_;
}

SEXP as_integer64_character(SEXP x_, SEXP ret_) {
  long long i, n = LENGTH(ret_);
  long long * ret = (long long *) REAL(ret_);
  const char * str;
  SEXP x_el;
  char * endpointer;
  Rboolean naflag = FALSE;
  int base;
  for (i = 0; i < n; i++) {
    x_el = STRING_ELT(x_, i);
    if (x_el == NA_STRING) {
      ret[i] = NA_INTEGER64;
    } else {
      base = 10; // default
      str = CHAR(x_el);
      const char *p = str;
      while (isspace((unsigned char)*p)) p++;
      if (*p == '+' || *p == '-') p++;
      if (p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) {
        base = 16;
      }
      endpointer = (char *)str; // thanks to Murray Stokely 28.1.2012
      errno = 0;
      ret[i] = strtoll(str, &endpointer, base);
      char *trailing_check = endpointer;
      while (isspace((unsigned char)*trailing_check)) {
        trailing_check++;
      }
      if (errno==ERANGE || *trailing_check) {
        ret[i] = NA_INTEGER64;
        naflag = TRUE;
      } else if (str==endpointer) {
        ret[i] = NA_INTEGER64; // "" -> NA without warning
      } else if(is_na64(ret[i])) { // i.e., received exact string value of NA_INTEGER64 sentinel
        naflag = TRUE;
      }
    }
  }
  if (naflag) warning(INTEGER64_NA_COERCION_WARNING);
  return ret_;
}

SEXP as_bitstring_integer64(SEXP x_, SEXP ret_) {
  int i, n = LENGTH(ret_);
  long long * x = (long long *) REAL(x_);
  unsigned long long mask;
  long long v;
  static char buff[64+1];
  char * str;
  for (i = 0; i < n; i++) {
    v = x[i];
    str = buff;
    mask = LEFTBIT_INTEGER64;
    while (mask) {
        if (v & mask)
              *str = '1';
          else
              *str = '0';
        str++;
        mask >>= 1;
    }
    *str = 0;
    SET_STRING_ELT(ret_, i, mkChar(buff));
    R_CheckUserInterrupt();
  }
  return ret_;
}

SEXP as_integer64_bitstring(SEXP x_, SEXP ret_) {
  Rboolean naflag = FALSE;
  int i, k, l, n = LENGTH(x_);
  long long * ret = (long long *) REAL(ret_);
  unsigned long long mask;
  long long v;
  const char * str;
  for (i = 0; i < n; i++) {
    str = CHAR(STRING_ELT(x_, i));
    l = strlen(str);
    // # nocov start: only reachable with invalid bitstring input
    if (l > 64) {
      ret[i] = NA_INTEGER64;
      naflag = TRUE;
      break;
    }
    // # nocov end
    mask = 1;
    v = 0;
    for (k=l-1; k>=0; k--) {
      if (str[k] != '0' &&  str[k] != ' ') {
        v |= mask;
      }
      mask <<= 1;
    }
    ret[i] = v;
    R_CheckUserInterrupt();
  }
  if (naflag) warning(BITSTRING_OVERFLOW_WARNING); // # nocov
  return ret_;
}



SEXP plus_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = plus64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP minus_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = minus64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP diff_integer64(SEXP x_, SEXP lag_, SEXP n_, SEXP ret_) {
  long long n = *((long long *) REAL(n_));
  long long * x = (long long *) REAL(x_);
  long long * lag = (long long *) REAL(lag_);
  long long * ret = (long long *) REAL(ret_);
  long long vlag = *lag;
  long long v;
  Rboolean naflag = FALSE;
  for(long long i = 0; i < n; i++) {
    v = x[i];
    ret[i] = minus64(x[i+vlag], v, &naflag);
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP intdiv_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = intdiv64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_DIVISION_BY_ZERO_WARNING);
  return ret_;
}

SEXP mod_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = mod64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_DIVISION_BY_ZERO_WARNING);
  return ret_;
}


SEXP times_integer64_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = prod64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP times_integer64_double(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  double * e2 = REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = prod64real(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP power_integer64_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    if (pow64_overflow(e1[i1], e2[i2], &ret[i])) {
      naflag = TRUE;
    }
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP power_integer64_double(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  double * e2 = REAL(e2_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = pow64real(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP divide_integer64_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = divide64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP divide_integer64_double(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  double * e2 = REAL(e2_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = divide64real(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}


/* Ofek Shilon */
SEXP divide_double_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e2 = (long long *) REAL(e2_);
  double * e1 = REAL(e1_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = dividereal64(e1[i1], e2[i2], &naflag);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP sign_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  for (long long i = 0; i < n; i++) {
    ret[i] = sign64(e1[i]);
  }
  return ret_;
}

SEXP abs_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  for (long long i = 0; i < n; i++) {
    ret[i] = abs64(e1[i]);
  }
  return ret_;
}

SEXP sqrt_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0; i < n; i++) {
    ret[i] = sqrt64(e1[i], &naflag);
  }
  if (naflag) warning(INTEGER64_NAN_CREATED_WARNING);
  return ret_;
}

// Natural logarithm: called when base is NULL (i.e. log(x)).
SEXP log_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0; i < n; i++) {
    ret[i] = log64(e1[i], &naflag);
  }
  if (naflag) warning(INTEGER64_NAN_CREATED_WARNING);
  return ret_;
}

// Vector base: called when length(base) > 1 (e.g. log(x, base=c(2, 10))).
// Recycles x and base; dispatches to log2_64/log10_64 if base element is 2 or 10.
SEXP logvect_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  double * e2 = REAL(e2_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    if (e2[i2] == 2.0) {
      ret[i] = log2_64(e1[i1], &naflag);
    } else if (e2[i2] == 10.0) {
      ret[i] = log10_64(e1[i1], &naflag);
    } else {
      ret[i] = logvect64(e1[i1], e2[i2], &naflag);
    }
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  if (naflag) warning(INTEGER64_NAN_CREATED_WARNING);
  return ret_;
}

// Scalar base: called when length(base) == 1 (e.g. log(x, base=2), log(x, base=10)).
// Dispatches to log2_64/log10_64 (matching base R's logbase), or precomputes logl(base) once.
SEXP logbase_integer64(SEXP e1_, SEXP base_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  double base = asReal(base_);
  double * ret = REAL(ret_);
  Rboolean naflag = base <= 0;
  if (base == 2.0) {
    for (long long i = 0; i < n; i++) {
      ret[i] = log2_64(e1[i], &naflag);
    }
  } else if (base == 10.0) {
    for (long long i = 0; i < n; i++) {
      ret[i] = log10_64(e1[i], &naflag);
    }
  } else {
    long double logbase = (long double) logl((long double)base);
    for (long long i = 0; i < n; i++) {
      ret[i] = logbase64(e1[i], logbase, &naflag);
    }
  }
  if (naflag) warning(INTEGER64_NAN_CREATED_WARNING);
  return ret_;
}

SEXP log10_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0; i < n; i++) {
    ret[i] = log10_64(e1[i], &naflag);
  }
  if (naflag) warning(INTEGER64_NAN_CREATED_WARNING);
  return ret_;
}

SEXP log2_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  double * ret = REAL(ret_);
  Rboolean naflag = FALSE;
  for (long long i = 0; i < n; i++) {
    ret[i] = log2_64(e1[i], &naflag);
  }
  if (naflag) warning(INTEGER64_NAN_CREATED_WARNING);
  return ret_;
}

SEXP any_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  int * ret = (int *) LOGICAL(ret_);
  Rboolean hasna=FALSE;
    if (asLogical(na_rm_)) {
        for (i = 0; i < n; i++) {
            if (!is_na64(e1[i]) && e1[i]) {
                ret[0] = TRUE;
                return ret_;
            }
        }
        ret[0] = FALSE;
    } else{
        for (i = 0; i < n; i++) {
            if (is_na64(e1[i])) {
                hasna = TRUE;
            } else if (e1[i]) {
                ret[0] = TRUE;
                return ret_;
            }
        }
        ret[0] = hasna ? NA_LOGICAL : FALSE;
    }
  return ret_;
}

SEXP all_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  int * ret = (int *) LOGICAL(ret_);
  Rboolean hasna=FALSE;
    if (asLogical(na_rm_)) {
        for (i = 0; i < n; i++) {
            if (!is_na64(e1[i]) && !e1[i]) {
                ret[0] = FALSE;
                return ret_;
            }
        }
        ret[0] = TRUE;
    } else{
        for (i = 0; i < n; i++) {
            if (is_na64(e1[i])) {
                hasna = TRUE;
            } else if (!e1[i]) {
                ret[0] = FALSE;
                return ret_;
            }
        }
        ret[0] = hasna ? NA_LOGICAL : TRUE;
    }
  return ret_;
}


SEXP sum_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  long long cumsum = 0;
  if (asLogical(na_rm_)) {
    for (i = 0; i < n; i++) {
      if (!is_na64(e1[i])) {
        if (add64_overflow(cumsum, e1[i], &cumsum)) {
          warning(INTEGER64_OVERFLOW_WARNING);
          ret[0] = NA_INTEGER64;
          return ret_;
        }
      }
    }
  } else{
    for (i = 0; i < n; i++) {
      if (is_na64(e1[i])) {
        ret[0] = NA_INTEGER64;
        return ret_;
      } else{
        if (add64_overflow(cumsum, e1[i], &cumsum)) {
          warning(INTEGER64_OVERFLOW_WARNING);
          ret[0] = NA_INTEGER64;
          return ret_;
        }
      }
    }
  }
  ret[0] = cumsum;
  return ret_;
}

SEXP mean_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
    long long i, n = LENGTH(e1_);
    long long * e1 = (long long *) REAL(e1_);
    long long * ret = (long long *) REAL(ret_);
    long double longret = 0;
    if (asLogical(na_rm_)) {
        long long nvalid = 0;
        for (i = 0; i < n; i++) {
            if (!is_na64(e1[i])) {
                longret += e1[i];
                nvalid++;
            }
        }
        ret[0] = longret / nvalid;
    } else{
        for (i = 0; i < n; i++) {
            if (is_na64(e1[i])) {
                ret[0] = NA_INTEGER64;
                return ret_;
            } else{
                longret += e1[i];
            }
        }
        ret[0] = longret / n;
    }
  return ret_;
}

SEXP prod_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  long long cumprod = 1;
  if (asLogical(na_rm_)) {
    for (i = 0; i < n; i++) {
      if (!is_na64(e1[i])) {
        if (mul64_overflow(cumprod, e1[i], &cumprod)) {
          warning(INTEGER64_OVERFLOW_WARNING);
          ret[0] = NA_INTEGER64;
          return ret_;
        }
      }
    }
  } else{
    for (i = 0; i < n; i++) {
      if (is_na64(e1[i])) {
        ret[0] = NA_INTEGER64;
        return ret_;
      } else{
        if (mul64_overflow(cumprod, e1[i], &cumprod)) {
          warning(INTEGER64_OVERFLOW_WARNING);
          ret[0] = NA_INTEGER64;
          return ret_;
        }
      }
    }
  }
  ret[0] = cumprod;
  return ret_;
}

SEXP min_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean onlyNas = TRUE;
  ret[0] = MAX_INTEGER64;
    if (asLogical(na_rm_)) {
        for (i = 0; i < n; i++) {
            if (!is_na64(e1[i])) {
              onlyNas = FALSE;
              if (e1[i]<ret[0]) {
                ret[0] = e1[i];
              }
            } 
        }
    } else{
        for (i = 0; i < n; i++) {
            if (is_na64(e1[i])) {
                ret[0] = NA_INTEGER64;
                return ret_;
            } else{
                onlyNas = FALSE;       
                if (e1[i]<ret[0])
                    ret[0] = e1[i];
            }
        }
    }
  if (onlyNas) {
    ret[0] = NA_INTEGER64;
  }
  return ret_;
}

SEXP max_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean onlyNas = TRUE;
  ret[0] = MIN_INTEGER64;
    if (asLogical(na_rm_)) {
        for (i = 0; i < n; i++) {
            if (!is_na64(e1[i])) {
              onlyNas = FALSE;
              if (e1[i]>ret[0]) {
                ret[0] = e1[i];
              }
            } 
        }
    } else{
        for (i = 0; i < n; i++) {
            if (is_na64(e1[i])) {
                ret[0] = NA_INTEGER64;
                return ret_;
            } else{
                onlyNas = FALSE;       
                if (e1[i]>ret[0])
                    ret[0] = e1[i];
            }
        }
    }
  if (onlyNas) {
    ret[0] = NA_INTEGER64;
  }
  return ret_;
}

SEXP range_integer64(SEXP e1_, SEXP na_rm_, SEXP ret_) {
  long long i, n = LENGTH(e1_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean onlyNas = TRUE;
  ret[0] = MAX_INTEGER64;
  ret[1] = MIN_INTEGER64;
    if (asLogical(na_rm_)) {
        for (i = 0; i < n; i++) {
            if (!is_na64(e1[i])) {
                onlyNas = FALSE;
                if (e1[i]<ret[0])
                    ret[0] = e1[i];
                if (e1[i]>ret[1])
                    ret[1] = e1[i];
            }
        }
    } else{
        for (i = 0; i < n; i++) {
            if (is_na64(e1[i])) {
                ret[0] = ret[1] = NA_INTEGER64;
                return ret_;
            } else{
                onlyNas = FALSE;
                if (e1[i]<ret[0])
                    ret[0] = e1[i];
                if (e1[i]>ret[1])
                    ret[1] = e1[i];
            }
        }
    }
  if (onlyNas) {
    ret[0] = NA_INTEGER64;
    ret[1] = NA_INTEGER64;
  }
  return ret_;
}

SEXP lim_integer64(SEXP ret_) {
  long long * ret = (long long *) REAL(ret_);
  ret[0] = MIN_INTEGER64;
  ret[1] = MAX_INTEGER64;
  return ret_;
}

SEXP cummin_integer64(SEXP e1_, SEXP ret_) {
  long long i, n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  if (n > 0) {
    i=0;
    ret[i] = e1[i];
    if(!is_na64(e1[i]))
    for (i = 1; i < n; i++) {
        if(is_na64(e1[i])) {
            ret[i] = e1[i];
            break;
        } else{
            ret[i] = e1[i]<ret[i - 1] ? e1[i] : ret[i - 1];
        }
    }
    for(i++; i<n; i++) {
      ret[i] = NA_INTEGER64;
    }
  }
  return ret_;
}

SEXP cummax_integer64(SEXP e1_, SEXP ret_) {
  long long i, n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  if (n > 0) {
    i=0;
    ret[i] = e1[i];
    if(!is_na64(e1[i]))
    for (i = 1; i < n; i++) {
        if(is_na64(e1[i])) {
            ret[i] = e1[i];
            break;
        } else{
            ret[i] = e1[i]>ret[i - 1] ? e1[i] : ret[i - 1];
        }
    }
    for(i++; i<n; i++) {
      ret[i] = NA_INTEGER64;
    }
  }
  return ret_;
}

SEXP cumsum_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  if (n > 0)
    ret[0] = e1[0];
  for(long long i = 1; i < n; i++) {
    ret[i] = plus64(e1[i], ret[i - 1], &naflag);
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP cumprod_integer64(SEXP e1_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  if (n > 0)
    ret[0] = e1[0];
  for(long long i = 1; i < n; i++) {
    ret[i] = prod64(e1[i], ret[i - 1], &naflag);
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP seq_integer64(SEXP from_, SEXP by_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long * from = (long long *) REAL(from_);
  long long * by1 = (long long *) REAL(by_);
  long long by = by1[0];
  long long * ret = (long long *) REAL(ret_);
  if (n > 0) {
    ret[0] = from[0];
    for(long long i = 1; i < n; i++) {
      ret[i] = ret[i - 1] + by;
    }
  }
  return ret_;
}

SEXP isna_integer64(SEXP e1_, SEXP ret_) {
  long long n = XLENGTH(ret_);
  long long * e1 = (long long *) REAL(e1_);
  int * ret = (int *) LOGICAL(ret_);
  for(long long i = 0; i < n; i++) {
    ret[i] = is_na64(e1[i]);
  }
  return ret_;
}

SEXP EQ_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  int * ret = (int *) LOGICAL(ret_);
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = eq64(e1[i1], e2[i2]);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  return ret_;
}

SEXP NE_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  int * ret = (int *) LOGICAL(ret_);
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = ne64(e1[i1], e2[i2]);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  return ret_;
}

SEXP LT_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  int * ret = (int *) LOGICAL(ret_);
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = lt64(e1[i1], e2[i2]);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  return ret_;
}

SEXP LE_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  int * ret = (int *) LOGICAL(ret_);
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = le64(e1[i1], e2[i2]);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  return ret_;
}

SEXP GT_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  int * ret = (int *) LOGICAL(ret_);
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = gt64(e1[i1], e2[i2]);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  return ret_;
}

SEXP GE_integer64(SEXP e1_, SEXP e2_, SEXP ret_) {
  long long n = LENGTH(ret_);
  long long n1 = LENGTH(e1_);
  long long n2 = LENGTH(e2_);
  long long * e1 = (long long *) REAL(e1_);
  long long * e2 = (long long *) REAL(e2_);
  int * ret = (int *) LOGICAL(ret_);
  for (long long i = 0, i1 = 0, i2 = 0; i < n; i++) {
    ret[i] = ge64(e1[i1], e2[i2]);
    if (++i1 == n1) i1 = 0;
    if (++i2 == n2) i2 = 0;
  }
  return ret_;
}

void draw_u32_twice(PunnedU32x2AndLongLong *x) {
  x->U32x2Repr.low = (unsigned int) floor(unif_rand()*4294967296 /* =2^32 */);
  x->U32x2Repr.high = (unsigned int) floor(unif_rand()*4294967296);
}

SEXP runif_integer64(SEXP n_, SEXP min_, SEXP max_) {
  int i, n=asInteger(n_);
  long long min = *((long long * ) REAL(min_));
  long long max = *((long long * ) REAL(max_));
  unsigned long long d;
  // max - min can overflow
  if (min < 0 && max > 0) {
     d = ((unsigned long long)(-min)) + ((unsigned long long)max) + 1;
  } else{
    d = (max - min) + 1;
  }
  SEXP ret_;
  PROTECT(ret_ = allocVector(REALSXP, n));
  long long * ret = (long long *) REAL(ret_);
  PunnedU32x2AndLongLong rand_draw;
  GetRNGstate();
  for (i = 0; i < n; i++) {
    draw_u32_twice(&rand_draw);
    // Requires exceedingly rare (2^(-64) probability) occurrence.
    //   In principle coverage could be done by finding with the 'perfect' random seed,
    //   but it's not worth burning compute to find out it is.
    // On a "normal" machine, drawing NA_INTEGER64 corresponds to low=0, high=2^31,
    //   so in principal we could just try and steer draw_u32_twice away from this.
    //   But the transformation becomes non-trivial, the statistics messy, and it's by no means
    //   guaranteed to work across all platforms -- simpler to just leave this simple retry approach.
    while(is_na64(rand_draw.LongLongRepr))
      draw_u32_twice(&rand_draw); // # nocov
    ret[i] = min + (rand_draw.LongLongRepr % d);
  }
  PutRNGstate();
  UNPROTECT(1);
  return ret_;
}
/*
require(bit64)
require(microbenchmark)
microbenchmark(runif64(1e6))

sort(runif64(1e2))


Unit: milliseconds
           expr      min       lq     mean   median       uq      max neval
 runif64(1e+06) 24.62306 25.60286 25.61903 25.61369 25.62032 26.40202   100
*/

SEXP as_list_integer64(SEXP x_) {
  long long i, n = LENGTH(x_);
  if (n) {
    SEXP class;
    PROTECT(class = allocVector(STRSXP, 1));
    SET_STRING_ELT(class, 0, mkChar("integer64"));
    for (i = 0; i < n; i++) {
      classgets(VECTOR_ELT(x_, i), class);
    }
    UNPROTECT(1);
  }
  return x_;
}

SEXP matmult_integer64_integer64(SEXP x_, SEXP y_, SEXP ret_) {
  // get dimension of x
  SEXP dim1 = getAttrib(x_, R_DimSymbol);
  long long nrow1 = INTEGER(dim1)[0];
  long long ncol1 = INTEGER(dim1)[1];
  // get dimension of y
  SEXP dim2 = getAttrib(y_, R_DimSymbol);
  long long nrow2 = INTEGER(dim2)[0];
  long long ncol2 = INTEGER(dim2)[1];

  long long * x = (long long *) REAL(x_);
  long long * y = (long long *) REAL(y_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  long long cumsum, addValue;

  for(long long i = 0; i < nrow1; i++) {
    for(long long j = 0; j < ncol2; j++) {
      cumsum = 0;
      for(long long k = 0; k < ncol1; k++) {
        addValue = prod64(x[i + k*nrow1], y[k + j*nrow2], &naflag);
        if(is_na64(addValue)) {
          cumsum = NA_INTEGER64; 
          break;
        }
        if(add64_overflow(cumsum, addValue, &cumsum)) {
          naflag = TRUE;
          cumsum = NA_INTEGER64;
          break;
        }
      }
      ret[i + j*nrow1] = cumsum;
    }  
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}


SEXP matmult_double_integer64(SEXP x_, SEXP y_, SEXP ret_) {
  // get dimension of x
  SEXP dim1 = getAttrib(x_, R_DimSymbol);
  long long nrow1 = INTEGER(dim1)[0];
  long long ncol1 = INTEGER(dim1)[1];
  // get dimension of y
  SEXP dim2 = getAttrib(y_, R_DimSymbol);
  long long nrow2 = INTEGER(dim2)[0];
  long long ncol2 = INTEGER(dim2)[1];

  double * x = REAL(x_);
  long long * y = (long long *) REAL(y_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  long long cumsum, addValue;

  for(long long i = 0; i < nrow1; i++) {
    for(long long j = 0; j < ncol2; j++) {
      cumsum = 0;
      for(long long k = 0; k < ncol1; k++) {
        addValue = prod64real(y[k + j*nrow2], x[i + k*nrow1], &naflag);
        if(is_na64(addValue)) {
          cumsum = NA_INTEGER64; 
          break;
        }
        if(add64_overflow(cumsum, addValue, &cumsum)) {
          naflag = TRUE;
          cumsum = NA_INTEGER64;
          break;
        }
      }
      ret[i + j*nrow1] = cumsum;
    }  
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP matmult_integer64_double(SEXP x_, SEXP y_, SEXP ret_) {
  // get dimension of x
  SEXP dim1 = getAttrib(x_, R_DimSymbol);
  long long nrow1 = INTEGER(dim1)[0];
  long long ncol1 = INTEGER(dim1)[1];
  // get dimension of y
  SEXP dim2 = getAttrib(y_, R_DimSymbol);
  long long nrow2 = INTEGER(dim2)[0];
  long long ncol2 = INTEGER(dim2)[1];

  long long * x = (long long *) REAL(x_);
  double * y = REAL(y_);
  long long * ret = (long long *) REAL(ret_);
  Rboolean naflag = FALSE;
  long long cumsum, addValue;

  for(long long i = 0; i < nrow1; i++) {
    for(long long j = 0; j < ncol2; j++) {
      cumsum = 0;
      for(long long k = 0; k < ncol1; k++) {
        addValue = prod64real(x[i + k*nrow1], y[k + j*nrow2], &naflag);
        if (is_na64(addValue)) {
          cumsum = NA_INTEGER64; 
          break;
        }
        if(add64_overflow(cumsum, addValue, &cumsum)) {
          naflag = TRUE;
          cumsum = NA_INTEGER64;
          break;
        }
      }
      ret[i + j*nrow1] = cumsum;
    }  
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

SEXP rowsum_integer64(SEXP x_, SEXP nr_, SEXP nc_, SEXP g_idx_, SEXP ng_, SEXP na_rm_, SEXP ret_) {
  const long long * x = (const long long *) REAL_RO(x_);
  const int * g_idx = INTEGER_RO(g_idx_);
  long long * ret = (long long *) REAL(ret_);
  const R_xlen_t nr = asInteger(nr_);
  const R_xlen_t nc = asInteger(nc_);
  const R_xlen_t ng = asInteger(ng_);
  const bool na_rm = asLogical(na_rm_);
  Rboolean naflag = FALSE;

  for (R_xlen_t j = 0; j < nc; j++) {
    const long long * x_col = x + j * nr;
    long long * ret_col = ret + j * ng;
    for (R_xlen_t i = 0; i < nr; i++) {
      R_xlen_t g = g_idx[i] - 1;
      long long val = x_col[i];
      if (is_na64(val)) {
        if (!na_rm) ret_col[g] = NA_INTEGER64;
        continue;
      }
      if (is_na64(ret_col[g])) continue;
      if (add64_overflow(ret_col[g], val, &ret_col[g])) {
        ret_col[g] = NA_INTEGER64;
        naflag = TRUE;
      }
    }
  }
  if (naflag) warning(INTEGER64_OVERFLOW_WARNING);
  return ret_;
}

static inline long long interp_one_integer64(long long lo, long long hi, double h) {
  if (ISNAN(h)) {
    return NA_INTEGER64;
  }
  if (h == 0.0 || lo == hi) {
    return lo;
  }
  const uint64_t low32_mask = 0xFFFFFFFFULL;
  const uint64_t high_bit_mask = 1ULL << 63;
  uint64_t diff = (uint64_t) hi - (uint64_t) lo;

  int exp;
  double frac = frexp(h, &exp);
  uint64_t m = (uint64_t) ldexp(frac, 53);
  int shift = 53 - exp;

  // Exact 64x53 -> 128-bit unsigned product P = diff * m = (p_hi << 64) | p_lo,
  // avoiding signed overflow and 53-bit long double loss on ARM64/MSVC.
  // Example: lo = -2^63 + 1, hi = 2^63 - 1, h = 0.25 -> diff = 2^64 - 2,
  //   m = 2^52, shift = 54, P / 2^54 = 2^62 - 0.5 -> base = -2^62 (even),
  //   tie rounds to even = -2^62.
  uint64_t a0 = diff & low32_mask;
  uint64_t a1 = diff >> 32;
  uint64_t b0 = m & low32_mask;
  uint64_t b1 = m >> 32;
  uint64_t p00 = a0 * b0;
  uint64_t p01 = a0 * b1;
  uint64_t p10 = a1 * b0;
  uint64_t p11 = a1 * b1;
  uint64_t mid = (p00 >> 32) + (p01 & low32_mask) + (p10 & low32_mask);
  uint64_t p_lo = (p00 & low32_mask) | (mid << 32);
  uint64_t p_hi = p11 + (p01 >> 32) + (p10 >> 32) + (mid >> 32);

  uint64_t k, half_bit, rem_low;
  if (shift < 64) {
    k = (p_hi << (64 - shift)) | (p_lo >> shift);
    half_bit = (p_lo >> (shift - 1)) & 1ULL;
    rem_low = p_lo & ((1ULL << (shift - 1)) - 1ULL);
  } else if (shift == 64) {
    k = p_hi;
    half_bit = (p_lo & high_bit_mask) != 0ULL;
    rem_low = p_lo & (high_bit_mask - 1ULL);
  } else {
    int s2 = shift - 64;
    k = p_hi >> s2;
    half_bit = (p_hi >> (s2 - 1)) & 1ULL;
    rem_low = (p_hi & ((1ULL << (s2 - 1)) - 1ULL)) | p_lo;
  }

  uint64_t ubase = (uint64_t) lo + k;
  long long base;
  memcpy(&base, &ubase, sizeof(base));
  if (half_bit && (rem_low != 0ULL || (base & 1LL))) {
    base += 1;
  }
  return base;
}

SEXP interp_integer64(SEXP lo_, SEXP hi_, SEXP h_) {
  R_xlen_t n = XLENGTH(h_);
  SEXP ret_ = PROTECT(allocVector(REALSXP, n));
  const long long *lo = (const long long *) REAL_RO(lo_);
  const long long *hi = (const long long *) REAL_RO(hi_);
  const double *h = REAL_RO(h_);
  long long *ret = (long long *) REAL(ret_);
  for (R_xlen_t i = 0; i < n; i++) {
    ret[i] = interp_one_integer64(lo[i], hi[i], h[i]);
  }
  UNPROTECT(1);
  return ret_;
}
