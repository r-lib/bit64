/*
# C-Code for searching and merging
# S3 atomic 64bit integers for R
# (c) 2011-2024 Jens Oehlschägel
# (c) 2025-2026 Michael Chirico
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include <math.h>

#include <R.h>
#include <Rinternals.h> // asLogical
#include <R_ext/Arith.h> // NA_INTEGER, NA_REAL
#include <R_ext/Memory.h> // R_alloc

#include "integer64.h"
#include "sort64.h"
#include "sortuse64.h"

SEXP r_init_order_index(SEXP x_) {
  int n = LENGTH(x_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, n));
  int *ret = INTEGER(ret_);
  for (int i = 0; i < n; i++) {
    ret[i] = i + 1;
  }
  UNPROTECT(1);
  return ret_;
}

SEXP r_is_altrep(SEXP x) {
  return ScalarLogical(ALTREP(x));
}

static inline ValueT *bitflags_alloc(IndexT n) {
  IndexT nbitflags = n / 64 + (n % 64 ? 1 : 0);
  ValueT *bitflags = (ValueT *) R_alloc(nbitflags, sizeof(ValueT));
  for (IndexT i = 0; i < nbitflags; i++) {
    bitflags[i] = 0;
  }
  return bitflags;
}

static inline void bitflags_set(ValueT *bitflags, IndexT k) {
  bitflags[k / 64] |= (RIGHTBIT_INTEGER64 << (k % 64));
}

static inline bool bitflags_test(const ValueT *bitflags, IndexT k) {
  return (bitflags[k / 64] & (RIGHTBIT_INTEGER64 << (k % 64))) != 0;
}

static inline IndexT integer64_bsearch_asc_EQ(const ValueT *data, IndexT l, IndexT r, ValueT value) {
  while (l < r) {
    IndexT m = l + ((r - l) / 2);
    if (data[m] < value)
      l = m + 1;
    else
      r = m;
  }
  if (value < data[l] || data[l] < value)
    return -1;
  return l;
}

static inline IndexT integer64_lsearch_asc_GE(const ValueT *data, IndexT l, IndexT r, ValueT value) {
  IndexT m, g, d = 1;
  while (l < r) {
    g = l - 1 + d;
    m = l + ((r - l) / 2);
    if (g < m) {
      if (data[g] < value) {
        l = g + 1;
        d *= 2;
      } else {
        r = g;
        break;
      }
    } else {
      if (data[m] < value)
        l = m + 1;
      else
        r = m;
      break;
    }
  }
  while (l < r) {
    m = l + ((r - l) / 2);
    if (data[m] < value)
      l = m + 1;
    else
      r = m;
  }
  if (data[l] < value)
    return r + 1;
  return l;
}

static inline IndexT integer64_bosearch_asc_EQ(const ValueT *data, const IndexT *index, IndexT l, IndexT r, ValueT value) {
  while (l < r) {
    IndexT m = l + ((r - l) / 2);
    if (data[index[m]] < value)
      l = m + 1;
    else
      r = m;
  }
  if (value < data[index[l]] || data[index[l]] < value)
    return -1;
  return l;
}

static inline IndexT integer64_losearch_asc_GE(const ValueT *data, const IndexT *index, IndexT l, IndexT r, ValueT value) {
  IndexT m, g, d = 1;
  while (l < r) {
    g = l - 1 + d;
    m = l + ((r - l) / 2);
    if (g < m) {
      if (data[index[g]] < value) {
        l = g + 1;
        d *= 2;
      } else {
        r = g;
        break;
      }
    } else {
      if (data[index[m]] < value)
        l = m + 1;
      else
        r = m;
      break;
    }
  }
  while (l < r) {
    m = l + ((r - l) / 2);
    if (data[index[m]] < value)
      l = m + 1;
    else
      r = m;
  }
  if (data[index[l]] < value)
    return r + 1;
  return l;
}

SEXP r_ram_integer64_nacount(
  SEXP x_
)
{
  int i,n = LENGTH(x_);
  ValueT *x = (ValueT *) REAL(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP, 1) );
  int ret = 0;
  if (n) {
    R_Busy(1);
    for (i = 0; i < n; i++)
        if (is_na64(x[i]))
            ret++;
  }
  INTEGER(ret_)[0]=ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_all_na(
  SEXP x_
)
{
  int i,n = LENGTH(x_);
  ValueT *x = (ValueT *) REAL(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP, 1) );
  Rboolean ret = TRUE;
  if (n) {
    R_Busy(1);
    for (i = 0; i < n; i++)
        if (!is_na64(x[i])) {
            ret = FALSE;
            break;
        }
  }
  LOGICAL(ret_)[0]=ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_any_na(
  SEXP x_
)
{
  int i,n = LENGTH(x_);
  ValueT *x = (ValueT *) REAL(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP, 1) );
  Rboolean ret = FALSE;
  if (n) {
    R_Busy(1);
    for (i = 0; i < n; i++)
        if (is_na64(x[i])) {
            ret = TRUE;
            break;
        }
  }
  LOGICAL(ret_)[0]=ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_issorted_asc(SEXP x_) {
  int i, n = LENGTH(x_);
  ValueT *x = (ValueT *) REAL(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP, 1) );
  Rboolean ret = TRUE;
  if (n) {
    R_Busy(1);
    for(i=1; i<n; i++)
      if (x[i] < x[i-1]) {
        ret = FALSE;
        goto wrapup;
      }
  }
wrapup:
  INTEGER(ret_)[0]=ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_sortnut(
  SEXP sorted_            /* somehow sorted table vector */
)
{
  SEXP ret_;
  int i,lasti,ities,nties=0,nunique=0,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  PROTECT( ret_ = allocVector(INTSXP, 2) );
  if (n) {
    R_Busy(1);
    nunique=1;
    lasti = 0;
    for(i=1;i<n;i++) {
        if (sorted[i]!=sorted[lasti]) {
            ities = i - lasti;
            if (ities>1)
                nties += ities;
            nunique++;
            lasti=i;
        }
    }
    if (lasti<(n-1))
        nties += n - lasti;
    R_Busy(0);
  }
  INTEGER(ret_)[0]=nunique;
  INTEGER(ret_)[1]=nties;
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_ordernut(
  SEXP table_
, SEXP order_
)
{
  SEXP ret_;
  int i,lasti,ities,nties=0,nunique=0,n = LENGTH(table_);
  ValueT *table;
  table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  PROTECT( ret_ = allocVector(INTSXP, 2) );
  if (n) {
    R_Busy(1);
    nunique=1;
    lasti = 0;
    for(i=1;i<n;i++) {
        if (table[index[i] - 1]!=table[index[lasti]-1]) {
            ities = i - lasti;
            if (ities>1)
                nties += ities;
            nunique++;
            lasti=i;
        }
    }
    if (lasti<(n-1))
        nties += n - lasti;
    R_Busy(0);
  }
  INTEGER(ret_)[0]=nunique;
  INTEGER(ret_)[1]=nties;
  UNPROTECT(1);
  return ret_;
}



SEXP r_ram_integer64_sortfin_asc(
  SEXP x_            /* data vector */
, SEXP sorted_            /* sorted table vector */
, SEXP method_
, SEXP ret_
)
{
  int i,n = LENGTH(x_);
  int pos,nt = LENGTH(sorted_);
  int n1 = nt-1;
  int method = asInteger(method_);

  ValueT *data;
  data = (ValueT *) REAL(x_);
  ValueT *sorted;
  sorted = (ValueT *) REAL(sorted_);

  int *ret = LOGICAL(ret_);

  R_Busy(1);

  if (nt == 0) {
    for (i = 0; i < n; i++)
      ret[i] = FALSE;
    goto wrapup;
  }

  switch (method) {
    case 1:{
        for (i = 0; i < n; i++)
            ret[i] = integer64_bsearch_asc_EQ(sorted, 0, n1, data[i]) >= 0;
        break;
    }
    case 2:{
        pos = 0;
        for (i = 0; i < n; i++) {
            pos = integer64_lsearch_asc_GE(sorted, pos, n1, data[i]);
            if (pos>n1) {
              for (; i < n; i++)
                ret[i] = FALSE;
            } else{
                ret[i] = data[i] == sorted[pos];
            }
        }
        break;
    }
    case 3:{
      pos = 0;
      for (i = 0; i < n; i++) {
        while(sorted[pos] < data[i]) {
          pos++;
          if (pos == nt) {
            for (; i < n; i++)
              ret[i] = FALSE;
            goto wrapup;
          }
        }
        ret[i] = data[i] == sorted[pos];
      }
      break;
    }
    default:
      method=0;
  }

wrapup:
      R_Busy(0);
  if (method==0)
    error("unimplemented method");
  return ret_;
}

SEXP r_ram_integer64_orderfin_asc(
  SEXP x_            /* data vector */
, SEXP table_            /* table vector */
, SEXP order_            /* order vector that makes table_ sorted */
, SEXP method_
, SEXP ret_
)
{
  int i,n = LENGTH(x_);
  int pos,nt = LENGTH(order_);
  int n1 = nt-1;
  int method = asInteger(method_);

  ValueT *data;
  data = (ValueT *) REAL(x_);
  ValueT *table;
  table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);

  int *ret = LOGICAL(ret_);

  R_Busy(1);

  for (i = 1; i < nt; i++)
    if (table[index[i] - 1] < table[index[i - 1] - 1]) {
      error("Invalid input -- 'table' is not sorted by 'order'");
    }

  for(i=0;i<nt;i++)
    index[i]--;

  switch (method) {
    case 1:{
        for (i = 0; i < n; i++) {
            ret[i] = integer64_bosearch_asc_EQ(table, index, 0, n1, data[i]) >= 0;
        }
        break;
    }
    case 2:{
        pos = 0;
        for (i = 0; i < n; i++) {
            pos = integer64_losearch_asc_GE(table, index, pos, n1, data[i]);
            if (pos>n1) {
              for (; i < n; i++)
                ret[i] = FALSE;
            } else{
                ret[i] = data[i] == table[index[pos]];
            }
        }
        break;
    }
    case 3:{
      pos = 0;
      for (i = 0; i < n; i++) {
        while(table[index[pos]] < data[i]) {
          pos++;
          if (pos == nt) {
            for (; i < n; i++)
              ret[i] = FALSE;
            goto wrapup;
          }
        }
        ret[i] = data[i] == table[index[pos]];
      }
      break;
    }
    default:
      method=0;
  }

wrapup:
  for(i=0;i<nt;i++)
    index[i]++;

      R_Busy(0);
  if (method==0)
    error("unimplemented method");
  return ret_;
}



SEXP r_ram_integer64_orderpos_asc(
  SEXP x_            /* data vector */
, SEXP table_            /* table vector */
, SEXP order_            /* order vector that makes table_ sorted */
, SEXP nomatch_
, SEXP method_
, SEXP ret_
)
{
  int i,n = LENGTH(x_);
  int pos,nt = LENGTH(order_);
  int n1 = nt-1;
  int method = asInteger(method_);
  int nomatch = asInteger(nomatch_);

  ValueT *data;
  data = (ValueT *) REAL(x_);
  ValueT *table;
  table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);

  int *ret = INTEGER(ret_);

  R_Busy(1);

  for (i = 1; i < nt; i++)
    if (table[index[i] - 1] < table[index[i - 1] - 1]) {
      error("Invalid input -- 'table' is not sorted by 'order'");
    }

  for(i=0;i<nt;i++)
    index[i]--;

  switch (method) {
    case 1:{
        for (i = 0; i < n; i++) {
            pos = integer64_bosearch_asc_EQ(table, index, 0, n1, data[i]);
            ret[i] = pos<0 ? nomatch : index[pos]+ 1;
        }
        break;
    }
    case 2:{
        pos = 0;
        for (i = 0; i < n; i++) {
            pos = integer64_losearch_asc_GE(table, index, pos, n1, data[i]);
            if (pos>n1) {
              for (; i < n; i++)
                ret[i] = nomatch;
            } else{
                ret[i] = data[i] == table[index[pos]] ? index[pos]+1 : nomatch;
            }
        }
        break;
    }
    case 3:{
      pos = 0;
      for (i = 0; i < n; i++) {
        while(table[index[pos]] < data[i]) {
          pos++;
          if (pos == nt) {
            for (; i < n; i++)
              ret[i] = nomatch;
            goto wrapup;
          }
        }
        ret[i] = data[i] == table[index[pos]] ? index[pos]+1 : nomatch;
      }
      break;
    }
    default:
      method=0;
  }

wrapup:
  for(i=0;i<nt;i++)
    index[i]++;

      R_Busy(0);
  if (method==0)
    error("unimplemented method");
  return ret_;
}

/* 1= simple binary search of unsorted in sorted
   2= double exponential search of sorted in sorted
   3= merge-search of sorted in sorted
*/
SEXP r_ram_integer64_sortorderpos_asc(
  SEXP x_            /* data vector */
, SEXP sorted_            /* sorted table vector */
, SEXP order_            /* order vector that makes table_ sorted */
, SEXP nomatch_
, SEXP method_
, SEXP ret_
)
{
  int i,n = LENGTH(x_);
  int pos,nt = LENGTH(sorted_);
  int n1 = nt-1;
  int method = asInteger(method_);
  int nomatch = asInteger(nomatch_);

  ValueT *data;
  data = (ValueT *) REAL(x_);
  ValueT *sorted;
  sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);

  int *ret = INTEGER(ret_);

  R_Busy(1);

  switch (method) {
    case 1:{
        for (i = 0; i < n; i++) {
            pos = integer64_bsearch_asc_EQ(sorted, 0, n1, data[i]);
            ret[i] = pos<0 ? nomatch : index[pos];
        }
        break;
    }
    case 2:{
        pos = 0;
        for (i = 0; i < n; i++) {
            pos = integer64_lsearch_asc_GE(sorted, pos, n1, data[i]);
            if (pos>n1) {
              for (; i < n; i++)
                ret[i] = nomatch;
            } else{
                ret[i] = data[i] == sorted[pos] ? index[pos] : nomatch;
            }
        }
        break;
    }
    case 3:{
      pos = 0;
      for (i = 0; i < n; i++) {
        while(sorted[pos] < data[i]) {
          pos++;
          if (pos == nt) {
            for (; i < n; i++)
              ret[i] = nomatch;
            goto wrapup;
          }
        }
        ret[i] = data[i] == sorted[pos] ? index[pos] : nomatch;
      }
        break;
    }
    default:
      method=0;
  }

wrapup:
      R_Busy(0);
  if (method==0)
    error("unimplemented method");
  return ret_;
}



SEXP r_ram_integer64_sortuni_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP ret_
)
{
  int i,pos,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  ValueT * ret = (ValueT *) REAL(ret_);
  if (n) {
      R_Busy(1);
      pos = 0;
      ret[0] = sorted[0];
      for(i=1;i<n;i++)
        if (sorted[i]!=ret[pos])
            ret[++pos] = sorted[i];
      R_Busy(0);
  }
  return ret_;

}

SEXP r_ram_integer64_sortorderuni_asc(
  SEXP table_            /* table vector */
, SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP ret_
)
{
  int i, pos, n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  ValueT *ret = (ValueT *) REAL(ret_);
  ValueT lastval;
  if (n) {
    R_Busy(1);
    ValueT *bitflags = bitflags_alloc(n);
    lastval = sorted[0];
    bitflags_set(bitflags, index[0] - 1);
    for (i = 1; i < n; i++)
      if (sorted[i] != lastval) {
        bitflags_set(bitflags, index[i] - 1);
        lastval = sorted[i];
      }
    pos = 0;
    for (i = 0; i < n; i++)
      if (bitflags_test(bitflags, i))
        ret[pos++] = table[i];
    R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_orderuni_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP keep_order_            /* sorted table vector */
, SEXP ret_
)
{
  int i, pos, n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  ValueT *ret = (ValueT *) REAL(ret_);
  ValueT val, lastval;
  if (n) {
    R_Busy(1);
    if (asLogical(keep_order_)) {
      ValueT *bitflags = bitflags_alloc(n);
      lastval = table[index[0] - 1];
      bitflags_set(bitflags, index[0] - 1);
      for (i = 1; i < n; i++) {
        pos = index[i] - 1;
        if (table[pos] != lastval) {
          bitflags_set(bitflags, pos);
          lastval = table[pos];
        }
      }
      pos = 0;
      for (i = 0; i < n; i++)
        if (bitflags_test(bitflags, i))
          ret[pos++] = table[i];
    } else {
      lastval = table[index[0] - 1];
      ret[0] = lastval;
      pos = 1;
      for (i = 1; i < n; i++) {
        val = table[index[i] - 1];
        if (val != lastval) {
          ret[pos++] = val;
          lastval = val;
        }
      }
    }
    R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_sortorderupo_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP keep_order_            /* sorted table vector */
, SEXP ret_
)
{
  int i, pos, n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  IndexT *ret = INTEGER(ret_);
  ValueT lastval;

  if (n) {
    R_Busy(1);
    if (asLogical(keep_order_)) {
      ValueT *bitflags = bitflags_alloc(n);
      lastval = sorted[0];
      bitflags_set(bitflags, index[0] - 1);
      for (i = 1; i < n; i++)
        if (sorted[i] != lastval) {
          bitflags_set(bitflags, index[i] - 1);
          lastval = sorted[i];
        }
      pos = 0;
      for (i = 0; i < n; i++)
        if (bitflags_test(bitflags, i))
          ret[pos++] = i + 1;
    } else {
      ret[0] = index[0];
      pos = 1;
      for (i = 1; i < n; i++) {
        if (sorted[i] != sorted[i - 1]) {
          ret[pos++] = index[i];
        }
      }
    }
    R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_orderupo_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP keep_order_            /* sorted table vector */
, SEXP ret_
)
{
  int i, pos, n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  IndexT *ret = INTEGER(ret_);
  ValueT lastval;
  if (n) {
    R_Busy(1);
    if (asLogical(keep_order_)) {
      ValueT *bitflags = bitflags_alloc(n);
      lastval = table[index[0] - 1];
      bitflags_set(bitflags, index[0] - 1);
      for (i = 1; i < n; i++) {
        pos = index[i] - 1;
        if (table[pos] != lastval) {
          bitflags_set(bitflags, pos);
          lastval = table[pos];
        }
      }
      pos = 0;
      for (i = 0; i < n; i++)
        if (bitflags_test(bitflags, i))
          ret[pos++] = i + 1;
    } else {
      ret[0] = index[0];
      pos = 1;
      for (i = 1; i < n; i++) {
        if ((table[index[i] - 1]) != (table[index[i - 1] - 1])) {
          ret[pos++] = index[i];
        }
      }
    }
    R_Busy(0);
  }
  return ret_;
}




SEXP r_ram_integer64_sorttab_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP ret_
)
{
  int i,pos,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT * ret = INTEGER(ret_);
  if (n) {
      R_Busy(1);
      pos = 0;
      ret[0] = 1;
      for(i=1;i<n;i++) {
        if (sorted[i]!=sorted[i-1])
            ret[++pos] = 1;
        else
            ret[pos]++;
      }
      R_Busy(0);
  }
  return ret_;

}

SEXP r_ram_integer64_ordertab_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP denormalize_            /* sorted table vector */
, SEXP keep_order_
, SEXP ret_
)
{
  int i,j,pos,n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  IndexT * ret = INTEGER(ret_);
  int cnt;
  if (n) {
      R_Busy(1);
      if (asLogical(denormalize_)) {
          j = 0;
          cnt=1;
          pos = index[j]-1;
          for(i=1;i<n;i++) {
            if (table[pos]!=table[index[i] - 1]) {
                for (;j<i;j++)
                    ret[index[j]-1] = cnt;
                cnt = 1;
                j = i;
                pos = index[j]-1;
            } else{
                cnt++;
            }
          }
        for (;j<i;j++)
            ret[index[j]-1] = cnt;
      } else if (asLogical(keep_order_)) {
          pos = index[0]-1;
          ret[pos] = 1;
          for(i=1;i<n;i++) {
            j = index[i]-1;
            if (table[pos]!=table[j]) {
                pos = j;
                ret[pos] = 1;
            } else{
                ret[pos]++;
                ret[j]=0;
            }
          }
          pos = 0;
          for (i = 0; i < n; i++)
            if (ret[i])
              ret[pos++] = ret[i];
          ret_ = lengthgets(ret_, pos); /* re-allocates ret_ */
      } else{
        int n_ret = LENGTH(ret_); // allow bailing if user mis-specified nunique (#168)
        if (n_ret > 0) {
          j = 0;
          ret[j] = 1;
          pos = index[j]-1;
          for(i=1;i<n;i++) {
            if (table[index[i] - 1]!=table[pos]) {
                pos = index[i]-1;
                if (j + 1 >= n_ret) break;
                ret[++j] = 1;
            } else{
                ret[j]++;
            }
          }
        }
      }
      PROTECT(ret_); /* Thanks to Tomas Kalibera */
      R_Busy(0);
      UNPROTECT(1);  /* Thanks to Tomas Kalibera */
  }
  return ret_;
}


SEXP r_ram_integer64_sortordertab_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP denormalize_
, SEXP ret_
)
{
  int i,pos,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  IndexT * ret = INTEGER(ret_);
  int cnt;
  if (n) {
      R_Busy(1);
      if (asLogical(denormalize_)) {
              pos = 0;
              cnt = 1;
              for(i=1;i<n;i++) {
                if (sorted[i]!=sorted[pos]) {
                    for (;pos<i;pos++)
                        ret[index[pos]-1] = cnt;
                    cnt = 1;
                    pos = i;
                } else{
                    cnt++;
                }
              }
            for (;pos<i;pos++)
                ret[index[pos]-1] = cnt;
      } else{
              pos = index[0]-1;
              ret[pos] = 1;
              for(i=1;i<n;i++) {
                if (sorted[i]!=sorted[i-1]) {
                    pos = index[i]-1;
                    ret[pos] = 1;
                } else{
                    ret[pos]++;
                    ret[index[i]-1]=0;
                }
              }
              pos = 0;
              for (i = 0; i < n; i++)
                if (ret[i])
                  ret[pos++] = ret[i];
              ret_ = lengthgets(ret_, pos); /* re-allocates ret_ */
      }
    PROTECT(ret_);  /* Thanks to Tomas Kalibera */
      R_Busy(0);
    UNPROTECT(1);   /* Thanks to Tomas Kalibera */
  }
  return ret_;
}


// with na_skip_num==0 this is the proper version doing proper star schema modelling:
// NAs receive a key value like all other values, such that they can be joined with the dimension table
// with na_skip_num==na_count this is the sick version needed for as.factor/as.ordered:
// NAs are propagated and can not be joined with the dimension table / NAs are not in levels
// this breaks all previous consistent modelling
SEXP r_ram_integer64_orderkey_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP na_skip_num_     /* number of NAs to be skiped before keying, must be 0 or na_count */
, SEXP ret_
)
{
  int i,j,pos,n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  IndexT na_skip_num = asInteger(na_skip_num_);
  IndexT * ret = INTEGER(ret_);
  IndexT key;
  if (n) {
      R_Busy(1);
          for (i=0;i<na_skip_num;i++)
            ret[index[i]-1] = NA_INTEGER;
          if (na_skip_num<n) {
              key = 1;
              pos = index[na_skip_num]-1;
              ret[pos]= key;
              for(i=na_skip_num+1;i<n;i++) {
                j = index[i]-1;
                if (table[pos]!=table[j]) {
                    pos = j;
                    key++;
                }
                ret[j] = key;
              }
          }
      R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_sortorderkey_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP na_skip_num_     /* number of NAs to be skiped before keying, must be 0 or na_count */
, SEXP ret_
)
{
  int i,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  IndexT na_skip_num = asInteger(na_skip_num_);
  IndexT * ret = INTEGER(ret_);
  IndexT key;
  if (n) {
    R_Busy(1);
    for (i=0;i<na_skip_num;i++)
        ret[index[i]-1] = NA_INTEGER;
    if (na_skip_num<n) {
      key = 1;
      ret[index[na_skip_num]-1]= key;
      for(i=na_skip_num+1;i<n;i++) {
        if (sorted[i]!=sorted[i-1]) {
            key++;
        }
        ret[index[i]-1] = key;
      }
    }
    R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_orderrnk_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP nacount_
, SEXP ret_
)
{
  int i,j,pos,n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  double * ret = REAL(ret_);
  double avgrank;
  int nacount = asInteger(nacount_);
  int lasti;
  if (n) {
      R_Busy(1);
          for (i=0;i<nacount;i++)
            ret[index[i]-1] = NA_REAL;
          index += nacount;
          n -= nacount;
          lasti = 0;
          pos = index[0]-1;
          for(i=1;i<n;i++) {
            j = index[i]-1;
            if (table[pos]!=table[j]) {
                pos = j;
                avgrank = (lasti + 1 + i)/2.0;
                for (j=i-1;j>=lasti;j--)
                  ret[index[j]-1] = avgrank;
                lasti = i;
            }
          }
          avgrank = (lasti + 1 + i)/2.0;
          for (j=i-1;j>=lasti;j--)
            ret[index[j]-1] = avgrank;

      R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_sortorderrnk_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP nacount_
, SEXP ret_
)
{
  int i,j,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  double * ret = REAL(ret_);
  double avgrank;
  int nacount = asInteger(nacount_);
  int lasti;
  if (n) {
      R_Busy(1);
          for (i=0;i<nacount;i++)
            ret[index[i]-1] = NA_REAL;
          index += nacount;
          sorted += nacount;
          n -= nacount;
          lasti = 0;
          for(i=1;i<n;i++) {
            if (sorted[i]!=sorted[i-1]) {
                avgrank = (lasti + 1 + i)/2.0;
                for (j=i-1;j>=lasti;j--)
                  ret[index[j]-1] = avgrank;
                lasti = i;
            }
          }
          avgrank = (lasti + 1 + i)/2.0;
          for (j=i-1;j>=lasti;j--)
            ret[index[j]-1] = avgrank;
      R_Busy(0);
  }
  return ret_;
}




SEXP r_ram_integer64_orderdup_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP method_
, SEXP ret_
)
{
  int i,pos,n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  int method = asInteger(method_);
  int * ret = LOGICAL(ret_);
  ValueT lastval;
  if (n) {
      R_Busy(1);
      switch (method) {
        case 1:{
          for (i = 0; i < n; i++)
            ret[i]=TRUE;
          lastval = table[index[0]-1];
          ret[index[0]-1] = FALSE;
          for(i=1;i<n;i++) {
            pos = index[i]-1;
            if (table[pos]!=lastval) {
                ret[pos] = FALSE;
                lastval = table[pos];
            }
          }
          break;
        }
        case 2: {
          ValueT *bitflags = bitflags_alloc(n);
          lastval = table[index[0] - 1];
          bitflags_set(bitflags, index[0] - 1);
          for (i = 1; i < n; i++) {
            pos = index[i] - 1;
            if (table[pos] != lastval) {
              bitflags_set(bitflags, pos);
              lastval = table[pos];
            }
          }
          for (i = 0; i < n; i++)
            ret[i] = !bitflags_test(bitflags, i);
          break;
        }
        default:
          method=0;
      }
      R_Busy(0);
  }
  if (method==0)
    error("unimplemented method");
  return ret_;
}


SEXP r_ram_integer64_sortorderdup_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP method_
, SEXP ret_
)
{
  int i,n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  int method = asInteger(method_);
  int * ret = LOGICAL(ret_);
  if (n) {
      R_Busy(1);
      switch (method) {
        case 1:{
          for (i = 0; i < n; i++)
            ret[i]=TRUE;
          ret[index[0]-1] = FALSE;
          for(i=1;i<n;i++) {
            if (sorted[i]!=sorted[i-1]) {
                ret[index[i]-1] = FALSE;
            }
          }
          break;
        }
        case 2: {
          ValueT *bitflags = bitflags_alloc(n);
          bitflags_set(bitflags, index[0] - 1);
          for (i = 1; i < n; i++) {
            if (sorted[i] != sorted[i - 1]) {
              bitflags_set(bitflags, index[i] - 1);
            }
          }
          for (i = 0; i < n; i++)
            ret[i] = !bitflags_test(bitflags, i);
          break;
        }
        default:
          method=0;
      }
      R_Busy(0);
  }
  if (method==0)
    error("unimplemented method");
  return ret_;
}


/* experimental: all origpos at which we have ties */
SEXP r_ram_integer64_sortordertie_asc(
  SEXP sorted_            /* somehow sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP ret_
)
{
  int i, j, n = LENGTH(sorted_);
  ValueT *sorted = (ValueT *) REAL(sorted_);
  IndexT *index = INTEGER(order_);
  IndexT *ret = INTEGER(ret_);

  if (n) {
    R_Busy(1);
    ValueT *bitflags = bitflags_alloc(n);
    j = 0;
    for (i = 1; i < n; i++)
      if (sorted[i] != sorted[j]) {
        if (i > j + 1) {
          for (; j < i; j++)
            bitflags_set(bitflags, index[j] - 1);
        } else {
          j = i;
        }
      }
    if (i > j + 1) {
      for (; j < i; j++)
        bitflags_set(bitflags, index[j] - 1);
    }
    j = 0;
    for (i = 0; i < n; i++)
      if (bitflags_test(bitflags, i))
        ret[j++] = i + 1;
    R_Busy(0);
  }
  return ret_;
}


SEXP r_ram_integer64_ordertie_asc(
  SEXP table_            /* sorted table vector */
, SEXP order_            /* sorted table vector */
, SEXP ret_
)
{
  int i, j, pos, n = LENGTH(table_);
  ValueT *table = (ValueT *) REAL(table_);
  IndexT *index = INTEGER(order_);
  IndexT *ret = INTEGER(ret_);
  if (n) {
    R_Busy(1);
    ValueT *bitflags = bitflags_alloc(n);
    j = 0;
    pos = index[0] - 1;
    for (i = 1; i < n; i++)
      if (table[index[i] - 1] != table[pos]) {
        if (i > j + 1) {
          for (; j < i; j++)
            bitflags_set(bitflags, index[j] - 1);
        } else {
          j = i;
        }
        pos = index[i] - 1;
      }
    if (i > j + 1) {
      for (; j < i; j++)
        bitflags_set(bitflags, index[j] - 1);
    }
    j = 0;
    for (i = 0; i < n; i++)
      if (bitflags_test(bitflags, i))
        ret[j++] = i + 1;

    R_Busy(0);
  }
  return ret_;
}

SEXP r_ram_integer64_sortsrt(
  SEXP x_            /* sorted data vector */
, SEXP na_count_     /* logical scalar */
, SEXP na_last_      /* logical scalar */
, SEXP decreasing_   /* logical scalar */
, SEXP ret_            /* logical scalar */
)
{
  R_Busy(1);

  int i,j,l,r,n = LENGTH(x_);
  int na_count   = asInteger(na_count_);
  int na_last    = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  ValueT *sorted;
  sorted = (ValueT *) REAL(x_);
  ValueT *ret;
  ret = (ValueT *) REAL(ret_);

  if (na_last) {
    for (i=0,j=n-na_count;i<na_count;i++,j++)
        ret[j] = sorted[i];
  } else{
    for (i=0,j=0;i<na_count;i++,j++)
        ret[j] = sorted[i];
    ret += na_count;
  }
  sorted += na_count;
  n = n - na_count;

  if (decreasing) {
      for(l=n-2,r=n-1,j=0;l>=0;l--)
        if (sorted[l]!=sorted[r]) {
            for (i=l+1;i<=r;i++,j++)
                ret[j] = sorted[i];
            r=l;
        }
            for (i=l+1;i<=r;i++,j++)
                ret[j] = sorted[i];
  } else{
    for (i=0,j=0;i<n;i++,j++)
        ret[j] = sorted[i];
  }

  R_Busy(0);
  return ret_;
}

SEXP r_ram_integer64_sortorderord(
  SEXP x_            /* sorted data vector */
, SEXP index_        /* index vector */
, SEXP na_count_     /* logical scalar */
, SEXP na_last_      /* logical scalar */
, SEXP decreasing_   /* logical scalar */
, SEXP ret_            /* logical scalar */
)
{
  R_Busy(1);

  int i,j,l,r,n = LENGTH(x_);
  int na_count   = asInteger(na_count_);
  int na_last    = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  ValueT *sorted;
  sorted = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);
  IndexT *ret = INTEGER(ret_);

  if (na_last) {
    for (i=0,j=n-na_count;i<na_count;i++,j++)
        ret[j] = index[i];
  } else{
    for (i=0,j=0;i<na_count;i++,j++)
        ret[j] = index[i];
    ret += na_count;
  }
  index += na_count;
  n = n - na_count;

  if (decreasing) {
      sorted += na_count;
      for(l=n-2,r=n-1,j=0;l>=0;l--)
        if (sorted[l]!=sorted[r]) {
            for (i=l+1;i<=r;i++,j++)
                ret[j] = index[i];
            r=l;
        }
            for (i=l+1;i<=r;i++,j++)
                ret[j] = index[i];
  } else{
    for (i=0,j=0;i<n;i++,j++)
        ret[j] = index[i];
  }

  R_Busy(0);
  return ret_;
}

SEXP r_ram_integer64_orderord(
  SEXP x_            /* sorted data vector */
, SEXP index_        /* index vector */
, SEXP na_count_     /* logical scalar */
, SEXP na_last_      /* logical scalar */
, SEXP decreasing_   /* logical scalar */
, SEXP ret_            /* logical scalar */
)
{
  R_Busy(1);

  int i,j,l,r,n = LENGTH(x_);
  int na_count   = asInteger(na_count_);
  int na_last    = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  ValueT *data;
  data = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);
  IndexT *ret = INTEGER(ret_);

  if (na_last) {
    for (i=0,j=n-na_count;i<na_count;i++,j++)
        ret[j] = index[i];
  } else{
    for (i=0,j=0;i<na_count;i++,j++)
        ret[j] = index[i];
    ret += na_count;
  }
  index += na_count;
  n = n - na_count;

  if (decreasing) {
      for(l=n-2,r=n-1,j=0;l>=0;l--)
        if (data[index[l] - 1]!=data[index[r] - 1]) {
            for (i=l+1;i<=r;i++,j++)
                ret[j] = index[i];
            r=l;
        }
            for (i=l+1;i<=r;i++,j++)
                ret[j] = index[i];
  } else{
    for (i=0,j=0;i<n;i++,j++)
        ret[j] = index[i];
  }

  R_Busy(0);
  return ret_;
}

SEXP r_ram_integer64_shellsort(
  SEXP x_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);

  if (decreasing) {
    ram_integer64_shellsort_desc(data, 0, n - 1);
  } else {
    ram_integer64_shellsort_asc(data, 0, n - 1);
  }

  int ret = ram_integer64_fixsortNA(
    data, n,
    has_na,
    na_last,
    decreasing
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_shellsortorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);

  if (decreasing) {
    ram_integer64_shellsortorder_desc(data, index, 0, n - 1);
  } else {
    ram_integer64_shellsortorder_asc(data, index, 0, n - 1);
  }

  int ret = ram_integer64_fixsortorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    0
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_shellorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);

  for (int i = 0; i < n; i++) {
    index[i]--;
  }

  if (decreasing) {
    ram_integer64_shellorder_desc(data, index, 0, n - 1);
  } else {
    ram_integer64_shellorder_asc(data, index, 0, n - 1);
  }

  int ret = ram_integer64_fixorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    0
  );

  for (int i = 0; i < n; i++) {
    index[i]++;
  }

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_mergesort(
  SEXP x_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);
  ValueT *auxdata = (ValueT *) R_alloc(n, sizeof(ValueT));

  for (int i = 0; i < n; i++) {
    auxdata[i] = data[i];
  }

  if (decreasing) {
    ram_integer64_mergesort_desc_rec(data, auxdata, 0, n - 1);
  } else {
    ram_integer64_mergesort_asc_rec(data, auxdata, 0, n - 1);
  }

  int ret = ram_integer64_fixsortNA(
    data, n,
    has_na,
    na_last,
    decreasing
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_mergesortorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  R_Busy(1);
  IndexT *index = INTEGER(index_);
  IndexT *auxindex = (IndexT *) R_alloc(n, sizeof(IndexT));
  ValueT *data = (ValueT *) REAL(x_);
  ValueT *auxdata = (ValueT *) R_alloc(n, sizeof(ValueT));

  for (int i = 0; i < n; i++) {
    auxindex[i] = index[i];
    auxdata[i] = data[i];
  }

  if (decreasing) {
    ram_integer64_mergesortorder_desc_rec(data, auxdata, index, auxindex, 0, n - 1);
  } else {
    ram_integer64_mergesortorder_asc_rec(data, auxdata, index, auxindex, 0, n - 1);
  }

  int ret = ram_integer64_fixsortorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    auxindex
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_mergeorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);
  IndexT *auxindex = (IndexT *) R_alloc(n, sizeof(IndexT));

  for (int i = 0; i < n; i++) {
    index[i]--;
  }
  for (int i = 0; i < n; i++) {
    auxindex[i] = index[i];
  }

  if (decreasing) {
    ram_integer64_mergeorder_desc_rec(data, index, auxindex, 0, n - 1);
  } else {
    ram_integer64_mergeorder_asc_rec(data, index, auxindex, 0, n - 1);
  }

  int ret = ram_integer64_fixorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    auxindex
  );

  for (int i = 0; i < n; i++) {
    index[i]++;
  }

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_quicksort(
  SEXP x_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_,
  SEXP restlevel_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);
  int restlevel = asInteger(restlevel_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);

  if (decreasing) {
    ram_integer64_quicksort_desc_intro(data, 0, n - 1, restlevel);
  } else {
    ram_integer64_quicksort_asc_intro(data, 0, n - 1, restlevel);
  }

  int ret = ram_integer64_fixsortNA(
    data, n,
    has_na,
    na_last,
    decreasing
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_quicksortorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_,
  SEXP restlevel_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);
  int restlevel = asInteger(restlevel_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);

  if (decreasing) {
    ram_integer64_quicksortorder_desc_intro(data, index, 0, n - 1, restlevel);
  } else {
    ram_integer64_quicksortorder_asc_intro(data, index, 0, n - 1, restlevel);
  }

  int ret = ram_integer64_fixsortorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    0
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_quickorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_,
  SEXP restlevel_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  int n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);
  int restlevel = asInteger(restlevel_);

  R_Busy(1);
  ValueT *data = (ValueT *) REAL(x_);
  IndexT *index = INTEGER(index_);

  for (int i = 0; i < n; i++) {
    index[i]--;
  }

  if (decreasing) {
    ram_integer64_quickorder_desc_intro(data, index, 0, n - 1, restlevel);
  } else {
    ram_integer64_quickorder_asc_intro(data, index, 0, n - 1, restlevel);
  }

  int ret = ram_integer64_fixorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    0
  );

  for (int i = 0; i < n; i++) {
    index[i]++;
  }

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_radixsort(
  SEXP x_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_,
  SEXP radixbits_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  R_Busy(1);
  IndexT n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);
  int radixbits = asInteger(radixbits_);
  int nradixes = 64 / radixbits;

  ValueT *data = (ValueT *) REAL(x_);
  ValueT *auxdata = (ValueT *) R_alloc(n, sizeof(ValueT));

  IndexT *stats = (IndexT *) R_alloc(nradixes * (pow(2, radixbits) + 1), sizeof(IndexT));
  IndexT **pstats = (IndexT **) R_alloc(nradixes, sizeof(IndexT *));

  ram_integer64_radixsort(
    (UValueT *) data,
    (UValueT *) auxdata,
    stats,
    pstats,
    n,
    nradixes,
    radixbits,
    decreasing
  );
  int ret = ram_integer64_fixsortNA(
    data, n,
    has_na,
    na_last,
    decreasing
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_radixsortorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_,
  SEXP radixbits_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  R_Busy(1);
  IndexT n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);
  int radixbits = asInteger(radixbits_);
  int nradixes = 64 / radixbits;

  IndexT *index = INTEGER(index_);
  IndexT *auxindex = (IndexT *) R_alloc(n, sizeof(IndexT));
  ValueT *data = (ValueT *) REAL(x_);
  ValueT *auxdata = (ValueT *) R_alloc(n, sizeof(ValueT));

  IndexT *stats = (IndexT *) R_alloc(nradixes * (pow(2, radixbits) + 1), sizeof(IndexT));
  IndexT **pstats = (IndexT **) R_alloc(nradixes, sizeof(IndexT *));

  ram_integer64_radixsortorder(
    (UValueT *) data,
    (UValueT *) auxdata,
    index,
    auxindex,
    stats,
    pstats,
    n,
    nradixes,
    radixbits,
    decreasing
  );
  int ret = ram_integer64_fixsortorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    auxindex
  );

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}

SEXP r_ram_integer64_radixorder(
  SEXP x_,
  SEXP index_,
  SEXP has_na_,
  SEXP na_last_,
  SEXP decreasing_,
  SEXP radixbits_
) {
  SEXP ret_;
  PROTECT(ret_ = allocVector(INTSXP, 1));

  R_Busy(1);
  IndexT n = LENGTH(x_);
  int has_na = asLogical(has_na_);
  int na_last = asLogical(na_last_);
  int decreasing = asLogical(decreasing_);
  int radixbits = asInteger(radixbits_);
  int nradixes = 64 / radixbits;

  IndexT *index = INTEGER(index_);
  IndexT *auxindex = (IndexT *) R_alloc(n, sizeof(IndexT));
  ValueT *data = (ValueT *) REAL(x_);

  IndexT *stats = (IndexT *) R_alloc(nradixes * (pow(2, radixbits) + 1), sizeof(IndexT));
  IndexT **pstats = (IndexT **) R_alloc(nradixes, sizeof(IndexT *));

  for (int i = 0; i < n; i++) {
    index[i]--;
  }
  ram_integer64_radixorder(
    (UValueT *) data,
    index,
    auxindex,
    stats,
    pstats,
    n,
    nradixes,
    radixbits,
    decreasing
  );
  int ret = ram_integer64_fixorderNA(
    data, index, n,
    has_na,
    na_last,
    decreasing,
    auxindex
  );

  for (int i = 0; i < n; i++) {
    index[i]++;
  }

  INTEGER(ret_)[0] = ret;
  R_Busy(0);
  UNPROTECT(1);
  return ret_;
}
