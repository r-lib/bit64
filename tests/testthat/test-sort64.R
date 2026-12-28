test_that("order basics work", {
  x = as.integer64(c(2L, 4L, 3L))
  expect_identical(order(x), c(1L, 3L, 2L))
  expect_identical(order(x, decreasing=TRUE), c(2L, 3L, 1L))

  x = c(x, NA_integer64_)
  expect_identical(order(x), c(1L, 3L, 2L, 4L))
  expect_identical(order(x, decreasing=TRUE), c(2L, 3L, 1L, 4L))
  expect_identical(order(x, na.last=FALSE), c(4L, 1L, 3L, 2L))
  expect_identical(order(x, na.last=FALSE, decreasing=TRUE), c(4L, 2L, 3L, 1L))
})

# adapted from old if(FALSE) region which used 10000000L to benchmark
local({
  withr::local_seed(348594L)

  x <- as.integer64(c(sample.int(10L), NA))
  sortordercache(x)

  with_parameters_test_that(
    "ramorder and sortordercache work for na.last={na.last}, decreasing={decreasing}",
    expect_identical(
      order(x, na.last=na.last, decreasing=decreasing),
      {
        xo = seq_along(x)[]
        bit::ramorder(x, xo, na.last=na.last, decreasing=decreasing)
        xo
      }
    ),
    .cases = expand.grid(na.last = c(FALSE, TRUE), decreasing = c(FALSE, TRUE))
  )
})

with_parameters_test_that(
  "sorting methods for integer64 work",
  {
    sort_fn = getExportedValue("bit", sort_function)
    x = as.integer64(1:10)

    na_entries = rep(NA_integer64_, n_missing)
    y = sample(c(x, if (duplicates) x[1L], na_entries))
    expect_identical(sort_fn(y, decreasing=decreasing, na.last=na.last), n_missing)
    expected_value = c(
      if (na.last) integer64() else na_entries,
      if (duplicates && !decreasing) x[1L],
      if (decreasing) rev(x) else x,
      if (duplicates && decreasing) x[1L],
      if (na.last) na_entries else integer64()
    )
    expect_identical(y, expected_value)
  },
  .cases = expand.grid(
    sort_function = c(
      "mergesort",
      "quicksort",
      "radixsort",
      "ramsort",
      "shellsort"
    ),
    na.last = c(FALSE, TRUE),
    decreasing = c(FALSE, TRUE),
    duplicates = c(FALSE, TRUE),
    n_missing = 0:2,
    stringsAsFactors = FALSE
  )
)

with_parameters_test_that(
  "order methods for integer64 work",
  {
    order_fn = getExportedValue("bit", order_function)
    x = as.integer64(1:10)

    na_entries = rep(NA_integer64_, n_missing)
    y = sample(c(x, if (duplicates) x[1L], na_entries))
    i = seq_along(y)[]
    expect_identical(order_fn(y, i, decreasing=decreasing, na.last=na.last), n_missing)
    expected_value = c(
      if (na.last) integer64() else na_entries,
      if (duplicates && !decreasing) x[1L],
      if (decreasing) rev(x) else x,
      if (duplicates && decreasing) x[1L],
      if (na.last) na_entries else integer64()
    )
    expect_identical(y[i], expected_value)
  },
  .cases = expand.grid(
    order_function = c(
      "mergeorder",
      "quickorder",
      "radixorder",
      "ramorder",
      "shellorder"
    ),
    na.last = c(FALSE, TRUE),
    decreasing = c(FALSE, TRUE),
    duplicates = c(FALSE, TRUE),
    n_missing = 0:2,
    stringsAsFactors = FALSE
  )
)

with_parameters_test_that(
  "sortorder methods for integer64 work",
  {
    sortorder_fn = getExportedValue("bit", sortorder_function)
    x = as.integer64(1:10)

    na_entries = rep(NA_integer64_, n_missing)
    y = sample(c(x, if (duplicates) x[1L], na_entries))
    y_orig = bit::clone(y)
    i = seq_along(y)[]
    expect_identical(sortorder_fn(y, i, decreasing=decreasing, na.last=na.last), n_missing)
    expected_value = c(
      if (na.last) integer64() else na_entries,
      if (duplicates && !decreasing) x[1L],
      if (decreasing) rev(x) else x,
      if (duplicates && decreasing) x[1L],
      if (na.last) na_entries else integer64()
    )
    info = sprintf(
      "(na.last, decreasing, duplicates, n_missing)=(%s, %s, %s, %d)",
      na.last, decreasing, duplicates, n_missing
    )
    expect_identical(y, expected_value, info=info)
    expect_identical(y_orig[i], expected_value, info=info)
  },
  .cases = expand.grid(
    sortorder_function = c(
      "mergesortorder",
      "quicksortorder",
      "radixsortorder",
      "ramsortorder",
      "shellsortorder"
    ),
    na.last = c(FALSE, TRUE),
    decreasing = c(FALSE, TRUE),
    duplicates = c(FALSE, TRUE),
    n_missing = 0:2,
    stringsAsFactors = FALSE
  )
)

test_that("Explicit algorithm dispatch hits C-level fallbacks and edge cases", {
  # The C code contains specific implementations for shellsort, mergesort, and
  # quicksort. ramsort() dispatches based on heuristics, so we must call the
  # exported algorithm-specific functions directly to ensure coverage of
  # specific C routines (like ram_integer64_sortmerge_desc).

  # We use a vector size likely to trigger partition loops but small enough to
  # be manageable.
  set.seed(42L)
  x_base = as.integer64(sample.int(1000L, 500L))
  x_dups = as.integer64(sample(c(1:5, NA), 500L, replace=TRUE)) # High duplicate count for pivot logic

  # --- Target: ram_integer64_sortmerge_desc (Image 1) ---
  # These lines are only hit when mergesort is forced into descending mode.
  # ramsort only selects mergesort for small vectors (< 2048), but we force it here.

  x = bit::clone(x_base)
  expect_identical(
    bit::mergesort(x, decreasing=TRUE),
    0L # No NAs
  )
  expect_identical(x, as.integer64(sort(as.integer(x_base), decreasing=TRUE)))

  # Verify mergesortorder and mergeorder descending paths
  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::mergesortorder(x, i, decreasing=TRUE)
  expect_identical(x, as.integer64(sort(as.integer(x_base), decreasing=TRUE)))
  expect_identical(x_base[i], as.integer64(sort(as.integer(x_base), decreasing=TRUE)))

  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::mergeorder(x, i, decreasing=TRUE)
  expect_identical(x[i], as.integer64(sort(as.integer(x_base), decreasing=TRUE)))

  # --- Target: ram_integer64_quicksort_..._intro (Shellsort fallback) ---
  # The C code switches from Quicksort to Shellsort if recursion depth (restlevel)
  # is exhausted. We force this by setting restlevel=0.

  x = bit::clone(x_base)
  # restlevel=0 forces immediate switch to ram_integer64_shellsort_asc/desc
  bit::quicksort(x, restlevel=0L)
  expect_identical(x, as.integer64(sort(as.integer(x_base))))

  x = bit::clone(x_base)
  bit::quicksort(x, decreasing=TRUE, restlevel=0L)
  expect_identical(x, as.integer64(sort(as.integer(x_base), decreasing=TRUE)))

  # --- Target: Quicksort Partitioning Loops (Image 2 & 3) ---
  # The 'no_sentinels' loops (lines 790+) have complex break conditions.
  # We need to test:
  # 1. Already sorted data (triggers specific pivot movements)
  # 2. Reverse sorted data
  # 3. All duplicates (triggers the "j<=i" breaks in the partition loops)

  # Case: Sorted input
  x_sorted = as.integer64(1:100)
  x = bit::clone(x_sorted)
  bit::quicksort(x, optimize="memory") # Force quicksort
  expect_identical(x, x_sorted)

  # Case: Reverse sorted input (Descending sort on Ascending data and vice versa)
  x_rev = as.integer64(100:1)
  x = bit::clone(x_rev)
  bit::quicksort(x, decreasing=FALSE, optimize="memory")
  expect_identical(x, x_sorted)

  # Case: All duplicates (High stress on partitioning equal values)
  x_all_dups = as.integer64(rep(10L, 50L))
  x = bit::clone(x_all_dups)
  bit::quicksort(x, optimize="memory")
  expect_identical(x, x_all_dups)

  # Case: High duplicates with NAs (verify pivot selection with NAs present)
  x = bit::clone(x_dups)
  bit::quicksort(x, optimize="memory", has.na=TRUE)
  expect_true(bit::is.sorted(x))
})

test_that("Specific sortorder/order variants for Quicksort coverage", {
  # Covering ram_integer64_quickorderpart_... and insertion fallbacks
  x_base = as.integer64(sample.int(100L, 50L))

  # quicksortorder descending
  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::quicksortorder(x, i, decreasing=TRUE)
  expect_identical(x, as.integer64(sort(as.integer(x_base), decreasing=TRUE)))
  expect_identical(x_base[i], as.integer64(sort(as.integer(x_base), decreasing=TRUE)))

  # quickorder descending (modifies i, not x)
  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::quickorder(x, i, decreasing=TRUE)
  expect_identical(x[i], as.integer64(sort(as.integer(x_base), decreasing=TRUE)))
})

test_that("Shellsort direct invocation", {
  # While quicksort falls back to shellsort, we can also invoke it directly
  # to ensure the 'shellsort_desc' and 'shellsortorder' paths are clean.
  x_base = as.integer64(sample.int(100L, 50L))

  x = bit::clone(x_base)
  bit::shellsort(x, decreasing=TRUE)
  expect_identical(x, as.integer64(sort(as.integer(x_base), decreasing=TRUE)))

  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::shellorder(x, i, decreasing=FALSE)
  expect_identical(x[i], as.integer64(sort(as.integer(x_base))))

  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::shellsortorder(x, i, decreasing=FALSE)
  expect_identical(x, as.integer64(sort(as.integer(x_base))))
  expect_identical(x_base[i], as.integer64(sort(as.integer(x_base))))

  x = bit::clone(x_base)
  i = seq_along(x)[]
  bit::shellsortorder(x, i, decreasing=TRUE)
  expect_identical(x, as.integer64(sort(as.integer(x_base), decreasing=TRUE)))
  expect_identical(x_base[i], as.integer64(sort(as.integer(x_base), decreasing=TRUE)))
})

test_that("Corner cases for partitioning logic", {
  # Single element and empty vectors often trip up "do { ... } while" or sentinel loops

  # Case 1: Empty
  x_empty = integer64()
  x = bit::clone(x_empty)
  # bit::quicksort returns the NA count (0L), and modifies 'x' in-place
  expect_identical(bit::quicksort(x), 0L)
  expect_identical(x, x_empty)
  expect_identical(bit::quicksort(x, decreasing = TRUE), 0L)
  expect_identical(x, x_empty)

  # Add explicit tests for shellsort variants with empty vectors
  expect_identical(bit::shellsort(x_empty), 0L)
  expect_identical(bit::shellsort(x_empty, decreasing = TRUE), 0L)
  expect_identical(bit::shellsortorder(x_empty, integer(0L)), 0L)
  expect_identical(bit::shellsortorder(x_empty, integer(0L), decreasing = TRUE), 0L)
  expect_identical(bit::shellorder(x_empty, integer(0L)), 0L)
  expect_identical(bit::shellorder(x_empty, integer(0L), decreasing = TRUE), 0L)

  # Case 2: Single Element
  x_single = as.integer64(1L)
  x = bit::clone(x_single)
  expect_identical(bit::quicksort(x), 0L)
  expect_identical(x, x_single)

  # Case 3: Pair (swap required)
  x_pair = as.integer64(c(2L, 1L))
  x = bit::clone(x_pair)
  expect_identical(bit::quicksort(x), 0L)
  expect_identical(x, as.integer64(c(1L, 2L)))
})

local({
  x_base = as.integer64(sample(c(1:100, 2L^30L, 2L^60L), 200L, replace = TRUE))

  # Group 1: sort (takes x)
  with_parameters_test_that(
    "radixsort works with radixbits={radixbits}",
    {
      x = bit::clone(x_base)
      bit::radixsort(x, radixbits = radixbits)
      expect_identical(x, as.integer64(sort(x_base)))
    },
    .cases = expand.grid(radixbits = c(1L, 2L, 4L, 8L, 16L))
  )

  # Group 2: order/sortorder (takes x, i)
  with_parameters_test_that(
    "{fun_name} works with radixbits={radixbits}",
    {
      x = bit::clone(x_base)
      i = seq_along(x)[]
      getExportedValue(fun_name, ns="bit")(x, i, radixbits = radixbits)

      # Check x (sortorder modifies x, order does not)
      if (fun_name == "radixsortorder") {
        expect_identical(x, as.integer64(sort(x_base)))
      } else {
        expect_identical(x, x_base)
      }
      # Check i
      expect_identical(x_base[i], as.integer64(sort(x_base)))
    },
    .cases = expand.grid(
      radixbits = c(1L, 2L, 4L, 8L, 16L),
      fun_name = c("radixorder", "radixsortorder"),
      stringsAsFactors = FALSE
    )
  )
})

local({
  x_small = as.integer64(sample.int(15L))
  x_large = as.integer64(sample.int(100L))

  # Group 1: quicksort (takes x)
  with_parameters_test_that(
    "quicksort handles restlevel={restlevel} and decreasing={decreasing}",
    {
      target_x = if (is.na(restlevel)) x_small else x_large
      x = bit::clone(target_x)

      args = list(x = x, decreasing = decreasing)
      if (!is.na(restlevel)) args$restlevel = restlevel

      do.call(bit::quicksort, args)

      expect_identical(x, as.integer64(sort(target_x, decreasing = decreasing)))
    },
    .cases = expand.grid(
      decreasing = c(TRUE, FALSE),
      restlevel = c(NA_integer_, 0L)
    )
  )

  # Group 2: quicksortorder/quickorder (takes x, i)
  with_parameters_test_that(
    "{fun_name} handles restlevel={restlevel} and decreasing={decreasing}",
    {
      target_x = if (is.na(restlevel)) x_small else x_large
      sorted_target = as.integer64(sort(target_x, decreasing = decreasing))

      x = bit::clone(target_x)
      i = seq_along(x)[]

      args = list(x = x, i = i, decreasing = decreasing)
      if (!is.na(restlevel)) args$restlevel = restlevel

      do.call(getExportedValue(fun_name, ns="bit"), args)

      if (fun_name == "quicksortorder") {
        # quicksortorder: x is modified in-place to be sorted
        expect_identical(x, sorted_target)
        # i is modified to represent the order of the *original* x
        expect_identical(target_x[i], sorted_target)
      } else {
        # quickorder: x is NOT modified; x[i] yields the sorted sequence
        expect_identical(x[i], sorted_target)
      }
    },
    .cases = expand.grid(
      decreasing = c(TRUE, FALSE),
      restlevel = c(NA_integer_, 0L),
      fun_name = c("quicksortorder", "quickorder"),
      stringsAsFactors = FALSE
    )
  )
})

# We test permutations of 1:3 to ensure every branch of the ternary median selector is hit
with_parameters_test_that(
  "quickorder correctly sorts permutation {toString(perm)}",
  {
    x_base = as.integer64(perm)
    x = bit::clone(x_base)
    i = seq_along(x)[]
    bit::quickorder(x, i)
    expect_identical(x[i], as.integer64(1:3))
  },
  .cases = data.frame(
    # List columns are tricky in data.frame, constructing manually or via list wrapping
    perm = I(list(
      c(1L, 2L, 3L), c(1L, 3L, 2L), c(2L, 1L, 3L),
      c(2L, 3L, 1L), c(3L, 1L, 2L), c(3L, 2L, 1L)
    ))
  )
)

local({
  # Cases covering scanners running past bounds or extreme pivots
  cases_list = list(
    sorted = as.integer64(1:50),
    rev_sorted = as.integer64(50:1),
    all_equal = as.integer64(rep(10L, 50L))
  )

  with_parameters_test_that(
    "{fun_name} handles {case_name} input (decreasing={decreasing})",
    {
      val = cases_list[[case_name]]
      x = bit::clone(val)

      if (fun_name == "quicksort") {
        bit::quicksort(x, decreasing = decreasing)
        expected = as.integer64(sort(val, decreasing = decreasing))
        expect_identical(x, expected)
      } else {
        i = seq_along(x)[]
        bit::quicksortorder(x, i, decreasing = decreasing)
        expected = as.integer64(sort(val, decreasing = decreasing))
        expect_identical(x, expected)
      }
    },
    .cases = expand.grid(
      case_name = c("sorted", "rev_sorted", "all_equal"),
      decreasing = c(TRUE, FALSE),
      fun_name = c("quicksort", "quicksortorder"),
      stringsAsFactors = FALSE
    )
  )
})

test_that("ramsort/ramsortorder/ramorder dispatch and VERBOSE", {
  x = as.integer64(c(2L, 1L, 3L))

  # ramsort optimize="memory" (dispatches to quicksort)
  x1 = bit::clone(x)
  expect_output(
    bit::ramsort(x1, optimize="memory", VERBOSE=TRUE),
    "ramsort selected quicksort"
  )
  expect_identical(x1, as.integer64(c(1L, 2L, 3L)))

  # ramsort with names (dispatches to ramsortorder or quicksortorder)
  x_names = as.integer64(c(2L, 1L, 3L))
  names(x_names) = c("b", "a", "c")

  x2 = bit::clone(x_names)
  expect_output(
    bit::ramsort(x2, stable=TRUE, VERBOSE=TRUE),
    "ramsortorder selected mergesortorder"
  )
  expected_x2 = as.integer64(c(1L, 2L, 3L))
  names(expected_x2) = c("a", "b", "c")
  expect_identical(x2, expected_x2)

  x3 = bit::clone(x_names)
  expect_output(
    bit::ramsort(x3, stable=FALSE, optimize="memory", VERBOSE=TRUE),
    "ramsort selected quicksortorder"
  )
  expect_identical(x3, expected_x2)

  # ramsortorder stable=FALSE, optimize="memory" (dispatches to quicksortorder)
  x4 = bit::clone(x)
  i4 = seq_along(x4)[]
  expect_output(
    bit::ramsortorder(x4, i4, stable=FALSE, optimize="memory", VERBOSE=TRUE),
    "ramsortorder selected quicksortorder"
  )

  # ramorder stable=FALSE (dispatches to quickorder)
  x5 = bit::clone(x)
  i5 = seq_along(x5)[]
  expect_output(
    bit::ramorder(x5, i5, stable=FALSE, VERBOSE=TRUE),
    "ramorder selected quickorder"
  )
})

test_that("sort.integer64 and order.integer64 with cache", {
  x = as.integer64(c(3L, 1L, 2L))

  # 1. sort with sortcache
  x_sort_cached = bit::clone(x)
  sortcache(x_sort_cached)
  expect_identical(sort(x_sort_cached), as.integer64(1:3))
  expect_identical(sort(x_sort_cached, decreasing=TRUE), as.integer64(3:1))

  # 2. sort with ordercache (has 'order' but not 'sort')
  x_order_cached = bit::clone(x)
  ordercache(x_order_cached)
  expect_identical(sort(x_order_cached), as.integer64(1:3))
  expect_identical(sort(x_order_cached, decreasing=TRUE), as.integer64(3:1))

  # 3a. order with ordercache only (has order, no sort)
  x_oc = bit::clone(x)
  ordercache(x_oc)
  expect_identical(order(x_oc), c(2L, 3L, 1L))
  expect_identical(order(x_oc, decreasing=TRUE), c(1L, 3L, 2L))

  # 3c. order with ordercache only (has order, no sort) - with NAs (Issue #340)
  x_na = as.integer64(c(3L, NA, 1L, NA, 2L))
  x_na_oc = bit::clone(x_na)
  ordercache(x_na_oc)
  expect_identical(order(x_na_oc, decreasing=TRUE), c(1L, 5L, 3L, 2L, 4L))

  # 3b. order with sortordercache (has both order and sort)
  x_soc = bit::clone(x)
  sortordercache(x_soc)
  expect_identical(order(x_soc), c(2L, 3L, 1L))
  expect_identical(order(x_soc, decreasing=TRUE), c(1L, 3L, 2L))
})

with_parameters_test_that(
  "ramsort/ramsortorder/ramorder correctness with stable={stable}, optimize={optimize}, n={n}",
  {

    x_base = as.integer64(sample(c(1:100, NA, 10L), n, replace=TRUE))

    # 1. ramsort
    x = bit::clone(x_base)
    bit::ramsort(x, stable=stable, optimize=optimize)
    expect_true(bit::is.sorted(x))

    # 2. ramsortorder
    x = bit::clone(x_base)
    i = seq_along(x)[]
    bit::ramsortorder(x, i, stable=stable, optimize=optimize)
    expect_true(bit::is.sorted(x))
    expect_identical(x_base[i], x)

    # 3. ramorder
    x = bit::clone(x_base)
    i = seq_along(x)[]
    bit::ramorder(x, i, stable=stable, optimize=optimize)
    expect_true(bit::is.sorted(x_base[i]))
  },
  .cases = expand.grid(
    n = c(200L, 3000L),
    stable = c(TRUE, FALSE),
    optimize = c("time", "memory"),
    stringsAsFactors = FALSE
  )
)

with_parameters_test_that(
  "sort and order correctness with stable={stable}, optimize={optimize}, n={n}",
  {
    x_base = as.integer64(sample(c(1:100, NA, 10L), n, replace=TRUE))

    # sort (NAs first to match is.sorted)
    s = sort(x_base, stable=stable, optimize=optimize, na.last=FALSE)
    expect_true(bit::is.sorted(s))

    # order (NAs first to match is.sorted)
    o = order(x_base, stable=stable, optimize=optimize, na.last=FALSE)
    expect_true(bit::is.sorted(x_base[o]))
  },
  .cases = expand.grid(
    n = c(200L, 3000L),
    stable = c(TRUE, FALSE),
    optimize = c("time", "memory"),
    stringsAsFactors = FALSE
  )
)

test_that("ramsort with names radix4sortorder dispatch", {
  n = 2100000L
  x_base = as.integer64(sample.int(100L, n, replace=TRUE))
  names(x_base) = as.character(seq_len(n))

  x = bit::clone(x_base)
  expect_output(
    bit::ramsort(x, stable=TRUE, optimize="time", VERBOSE=TRUE),
    "ramsortorder selected radix4sortorder"
  )
  expect_true(bit::is.sorted(x))
})

test_that("ramsort and ramsortorder radix4 dispatch (large vector)", {
  n = 16800000L
  x_base = as.integer64(sample.int(100L, n, replace=TRUE))

  # 1. ramsort (should trigger radix4sort)
  x = bit::clone(x_base)
  expect_output(
    bit::ramsort(x, stable=TRUE, optimize="time", VERBOSE=TRUE),
    "ramsort selected radix4sort"
  )
  expect_true(bit::is.sorted(x))

  # 2. ramsortorder (should trigger radix4sortorder)
  x = bit::clone(x_base)
  i = seq_along(x)[]
  expect_output(
    bit::ramsortorder(x, i, stable=TRUE, optimize="time", VERBOSE=TRUE),
    "ramsortorder selected radix4sortorder"
  )
  expect_true(bit::is.sorted(x))
})

with_parameters_test_that(
  "sorting/ordering S3 methods throw error on wrong length of i for {fun_name}",
  {
    x = as.integer64(c(1L, 2L, 3L))
    i_wrong_len = c(1L, 2L)
    expect_error(fun(x, i_wrong_len), "lengths of x and i don't match")
  },
  .cases = data.frame(
    fun_name = c(
      "shellsortorder", "shellorder", "mergeorder", "mergesortorder",
      "quicksortorder", "quickorder", "radixsortorder", "radixorder"
    ),
    fun = I(list(
      bit::shellsortorder, bit::shellorder, bit::mergeorder, bit::mergesortorder,
      bit::quicksortorder, bit::quickorder, bit::radixsortorder, bit::radixorder
    )),
    stringsAsFactors = FALSE
  )
)

with_parameters_test_that(
  "sorting/ordering S3 methods throw error if i is not integer for {fun_name}",
  {
    x = as.integer64(1:3)
    i_not_int = c(1.0, 2.0, 3.0)
    expect_error(fun(x, i_not_int), "i must be integer")
  },
  .cases = data.frame(
    fun_name = c(
      "shellsortorder", "shellorder", "mergeorder", "mergesortorder",
      "quicksortorder", "quickorder", "radixsortorder", "radixorder"
    ),
    fun = I(list(
      bit::shellsortorder, bit::shellorder, bit::mergeorder, bit::mergesortorder,
      bit::quicksortorder, bit::quickorder, bit::radixsortorder, bit::radixorder
    )),
    stringsAsFactors = FALSE
  )
)

test_that("radix S3 methods throw error on invalid radixbits", {
  x = as.integer64(1:3)
  expect_error(bit::radixsort(x, radixbits=3L), "radixbits.*%in%.*not TRUE")
  expect_error(bit::radixsortorder(x, seq_along(x), radixbits=3L), "radixbits.*%in%.*not TRUE")
  expect_error(bit::radixorder(x, seq_along(x), radixbits=3L), "radixbits.*%in%.*not TRUE")
})

test_that("ramsortorder and ramorder throw error on unsupported names", {
  x = as.integer64(1:3)
  x_names = x
  names(x_names) = c("a", "b", "c")
  i_names = seq_along(x)[]
  names(i_names) = c("a", "b", "c")

  expect_error(bit::ramsortorder(x_names, i_names), "names not supported")
  expect_error(bit::ramorder(x_names, seq_along(x)), "names not supported")
  expect_error(bit::ramorder(x, i_names), "names not supported")
})

with_parameters_test_that(
  "in-place ordering warns once for ALTREP indices in {fun_name}",
  {
    x <- as.integer64(c(3L, 1L, 2L))
    expect_warning(
      order_fun(bit::clone(x), seq_along(x)),
      "`seq_along(x)[]` (faster for compact sequences) or `c(i)`",
      fixed = TRUE
    )
    expect_no_warning(order_fun(bit::clone(x), seq_along(x)[]))

    oo <- seq_along(x)
    expect_warning(order_fun(bit::clone(x), oo), "`oo` is an ALTREP object", fixed = TRUE)
    idx <- seq_along(x)
    expect_warning(
      order_fun(bit::clone(x), idx),
      "`idx <- idx[]` (faster for compact sequences) or `idx <- c(idx)`",
      fixed = TRUE
    )
    idx <- seq_along(x)
    idx <- idx[]
    expect_no_warning(order_fun(bit::clone(x), idx))
    expect_identical(idx, c(2L, 3L, 1L))

    # Wrapper ALTREP (e.g. from sort()) warns and is unwrapped by c() or bound `+ 0L`
    w <- sort(c(3L, 1L, 2L))
    expect_warning(order_fun(bit::clone(x), w), "`w` is an ALTREP object", fixed = TRUE)
    w <- c(sort(c(3L, 1L, 2L)))
    expect_no_warning(order_fun(bit::clone(x), w))
    expect_identical(w, c(2L, 3L, 1L))
    w2 <- sort(c(3L, 1L, 2L))
    w2 <- w2 + 0L
    expect_no_warning(order_fun(bit::clone(x), w2))
    expect_identical(w2, c(2L, 3L, 1L))

    # Validation errors fire before any ALTREP warning
    expect_no_warning(expect_error(order_fun(bit::clone(x), 1:5), "lengths of x and i don't match", fixed = TRUE))
  },
  .cases = data.frame(
    fun_name = c(
      "ramorder", "ramsortorder",
      "shellorder", "shellsortorder",
      "mergeorder", "mergesortorder",
      "quickorder", "quicksortorder",
      "radixorder", "radixsortorder"
    ),
    order_fun = I(list(
      bit::ramorder, bit::ramsortorder,
      bit::shellorder, bit::shellsortorder,
      bit::mergeorder, bit::mergesortorder,
      bit::quickorder, bit::quicksortorder,
      bit::radixorder, bit::radixsortorder
    )),
    stringsAsFactors = FALSE
  )
)

test_that("ALTREP warning quotes non-syntactic index names cleanly", {
  x <- as.integer64(c(3L, 1L, 2L))
  `my index` <- seq_along(x)
  expect_warning(bit::ramorder(x, `my index`), "^`my index` is an ALTREP object")
})

test_that("order indices keep their values after serialization", {
  x <- as.integer64(c(3L, 1L, 2L))
  expected <- c(2L, 3L, 1L)
  roundtrip <- function(v) unserialize(serialize(v, NULL))

  expect_identical(roundtrip(order(x)), expected)
  expect_identical(roundtrip(order(x, optimize = "memory")), expected)
  expect_true(is.unsorted(order(x)))
  expect_identical(roundtrip(order(integer64())), integer())
})

with_parameters_test_that(
  "cached order indices keep their values after serialization ({cache_name})",
  {
    x <- as.integer64(c(3L, 1L, 2L))
    expected <- c(2L, 3L, 1L)
    roundtrip <- function(v) unserialize(serialize(v, NULL))

    cache_fun(x)
    expect_identical(roundtrip(order(x)), expected)
    expect_identical(roundtrip(cache(x)$order), expected)
    expect_identical(roundtrip(order(x, na.last = FALSE)), expected)
  },
  .cases = data.frame(
    cache_name = c("ordercache", "sortordercache"),
    cache_fun = I(list(ordercache, sortordercache)),
    stringsAsFactors = FALSE
  )
)
