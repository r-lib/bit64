# Minimal testthat masks for R before testthat support so that source(test_script) works

testthat_shim_env <- new.env()
patrick_shim_env <- new.env()
withr_shim_env <- new.env()

with(testthat_shim_env, {

test_that <- function(desc, code) {
  cat(sprintf("\nTEST: %s\n  ", desc))
  # Evaluate inside a function call so local_options()/local_seed()/defer() attach to this test frame.
  test_fn <- function() NULL
  body(test_fn) <- substitute(code)
  environment(test_fn) <- new.env(parent = parent.frame())
  tryCatch(
    test_fn(),
    skip = identity
  )
  cat("\n")
}

skip_if = function(cond, info) {
  if (!cond) return(invisible())
  e = simpleError(paste("Skipping:", info))
  class(e) = c("skip", class(e))
  stop(e)
}

skip_if_not_installed = function(pkg) {
  skip_if(!requireNamespace(pkg), paste(pkg, "is not installed"))
}

skip_if_not = function(cond, info) skip_if(!cond, info)

skip_unless_r = function(spec) {
  msg = paste("R version requirement not satisfied:", spec)
  spec = unlist(strsplit(trimws(spec), "\\s+"))
  skip_if_not(eval(parse(text = sprintf("getRversion() %s '%s'", spec[1L], spec[2L]))), msg)
}

expect_identical = function(x, y, tolerance = NULL, ignore_attr = NULL, info = character()) {
  if (!is.null(ignore_attr)) {
    attributes(x) = attributes(x)[!names(attributes(x)) %in% ignore_attr]
    attributes(y) = attributes(y)[!names(attributes(y)) %in% ignore_attr]
  }
  if (is.null(tolerance)) {
    # NB: some tests _do_ require identical() dispatch here.
    if (!identical(x, y)) {
      cat("all.equal(x, y, tolerance=0) result:\n")
      writeLines(paste0("  ", all.equal(x, y, tolerance=0)))
      cat("----\nx:\n")
      print(x)
      cat("----\ny:\n")
      print(y)
      stop("x and y are not identical.", if (length(info)) "\n", info)
    }
  } else {
    if (!isTRUE(all.equal(x, y, tolerance=tolerance))) {
      stop("x and y are not identical (within tolerance)", if (length(info)) "\n", info)
    }
  }
  cat(".")
  invisible(x)
}

expect_true = function(x) expect_identical(x, TRUE)
expect_all_true = function(x) { stopifnot(is.logical(x), !anyNA(x), all(x)); cat(".") }
expect_false = function(x) expect_identical(x, FALSE)

expect_null = function(x) expect_identical(x, NULL)

expect_setequal = function(x, y) expect_true(setequal(x, y))

expect_named = function(x, y) expect_identical(names(x), y)

expect_shape = function(x, ..., nrow=NULL, ncol=NULL, dim=NULL) {
  true_dim <- dim(x)
  if (!is.null(dim)) return(expect_identical(true_dim, dim))
  if (!is.null(ncol)) return(expect_identical(true_dim[2L], ncol))
  if (!is.null(nrow)) return(expect_identical(true_dim[1L], nrow))
}

expect_type = function(x, tp) expect_identical(typeof(x), tp)

expect_warning <- function(object, regexp = NULL, ...) {
  matched <- FALSE
  warnings <- character()
  e <- environment()
  withCallingHandlers({
    object
  }, warning = function(w) {
    msg <- conditionMessage(w)
    e$warnings <- c(e$warnings, msg)
    if (is.null(regexp) || (!e$matched && grepl(regexp, msg, ...))) {
      e$matched <- TRUE
      invokeRestart("muffleWarning")
    }
  })

  if (!length(warnings)) {
    stop("FAILURE: expect_warning() failed (no warning caught).")
  }

  if (is.null(regexp)) { cat("."); return(invisible()) }
  if (!matched) {
    stop(sprintf("FAILURE: expect_warning() regex mismatch.\n  Expected: %s\n  Actual: %s", regexp, toString(warnings)))
  }
  cat(".")
}

expect_no_warning <- function(object, ...) {
  tryCatch({
    object
  }, warning = function(w) {
    stop(sprintf("FAILURE: expect_no_warning() failed. Caught warning: %s", conditionMessage(w)))
  })
  cat(".")
}

expect_error = function(expr, msg, ...) {
  val = tryCatch(expr, error=identity)
  stopifnot(inherits(val, "error") && grepl(msg, conditionMessage(val), ...))
  cat(".")
}

expect_no_error = function(expr) {
  val = tryCatch(expr, error=identity)
  stopifnot(!inherits(val, "error"))
  cat(".")
}

expect_s3_class = function(x, kls, exact = FALSE) {
  stopifnot(!isS4(x))
  if (exact) {
    stopifnot(identical(class(x), kls))
  } else {
    stopifnot(inherits(x, kls))
  }
  cat(".")
}
expect_s4_class = function(x, kls) {
  stopifnot(isS4(x), inherits(x, kls))
  cat(".")
}
expect_length = function(x, l) expect_identical(length(x), l)

expect_output = function(expr, str, ...) {
  act = paste(capture.output(val <- expr), collapse="\n")
  stopifnot(grepl(str, act, ...))
  cat(".")
  invisible(val)
}

expect_match = function(x, pattern, ..., all=TRUE) {
  agg = if (all) base::all else any
  stopifnot(agg(grepl(pattern, x, ...)))
  cat(".")
  invisible(x)
}

expect_no_match = function(x, pattern, ...) {
  stopifnot(!any(grepl(pattern, x, ...)))
  cat(".")
  invisible(x)
}

pass = function() invisible()
fail = function(message) stop(message)

})

with(patrick_shim_env, {

# Handles both .cases data.frame and ... vector arguments
with_parameters_test_that <- function(desc, code, .cases = NULL, .interpret_glue = TRUE, ...) {
  cat(sprintf("\nPARAM TEST: %s\n", desc))
  code_expr <- substitute(code)  
  # If .cases is not provided, build it from ... (grid expansion)
  if (is.null(.cases)) {
    .cases = list(...)
    for (ii in seq_along(.cases)) if (is.list(.cases[[ii]])) .cases[[ii]] = I(.cases[[ii]])
    .cases = data.frame(.cases, stringsAsFactors=FALSE)
  }

  # Iterate over cases
  for (i in seq_len(nrow(.cases))) {
    # Create env for this specific case
    case_env <- new.env(parent = parent.frame())

    # Assign parameters into the environment
    row_vals <- .cases[i, , drop = FALSE]
    for (var_name in names(row_vals)) {
      assign(var_name, row_vals[[1, var_name]], envir = case_env) 
    }
    # Run each case inside its own function call so local_options()/local_seed()/defer() clean up per case.
    case_fn <- function() NULL
    body(case_fn) <- code_expr
    environment(case_fn) <- case_env
    tryCatch({
      case_fn()
      cat(".") # print dot for progress
    }, skip = function(s) {
      cat(sprintf("\nSKIPPED at case %d: %s\n", i, conditionMessage(s)))
    }, error = function(e) {
      cat(sprintf("\nFAILED at case %d: %s\n", i, conditionMessage(e)))
      cat("  Case parameters:\n")
      print(row_vals)
      stop(e)
    })
  }
  cat("\n")
}

})

with(withr_shim_env, {

with_options <- function(new_opts, code) {
  old_opts <- options(new_opts)
  on.exit(options(old_opts))
  force(code)
}

# local_options: Apply options, defer reset to parent frame
local_options <- function(new_opts) {
  old_opts <- options(new_opts)
  do.call(on.exit, list(substitute(options(x), list(x = old_opts)), add = TRUE), envir = parent.frame())
  invisible()
}

# seed handling: Save seed, set new seed, defer restore to parent frame
with_seed <- function(seed, expr) {
  # Check if global seed exists
  if (exists(".Random.seed", envir = .GlobalEnv)) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
    # Cleanup: restore the vector to global env
    cleanup <- substitute(assign(".Random.seed", val, envir = .GlobalEnv), list(val = old_seed))
  } else {
    # Cleanup: remove the seed if it didn't exist
    cleanup <- quote(rm(".Random.seed", envir = .GlobalEnv))
  }
  
  set.seed(seed)
  do.call(on.exit, list(cleanup, add = TRUE))
  expr
}

local_seed <- function(seed) {
  # Check if global seed exists
  if (exists(".Random.seed", envir = .GlobalEnv)) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
    # Cleanup: restore the vector to global env
    cleanup <- substitute(assign(".Random.seed", val, envir = .GlobalEnv), list(val = old_seed))
  } else {
    # Cleanup: remove the seed if it didn't exist
    cleanup <- quote(rm(".Random.seed", envir = .GlobalEnv))
  }
  
  set.seed(seed)
  do.call(on.exit, list(cleanup, add = TRUE), envir = parent.frame())
  invisible()
}

defer <- function(expr, envir = parent.frame()) {
  do.call(on.exit, list(substitute(expr), add = TRUE), envir = envir)
}

})

# Attach the shim so functions are available globally
attach(withr_shim_env); attach(testthat_shim_env); attach(patrick_shim_env)
rm(withr_shim_env, testthat_shim_env, patrick_shim_env)
