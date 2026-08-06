# ----------------------------------------------------------------- #
# Regression tests for two known invalidation defects.
#
# These tests assert the CORRECT behaviour, so they currently FAIL. They are
# skipped by default to keep CI green; run them with:
#
#     CACHER_TEST_KNOWN_DEFECTS=true Rscript -e 'devtools::test()'
#
# When a defect is fixed, delete its skip_known_defect() call so the test
# becomes a permanent regression guard.
#
# Both defects were found by a systematic perturbation study: sixteen classes
# of change (arguments, defaults, function bodies, globals, helpers at one and
# two hops, file contents, directory membership, package versions, environment
# variables, R options, explicit dependencies) applied to a five-node pipeline,
# scoring which nodes re-executed against which nodes needed to.
# ----------------------------------------------------------------- #

skip_known_defect <- function(id) {
  if (!identical(Sys.getenv("CACHER_TEST_KNOWN_DEFECTS"), "true")) {
    skip(paste0("known defect ", id,
                " — unfixed; set CACHER_TEST_KNOWN_DEFECTS=true to run"))
  }
}

# Build a function with srcrefs stripped — i.e. as `Rscript` parses code.
#
# This helper is essential, not stylistic. Defect A only manifests without
# srcrefs, and options(keep.source = FALSE) set at RUNTIME does not strip
# srcrefs from functions already parsed when this file was sourced. testthat
# sources test files with keep.source enabled, so a function written literally
# in this file always carries a srcref and would mask the defect. Functions
# under test must therefore be parsed here, explicitly, with keep.source off.
fn <- function(src, envir) {
  eval(parse(text = src, keep.source = FALSE), envir = envir)
}


# ================================================================== #
# DEFECT A — the closure-hash chain breaks at every nested cached call,
#            but ONLY when srcrefs are absent
#
# .get_scoped_env_hash() walks the globals a function references and recurses
# into any it finds. When the referenced global is itself a cacheR-decorated
# function, the recursive call errors. That error is caught by the tryCatch in
# .get_scoped_env_hash(), whose fallback is digest(deparse(body(val))) — and
# for a decorated function body(val) is cacheR's *generic wrapper*. That
# fallback still distinguishes two different cached functions, so it is not
# constant outright — but it is blind to any CHANGE beneath an already-created
# decorated function, which is what invalidation requires.
#
# The hash chain therefore terminates at the first nested cached call, and the
# user silently receives a stale result. This is the composition pattern the
# package's own vignettes use.
#
# ---- WHY THIS WAS NEVER CAUGHT -----------------------------------------
# keep.source is TRUE by default in interactive R and FALSE by default under
# Rscript. With srcrefs retained, a decorated function's body carries the
# ORIGINAL source text, so the "constant" fallback hash accidentally varies
# with the wrapped function and invalidation appears to work:
#
#   srcrefs kept     ->  outer() == 202   correct
#   srcrefs stripped ->  outer() ==   4   STALE
#
# testthat keeps srcrefs, so the existing suite runs in the safe regime. So
# does the REPL, and so do knitted vignettes. The failing regime is
# `Rscript pipeline.R` — which is how production analyses actually run.
# A cache whose correctness depends on whether srcrefs were retained is broken
# regardless of which default one considers canonical.
#
# Note test-recursive-deps.R already covers helper changes below a SINGLE
# cached function, and passes. The defect is specific to nesting.
# ================================================================== #

test_that("a change below a nested cached function invalidates the outer one", {
  skip_known_defect("A")

  cache_dir <- file.path(tempdir(), "defect_a_nested")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(cache_dir, recursive = TRUE))

  env <- new.env()
  env$h       <- fn("function(x) x + 1",        env)
  env$inner_f <- fn("function(x) h(x)",         env)
  env$outer_f <- fn("function(x) inner(x) * 2", env)
  for (nm in c("h", "inner_f", "outer_f")) environment(env[[nm]]) <- env

  env$inner <- cacheFile(cache_dir) %@% env$inner_f
  env$outer <- cacheFile(cache_dir) %@% env$outer_f

  expect_equal(env$inner(1), 2)
  expect_equal(env$outer(1), 4)

  # Change the helper two levels below `outer`.
  env$h <- fn("function(x) x + 100", env)
  environment(env$h) <- env

  expect_equal(env$inner(1), 101)   # passes today: single-level tracking works
  expect_equal(env$outer(1), 202)   # FAILS today: returns the stale 4
})


test_that("cache correctness does not depend on whether srcrefs are kept", {
  skip_known_defect("A")

  # The sharpest statement of defect A: identical code, cache and inputs,
  # differing only in whether R retained srcrefs, must not yield different
  # values. Today this is 202 with srcrefs and 4 without.
  run_once <- function(keep, tag) {
    cache_dir <- file.path(tempdir(), tag)
    unlink(cache_dir, recursive = TRUE)
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)

    mkfn <- function(src, envir) eval(parse(text = src, keep.source = keep),
                                      envir = envir)
    env <- new.env()
    env$h       <- mkfn("function(x) x + 1",        env)
    env$inner_f <- mkfn("function(x) h(x)",         env)
    env$outer_f <- mkfn("function(x) inner(x) * 2", env)
    for (nm in c("h", "inner_f", "outer_f")) environment(env[[nm]]) <- env

    env$inner <- cacheFile(cache_dir) %@% env$inner_f
    env$outer <- cacheFile(cache_dir) %@% env$outer_f
    env$outer(1)

    env$h <- mkfn("function(x) x + 100", env)
    environment(env$h) <- env
    env$outer(1)
  }

  expect_equal(run_once(FALSE, "defect_a_ks_false"),
               run_once(TRUE,  "defect_a_ks_true"))
})


test_that(".get_scoped_env_hash() does not error on a decorated function", {
  skip_known_defect("A")

  cache_dir <- file.path(tempdir(), "defect_a_hash_error")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(cache_dir, recursive = TRUE))

  env <- new.env()
  env$h <- fn("function(x) x + 1", env)
  env$f <- fn("function(x) h(x)",  env)
  environment(env$h) <- env
  environment(env$f) <- env

  cached <- cacheFile(cache_dir) %@% env$f

  # The proximate cause of defect A: the recursion cannot hash a decorated
  # function, so any caller of one degrades to a constant.
  expect_no_error(.get_scoped_env_hash(cached))
})


# ================================================================== #
# DEFECT B — the AST scan only examines the cached function's own body
#
# .scan_ast_deps() and .find_path_specs() run once at decoration time over
# body(f). They therefore see only what the cached function's own body
# references, not what the functions it calls reference. A cached function
# whose body is `helper(x)` records no package dependency, no getOption() use
# and no file path from inside `helper`.
#
# Unlike defect A this does not depend on srcrefs — it fails in every regime.
#
# The README already documents that cacheR stops at package boundaries. It does
# not document that it also stops at the first call boundary *within* user
# code, which is what these tests pin down.
# ================================================================== #

test_that("a package used one call level down is recorded as a dependency", {
  skip_known_defect("B")

  env <- new.env()
  env$helper <- fn("function(x) stats::median(x)", env)
  env$f      <- fn("function(x) helper(x)",        env)
  environment(env$helper) <- env
  environment(env$f) <- env

  deps <- .scan_ast_deps(body(env$f))

  # `stats` is genuinely a dependency of this computation: upgrading it could
  # change the result. Today the scan sees only `helper(x)` and finds nothing.
  expect_true("stats" %in% deps$pkgs)
})


test_that("an R option read one call level down invalidates the cache", {
  skip_known_defect("B")

  cache_dir <- file.path(tempdir(), "defect_b_option")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit({
    unlink(cache_dir, recursive = TRUE)
    options(cacheR.test.mult = NULL)
  })

  options(cacheR.test.mult = 1)

  env <- new.env()
  env$helper <- fn('function(x) x * getOption("cacheR.test.mult", default = 1)', env)
  env$f      <- fn("function(x) helper(x)", env)
  environment(env$helper) <- env
  environment(env$f) <- env

  cached <- cacheFile(cache_dir) %@% env$f
  expect_equal(cached(2), 2)

  options(cacheR.test.mult = 10)
  expect_equal(cached(2), 20)   # FAILS today: returns the stale 2
})


test_that("an option read in the cached function's own body invalidates", {
  # Control for the test above: the depth-0 case, which WORKS. Deliberately not
  # skipped — if it ever breaks, the AST scan has regressed outright rather than
  # merely being too shallow.
  cache_dir <- file.path(tempdir(), "defect_b_option_depth0")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit({
    unlink(cache_dir, recursive = TRUE)
    options(cacheR.test.mult0 = NULL)
  })

  options(cacheR.test.mult0 = 1)

  cached <- cacheFile(cache_dir) %@% function(x) {
    x * getOption("cacheR.test.mult0", default = 1)
  }

  expect_equal(cached(2), 2)
  options(cacheR.test.mult0 = 10)
  expect_equal(cached(2), 20)
})
