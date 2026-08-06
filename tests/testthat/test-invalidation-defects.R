# ----------------------------------------------------------------- #
# Regression tests for three invalidation defects.
#
#   A  nested cached calls did not invalidate      FIXED
#   B  dependency scan stopped at the own body     FIXED
#   C  a declaration on an inner cached function
#      does not reach its callers                  OPEN — tests skipped
#
# Run the unfixed ones with:
#
#     CACHER_TEST_KNOWN_DEFECTS=true Rscript -e 'devtools::test()'
#
# When a defect is fixed, delete its skip_known_defect() call so the test
# becomes a permanent regression guard.
#
# All three were found by a systematic perturbation study: sixteen classes of
# change (arguments, defaults, function bodies, globals, helpers at one and two
# hops, file contents, directory membership, package versions, environment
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
# DEFECT A (fixed) — the closure-hash chain broke at every nested cached call,
#                    but ONLY when srcrefs were absent
#
# Cause, in three steps:
#
#   1. prettify() stored body(original) in the wrapper's `srcref` attribute
#      whenever the original had no srcref (keep.source = FALSE, the default
#      under Rscript).
#   2. R's closure printer EVALUATES a `srcref` attribute that is not a real
#      srcref object. So print.default(<decorated fn>) raised
#      `could not find function "h"` — i.e. decorated functions were not even
#      printable under Rscript.
#   3. .get_scoped_env_hash() derived its cycle-detection id from
#      print.default(fun). That error was swallowed by its tryCatch, whose
#      fallback hashed cacheR's generic wrapper body — blind to any change
#      beneath an already-created decorated function.
#
# The hash chain therefore terminated at the first nested cached call and the
# user silently received a stale result, in the composition pattern the
# package's own vignettes use.
#
# ---- WHY THIS WAS NEVER CAUGHT -----------------------------------------
# keep.source is TRUE by default in interactive R and FALSE by default under
# Rscript. With srcrefs retained, step 1 never fires, so the chain held:
#
#   srcrefs kept     ->  outer() == 202   correct
#   srcrefs stripped ->  outer() ==   4   STALE
#
# testthat keeps srcrefs, so the existing suite ran entirely in the safe
# regime. So does the REPL, and so do knitted vignettes. The failing regime was
# `Rscript pipeline.R` — which is how production analyses actually run.
#
# Fixed by: keeping non-srcrefs out of the `srcref` attribute (decorate.R),
# passing useSource = FALSE when deriving the cycle id, unwrapping decorated
# functions before hashing them, and warning instead of silently degrading when
# a scope cannot be hashed.
#
# Note test-recursive-deps.R already covers helper changes below a SINGLE
# cached function, and always passed. The defect was specific to nesting.
# ================================================================== #

test_that("a change below a nested cached function invalidates the outer one", {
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

  expect_equal(env$inner(1), 101)   # single-level tracking always worked
  expect_equal(env$outer(1), 202)   # the regression guard: was a stale 4
})


test_that("cache correctness does not depend on whether srcrefs are kept", {
  # The sharpest statement of defect A: identical code, cache and inputs,
  # differing only in whether R retained srcrefs, must not yield different
  # values. Before the fix this was 202 with srcrefs and 4 without.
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

  # The proximate cause of defect A: the recursion could not hash a decorated
  # function, so any caller of one degraded to the wrapper body.
  expect_no_error(.get_scoped_env_hash(cached))
})


# ================================================================== #
# DEFECT B (fixed) — the AST scan only examined the cached function's own body
#
# .scan_ast_deps() and .find_path_specs() ran once at decoration time over
# body(f) alone. They therefore saw only what the cached function's own body
# referenced, not what the functions it calls reference: a cached function
# whose body is `helper(x)` recorded no package dependency, no getOption() use
# and no file path from inside `helper`. `pkg::fn()` was not detected at any
# depth, since only library()/require() calls were matched.
#
# Unlike defect A this did not depend on srcrefs — it failed in every regime.
#
# Fixed by .collect_ast_deps(), which follows calls into user-defined functions
# (bounded by getOption("cacheR.scan_depth", 5), cycle-protected) and records
# pkg::fn / pkg:::fn. Package functions are still not descended into — their
# version covers them — so cacheR continues to stop at package boundaries.
# ================================================================== #

test_that("a package used one call level down is recorded as a dependency", {
  env <- new.env()
  env$helper <- fn("function(x) stats::median(x)", env)
  env$f      <- fn("function(x) helper(x)",        env)
  environment(env$helper) <- env
  environment(env$f) <- env

  # Pass the function, not a bare AST: resolving `helper` needs its environment.
  deps <- .scan_ast_deps(env$f)

  # `stats` is genuinely a dependency of this computation: upgrading it could
  # change the result. Before the fix the scan saw only `helper(x)`.
  expect_true("stats" %in% deps$pkgs)
})


test_that("an R option read one call level down invalidates the cache", {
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
  expect_equal(cached(2), 20)   # the regression guard: was a stale 2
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


# ================================================================== #
# DEFECT C (open) — a dependency DECLARED on an inner cached function does not
#                   reach the functions that call it
#
# `env_vars`, `depends_on_files` and `version` are declarations on the wrapper,
# not code. Since the defect-A fix a caller correctly hashes its callee's body,
# formals and lexical scope — but changing an environment variable, a declared
# sidecar file or a version tag alters no code, so nothing the caller hashes
# moves, and the caller serves a stale result.
#
# This is the same SHAPE as defect B (a dependency below the caller is
# invisible to it) but for explicit declarations rather than AST-discovered
# ones, so the defect-B fix does not cover it.
#
# This is the one remaining silent-staleness cell in the correctness matrix
# (class 13, environment variable).
#
# Fix direction: .get_scoped_env_hash() already peels cacheR wrappers via
# .unwrap_cached(). At that point it can also read the wrapper's decorator
# frame for env_vars / depends_on_files / version and fold their currently
# realised values into the caller's hash.
# ================================================================== #

# Count executions from OUTSIDE the hashed scope.
#
# The obvious instrument — a counter in the enclosing environment — cannot be
# used: cacheR hashes the closure, so the counter's value becomes part of the
# cache key and every increment forces a miss. The instrument would create the
# behaviour it measures. Appending to a file named by a literal in the body is
# inert: the literal is identical across constructions, and .find_path_specs()
# scans for READ calls, not cat().
exec_log <- function(tag) {
  path <- file.path(tempdir(), paste0(tag, ".log"))
  unlink(path)
  file.create(path)
  path
}
n_runs <- function(path) length(readLines(path, warn = FALSE))


test_that("env_vars declared on a nested cached function invalidates its caller", {
  skip_known_defect("C")

  cache_dir <- file.path(tempdir(), "defect_c_envvars")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit({
    unlink(cache_dir, recursive = TRUE)
    Sys.unsetenv("CACHER_TEST_OFFSET")
  })

  build <- function() {
    env <- new.env()
    env$inner_f <- fn('function(x) x + as.numeric(Sys.getenv("CACHER_TEST_OFFSET", unset = "0"))', env)
    env$outer_f <- fn("function(x) inner(x) * 10", env)
    environment(env$inner_f) <- env
    environment(env$outer_f) <- env
    env$inner <- cacheFile(cache_dir, env_vars = "CACHER_TEST_OFFSET") %@% env$inner_f
    env$outer <- cacheFile(cache_dir)                                  %@% env$outer_f
    env
  }

  Sys.setenv(CACHER_TEST_OFFSET = "0")
  p <- build()
  expect_equal(p$inner(1), 1)
  expect_equal(p$outer(1), 10)

  Sys.setenv(CACHER_TEST_OFFSET = "0.5")
  q <- build()
  expect_equal(q$inner(1), 1.5)   # the declaration works on its own node
  expect_equal(q$outer(1), 15)    # FAILS today: returns the stale 10
})


test_that("depends_on_files declared on a nested cached function invalidates its caller", {
  skip_known_defect("C")

  cache_dir <- file.path(tempdir(), "defect_c_depfiles")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  sidecar <- file.path(tempdir(), "defect_c_sidecar.txt")
  writeLines("A", sidecar)
  log <- exec_log("defect_c_depfiles")
  on.exit(unlink(c(cache_dir, sidecar, log), recursive = TRUE))

  build <- function() {
    env <- new.env()
    env$inner_f <- fn("function(x) x + 1", env)
    env$outer_f <- fn(sprintf('function(x) { cat("r\\n", file = "%s", append = TRUE); inner(x) * 10 }',
                              log), env)
    environment(env$inner_f) <- env
    environment(env$outer_f) <- env
    env$inner <- cacheFile(cache_dir, depends_on_files = sidecar) %@% env$inner_f
    env$outer <- cacheFile(cache_dir)                             %@% env$outer_f
    env
  }

  build()$outer(1)
  expect_equal(n_runs(log), 1L)
  build()$outer(1)
  expect_equal(n_runs(log), 1L)   # nothing changed: must NOT re-run

  writeLines("B", sidecar)
  cache_file_state_clear()
  Sys.sleep(1.1)                  # mtime granularity
  build()$outer(1)
  expect_equal(n_runs(log), 2L)   # FAILS today: stays at 1
})


test_that("version declared on a nested cached function invalidates its caller", {
  skip_known_defect("C")

  cache_dir <- file.path(tempdir(), "defect_c_version")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  log <- exec_log("defect_c_version")
  on.exit(unlink(c(cache_dir, log), recursive = TRUE))

  build <- function(tag) {
    env <- new.env()
    env$inner_f <- fn("function(x) x + 1", env)
    env$outer_f <- fn(sprintf('function(x) { cat("r\\n", file = "%s", append = TRUE); inner(x) * 10 }',
                              log), env)
    environment(env$inner_f) <- env
    environment(env$outer_f) <- env
    env$inner <- cacheFile(cache_dir, version = tag) %@% env$inner_f
    env$outer <- cacheFile(cache_dir)                %@% env$outer_f
    env
  }

  build("v1")$outer(1)
  expect_equal(n_runs(log), 1L)
  build("v1")$outer(1)
  expect_equal(n_runs(log), 1L)   # same version: must NOT re-run

  build("v2")$outer(1)
  expect_equal(n_runs(log), 2L)   # FAILS today: stays at 1
})


test_that("a declaration on the cached function itself invalidates it", {
  # Control for the three above: the depth-0 case, which WORKS. Deliberately
  # not skipped — if it ever breaks, declarations have stopped working
  # outright rather than merely failing to propagate to callers.
  cache_dir <- file.path(tempdir(), "defect_c_depth0")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit({
    unlink(cache_dir, recursive = TRUE)
    Sys.unsetenv("CACHER_TEST_OFFSET0")
  })

  build <- function() {
    f <- fn('function(x) x + as.numeric(Sys.getenv("CACHER_TEST_OFFSET0", unset = "0"))',
            new.env())
    cacheFile(cache_dir, env_vars = "CACHER_TEST_OFFSET0") %@% f
  }

  Sys.setenv(CACHER_TEST_OFFSET0 = "0")
  expect_equal(build()(1), 1)
  Sys.setenv(CACHER_TEST_OFFSET0 = "0.5")
  expect_equal(build()(1), 1.5)
})
