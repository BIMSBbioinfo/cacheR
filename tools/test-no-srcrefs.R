# ------------------------------------------------------------------------- #
# Run the whole test suite with srcrefs STRIPPED.
#
#     Rscript tools/test-no-srcrefs.R
#
# WHY THIS EXISTS
#
# cacheR hashes function code, and `body()` silently carries srcrefs. Whether R
# retained them therefore changes what cacheR sees — and `keep.source` is TRUE
# in interactive R, knitr and testthat, but FALSE under `Rscript`. The package
# has already shipped one bug that was correct in development, correct in the
# 130+ test suite, correct in knitted vignettes, and silently returned stale
# results in production `Rscript` pipelines (see NEWS 1.1.0, defect A).
#
# `devtools::test()` cannot reach that regime. testthat's source_file() calls
#
#     parse(con, n = -1, srcfile = srcfile, encoding = "UTF-8")
#
# and passing `srcfile=` forces srcrefs on regardless of
# options(keep.source), keep.source.pkgs, or R_KEEP_PKG_SOURCE=no. Verified
# against testthat 3.3.1. Plain source(keep.source = FALSE) bypasses it.
#
# The PROBE test below asserts the regime actually took effect. If testthat or
# R changes such that srcrefs sneak back in, the probe fails loudly rather than
# this script quietly re-running the same regime devtools::test() already
# covers — which is the failure mode that hid defect A in the first place.
#
# Run this alongside devtools::test(), not instead of it: the two cover
# different regimes and neither subsumes the other.
# ------------------------------------------------------------------------- #

options(keep.source = FALSE, keep.source.pkgs = FALSE)
Sys.setenv(NOT_CRAN = "true")   # match devtools::test(), else skip_on_cran() fires

suppressMessages(pkgload::load_all(".", quiet = TRUE))
library(testthat)

# Run from tests/testthat/, as testthat::test_dir() does — some tests use paths
# relative to it (e.g. skip_if(!file.exists("../../DESCRIPTION"))).
owd <- setwd("tests/testthat")
on.exit(setwd(owd), add = TRUE)

probe <- tempfile(pattern = "test-srcref-probe", fileext = ".R")
writeLines(c(
  'test_that("PROBE: srcrefs are stripped in this run", {',
  '  g <- function(x) x + 1',
  '  expect_null(attr(g, "srcref"))',
  '})'), probe)
on.exit(unlink(probe), add = TRUE)

files <- c(probe,
           sort(list.files(".", pattern = "^test-.*\\.R$", full.names = TRUE)))

lister <- testthat::ListReporter$new()
reporter <- testthat::MultiReporter$new(
  reporters = list(testthat::SummaryReporter$new(), lister))

testthat::with_reporter(reporter, {
  for (f in files) {
    reporter$start_file(basename(f))
    source(f, local = new.env(parent = globalenv()), keep.source = FALSE)
    reporter$end_context_if_started()
    reporter$end_file()
  }
})

d <- as.data.frame(lister$get_results())
cat(sprintf("\nSRCREFS-STRIPPED REGIME: fail=%d error=%d skip=%d pass=%d\n",
            sum(d$failed), sum(d$error), sum(d$skipped), sum(d$passed)))

if (sum(d$failed) + sum(d$error) > 0) quit(status = 1L)
