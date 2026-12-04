# Sampled (probabilistic) hash v1 — spec and vectors shared with cachepy (inst/HASH_SPEC.md).

BIG_SMALLK     <- "5cb810bad57f8f88bb91cabc756e817781bb9676c0d0399f44bd8836c5087e57"
BIG100_DEFAULT <- "4ccf7fe931b6f0500573fa6dae2c52755a0f62c43fa8ffe065b14cbfc88ca91f"
OFFS <- c(0, 157259, 815918, 1127009, 1714323, 2090196, 2257641, 2728794, 3080209)

patfile <- function(n) {
  f <- tempfile()
  writeBin(rep(as.raw(0:250), length.out = n), f)
  f
}

local_defaults <- function(env = parent.frame()) {
  withr::local_options(cacheR.sample_eps = NULL, cacheR.sample_frac = NULL, .local_envir = env)
  withr::local_envvar(CACHER_SAMPLE_EPS = "", CACHER_SAMPLE_FRAC = "", .local_envir = env)
}

test_that("block counts give the stated bound", {
  local_defaults()
  expect_equal(sample_blocks(), 1375L)
  got <- mapply(sample_blocks, c(1e-6, 1e-9, 1e-9, .01, .5), c(.1, .01, .1, .5, 1))
  expect_equal(unname(got), c(132L, 2062L, 197L, 7L, 1L))
  for (p in list(c(1e-6, .01), c(1e-3, .05), c(1e-12, .2))) {
    k <- sample_blocks(p[1], p[2])
    expect_true((1 - p[2])^k <= p[1] && p[1] < (1 - p[2])^(k - 1))
  }
  expect_error(sample_blocks(0, .1))
  expect_error(sample_blocks(.1, 1.5))
})

test_that("options and env vars set eps/frac", {
  local_defaults()
  withr::with_envvar(c(CACHER_SAMPLE_EPS = "1e-9", CACHER_SAMPLE_FRAC = "0.1"),
                     expect_equal(sample_blocks(), 197L))
  withr::with_options(list(cacheR.sample_eps = .01, cacheR.sample_frac = .5),
                      expect_equal(sample_blocks(), 7L))
})

test_that("shared vectors match cachepy", {
  local_defaults()
  k <- sample_blocks(.01, .5)
  small <- patfile((k + 2) * 65536)
  expect_equal(.probabilistic_file_hash(small, eps = .01, frac = .5),
               exact_file_hash(small, use_cache = FALSE))
  expect_equal(.sample_offsets(3 * 1024 * 1024 + 17, k), OFFS)
  expect_equal(.probabilistic_file_hash(patfile(3 * 1024 * 1024 + 17), eps = .01, frac = .5), BIG_SMALLK)
  expect_equal(.probabilistic_file_hash(patfile(1e8)), BIG100_DEFAULT)
})

test_that("any size change is detected", {
  local_defaults()
  f <- patfile(3 * 1024 * 1024)
  h <- .probabilistic_file_hash(f, eps = .01, frac = .5)
  con <- file(f, "ab"); writeBin(as.raw(0), con); close(con)
  expect_false(identical(.probabilistic_file_hash(f, eps = .01, frac = .5), h))
})

test_that("a change spread over 10% of blocks is caught at k = 132", {
  local_defaults()
  n <- 65536 * 2000
  f <- patfile(n)
  h0 <- .probabilistic_file_hash(f, eps = 1e-6, frac = .1)
  con <- file(f, "r+b")
  for (blk in seq(0, 1999, by = 10)) { seek(con, blk * 65536 + 100, rw = "write"); writeBin(as.raw(255), con) }
  close(con)
  expect_false(identical(.probabilistic_file_hash(f, eps = 1e-6, frac = .1), h0))
})
