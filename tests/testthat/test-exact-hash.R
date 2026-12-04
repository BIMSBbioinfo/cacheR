# Exact hashing mode — vectors shared with cachepy and prov (inst/HASH_SPEC.md).

VEC <- c(
  "a.txt"            = "ca978112ca1bbdcafac231b39a23dc4da786eff8147c4e72b9807785afee48bb",
  "sub/b.txt"        = "0263829989b6fd954f72baaf2fc64bc2e2f01d692d4de72986ea808f6e99813f",
  "sub/deeper/c.bin" = "40aff2e9d2d8922e47afd4648e6967497158785fbd1da870e7110266bf944880"
)
DIRH  <- "c24b7ba48881ee3b35ca146dde401d42d88401aa65fcfe36d0a9007cb98934aa"
HELLO <- "5891b5b522d5df086d0ff0b110fbd9d21bb4fc7163af34d08286a2e846f6be03"
EMPTY <- "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

local_hash_cache <- function(env = parent.frame()) {
  db <- tempfile(fileext = ".sqlite")
  withr::local_envvar(CACHER_HASH_CACHE = db, CACHER_FILE_HASH = "", .local_envir = env)
  withr::local_options(cacheR.file_hash = NULL, .local_envir = env)
  reset <- function() {
    e <- cacheR:::.exact_cache_env
    if (exists("con", envir = e) && !isFALSE(e$con)) DBI::dbDisconnect(e$con)
    rm(list = ls(e), envir = e)
  }
  reset()
  withr::defer(reset(), envir = env)
}

make_vector_dir <- function() {
  d <- tempfile("vec")
  dir.create(file.path(d, "sub", "deeper"), recursive = TRUE)
  dir.create(file.path(d, ".git")); dir.create(file.path(d, "sub", ".cache"))
  writeBin(charToRaw("a"), file.path(d, "a.txt"))
  writeBin(charToRaw("b\n"), file.path(d, "sub", "b.txt"))
  writeBin(as.raw(0:255), file.path(d, "sub", "deeper", "c.bin"))
  writeBin(charToRaw("x"), file.path(d, ".hidden"))
  writeBin(charToRaw("y"), file.path(d, ".git", "config"))
  writeBin(charToRaw("z"), file.path(d, "sub", ".cache", "z"))
  d
}

test_that("exact hashes match the shared spec vectors", {
  local_hash_cache()
  d <- make_vector_dir()
  for (rel in names(VEC)) expect_equal(exact_file_hash(file.path(d, rel)), unname(VEC[rel]))
  expect_equal(exact_path_hash(d), DIRH)
  h <- tempfile(); writeBin(charToRaw("hello\n"), h)
  expect_equal(exact_path_hash(h), HELLO)
  e <- tempfile(); dir.create(e)
  expect_equal(exact_path_hash(e), EMPTY)
  expect_true(is.na(exact_path_hash(tempfile())))
})

test_that("persistent cache is reused and invalidated on change", {
  local_hash_cache()
  f <- tempfile(); writeBin(charToRaw("hello\n"), f)
  expect_equal(exact_file_hash(f), HELLO)
  expect_equal(exact_file_hash(f), HELLO)
  writeBin(charToRaw("hello!\n"), f)
  expect_false(identical(exact_file_hash(f), HELLO))
  expect_equal(exact_file_hash(f, use_cache = FALSE), exact_file_hash(f))
})

test_that("a mid-file edit in a large file is caught by exact mode", {
  local_hash_cache()
  f <- tempfile()
  size <- 8 * 1024 * 1024
  writeBin(raw(size), f)
  before <- exact_file_hash(f)
  con <- file(f, "r+b"); seek(con, size %/% 2 + 12345, rw = "write"); writeBin(as.raw(1), con); close(con)
  expect_false(identical(exact_file_hash(f, use_cache = FALSE), before))
})

test_that("mode switch: option and env var route .fast_file_hash to exact", {
  local_hash_cache()
  withr::local_options(cacheR.sample_eps = 0.5, cacheR.sample_frac = 1)  # k = 1: > 192 KB sampled
  f <- tempfile(); writeBin(rep(as.raw(0:250), length.out = 1024 * 1024), f)
  full <- exact_file_hash(f, use_cache = FALSE)
  expect_false(identical(cacheR:::.fast_file_hash(f), full))
  withr::with_options(list(cacheR.file_hash = "exact"),
                      expect_equal(cacheR:::.fast_file_hash(f), full))
  withr::with_envvar(c(CACHER_FILE_HASH = "exact"),
                     expect_equal(cacheR:::.fast_file_hash(f), full))
  withr::with_options(list(cacheR.file_hash = "sampled"),
                      expect_error(cacheR:::.fast_file_hash(f), "probabilistic"))
})

test_that(".fast_file_hash on a directory reflects its contents (was a constant)", {
  local_hash_cache()
  d <- make_vector_dir()
  h1 <- cacheR:::.fast_file_hash(d)
  writeBin(charToRaw("AA"), file.path(d, "a.txt"))
  expect_false(identical(cacheR:::.fast_file_hash(d), h1))
})

test_that("exact mode invalidates a cached function when its input file changes", {
  local_hash_cache()
  withr::local_options(cacheR.file_hash = "exact")
  cdir <- tempfile("cache"); f <- tempfile(); log <- tempfile()
  writeLines("1", f)
  load <- cacheFile(cache_dir = cdir) %@% function(path) {
    cat("x", file = log, append = TRUE)
    readLines(path)
  }
  expect_equal(load(f), "1"); expect_equal(load(f), "1")
  expect_equal(nchar(readLines(log, warn = FALSE)), 1L)
  writeLines("22", f)
  expect_equal(load(f), "22")
  expect_equal(nchar(readLines(log, warn = FALSE)), 2L)
})

test_that("symlinks are followed, loops cut, broken links skipped (same as cachepy)", {
  skip_on_os("windows")
  local_hash_cache()
  root <- tempfile("sl"); d <- file.path(root, "d"); target <- file.path(root, "target")
  dir.create(d, recursive = TRUE); dir.create(target)
  writeLines("a", file.path(d, "a.txt")); writeLines("t", file.path(target, "t.txt"))
  writeLines("f", file.path(root, "ext.txt"))
  file.symlink(target, file.path(d, "linkdir")); file.symlink(target, file.path(d, "samedir"))
  file.symlink(file.path(root, "ext.txt"), file.path(d, "linkfile.txt"))
  file.symlink(file.path(root, "missing"), file.path(d, "broken"))
  file.symlink(d, file.path(d, "loop"))
  expect_equal(exact_path_hash(d, use_cache = FALSE),
               "9ab905e612929a51aaca2e2c4659d77b9885c95b32b500c6d119755f2b121cef")
})
