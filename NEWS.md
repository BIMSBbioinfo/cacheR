# cacheR (development version)

## New features

* **Exact file hashing (opt-in).** `options(cacheR.file_hash = "exact")` or env
  `CACHER_FILE_HASH=exact` makes every file-dependency hash a full SHA-256 of the
  bytes instead of the default block-sampled hash, so an edit anywhere in a large
  file invalidates the cache. Directories hash as SHA-256 of sorted
  `relpath<TAB>sha256` lines (dot-names skipped); symlinks followed with a loop guard, broken links skipped). The spec (`inst/HASH_SPEC.md`)
  is identical in cachepy and prov, with shared test vectors, so the same file
  hashes the same in R and Python. Results are cached persistently in SQLite when
  RSQLite is installed (`CACHER_HASH_CACHE`, `off` to disable). New exported
  helpers: `exact_file_hash()`, `exact_path_hash()`. The default stays
  `"probabilistic"`; existing caches are unaffected unless you switch modes.

* **Sampled hash v1 with a stated guarantee (changes the default hash).**
  The probabilistic file hash now samples k = ceil(ln(eps)/ln(1-frac))
  stratified 64 KB blocks plus the first and last block, and includes the
  file size in the digest. Guarantees: any size change is detected; a change
  touching >= `frac` of blocks is missed with probability <= `eps`
  (defaults 1e-6 and 1 %, k = 1375, ~86 MiB read; files up to that size are
  hashed in full). Tune with options `cacheR.sample_eps` / `cacheR.sample_frac`
  or env `CACHER_SAMPLE_EPS` / `CACHER_SAMPLE_FRAC`; see `sample_blocks()`.
  Positions depend only on file size, so copies hash identically at any path
  (previously the path seeded the sampler). The algorithm is SHA-256 and the
  spec is shared with cachepy, so R and Python agree.
  **Every cache entry with a file dependency misses once after upgrading**
  (small files were xxhash64, now SHA-256), and more bytes are read per large
  file (~86 MiB vs 448 KiB), so the speed benchmarks need re-running.

## Bug fixes

* `.fast_file_hash()` returned a constant placeholder for directories, so
  `cacheTree_changed_files()` always reported a `track_file()`-ed directory as
  changed. Directories now hash their contents. Cache keys for directory
  arguments were already content-based and are unchanged.

# cacheR 1.1.0

## Bug fixes (correctness)

Both fixes below change cache keys, so **existing cache entries will miss once
and be recomputed** after upgrading. This is intentional: some of those entries
were stale.

* **Nested cached functions now invalidate correctly.** When a cached function
  called another cached function, a change below the inner one did not
  invalidate the outer one — it silently returned a stale result. This affected
  the composition pattern the vignettes recommend.

  The cause was a three-step chain. `prettify()` stored `body(original)` in the
  wrapper's `srcref` attribute when the original had no srcref; R's closure
  printer *evaluates* a `srcref` attribute that is not a genuine srcref, so
  printing a decorated function raised `could not find function ...`; and
  `.get_scoped_env_hash()` derived its cycle-detection id by printing the
  function, caught that error, and fell back to hashing cacheR's generic
  wrapper body — which is blind to changes beneath an already-decorated
  function.

  Because a function only lacks a srcref when `keep.source` is `FALSE`, this
  manifested under `Rscript` (the default there) but *not* in interactive R,
  knitted vignettes or the test suite — correct in development, silently wrong
  in production pipelines.

  As a consequence of the same fix, **printing a decorated function no longer
  errors** under `Rscript`, and now shows the user's function rather than
  cacheR's wrapper.

* **A dependency declared on a nested cached function now invalidates its
  callers.** `env_vars`, `depends_on_files`, `depends_on_vars` and `version`
  are declarations on the wrapper rather than code, so a caller that hashed
  only its callee's body, formals and lexical scope could not see any of them
  change:

  ```r
  inner <- cacheFile(cd, env_vars = "OFF") %@% function(x) x + as.numeric(Sys.getenv("OFF"))
  outer <- cacheFile(cd)                   %@% function(x) inner(x) * 10
  # OFF=0.5 -> inner correctly gave 1.5, but outer served a stale 10
  ```

  `cacheFile()` now records its declarations on the wrapper, and the scope hash
  realises them exactly as the declaring function does — so a caller
  invalidates precisely when its callee would, and no more often. Functions
  that declare nothing keep their previous hashes.

* **Dependency scanning now follows calls into your own functions.**
  `.scan_ast_deps()` and `.find_path_specs()` previously examined only the
  cached function's own body, so a package, `getOption()` call or literal file
  path used inside a helper one level down was not tracked. They now descend
  into user-defined functions, bounded by `getOption("cacheR.scan_depth", 5)`
  and protected against cycles. Package functions are still not descended into
  — their version covers them — so cacheR continues to stop at package
  boundaries.

* **`pkg::fun()` and `pkg:::fun()` are now detected** as package dependencies.
  Previously only `library()` / `require()` / `requireNamespace()` calls were,
  so a function using `dplyr::filter()` recorded no dependency on dplyr at all.

* **A scope that cannot be hashed now warns** instead of silently degrading.
  The fallback in `.get_scoped_env_hash()` previously returned a hash that
  omitted a dependency, which guarantees a false cache hit; it now emits a
  warning naming the variable involved.

# cacheR 1.0.0

## Breaking changes

* Replaced `qs` backend with `qs2`. The `qs` package was removed from CRAN;
  its successor `qs2` is actively maintained with improved performance.
  Cache files now use the `.qs2` extension. **Old `.qs` files are not
  backward-compatible** and must be regenerated.

## New features

* **AST path spec detection** (`B3`): Function bodies are scanned for calls to
  `list.files()`, `readRDS()`, `read.csv()`, and other file-reading functions.
  Literal path arguments are hashed and included in the cache key, so the cache
  invalidates automatically when referenced files change.

* **`cache_tree_changed_files()`**: Standalone exported function that identifies
  graph nodes whose tracked files have changed on disk.

* **Edge style differentiation**: `plot_cache_graph()` now draws
  file-dependency edges as dashed lines and function-call edges as solid lines.

* **Sentinel early exit** (`B1`): The sentinel wait loop now breaks immediately
  if the `.computing` sentinel file disappears, instead of waiting until
  timeout.

* **`CACHER_DIR` environment variable** (`B6`): `cacheR_default_dir()` checks
  the `CACHER_DIR` env var before falling back to R options or the default
  directory.

* **Verbose miss reasons**: Cache miss messages now report exactly which hash
  component changed (arguments, closure, file contents, env vars, package
  versions, AST-detected paths, etc.).

## Documentation

* pkgdown site deployed via GitHub Actions at
 <http://bioinformatics.mdc-berlin.de/cacheR/>.
* Three vignettes: Introduction, RNA-seq workflow, Machine Learning workflow.
* Full function reference with roxygen documentation.

# cacheR 0.2.0

## New features

* **Cache dependency graph**: `plot_cache_graph()` visualises the live
  dependency DAG with stale-node highlighting via igraph.
* **`cacheTree_*` family**: `cacheTree_nodes()`, `cacheTree_reset()`,
  `cacheTree_save()`, `cacheTree_load()`, `cacheTree_sync()`,
  `cacheTree_for_file()` for inspecting and persisting the call tree.
* **`track_file()`**: Register external file dependencies with content hashes.
* **`export_targets_file()`**: Export the cache graph as a targets-compatible
  script.
* **`cache_stats()`**: Aggregate cache directory statistics with per-function
  breakdown.
* **`cache_file_state_info()` / `cache_file_state_clear()`**: Inspect and
  manage the in-memory file hash cache.
* **`.cacheR.yml` project config**: Load backend, verbose, env_vars settings
  from a YAML config file.
* **Sentinel-based concurrency**: `.computing` sentinel files prevent duplicate
  work across parallel workers.
* **Conditional caching, versioning, and `depends_on_files` /
  `depends_on_vars`** for explicit dependency declaration.
* **File locking** via the filelock package for safe concurrent writes.
* **Probabilistic file hashing** for fast content-change detection on large
  files.

# cacheR 0.1.0

* Initial release with `cacheFile()` decorator and `%@%` operator.
* RDS and qs backends.
* Recursive closure hashing with cycle detection.
* Automatic file path detection in arguments.
