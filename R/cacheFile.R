# =========================================================================
# cacheR: Robust Disk-Backed Memoization for R
# =========================================================================

# Suppress R CMD check NOTEs for internal functions used inside closures
#' @importFrom utils head tail capture.output
#' @importFrom methods slotNames slot
NULL

utils::globalVariables(c(".extract_paths_recursively", ".cacheTree_register_node"))

# -------------------------------------------------------------------------
# 1. Global State
# -------------------------------------------------------------------------

#' File State Cache
#' @keywords internal
.file_state_cache <- new.env(parent = emptyenv())

#' Maximum entries in .file_state_cache before eviction
#' @keywords internal
.file_state_cache_limit <- 10000L

#' Execution Graph Cache
#' @keywords internal
.graph_cache <- new.env(parent = emptyenv())
.graph_cache$nodes <- new.env(parent = emptyenv())
.graph_cache$edges <- new.env(parent = emptyenv())
.graph_cache$call_stack <- character()

#' Reset the Graph Tracker
#' @export
cacheR_reset_graph <- function() {
  .graph_cache$nodes <- new.env(parent = emptyenv())
  .graph_cache$edges <- new.env(parent = emptyenv())
  .graph_cache$call_stack <- character()
}

#' Alias for reset (for test compatibility)
#' @export
cacheTree_reset <- cacheR_reset_graph

# -------------------------------------------------------------------------
# 2. Graph & Tracking Helpers
# -------------------------------------------------------------------------

#' Get all nodes
#' @export
cacheTree_nodes <- function() {
  as.list(.graph_cache$nodes)
}

#' List All Tracked Files
#'
#' Returns a sorted character vector of all file paths tracked across
#' all graph nodes.
#'
#' @return A character vector of unique file paths.
#' @export
cache_tree_files <- function() {
  nodes_list <- as.list(.graph_cache$nodes)
  all_files <- character()
  for (nd in nodes_list) {
    all_files <- c(all_files, nd$files, names(nd$file_hashes))
  }
  sort(unique(all_files))
}

#' Summarise the Cache Tree
#'
#' Prints a human-readable summary of all graph nodes showing
#' function name, node ID, parents, children, and tracked files.
#'
#' @return The summary string (invisibly).
#' @export
cache_tree_summary <- function() {
  nodes_list <- as.list(.graph_cache$nodes)
  lines <- character()
  lines <- c(lines, sprintf("Cache tree: %d node(s)\n", length(nodes_list)))
  for (nid in names(nodes_list)) {
    nd <- nodes_list[[nid]]
    fname <- if (!is.null(nd$fname)) nd$fname else "?"
    parents <- nd$parents
    children <- nd$children
    all_files <- sort(unique(c(nd$files, names(nd$file_hashes))))

    lines <- c(lines, sprintf("  %s", fname))
    lines <- c(lines, sprintf("    id:       %s", nid))
    if (length(parents) > 0)
      lines <- c(lines, sprintf("    parents:  %s", paste(parents, collapse = ", ")))
    if (length(children) > 0)
      lines <- c(lines, sprintf("    children: %s", paste(children, collapse = ", ")))
    if (length(all_files) > 0)
      lines <- c(lines, sprintf("    files:    %s", paste(all_files, collapse = ", ")))
    lines <- c(lines, "")
  }
  out <- paste(lines, collapse = "\n")
  cat(out, "\n")
  invisible(out)
}

#' Export Cache Tree as JSON
#'
#' Returns the cache tree as a JSON string. If \code{path} is given,
#' also writes to file.
#'
#' @param path Optional file path to write JSON to.
#' @return JSON string (invisibly).
#' @export
cache_tree_to_json <- function(path = NULL) {
  nodes_list <- as.list(.graph_cache$nodes)
  edges_list <- as.list(.graph_cache$edges)
  export_nodes <- lapply(names(nodes_list), function(nid) {
    nd <- nodes_list[[nid]]
    list(
      id = nid,
      fname = nd$fname,
      outfile = nd$outfile,
      parents = as.list(nd$parents),
      children = as.list(nd$children),
      files = as.list(nd$files),
      file_hashes = as.list(nd$file_hashes)
    )
  })
  export_edges <- lapply(edges_list, function(e) {
    list(from = e$from, to = e$to)
  })
  obj <- list(nodes = export_nodes, edges = export_edges)
  if (!requireNamespace("jsonlite", quietly = TRUE))
    stop("jsonlite is required for JSON export. Install with: install.packages('jsonlite')", call. = FALSE)
  txt <- jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE)
  if (!is.null(path)) writeLines(txt, path)
  invisible(txt)
}

#' Export Cache Tree as Graphviz DOT
#'
#' Returns the cache tree in Graphviz DOT format. If \code{path} is
#' given, also writes to file.
#'
#' @param path Optional file path to write DOT to.
#' @return DOT string (invisibly).
#' @export
cache_tree_to_dot <- function(path = NULL) {
  nodes_list <- as.list(.graph_cache$nodes)
  edges_list <- as.list(.graph_cache$edges)
  lines <- c(
    "digraph cache_tree {",
    "  rankdir=TB;",
    '  node [shape=box, style=filled, fillcolor="#1D3557", fontcolor=white, fontname="sans-serif"];'
  )
  for (nid in names(nodes_list)) {
    nd <- nodes_list[[nid]]
    label <- gsub('"', '\\\\"', nd$fname)
    lines <- c(lines, sprintf('  "%s" [label="%s"];', nid, label))
  }
  for (e in edges_list) {
    lines <- c(lines, sprintf('  "%s" -> "%s";', e$from, e$to))
  }
  lines <- c(lines, "}")
  txt <- paste(lines, collapse = "\n")
  if (!is.null(path)) writeLines(txt, path)
  invisible(txt)
}

#' Append graph changes to disk (Persistence Layer)
#' @keywords internal
.append_graph_to_disk <- function(cache_dir, new_node = NULL, new_edge = NULL) {
  if (is.null(cache_dir)) return()
  
  graph_file <- file.path(cache_dir, "graph.rds")
  lock_file  <- paste0(graph_file, ".lock")
  
  # Try to acquire lock
  if (requireNamespace("filelock", quietly = TRUE)) {
    lock <- tryCatch(filelock::lock(lock_file, timeout = 5000), error = function(e) NULL)
    if (!is.null(lock)) {
      on.exit(filelock::unlock(lock), add = TRUE)
    } else {
      warning("cacheR: could not acquire graph lock; proceeding without lock", call. = FALSE)
    }
  }
  
  # Load existing
  current_graph <- list(nodes = list(), edges = list())
  if (file.exists(graph_file)) {
    try({ current_graph <- readRDS(graph_file) }, silent = TRUE)
  }
  
  changed <- FALSE
  
  # Append Node
  if (!is.null(new_node)) {
    # Check by ID to prevent duplicates
    existing_ids <- vapply(current_graph$nodes, function(n) n$id, character(1))
    if (!new_node$id %in% existing_ids) {
      current_graph$nodes[[length(current_graph$nodes) + 1]] <- new_node
      changed <- TRUE
    }
  }
  
  # Append Edge
  if (!is.null(new_edge)) {
    edge_sig <- function(e) paste(e$from, e$to, sep="|")
    existing_sigs <- vapply(current_graph$edges, edge_sig, character(1))
    new_sig <- edge_sig(new_edge)
    
    if (!new_sig %in% existing_sigs) {
      current_graph$edges[[length(current_graph$edges) + 1]] <- new_edge
      changed <- TRUE
    }
  }
  
  if (changed) saveRDS(current_graph, graph_file)
}

#' Register a Node
#' @keywords internal
.register_node <- function(id, type, label = id, code = NULL, cache_dir = NULL) {
  # 1. Update In-Memory
  if (!exists(id, envir = .graph_cache$nodes)) {
    node <- list(
      id = id, type = type, label = label, code = code,
      files = character(), file_hashes = list(),
      children = character(), parents = character(),
      time = Sys.time()
    )
    assign(id, node, envir = .graph_cache$nodes)
    
    # 2. Update Disk
    .append_graph_to_disk(cache_dir, new_node = node)
  }
}

#' Register an Edge
#' @keywords internal
.register_edge <- function(from, to, cache_dir = NULL) {
  edge_id <- paste(from, to, sep = "->")
  
  if (!exists(edge_id, envir = .graph_cache$edges)) {
    edge <- list(from = from, to = to)
    assign(edge_id, edge, envir = .graph_cache$edges)
    
    # Update In-Memory Links
    if (exists(from, envir = .graph_cache$nodes)) {
      n <- get(from, envir = .graph_cache$nodes)
      n$children <- unique(c(n$children, to))
      assign(from, n, envir = .graph_cache$nodes)
    }
    if (exists(to, envir = .graph_cache$nodes)) {
      n <- get(to, envir = .graph_cache$nodes)
      n$parents <- unique(c(n$parents, from))
      assign(to, n, envir = .graph_cache$nodes)
    }
    
    # Update Disk
    .append_graph_to_disk(cache_dir, new_edge = edge)
  }
}

#' Remove a graph node and its edges (cleanup on error)
#' @keywords internal
.remove_graph_node <- function(node_id, cache_dir) {
  # Remove node from memory
  if (exists(node_id, envir = .graph_cache$nodes)) {
    rm(list = node_id, envir = .graph_cache$nodes)
  }
  # Remove edges referencing this node from memory
  edge_ids <- ls(.graph_cache$edges)
  for (eid in edge_ids) {
    edge <- get(eid, envir = .graph_cache$edges)
    if (edge$from == node_id || edge$to == node_id) {
      rm(list = eid, envir = .graph_cache$edges)
    }
  }
  # Remove from disk
  if (!is.null(cache_dir)) {
    graph_file <- file.path(cache_dir, "graph.rds")
    if (file.exists(graph_file)) {
      g <- tryCatch(readRDS(graph_file), error = function(e) NULL)
      if (!is.null(g)) {
        g$nodes <- Filter(function(n) n$id != node_id, g$nodes)
        g$edges <- Filter(function(e) e$from != node_id && e$to != node_id, g$edges)
        saveRDS(g, graph_file)
      }
    }
  }
}

#' Find nodes associated with a specific file path
#' @param path Character path to the file to look up.
#' @return A list of nodes that reference the given file.
#' @export
cacheTree_for_file <- function(path) {
  path <- normalizePath(path, mustWork = FALSE, winslash = "/")
  all_nodes <- cacheTree_nodes()
  if (is.environment(all_nodes)) all_nodes <- as.list(all_nodes)
  Filter(function(x) path %in% x$files, all_nodes)
}

#' Load graph from disk into memory
#' @param cache_dir Character path to the cache directory containing \code{graph.rds}.
#' @return Invisible \code{NULL}.
#' @export
cacheTree_sync <- function(cache_dir) {
  graph_file <- file.path(cache_dir, "graph.rds")
  if (file.exists(graph_file)) {
    data <- tryCatch(readRDS(graph_file), error = function(e) NULL)
    if (!is.null(data)) {
      # Load Nodes
      for (n in data$nodes) {
        if (!exists(n$id, envir = .graph_cache$nodes)) {
          assign(n$id, n, envir = .graph_cache$nodes)
        }
      }
      # Load Edges
      for (e in data$edges) {
        edge_id <- paste(e$from, e$to, sep = "->")
        if (!exists(edge_id, envir = .graph_cache$edges)) {
          assign(edge_id, e, envir = .graph_cache$edges)
        }
      }
    }
  }
}

#' Save the execution graph to disk
#' @param path File path to save to
#' @export
cacheTree_save <- function(path) {
  saveRDS(list(nodes = .graph_cache$nodes, edges = .graph_cache$edges), path)
  invisible(path)
}

#' Load an execution graph from disk
#' @param path File path to load from
#' @export
cacheTree_load <- function(path) {
  data <- readRDS(path)
  if (!all(c("nodes", "edges") %in% names(data))) stop("Invalid graph file")
  .graph_cache$nodes <- data$nodes
  .graph_cache$edges <- data$edges
  .graph_cache$call_stack <- character()
  invisible(TRUE)
}

#' Find Nodes With Changed Tracked Files
#'
#' For each graph node, check whether any tracked files have changed or
#' disappeared since the cache was created.
#'
#' @param cache_dir Optional cache directory to sync from disk before checking.
#' @return A named list where each element is
#'   \code{list(node = <node>, changed_files = <character>)}.
#' @export
cache_tree_changed_files <- function(cache_dir = NULL) {
  if (!is.null(cache_dir)) cacheTree_sync(cache_dir)
  nodes_list <- as.list(.graph_cache$nodes)
  out <- list()
  for (nid in names(nodes_list)) {
    nd <- nodes_list[[nid]]
    fh <- nd$file_hashes
    if (length(fh) == 0) next
    changed <- character()
    for (fp in names(fh)) {
      if (!file.exists(fp)) {
        changed <- c(changed, fp)
        next
      }
      new_hash <- tryCatch(.fast_file_hash(fp), error = function(e) NA)
      if (!identical(new_hash, fh[[fp]])) changed <- c(changed, fp)
    }
    if (length(changed) > 0)
      out[[nid]] <- list(node = nd, changed_files = changed)
  }
  out
}


#' Visualise the Cache Tree as a Directed Graph
#'
#' Requires the \pkg{igraph} package (listed in Suggests).
#'
#' @param cache_dir Optional cache directory. When provided the graph is
#'   first synchronised from disk via \code{\link{cacheTree_sync}}.
#' @param output Optional file path (e.g. \code{"graph.png"} or
#'   \code{"graph.pdf"}). If \code{NULL} (default), plots to the current
#'   graphics device.
#' @param highlight_stale Logical. If \code{TRUE} (default), nodes whose
#'   tracked files have changed on disk are coloured amber.
#' @return An \pkg{igraph} graph object (invisibly).
#' @export
plot_cache_graph <- function(cache_dir = NULL, output = NULL,
                             highlight_stale = TRUE) {

  if (!requireNamespace("igraph", quietly = TRUE)) {
    stop("plot_cache_graph requires the 'igraph' package.\n",
         "Install it with:  install.packages(\"igraph\")", call. = FALSE)
  }

  # sync from disk if requested
  if (!is.null(cache_dir)) {
    cacheTree_sync(cache_dir)
  }

  nodes_list <- as.list(.graph_cache$nodes)
  edges_list <- as.list(.graph_cache$edges)

  # -- empty graph -----------------------------------------------------------
  if (length(nodes_list) == 0) {
    g <- igraph::make_empty_graph(directed = TRUE)
    message("Cache graph is empty.")
    return(invisible(g))
  }

  # -- build igraph ----------------------------------------------------------
  node_ids <- names(nodes_list)
  node_types   <- vapply(nodes_list, function(n) if (!is.null(n$type)) n$type else "function", "")
  node_labels  <- vapply(nodes_list, function(n) if (!is.null(n$label)) n$label else n$id, "")

  # colours
  COL_CACHED  <- "#1D3557"
  COL_STALE   <- "#FBBC04"
  COL_FILE    <- "#457B9D"
  COL_MISSING <- "#ADB5BD"

  stale_ids <- character()
  if (highlight_stale) {
    stale_ids <- names(cache_tree_changed_files())
  }

  node_colors <- vapply(seq_along(node_ids), function(i) {
    nid <- node_ids[i]
    if (nid %in% stale_ids) return(COL_STALE)
    if (node_types[i] == "file")  return(COL_FILE)
    return(COL_CACHED)
  }, "")

  node_text_colors <- ifelse(
    node_colors %in% c(COL_CACHED), "#FFFFFF", "#333333"
  )

  node_shapes <- ifelse(node_types == "file", "square", "circle")

  # edges
  edge_from <- vapply(edges_list, function(e) e$from, "")
  edge_to   <- vapply(edges_list, function(e) e$to, "")

  # filter to edges whose both endpoints exist
  valid <- edge_from %in% node_ids & edge_to %in% node_ids
  edge_from <- edge_from[valid]
  edge_to   <- edge_to[valid]

  g <- igraph::make_empty_graph(directed = TRUE)
  g <- igraph::add_vertices(g, length(node_ids), name = node_ids)

  if (length(edge_from) > 0) {
    edge_vec <- as.vector(rbind(edge_from, edge_to))
    g <- igraph::add_edges(g, edge_vec)
  }

  igraph::V(g)$label       <- node_labels
  igraph::V(g)$color       <- node_colors
  igraph::V(g)$frame.color <- node_colors
  igraph::V(g)$label.color <- node_text_colors
  igraph::V(g)$shape       <- node_shapes
  igraph::V(g)$size        <- ifelse(node_types == "file", 18, 25)
  igraph::V(g)$label.cex   <- 0.7

  igraph::E(g)$color       <- "#888888"
  igraph::E(g)$arrow.size  <- 0.5
  # differentiate file-dependency edges (dashed) from function-call edges (solid)
  if (length(edge_from) > 0) {
    edge_lty <- vapply(seq_along(edge_from), function(i) {
      nd <- nodes_list[[edge_from[i]]]
      if (!is.null(nd$type) && nd$type == "file") 2L else 1L  # 2=dashed, 1=solid
    }, integer(1L))
    igraph::E(g)$lty <- edge_lty
  }

  # layout
  lay <- tryCatch(
    igraph::layout_with_sugiyama(g)$layout,
    error = function(e) igraph::layout_with_fr(g)
  )

  # -- plot / save -----------------------------------------------------------
  if (!is.null(output)) {
    ext <- tolower(tools::file_ext(output))
    if (ext == "pdf") {
      grDevices::pdf(output, width = 8, height = 6)
    } else {
      grDevices::png(output, width = 960, height = 720, res = 120)
    }
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  igraph::plot.igraph(
    g, layout = lay,
    main = "cacheR - Cache Graph",
    margin = 0.1
  )

  invisible(g)
}


#' Explicitly Track a File Dependency
#' @param path Character path to the file or directory to track.
#' @param cache_dir Optional cache directory (unused; reserved for future use).
#' @return The normalised path (invisibly).
#' @export
track_file <- function(path, cache_dir = NULL) {
  path_norm <- normalizePath(path, mustWork = FALSE, winslash = "/")
  
  if (dir.exists(path_norm)) {
    hash <- .get_path_hash(path_norm)
  } else {
    hash <- .fast_file_hash(path_norm)
  }
  
  # Register the file as a node
  .register_node(id = path_norm, type = "file", label = basename(path_norm), cache_dir = cache_dir)
  
  if (length(.graph_cache$call_stack) > 0) {
    active_node_id <- tail(.graph_cache$call_stack, 1)
    
    # Register Edge: Function -> File
    .register_edge(from = active_node_id, to = path_norm, cache_dir = cache_dir)
    
    # Update Function Node Metadata
    if (exists(active_node_id, envir = .graph_cache$nodes)) {
      node <- get(active_node_id, envir = .graph_cache$nodes)
      if (!path_norm %in% node$files) {
        node$files <- c(node$files, path_norm)
      }
      node$file_hashes[[path_norm]] <- hash
      assign(active_node_id, node, envir = .graph_cache$nodes)
      
      # We don't save metadata updates to disk immediately to save IO, 
      # but ideally, this update should be synced. 
      # For now, we rely on the node creation snapshot.
    }
  }
  return(path)
}

# -------------------------------------------------------------------------
# 3. Hashing Helpers
# -------------------------------------------------------------------------

#' Number of sample blocks for the sampled file hash
#'
#' Smallest k with (1 - frac)^k <= eps: a change touching at least `frac` of a
#' file's 64 KB blocks is missed with probability at most `eps`.
#' Defaults: option `cacheR.sample_eps` / env `CACHER_SAMPLE_EPS` (1e-6) and
#' option `cacheR.sample_frac` / env `CACHER_SAMPLE_FRAC` (0.01), giving k = 1375.
#' @param eps Maximum miss probability.
#' @param frac Minimum fraction of blocks changed.
#' @return Integer k.
#' @export
sample_blocks <- function(eps = NULL, frac = NULL) {
  num <- function(opt, env, def) {
    v <- getOption(opt, NULL)
    if (is.null(v)) { e <- Sys.getenv(env, ""); v <- if (nzchar(e)) as.numeric(e) else def }
    as.numeric(v)
  }
  eps  <- if (is.null(eps))  num("cacheR.sample_eps",  "CACHER_SAMPLE_EPS",  1e-6) else eps
  frac <- if (is.null(frac)) num("cacheR.sample_frac", "CACHER_SAMPLE_FRAC", 0.01) else frac
  if (!(is.finite(eps) && eps > 0 && eps < 1 && is.finite(frac) && frac > 0 && frac <= 1))
    stop("sampling needs 0 < eps < 1 and 0 < frac <= 1 (got eps=", eps, ", frac=", frac, ")",
         call. = FALSE)
  if (frac == 1) return(1L)
  as.integer(ceiling(round(log(eps) / log1p(-frac), 9)))
}

.SAMPLE_BLOCK <- 65536

.sample_offsets <- function(size, k, block = .SAMPLE_BLOCK) {
  stratum <- size / k
  u <- vapply(seq_len(k) - 1L, function(i) {
    strtoi(substr(digest::digest(sprintf("%.0f:%d", size, i), algo = "sha256",
                                 serialize = FALSE), 1, 7), base = 16L) / 268435456
  }, numeric(1))
  i <- seq_len(k) - 1
  c(0, floor(i * size / k + u * (stratum - block)), size - block)
}

#' Sampled File Hash (spec: inst/HASH_SPEC.md, identical in cachepy)
#'
#' Files <= (k+2) * 64 KB are hashed in full (equal to `exact_file_hash()`).
#' Larger files: SHA-256 of "cacheR-sample-v1\n<size>\n<k>\n" followed by the
#' first block, one 64 KB block per size/k stratum and the last block. Positions
#' depend only on size, so identical bytes hash identically at any path.
#' Any size change is detected; a change touching >= frac of blocks is missed
#' with probability <= eps. `block_size`, `algo` and `full_hash_limit` are
#' kept for compatibility and ignored; `n_blocks` overrides k.
#' @keywords internal
.probabilistic_file_hash <- function(path, block_size = NULL, n_blocks = NULL, algo = NULL,
                                     full_hash_limit = NULL, eps = NULL, frac = NULL) {
  path <- normalizePath(path, mustWork = FALSE)
  if (!file.exists(path) || dir.exists(path)) return(NA_character_)
  size <- file.info(path)$size
  if (is.na(size)) return(NA_character_)
  k <- if (!is.null(n_blocks)) as.integer(n_blocks) else sample_blocks(eps, frac)
  B <- .SAMPLE_BLOCK
  if (size <= (k + 2) * B) return(digest::digest(file = path, algo = "sha256"))

  con <- tryCatch(file(path, "rb"), error = function(e) NULL)
  if (is.null(con)) return(NA_character_)
  on.exit(close(con), add = TRUE)
  offs <- .sample_offsets(size, k, B)
  blocks <- vector("list", length(offs) + 1L)
  blocks[[1]] <- charToRaw(sprintf("cacheR-sample-v1\n%.0f\n%d\n", size, k))
  for (j in seq_along(offs)) {
    seek(con, offs[j], "start")
    blocks[[j + 1L]] <- readBin(con, "raw", B)
  }
  digest::digest(do.call(c, blocks), algo = "sha256", serialize = FALSE)
}

#' Fast File Hash
#' @keywords internal
.fast_file_hash <- function(path, algo = "xxhash64") {
  if (.file_hash_mode() == "exact") return(exact_path_hash(path))
  path <- normalizePath(path, mustWork = FALSE, winslash = "/")
  # Directories hash their contents (previously a constant placeholder, so
  # cacheTree_changed_files() reported tracked directories as always changed).
  if (dir.exists(path)) {
    files <- .spec_list_files(path)
    hashes <- vapply(file.path(path, files), .fast_file_hash, character(1L), algo = algo)
    txt <- if (length(files)) paste0(files, "\t", hashes, "\n", collapse = "") else ""
    return(digest::digest(enc2utf8(txt), algo = "sha256", serialize = FALSE))
  }
  
  info <- file.info(path)
  if (is.na(info$size)) return(NA_character_)
  
  fp <- paste(info$size, unclass(info$mtime), sample_blocks(), sep = "|")
  prev <- tryCatch(get(path, envir = .file_state_cache), error = function(e) NULL)
  
  if (!is.null(prev) && identical(prev$fp, fp)) return(prev$hash)
  
  h <- .probabilistic_file_hash(path, algo = algo)

  # Evict all entries if cache exceeds limit
  if (length(ls(.file_state_cache)) >= .file_state_cache_limit) {
    rm(list = ls(.file_state_cache), envir = .file_state_cache)
  }

  assign(path, list(fp = fp, hash = h), envir = .file_state_cache)
  h
}

# ---------------------------------------------------------------------------
# Exact hashing (opt-in). Spec: inst/HASH_SPEC.md — identical to cachepy and prov.
# ---------------------------------------------------------------------------

.exact_cache_env <- new.env(parent = emptyenv())

# Regular files below `root` per HASH_SPEC.md: dot-names skipped, symlinks followed, a directory
# resolving to itself or an ancestor in the current walk is not entered, broken links and
# non-regular files skipped. Returns relative paths sorted bytewise.
.spec_list_files <- function(root) {
  out <- character()
  walk <- function(d, rel, ancestors) {
    names <- tryCatch(list.files(d, all.files = FALSE, no.. = TRUE), error = function(e) character())
    for (nm in names) {
      if (startsWith(nm, ".")) next
      full <- file.path(d, nm)
      r <- if (nzchar(rel)) paste0(rel, "/", nm) else nm
      if (dir.exists(full)) {
        real <- normalizePath(full, mustWork = FALSE)
        if (!real %in% ancestors) walk(full, r, c(ancestors, real))
      } else if (file_test("-f", full)) {
        out <<- c(out, r)
      }
    }
  }
  walk(root, "", normalizePath(root, mustWork = FALSE))
  sort(out, method = "radix")
}

.file_hash_mode <- function() {
  mode <- getOption("cacheR.file_hash", NULL)
  if (is.null(mode)) mode <- tolower(trimws(Sys.getenv("CACHER_FILE_HASH", "")))
  if (!nzchar(mode)) mode <- "probabilistic"
  if (!mode %in% c("probabilistic", "exact"))
    stop("cacheR.file_hash / CACHER_FILE_HASH must be 'probabilistic' or 'exact', not '", mode, "'",
         call. = FALSE)
  mode
}

.exact_cache_con <- function() {
  if (exists("con", envir = .exact_cache_env, inherits = FALSE)) return(get("con", envir = .exact_cache_env))
  con <- FALSE
  loc <- Sys.getenv("CACHER_HASH_CACHE", "")
  if (!identical(tolower(loc), "off") && requireNamespace("RSQLite", quietly = TRUE) &&
      requireNamespace("DBI", quietly = TRUE)) {
    if (!nzchar(loc)) {
      base <- Sys.getenv("XDG_CACHE_HOME", "")
      if (!nzchar(base)) base <- file.path(path.expand("~"), ".cache")
      loc <- file.path(base, "cacheR", "exact_hashes.sqlite")
    }
    con <- tryCatch({
      dir.create(dirname(loc), recursive = TRUE, showWarnings = FALSE)
      c0 <- DBI::dbConnect(RSQLite::SQLite(), loc)
      DBI::dbExecute(c0, "PRAGMA busy_timeout = 30000")
      DBI::dbExecute(c0, paste("CREATE TABLE IF NOT EXISTS files_r (path TEXT PRIMARY KEY,",
                               "size REAL, mtime TEXT, ctime TEXT, sha256 TEXT)"))
      c0
    }, error = function(e) FALSE)
  }
  assign("con", con, envir = .exact_cache_env)
  con
}

#' Exact SHA-256 of a file
#'
#' Full SHA-256 of the file's bytes, identical to `sha256sum` and to
#' `cachepy.exact_file_hash()`. Results are cached persistently (if RSQLite is
#' installed) keyed on real path, size, mtime and ctime; see `inst/HASH_SPEC.md`.
#' @param path File path.
#' @param use_cache Use the persistent hash cache.
#' @return Lowercase hex digest, or `NA` if the file does not exist.
#' @export
exact_file_hash <- function(path, use_cache = TRUE) {
  p <- normalizePath(path, mustWork = FALSE, winslash = "/")
  info <- file.info(p)
  if (is.na(info$size) || isTRUE(info$isdir)) return(NA_character_)
  key_m <- sprintf("%.6f", as.numeric(info$mtime))
  key_c <- sprintf("%.6f", as.numeric(info$ctime))
  con <- if (use_cache) .exact_cache_con() else FALSE
  if (!isFALSE(con)) {
    row <- tryCatch(DBI::dbGetQuery(con, "SELECT size, mtime, ctime, sha256 FROM files_r WHERE path = ?",
                                    params = list(p)), error = function(e) NULL)
    if (!is.null(row) && nrow(row) == 1 && row$size == info$size &&
        row$mtime == key_m && row$ctime == key_c) return(row$sha256)
  }
  h <- digest::digest(file = p, algo = "sha256")
  if (!isFALSE(con)) {
    tryCatch(DBI::dbExecute(con, "INSERT OR REPLACE INTO files_r VALUES (?, ?, ?, ?, ?)",
                            params = list(p, as.numeric(info$size), key_m, key_c, h)),
             error = function(e) NULL)
  }
  h
}

#' Exact hash of a file or directory
#'
#' Files: SHA-256 of the bytes. Directories: SHA-256 of the sorted
#' `relpath<TAB>sha256<LF>` lines of all files below it, skipping dot-names.
#' Identical to `cachepy.exact_path_hash()` and `prov`; see `inst/HASH_SPEC.md`.
#' Select it for all cache keys with `options(cacheR.file_hash = "exact")` or
#' env `CACHER_FILE_HASH=exact` (default `"probabilistic"`).
#' @param path File or directory path.
#' @param use_cache Use the persistent hash cache.
#' @return Lowercase hex digest, or `NA` if the path does not exist.
#' @export
exact_path_hash <- function(path, use_cache = TRUE) {
  p <- normalizePath(path, mustWork = FALSE, winslash = "/")
  if (dir.exists(p)) {
    files <- .spec_list_files(p)
    hashes <- vapply(file.path(p, files), exact_file_hash, character(1L), use_cache = use_cache)
    txt <- paste0(files, "\t", hashes, "\n", collapse = "")
    if (!length(files)) txt <- ""
    return(digest::digest(enc2utf8(txt), algo = "sha256", serialize = FALSE))
  }
  if (file.exists(p)) return(exact_file_hash(p, use_cache = use_cache))
  NA_character_
}

#' Get Connection Path
#' @keywords internal
.get_connection_path <- function(x) {
  if (inherits(x, "connection")) {
    try_desc <- try(summary(x)$description, silent = TRUE)
    if (!inherits(try_desc, "try-error") && is.character(try_desc) && file.exists(try_desc)) return(try_desc)
  }
  if (inherits(x, "SQLiteConnection")) {
     if (requireNamespace("DBI", quietly = TRUE)) {
       info <- try(DBI::dbGetInfo(x), silent = TRUE)
       if (!inherits(info, "try-error") && is.list(info) && "dbname" %in% names(info) && file.exists(info$dbname)) return(info$dbname)
     }
     if (isS4(x) && "dbname" %in% slotNames(x) && file.exists(slot(x, "dbname"))) return(slot(x, "dbname"))
  }
  return(NULL)
}

#' Extract Paths Recursively
#' @keywords internal
.extract_paths_recursively <- function(x) {
  paths <- character()
  if (is.character(x)) {
    valid <- x[file.exists(x) | dir.exists(x)]
    if (length(valid) > 0) paths <- c(paths, valid)
  } else if (is.list(x)) {
    for (el in x) paths <- c(paths, .extract_paths_recursively(el))
  } else if (is.environment(x) && !isNamespace(x) && !identical(x, .GlobalEnv)) {
    paths <- c(paths, .extract_paths_recursively(as.list(x)))
  } else if (inherits(x, "connection") || inherits(x, "DBIConnection")) {
    p <- .get_connection_path(x)
    if (!is.null(p)) paths <- c(paths, p)
  } else if (isS4(x)) {
    for (sn in slotNames(x)) {
      paths <- c(paths, .extract_paths_recursively(slot(x, sn)))
    }
  }
  # Check custom attributes for file paths (applies to any object type)
  attrs <- attributes(x)
  if (!is.null(attrs)) {
    std_attrs <- c("names", "class", "dim", "dimnames", "row.names",
                   "levels", "tsp", "comment")
    custom_attrs <- attrs[!names(attrs) %in% std_attrs]
    for (a in custom_attrs) {
      paths <- c(paths, .extract_paths_recursively(a))
    }
  }
  return(paths)
}

#' Substitute Paths with Hashes
#' @keywords internal
.replace_paths_with_hashes <- function(x, file_pattern = NULL, algo = "xxhash64") {
  if (is.character(x)) {
    if (length(x) == 1 && !is.na(x) && (file.exists(x) || dir.exists(x))) {
       if (dir.exists(x)) {
         files <- list.files(x, pattern = file_pattern, recursive = TRUE, full.names = FALSE)
         if (length(files) == 0) return(digest::digest("empty_dir", algo = algo))
         files <- sort(files)
         full_paths <- file.path(x, files)
         hashes <- vapply(full_paths, .fast_file_hash, character(1L), algo = algo)
         return(digest::digest(list(rel=files, dat=hashes), algo = algo))
       } else {
         return(.fast_file_hash(x, algo = algo))
       }
    }
    if (length(x) > 1) {
      return(vapply(x, function(el) {
        if (!is.na(el) && (file.exists(el) || dir.exists(el))) {
          if (dir.exists(el)) {
            .replace_paths_with_hashes(el, file_pattern, algo)
          } else {
            .fast_file_hash(el, algo)
          }
        } else {
          el
        }
      }, character(1)))
    }
    return(x)
  } else if (is.list(x)) {
    return(lapply(x, .replace_paths_with_hashes, file_pattern=file_pattern, algo=algo))
  } else if (is.environment(x) && !isNamespace(x) && !identical(x, .GlobalEnv)) {
    return(lapply(as.list(x), .replace_paths_with_hashes, file_pattern=file_pattern, algo=algo))
  } else if (inherits(x, "connection") || inherits(x, "DBIConnection")) {
     p <- .get_connection_path(x)
     if (!is.null(p)) return(.fast_file_hash(p, algo = algo))
  } else if (isS4(x)) {
    slot_hashes <- list()
    for (sn in slotNames(x)) {
      slot_hashes[[sn]] <- .replace_paths_with_hashes(slot(x, sn), file_pattern, algo)
    }
    return(digest::digest(slot_hashes, algo = algo))
  }
  # Check custom attributes for file paths
  attrs <- attributes(x)
  if (!is.null(attrs)) {
    std_attrs <- c("names", "class", "dim", "dimnames", "row.names",
                   "levels", "tsp", "comment")
    custom_attrs <- attrs[!names(attrs) %in% std_attrs]
    if (length(custom_attrs) > 0) {
      hashed_attrs <- lapply(custom_attrs, .replace_paths_with_hashes,
                             file_pattern = file_pattern, algo = algo)
      if (!identical(hashed_attrs, custom_attrs)) {
        return(digest::digest(list(value = x, hashed_attrs = hashed_attrs), algo = algo))
      }
    }
  }
  return(x)
}

#' Functions whose first argument names a file or directory
#' @keywords internal
.PATH_TARGET_FNS <- c("list.files", "list.dirs", "readRDS", "read.csv",
                      "read.table", "readLines", "scan", "file", "read_csv",
                      "read_tsv", "read_delim", "fread", "read.delim",
                      "source", "load")

#' Scan an AST for package, option and path dependencies
#'
#' Walks \code{expr}, and — when \code{envir} is available — follows calls into
#' user-defined functions so that a package, \code{getOption()} call or file
#' path used one or more levels below the cached function is still recorded.
#' Functions belonging to a package namespace are not descended into; the
#' package version covers them.
#'
#' @param expr A function, or an expression plus the \code{envir} it lives in.
#' @param envir Environment used to resolve called functions. Taken from
#'   \code{expr} when it is a function.
#' @param max_depth How many call levels below \code{expr} to follow.
#' @keywords internal
.collect_ast_deps <- function(expr, envir = NULL,
                              max_depth = getOption("cacheR.scan_depth", 5L),
                              .visited = NULL) {
  if (is.function(expr)) {
    if (is.null(envir)) envir <- environment(.unwrap_cached(expr))
    expr <- body(.unwrap_cached(expr))
  }

  pkgs <- character(); opts <- character()
  literals <- character(); symbols <- character()
  seen_names <- character()

  walker <- function(e) {
    if (is.symbol(e)) {
      seen_names <<- c(seen_names, as.character(e))
      return(invisible(NULL))
    }
    if (!is.call(e)) return(invisible(NULL))

    head <- e[[1]]
    fn_name <- ""
    if (is.symbol(head)) {
      fn_name <- as.character(head)
    } else if (is.call(head) && length(head) == 3L &&
               is.symbol(head[[1]]) &&
               as.character(head[[1]]) %in% c("::", ":::")) {
      # pkg::fn() / pkg:::fn() is a genuine package dependency
      pkgs <<- c(pkgs, as.character(head[[2]]))
      fn_name <- as.character(head[[3]])
    }

    if (nzchar(fn_name)) {
      if (fn_name %in% c("library", "require", "requireNamespace") &&
          length(e) >= 2) {
        arg <- e[[2]]
        if (is.character(arg)) pkgs <<- c(pkgs, arg)
        else if (is.symbol(arg)) pkgs <<- c(pkgs, as.character(arg))
      }
      if (fn_name == "getOption" && length(e) >= 2 && is.character(e[[2]])) {
        opts <<- c(opts, e[[2]])
      }
      if (fn_name %in% .PATH_TARGET_FNS && length(e) >= 2) {
        arg <- e[[2]]
        if (is.character(arg)) literals <<- c(literals, arg)
        else if (is.symbol(arg)) symbols <<- c(symbols, as.character(arg))
      }
    }
    lapply(e, walker)
  }
  walker(expr)

  # Follow calls into user-defined functions.
  if (is.environment(envir) && max_depth > 0L) {
    for (nm in unique(seen_names)) {
      val <- tryCatch(
        if (exists(nm, envir = envir, inherits = TRUE)) {
          get(nm, envir = envir, inherits = TRUE)
        } else NULL,
        error = function(e) NULL)
      if (!is.function(val)) next
      val <- .unwrap_cached(val)
      callee_env <- environment(val)
      if (is.null(callee_env)) next                       # primitive
      pkg_name <- environmentName(callee_env)
      # Package functions are covered by their package version; do not descend.
      if (nzchar(pkg_name) && pkg_name != "R_GlobalEnv") next

      id <- digest::digest(list(formals(val), body(val)), algo = "xxhash64")
      if (id %in% .visited) next
      sub <- tryCatch(
        .collect_ast_deps(val, envir = callee_env,
                          max_depth = max_depth - 1L,
                          .visited = c(.visited, id)),
        error = function(e) NULL)
      if (is.null(sub)) next
      pkgs <- c(pkgs, sub$pkgs); opts <- c(opts, sub$opts)
      literals <- c(literals, sub$literals); symbols <- c(symbols, sub$symbols)
    }
  }

  list(pkgs = unique(pkgs), opts = unique(opts),
       literals = unique(literals), symbols = unique(symbols))
}

#' Scan AST for Dependencies
#' @keywords internal
.scan_ast_deps <- function(expr, envir = NULL) {
  res <- .collect_ast_deps(expr, envir = envir)
  list(pkgs = res$pkgs, opts = res$opts)
}

#' Get Package Versions
#' @keywords internal
.get_pkg_versions <- function(pkgs) {
  if (length(pkgs) == 0) return(NULL)
  vapply(pkgs, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "NA"), character(1))
}

#' Scan function AST for path-like function calls
#' @keywords internal
.find_path_specs <- function(expr, envir = NULL) {
  res <- .collect_ast_deps(expr, envir = envir)
  list(literals = res$literals, symbols = res$symbols)
}

#' Robust Path Hashing
#' @keywords internal
.get_path_hash <- function(path, file_pattern = NULL, algo = "xxhash64") {
  path <- normalizePath(path, mustWork = FALSE)
  if (dir.exists(path)) {
    files <- list.files(path, pattern = file_pattern, recursive = TRUE, full.names = FALSE)
    if (length(files) == 0) return(digest::digest("empty_dir", algo = algo))
    files <- sort(files)
    full_paths <- file.path(path, files)
    hashes <- vapply(full_paths, .fast_file_hash, character(1L), algo = algo)
    dir_data <- list(relative_paths = files, content_hashes = hashes)
    return(digest::digest(dir_data, algo = algo))
  } 
  if (file.exists(path)) return(.fast_file_hash(path, algo = algo))
  return(NULL)
}

#' Helper: Standardize arguments to ignore variable names and fill defaults
#' @keywords internal
.get_canonical_values <- function(fun, call_obj, env) {
  # 1. Standardize the call (matches args to names, fixes order)
  matched_call <- match.call(definition = fun, call = call_obj, expand.dots = FALSE)

  # 2. Extract explicit arguments passed by user
  args_list <- as.list(matched_call)[-1]

  # 3. Identify missing (default) arguments
  defaults <- formals(fun)
  missing_args <- setdiff(names(defaults), names(args_list))

  # 4. Handle '...' specifically
  if ("..." %in% names(args_list)) {
    args_list[["..."]] <- NULL
  }

  # 5. Evaluate user-supplied args in the caller's env
  eval_values <- lapply(args_list, function(expr) {
    tryCatch(eval(expr, envir = env), error = function(e) expr)
  })

  # 6. Build a local env with evaluated args for default evaluation
  #    Parent is the function's own environment (closure) so defaults
  #    can reference both other args and captured variables.
  default_env <- list2env(eval_values, parent = environment(fun))

  # 7. Evaluate missing defaults in the local env
  for (arg in missing_args) {
    if (arg != "...") {
      eval_values[[arg]] <- tryCatch(
        eval(defaults[[arg]], envir = default_env),
        error = function(e) defaults[[arg]]
      )
    }
  }

  # 8. Sort by name (guard against zero-arg functions)
  if (length(eval_values) > 0) {
    eval_values <- eval_values[order(names(eval_values))]
  }
  return(eval_values)
}

#' Helper: Hash ONLY the globals used by the function (Scope Isolation)
#' @keywords internal
.get_scoped_env_hash <- function(fun, .visited = NULL) {
  if (!requireNamespace("codetools", quietly = TRUE)) {
    return(digest::digest(environment(fun)))
  }

  # See through cacheR wrappers: a nested cached call must contribute the
  # user's function, not cacheR's generic wrapper (which is identical for
  # every cached function and so would make the hash blind to the callee).
  fun <- .unwrap_cached(fun)

  # Cycle detection: track visited function identities.
  # useSource = FALSE is required, not cosmetic: R's closure printer evaluates
  # a `srcref` attribute that is not a genuine srcref, so printing with
  # useSource = TRUE can raise an error rather than return text.
  fun_id <- paste(capture.output(print.default(fun, useSource = FALSE)),
                  collapse = "\n")
  fun_id <- digest::digest(fun_id, algo = "xxhash64")
  if (fun_id %in% .visited) return("CYCLE")
  .visited <- c(.visited, fun_id)

  globals <- codetools::findGlobals(fun, merge = FALSE)
  used_names <- unique(c(globals$variables, globals$functions))
  env <- environment(fun)
  captured_globals <- list()

  for (var in used_names) {
    if (exists(var, envir = env, inherits = TRUE)) {
      val <- tryCatch(get(var, envir = env, inherits = TRUE), error = function(e) NULL)
      if (is.null(val)) next
      if (is.function(val)) {
        # Capture the callee's explicit declarations BEFORE unwrapping: they
        # live on the wrapper, not in the function's code, so hashing body +
        # formals + scope alone cannot see them change.
        decl <- .cacheR_decl_state(val)
        val <- .unwrap_cached(val)
        fun_env <- environment(val)
        if (is.null(fun_env)) next  # primitive — skip
        pkg_name <- environmentName(fun_env)
        if (nzchar(pkg_name) && pkg_name != "" && pkg_name != "R_GlobalEnv") {
          next
        }
        captured_globals[[var]] <- tryCatch(
          .with_decl(
            list(
              body = body(val),
              formals = formals(val),
              env_hash = .get_scoped_env_hash(val, .visited = .visited)
            ), decl),
          # Degraded fallback: the returned hash covers this function's own
          # code but NOT what it in turn depends on, so a change beneath it
          # will not invalidate the cache. Warn rather than fail silently —
          # a silent fallback here is a guaranteed stale hit.
          error = function(e) {
            warning(sprintf(
              paste0("cacheR: could not hash the scope of '%s' (%s); its own ",
                     "dependencies are NOT tracked and changes beneath it may ",
                     "not invalidate the cache."),
              var, conditionMessage(e)), call. = FALSE)
            .with_decl(list(body = body(val), formals = formals(val),
                            env_hash = "UNHASHABLE_SCOPE"), decl)
          }
        )
      } else {
        captured_globals[[var]] <- val
      }
    }
  }
  return(digest::digest(captured_globals))
}

#' Helper to hash inputs
#' @keywords internal
.hash_inputs <- function(inputs, hash_file_paths, file_pattern = NULL, algo = "xxhash64") {
  hashed_inputs <- list()
  for (nm in names(inputs)) {
    val <- inputs[[nm]]
    
    is_file <- FALSE
    if (is.character(val) && length(val) == 1 && !is.na(val) && (file.exists(val) || dir.exists(val))) {
      is_file <- TRUE
    }

    # Check for vector of file paths (length > 1)
    is_file_vector <- FALSE
    if (is.character(val) && length(val) > 1) {
      file_mask <- !is.na(val) & (file.exists(val) | dir.exists(val))
      if (any(file_mask)) is_file_vector <- TRUE
    }

    if (is_file) {
      norm_p <- normalizePath(val, winslash = "/", mustWork = FALSE)
      if (hash_file_paths) {
         hashed_inputs[[nm]] <- norm_p
      } else {
         hashed_inputs[[nm]] <- .replace_paths_with_hashes(norm_p, file_pattern, algo)
      }
    } else if (is_file_vector) {
      if (hash_file_paths) {
        hashed_inputs[[nm]] <- vapply(val, function(el) {
          if (!is.na(el) && (file.exists(el) || dir.exists(el))) {
            normalizePath(el, winslash = "/", mustWork = FALSE)
          } else {
            el
          }
        }, character(1))
      } else {
        hashed_inputs[[nm]] <- .replace_paths_with_hashes(val, file_pattern, algo)
      }
    } else {
       if (hash_file_paths) {
         hashed_inputs[[nm]] <- val
       } else {
         hashed_inputs[[nm]] <- .replace_paths_with_hashes(val, file_pattern, algo)
       }
    }
  }
  return(digest::digest(hashed_inputs, algo = algo))
}


# -------------------------------------------------------------------------
# 4. Main Decorator
# -------------------------------------------------------------------------

#' Default Cache Directory
#' @export
cacheR_default_dir <- function() {
  env_dir <- Sys.getenv("CACHER_DIR", unset = "")
  if (nzchar(env_dir)) return(env_dir)
  getOption("cacheR.dir", default = file.path(getwd(), ".cacheR"))
}


#' Create a caching decorator
#'
#' Returns a decorator (for use with \code{\%@\%}) that wraps a function with
#' disk-backed memoization.
#'
#' @param cache_dir Character path to the cache directory.
#'   Defaults to \code{cacheR_default_dir()}.
#' @param backend Character string selecting the serialization backend,
#'   either \code{"rds"} or \code{"qs2"}.
#' @param ignore_args Character vector of argument names to exclude from
#'   the cache key.
#' @param file_pattern Optional regex pattern used to filter files when
#'   hashing directory contents.
#' @param env_vars Character vector of environment variable names to include
#'   in the cache key.
#' @param hash_file_paths Logical; if \code{TRUE} (default), file path arguments
#'   are normalised and their content hashed as part of the cache key.
#' @param algo Character string specifying the hashing algorithm passed to
#'   \code{\link[digest]{digest}}. Default \code{"xxhash64"}.
#' @param version Optional version tag appended to the cache key so that
#'   cached results can be manually invalidated.
#' @param depends_on_files Character vector of file paths whose content
#'   should be included in the cache key.
#' @param depends_on_vars Character vector of global variable names whose
#'   values should be included in the cache key.
#' @return A decorator function suitable for use with \code{\%@\%}.
#' @export
cacheFile <- function(cache_dir       = NULL,
                      backend         = getOption("cacheR.backend", "rds"),
                      ignore_args     = NULL,
                      file_pattern    = NULL,
                      env_vars        = NULL,
                      hash_file_paths = TRUE,
                      algo            = "xxhash64",
                      version         = NULL,
                      depends_on_files = NULL,
                      depends_on_vars  = NULL) decorator %@% function(f) {

  force(f)
    if (is.null(cache_dir)) cache_dir <- cacheR_default_dir()
    if (!dir.exists(cache_dir)) {
      created <- dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
      if (!created) warning("cacheR: could not create cache directory: ", cache_dir, call. = FALSE)
    }
    if (dir.exists(cache_dir) && file.access(cache_dir, mode = 2) != 0) {
      warning("cacheR: cache directory is not writable: ", cache_dir, call. = FALSE)
    }
    cache_dir <- normalizePath(cache_dir, mustWork = FALSE)
    backend   <- match.arg(backend, c("rds", "qs2"))
    if (is.null(env_vars)) env_vars <- getOption("cacheR.env_vars", NULL)

    # Sync Graph from disk on init
    cacheTree_sync(cache_dir)
    # Scan f's body AND the user functions it calls (see .collect_ast_deps),
    # so packages, options and literal paths used below f are tracked too.
    ast_scan <- .collect_ast_deps(f)
    ast_deps <- list(pkgs = ast_scan$pkgs, opts = ast_scan$opts)
    ast_path_specs <- list(literals = ast_scan$literals,
                           symbols  = ast_scan$symbols)

    # The actual wrapped function
    wrapper <- function(..., .load = TRUE, .force = FALSE, .skip_save = FALSE) {
      # --- 1. CAPTURE & CANONICALIZE ARGUMENTS ---
      
      # A. Get the definition-based args (Standard args + Defaults)
      # We pass sys.call() to get the exact expression used to call this wrapper
      # parent.frame() is where the arguments (like 'x') exist.
      # Strip wrapper-specific params (.load, .force, .skip_save) so they don't
      # confuse match.call() when f doesn't have these params.
      raw_call <- sys.call()
      wrapper_params <- c(".load", ".force", ".skip_save")
      call_names <- names(raw_call)
      if (!is.null(call_names)) {
        keep <- !(call_names %in% wrapper_params)
        raw_call <- raw_call[keep]
      }
      canon_args <- .get_canonical_values(f, raw_call, parent.frame())
      
      # B. Handle Dots (...) Explicitly
      # .get_canonical_values strips '...' because they are hard to eval from call.
      # But inside this wrapper, 'list(...)' works perfectly.
      dots_values <- list(...)
      
      # Combine them: Named Defaults + Explicit Dots
      # This represents the "True Data" passed to the function.
      input_values <- c(canon_args, dots_values)
      
      if (!is.null(ignore_args)) {
        input_values <- input_values[ !names(input_values) %in% ignore_args ]
      }

      # C. Hash Inputs (Ignoring variable names, respecting content)
      input_hash <- .hash_inputs(input_values, hash_file_paths, file_pattern, algo)
      
      # --- 2. STATIC ANALYSIS (ENVIRONMENT & OPS) ---
      env_hash <- .get_scoped_env_hash(f)
      
      pkg_versions <- .get_pkg_versions(ast_deps$pkgs)
      current_envs <- if (!is.null(env_vars)) as.list(Sys.getenv(sort(env_vars), unset = NA)) else NULL
      current_opts <- if (length(ast_deps$opts) > 0) options()[ast_deps$opts] else NULL
      if (!is.null(current_opts)) current_opts <- current_opts[order(names(current_opts))]
      
      dir_states_key <- NULL
      if (hash_file_paths) {
        paths_to_hash <- unique(.extract_paths_recursively(input_values))
        if (length(paths_to_hash) > 0) {
           local_hasher <- function(p) .get_path_hash(p, file_pattern = file_pattern, algo = algo)
           dir_hashes <- vapply(paths_to_hash, local_hasher, character(1L))
           dir_states_key <- dir_hashes[order(names(dir_hashes))]
        }
      }

      # --- 3. COMPUTE FINAL KEY ---
      body_hash <- digest::digest(body(f), algo = algo)
      
      # Explicit file dependencies (declared via depends_on_files)
      explicit_deps_hash <- NULL
      if (!is.null(depends_on_files)) {
        dep_hashes <- vapply(depends_on_files, function(p) {
          .get_path_hash(p, file_pattern = file_pattern, algo = algo)
        }, character(1L))
        explicit_deps_hash <- dep_hashes[order(names(dep_hashes))]
      }

      # Explicit variable dependencies (declared via depends_on_vars)
      explicit_vars_hash <- NULL
      if (!is.null(depends_on_vars)) {
        explicit_vars_hash <- digest::digest(depends_on_vars, algo = algo)
      }

      # Hash literal paths detected by AST scan (e.g., list.files("/data"))
      path_specs_hash <- NULL
      if (length(ast_path_specs$literals) > 0) {
        spec_hashes <- vapply(ast_path_specs$literals, function(p) {
          if (file.exists(p) || dir.exists(p)) {
            .get_path_hash(p, file_pattern = file_pattern, algo = algo)
          } else {
            ""
          }
        }, character(1L))
        path_specs_hash <- spec_hashes[nzchar(spec_hashes)]
        if (length(path_specs_hash) == 0) path_specs_hash <- NULL
      }

      hashlist <- list(
        input_hash = input_hash,
        env_hash = env_hash,
        body_hash = body_hash,
        pkgs = pkg_versions,
        sys_envs = current_envs,
        sys_opts = current_opts,
        dir_states = dir_states_key,
        version = version,
        explicit_deps = explicit_deps_hash,
        explicit_vars = explicit_vars_hash,
        path_specs = path_specs_hash
      )
      
      master_key <- digest::digest(hashlist, algo = algo)
      
      # Determine Filename
      fname_raw <- tryCatch(as.character(sys.call()[[1]]), error = function(e) "anon")
      if (length(fname_raw) > 1) fname_raw <- "anon" # handle complex calls
      fname <- gsub("[^a-zA-Z0-9_]", "_", fname_raw)
      if (nchar(fname) > 50) fname <- substring(fname, 1, 50)
      
      outfile <- file.path(cache_dir, paste(fname, master_key, backend, sep = "."))
      
      # --- 4. PERSISTENCE LAYER ---
      
      # Register Graph Node
      node_id <- paste(fname, master_key, sep = "_")
      .register_node(node_id, "function", label = fname, code = paste(deparse(sys.call()), collapse=" "), cache_dir = cache_dir)
      
      if (length(.graph_cache$call_stack) > 0) {
        parent_id <- tail(.graph_cache$call_stack, 1)
        .register_edge(from = parent_id, to = node_id, cache_dir = cache_dir)
      }
      
      .graph_cache$call_stack <- c(.graph_cache$call_stack, node_id)
      on.exit(.graph_cache$call_stack <- head(.graph_cache$call_stack, -1), add = TRUE)
      
      # Track Input Files
      input_paths <- unique(.extract_paths_recursively(input_values))
      for (p in input_paths) track_file(p, cache_dir = cache_dir)

      # Track explicit file dependencies in graph
      if (!is.null(depends_on_files)) {
        for (p in depends_on_files) track_file(p, cache_dir = cache_dir)
      }

      # Hook
      if (exists(".cacheTree_register_node", mode = "function")) .cacheTree_register_node(node_id, fname, master_key, outfile)
      
      # --- 5. CHECK CACHE ---
      if (.load && !.force && file.exists(outfile)) {
        cached_obj <- tryCatch(.safe_load(outfile, backend), error = function(e) {
          warning(sprintf("cacheR: cache file unreadable (re-executing): %s", conditionMessage(e)), call. = FALSE)
          NULL
        })
        if (!is.null(cached_obj)) {
          if (is.list(cached_obj) && "value" %in% names(cached_obj)) {
            if (isTRUE(cached_obj$invisible)) return(invisible(cached_obj$value))
            return(cached_obj$value)
          }
          return(cached_obj)
        }
      }
      
      # --- VERBOSE MISS REPORTING ---
      if (isTRUE(getOption("cacheR.verbose"))) {
        existing <- list.files(cache_dir,
          pattern = paste0("^", fname, "\\..*\\.", backend, "$"),
          full.names = TRUE)
        if (length(existing) > 0) {
          newest <- existing[which.max(file.mtime(existing))]
          stored <- tryCatch(.safe_load(newest, backend), error = function(e) NULL)
          if (!is.null(stored) && is.list(stored) && "meta" %in% names(stored)) {
            sm <- stored$meta
            changes <- character()
            if (!identical(sm$body_hash, body_hash))    changes <- c(changes, "function body")
            if (!identical(sm$input_hash, input_hash))  changes <- c(changes, "arguments")
            if (!identical(sm$env_hash, env_hash))      changes <- c(changes, "environment/globals")
            if (!identical(sm$pkgs, pkg_versions))       changes <- c(changes, "package versions")
            if (!identical(sm$sys_envs, current_envs))   changes <- c(changes, "environment variables")
            if (!identical(sm$sys_opts, current_opts))   changes <- c(changes, "R options")
            if (!identical(sm$dir_states, dir_states_key)) changes <- c(changes, "file/directory contents")
            if (!identical(sm$version, version))           changes <- c(changes, "version")
            if (!identical(sm$explicit_deps, explicit_deps_hash)) changes <- c(changes, "explicit file dependencies")
            if (!identical(sm$explicit_vars, explicit_vars_hash)) changes <- c(changes, "explicit variable dependencies")
            if (!identical(sm$path_specs, path_specs_hash)) changes <- c(changes, "AST-detected path contents")
            if (length(changes) == 0) changes <- "unknown (possibly new argument combination)"
            message(sprintf("cacheR: miss for %s() -- changed: %s", fname, paste(changes, collapse = ", ")))
          } else {
            message(sprintf("cacheR: miss for %s() -- previous entry unreadable", fname))
          }
        } else {
          message(sprintf("cacheR: miss for %s() -- first execution", fname))
        }
      }

      # --- PARALLEL WAIT (sentinel check) ---
      sentinel <- paste0(outfile, ".computing")

      if (!.force && file.exists(sentinel)) {
        sentinel_info <- file.info(sentinel)
        sentinel_age <- as.numeric(difftime(Sys.time(), sentinel_info$mtime, units = "secs"))
        # Only wait if sentinel is fresh (< 1 hour); stale sentinels are ignored
        if (!is.na(sentinel_age) && sentinel_age < 3600) {
          wait_timeout <- getOption("cacheR.wait_timeout", 600)
          poll_interval <- getOption("cacheR.poll_interval", 2)
          waited <- 0
          while (waited < wait_timeout) {
            Sys.sleep(poll_interval)
            waited <- waited + poll_interval
            if (file.exists(outfile)) {
              cached_obj <- tryCatch(.safe_load(outfile, backend), error = function(e) NULL)
              if (!is.null(cached_obj)) {
                if (isTRUE(getOption("cacheR.verbose")))
                  message(sprintf("cacheR: %s() loaded from parallel worker after %.0fs wait", fname, waited))
                if (is.list(cached_obj) && "value" %in% names(cached_obj)) {
                  if (isTRUE(cached_obj$invisible)) return(invisible(cached_obj$value))
                  return(cached_obj$value)
                }
                return(cached_obj)
              }
            }
            # sentinel removed but no cache file -> other process failed, stop waiting
            if (!file.exists(sentinel)) break
          }
          if (isTRUE(getOption("cacheR.verbose")))
            message(sprintf("cacheR: %s() wait timed out after %ds; executing", fname, wait_timeout))
        }
      }

      # Create sentinel before executing (may fail on read-only dirs — that's OK)
      suppressWarnings(try(file.create(sentinel), silent = TRUE))
      on.exit(suppressWarnings(try(unlink(sentinel), silent = TRUE)), add = TRUE)

      # --- 6. EXECUTE (MISS) ---

      # Setup file monitoring for warning
      paths_to_monitor <- input_paths
      file_snapshots <- character()
      if (length(paths_to_monitor) > 0) {
         infos <- file.info(paths_to_monitor)
         file_snapshots <- paste(infos$size, unclass(infos$mtime))
         names(file_snapshots) <- paths_to_monitor
      }
      
      # RUN FUNCTION (capture visibility for invisible() preservation)
      dat_vis <- tryCatch(
        withVisible(f(...)),
        error = function(e) {
          .remove_graph_node(node_id, cache_dir)
          stop(e)
        }
      )
      dat <- dat_vis$value
      dat_invisible <- !dat_vis$visible

      # Check for file side-effects
      if (length(paths_to_monitor) > 0) {
         new_infos <- file.info(paths_to_monitor)
         new_snapshots <- paste(new_infos$size, unclass(new_infos$mtime))
         changed_files <- paths_to_monitor[file_snapshots != new_snapshots]
         if (length(changed_files) > 0) {
           warning(sprintf("cacheR: [WARNING] Function modified argument files during execution: %s.", paste(basename(changed_files), collapse=", ")))
         }
      }
      
      # --- 7. SAVE RESULT ---
      full_meta <- c(hashlist, list(
         fname = fname, 
         args_hash = master_key, 
         created = Sys.time(),
         cache_file = normalizePath(outfile, winslash = "/", mustWork = FALSE),
         cache_dir  = normalizePath(cache_dir, winslash = "/", mustWork = FALSE),
         args_values = input_values
      ))
      
      if (!.skip_save) {
        save_obj <- list(value=dat, meta=full_meta)
        if (dat_invisible) save_obj$invisible <- TRUE
        do_save <- function() .atomic_save(save_obj, outfile, backend)

        if (requireNamespace("filelock", quietly = TRUE)) {
          lock <- tryCatch(filelock::lock(paste0(outfile, ".lock"), timeout = 5000), error = function(e) NULL)
          if (!is.null(lock)) {
            on.exit(filelock::unlock(lock), add = TRUE)
            # Double-check if someone else wrote it while we waited
            if (.load && !.force && file.exists(outfile)) {
               cached_obj <- tryCatch(.safe_load(outfile, backend), error = function(e) NULL)
               if (!is.null(cached_obj)) {
                 if (is.list(cached_obj) && "value" %in% names(cached_obj)) {
                   if (isTRUE(cached_obj$invisible)) return(invisible(cached_obj$value))
                   return(cached_obj$value)
                 }
                 return(cached_obj)
               }
            }
            do_save()
          } else {
            warning("cacheR: could not acquire save lock; saving without lock", call. = FALSE)
            do_save()
          }
        } else { do_save() }
      }

      if (dat_invisible) invisible(dat) else dat
    }
    
    # Tag the wrapper with the function it wraps. .get_scoped_env_hash() and the
    # AST scanners use this to see through a nested cached call to the user's
    # own function, instead of hashing/scanning cacheR's generic wrapper.
    attr(wrapper, "cacheR_target") <- f

    # Record the explicit declarations too. They are not in the function's
    # code, so a caller hashing only body + formals + scope cannot see them
    # change -- it reads them back through .cacheR_decl_state(). Recorded here
    # rather than recovered from the closure's frames because these names are
    # spread across two frames (only some are re-assigned inside this one).
    attr(wrapper, "cacheR_decl") <- list(
      env_vars         = env_vars,
      depends_on_files = depends_on_files,
      depends_on_vars  = depends_on_vars,
      version          = version,
      algo             = algo,
      file_pattern     = file_pattern)

    return(wrapper)
}

#' Peel cacheR wrappers off a function
#'
#' Returns the innermost user function behind any stack of cacheR decorators.
#' Non-decorated functions are returned unchanged.
#' @keywords internal
.unwrap_cached <- function(val, max_depth = 20L) {
  depth <- 0L
  repeat {
    target <- attr(val, "cacheR_target", exact = TRUE)
    if (is.null(target) || !is.function(target)) return(val)
    depth <- depth + 1L
    if (depth > max_depth) return(val)
    val <- target
  }
}

#' Realised state of a cacheR wrapper's explicit declarations
#'
#' \code{env_vars}, \code{depends_on_files}, \code{depends_on_vars} and
#' \code{version} are declared on the wrapper rather than written in the
#' function's code. A caller that hashes only a callee's body, formals and
#' lexical scope therefore cannot see any of them change, and would serve a
#' stale result after e.g. an environment variable moved.
#'
#' This reads those declarations off a wrapper's decorator frame and realises
#' them exactly as the wrapper realises them for its own cache key, so a caller
#' that folds the result into its hash invalidates precisely when the callee
#' does. Returns \code{NULL} for a plain function or a wrapper that declares
#' nothing, so undeclared code paths keep their previous hashes.
#'
#' @param w A possibly cacheR-decorated function.
#' @keywords internal
.cacheR_decl_state <- function(w) {
  d <- attr(w, "cacheR_decl", exact = TRUE)
  if (!is.list(d)) return(NULL)

  env_vars  <- d$env_vars
  dep_files <- d$depends_on_files
  dep_vars  <- d$depends_on_vars
  version   <- d$version
  if (!length(env_vars) && !length(dep_files) &&
      !length(dep_vars) && is.null(version)) return(NULL)

  algo <- d$algo; if (is.null(algo)) algo <- "xxhash64"
  fpat <- d$file_pattern

  state <- list()
  if (length(env_vars)) {
    state$env_vars <- as.list(Sys.getenv(sort(env_vars), unset = NA))
  }
  if (length(dep_files)) {
    state$depends_on_files <- vapply(sort(dep_files), function(p) {
      h <- tryCatch(.get_path_hash(p, file_pattern = fpat, algo = algo),
                    error = function(err) NULL)
      if (is.null(h)) NA_character_ else h
    }, character(1L))
  }
  ## Mirrors the wrapper, which hashes the NAMES rather than the values -- see
  ## the note in cacheFile(). Diverging here would make a caller invalidate on
  ## a change its callee ignores.
  if (length(dep_vars)) {
    state$depends_on_vars <- digest::digest(dep_vars, algo = algo)
  }
  if (!is.null(version)) state$version <- version
  state
}

#' Attach declared state to a captured-global entry, only when there is any
#'
#' Keeps the hash of functions that declare nothing byte-identical to what it
#' was before declaration tracking existed.
#' @keywords internal
.with_decl <- function(entry, decl) {
  if (!is.null(decl) && length(decl)) entry$decl <- decl
  entry
}

# -------------------------------------------------------------------------
# 5. Export / Helpers
# -------------------------------------------------------------------------

#' Prune old cache files
#'
#' Removes cached result files older than a given number of days and cleans
#' up stale lock, temp, and computing sentinel files.
#'
#' @param cache_dir Character path to the cache directory to prune.
#' @param days_old Numeric; cache files with modification times older than
#'   this many days are deleted. Default \code{30}.
#' @return Invisible \code{NULL}.
#' @export
cachePrune <- function(cache_dir, days_old = 30) {
  if (!dir.exists(cache_dir)) return(invisible(NULL))

  # Prune old cache files
  cache_files <- list.files(cache_dir, pattern = "\\.(rds|qs2)$", full.names = TRUE)
  if (length(cache_files) > 0) {
    infos <- file.info(cache_files)
    cutoff <- Sys.time() - (days_old * 24 * 60 * 60)
    to_delete <- cache_files[infos$mtime < cutoff]
    if (length(to_delete) > 0) {
      unlink(to_delete)
      message(sprintf("Pruned %d cache files older than %d days.", length(to_delete), days_old))
    }
  }

  # Always clean up stale lock files, temp files, and computing sentinels
  lock_files <- list.files(cache_dir, pattern = "\\.lock$", full.names = TRUE)
  tmp_files <- list.files(cache_dir, pattern = "\\.tmp\\.", full.names = TRUE)
  computing_files <- list.files(cache_dir, pattern = "\\.computing$", full.names = TRUE)
  stale <- c(lock_files, tmp_files, computing_files)
  if (length(stale) > 0) {
    unlink(stale)
    message(sprintf("Removed %d stale lock/temp files.", length(stale)))
  }

  invisible(NULL)
}

#' Get info about the in-memory file state cache
#'
#' Returns the number of cached file fingerprints and the file paths tracked.
#' The file state cache avoids redundant re-hashing of unchanged files within
#' the same R session, but grows unbounded. Use \code{cache_file_state_clear()}
#' to free memory.
#'
#' @return A list with \code{n_entries} (integer) and \code{paths} (character vector).
#' @export
cache_file_state_info <- function() {
  entries <- ls(.file_state_cache)
  list(
    n_entries = length(entries),
    paths = entries
  )
}

#' Clear the in-memory file state cache
#'
#' Removes all cached file fingerprints and hashes. Subsequent file hash
#' lookups will re-read file metadata and recompute hashes.
#'
#' @return Invisible integer: number of entries cleared.
#' @export
cache_file_state_clear <- function() {
  n <- length(ls(.file_state_cache))
  rm(list = ls(.file_state_cache), envir = .file_state_cache)
  message(sprintf("Cleared %d entries from file state cache.", n))
  invisible(n)
}

#' Export to targets
#' @param path Character path to write the targets pipeline script.
#' @return Invisible \code{NULL}.
#' @export
export_targets_file <- function(path = "_targets.R") {
  nodes_env <- .graph_cache$nodes
  nodes_list <- as.list(nodes_env)
  
  header <- c("library(targets)", "library(tarchetypes)", "tar_option_set(packages = c('base'))", "", "list(")
  targets_list <- c()
  
  file_nodes <- Filter(function(x) x$type == "file", nodes_list)
  # Sort for deterministic output
  if (length(file_nodes) > 0) file_nodes <- file_nodes[order(names(file_nodes))]
  
  for (f in file_nodes) {
    t_name <- paste0("file_", gsub("[^a-zA-Z0-9_]", "_", basename(f$id)))
    # For file nodes, command is the path
    targets_list <- c(targets_list, sprintf("  tar_target(name = %s, command = \"%s\", format = \"file\")", t_name, f$id))
  }
  
  func_nodes <- Filter(function(x) x$type == "function", nodes_list)
  if (length(func_nodes) > 0) func_nodes <- func_nodes[order(names(func_nodes))]
  
  for (fn in func_nodes) {
    cmd <- if (!is.null(fn$code)) fn$code else "NULL"
    safe_name <- gsub("[^a-zA-Z0-9_]", "_", fn$label)
    targets_list <- c(targets_list, sprintf("  tar_target(name = %s, command = { %s })", safe_name, cmd))
  }
  
  writeLines(c(header, paste(targets_list, collapse = ",\n\n"), ")"), path)
  message(sprintf("Exported %d targets to %s", length(targets_list), path))
}

.atomic_save <- function(object, path, backend) {
  tmp_path <- paste0(path, ".tmp.", paste(sample(c(letters, 0:9), 8, replace=TRUE), collapse=""))
  tryCatch({
    if (backend == "qs2") { if (!requireNamespace("qs2", quietly=TRUE)) stop("qs2 required"); qs2::qs_save(object, tmp_path) }
    else { saveRDS(object, tmp_path) }
    file.rename(tmp_path, path)
  }, error = function(e) {
    if(file.exists(tmp_path)) unlink(tmp_path)
    warning(sprintf("cacheR: failed to save cache file '%s': %s", basename(path), conditionMessage(e)), call. = FALSE)
  })
}
.safe_load <- function(path, backend) {
  if (backend == "qs2") { if (!requireNamespace("qs2", quietly=TRUE)) stop("qs2 required"); qs2::qs_read(path) }
  else { readRDS(path) }
}
.get_recursive_closure_hash <- function(obj, visited=NULL, algo="xxhash64", version_checker=utils::packageVersion) {
   if(is.null(visited)) visited <- new.env(parent=emptyenv())
   if(is.function(obj)) {
     obj_id <- digest::digest(obj, algo = algo)
     if (exists(obj_id, envir = visited)) return(visited[[obj_id]])
     visited[[obj_id]] <- "RECURSION_CYCLE"
     
     fn_env <- environment(obj)
     if (is.environment(fn_env) && isNamespace(fn_env)) {
       pkg_name <- getNamespaceName(fn_env)
       pkg_ver <- tryCatch(as.character(version_checker(pkg_name)), error = function(e) "unknown")
       final_hash <- digest::digest(list(package = pkg_name, version = pkg_ver), algo = algo)
       visited[[obj_id]] <- final_hash
       return(final_hash)
     }

     body_hash <- digest::digest(list(formals(obj), body(obj)), algo=algo)
     globals   <- codetools::findGlobals(obj, merge = TRUE)
     dep_hashes <- lapply(globals, function(var_name) {
      val <- try(get(var_name, envir = fn_env), silent = TRUE)
      if (inherits(val, "try-error")) return(NULL)
      .get_recursive_closure_hash(val, visited, algo = algo, version_checker = version_checker)
     })
     final_hash <- digest::digest(list(body = body_hash, deps = dep_hashes), algo = algo)
     visited[[obj_id]] <- final_hash
     return(final_hash)
   }
   
   if (is.environment(obj)) {
     if (isNamespace(obj) || identical(obj, .GlobalEnv)) return(digest::digest(environmentName(obj), algo=algo))
     obj_list <- as.list(obj)
     if (length(obj_list) > 0) {
       obj_list <- obj_list[order(names(obj_list))]
       hashes <- lapply(obj_list, function(x) .get_recursive_closure_hash(x, visited, algo, version_checker))
       return(digest::digest(hashes, algo=algo))
     }
     return(digest::digest("empty_env", algo=algo))
   }
   
   if (is.list(obj)) {
     hashes <- lapply(obj, function(x) .get_recursive_closure_hash(x, visited, algo, version_checker))
     return(digest::digest(hashes, algo=algo))
   }
   
   return(digest::digest(.replace_paths_with_hashes(obj, algo=algo), algo=algo))
}