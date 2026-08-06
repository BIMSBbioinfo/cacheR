#' Decorator application operator
#'
#' Applies a decorator returned by [cacheFile()] to a function.
#'
#' @param decorator A decorator object, such as that returned by [cacheFile()].
#' @param f A function to decorate.
#'
#' @return A new function with caching behavior.
#' @name grapes-at-grapes
#' @export
`%@%` <- function(decorator, f) {
  if (!is.function(f)) {
    stop("Right-hand side of %@% must be a function.", call. = FALSE)
  }
  UseMethod("%@%", decorator)
}

#' @rdname grapes-at-grapes
#' @export
`%@%.default` <- function(decorator, f) {
  stop(
    sprintf(
      "%s (class: %s) is not a decorator",
      deparse(substitute(decorator)),
      paste(class(decorator), collapse = ", ")
    ),
    call. = FALSE
  )
}

#' @rdname grapes-at-grapes
#' @export
`%@%.decorator` <- function(decorator, f) {
  # calls: list(decorator, f) plus possibly more if chained
  mc <- match.call(expand.dots = FALSE)
  decorator_calls <- as.list(mc)[-1L]  # drop the `%@%` symbol

  # Patch delayed decorator.
  patched_calls <- attr(decorator, "calls", exact = TRUE)
  if (!is.null(patched_calls)) {
    # first element of decorator_calls is the decorator itself,
    # which is already represented in patched_calls.
    decorator_calls <- c(patched_calls, decorator_calls[-1L])
  }

  # If RHS is itself a decorator, create a *combined* decorator lazily.
  if (inherits(f, "decorator")) {
    .delayed_decorate(decorator, f, decorator_calls)
  } else {
    # Actual decoration: apply decorator to f
    wrapped <- decorator(f)

    # All but the last element of decorator_calls correspond to decorators,
    # last element is the function itself.
    prettify(
      f = wrapped,
      original = f,
      decorator_calls = decorator_calls[-length(decorator_calls)]
    )
  }
}

#' Turn a function into a decorator.
#' @param f A function to wrap as a decorator.
#' @return A decorator object (function with class \code{"decorator"}).
#' @export
decorator <- function(f) {
  stopifnot(is.function(f))
  structure(
    f,
    class = c("decorator", setdiff(class(f), "decorator"))
  )
}

# Make `decorator` itself a decorator, as in the original code.
decorator <- decorator(decorator)

#' Pretty-print decorated functions.
#' @param x A decorated function.
#' @param useSource Logical; use source references if available.
#' @param ... Additional arguments passed to \code{print.function}.
#' @return Invisible \code{x}.
#' @export
print.decorated <- function(x, useSource = TRUE, ...) {
  bare_fun <- function(f) {
    bare <- unclass(f)
    attr(bare, "decorators") <- NULL
    attr(bare, "original_fn") <- NULL
    attr(bare, "cacheR_target") <- NULL
    bare
  }

  # When srcrefs were stripped at parse time the wrapper carries no srcref, so
  # printing it would show cacheR's generic wrapper rather than the user's
  # function. Show the recorded original in that case.
  orig_fn <- attr(x, "original_fn", exact = TRUE)
  fun_def <- if (!is.null(orig_fn) && is.null(attr(x, "srcref", exact = TRUE))) {
    deparse(orig_fn)
  } else {
    capture.output(print.function(bare_fun(x), useSource = useSource, ...))
  }

  decorators <- attr(x, "decorators", exact = TRUE)
  if (!is.null(decorators)) {
    for (d in decorators) {
      cat(deparse(d), "%@%\n")
    }
  }

  cat(fun_def, sep = "\n")
  invisible(x)
}

# If you're in a package, do this in .onLoad instead:
# box::register_S3_method('print', 'decorated', print.decorated)

#' Attach pretty metadata to a decorated function.
#' @param f The wrapped function.
#' @param original The original unwrapped function.
#' @param decorator_calls List of decorator call expressions.
#' @return The function \code{f} with class \code{"decorated"} and metadata attributes.
#' @export
prettify <- function(f, original, decorator_calls) {
  # Keep any existing srcref if present. When the original has none (R was
  # started with keep.source = FALSE, the default under Rscript) we must NOT
  # substitute body(original): R's closure printer evaluates a `srcref`
  # attribute that is not a genuine srcref, so `print(decorated_fn)` would
  # raise "could not find function ..." for whatever the body calls. That
  # error also broke .get_scoped_env_hash(), silently disabling invalidation
  # for nested cached functions. The original body is kept under its own
  # attribute instead and used by pretty_code()/print.decorated().
  if (!is.null(attr(original, "srcref"))) {
    attr(f, "srcref") <- attr(original, "srcref")
  } else {
    # Drop the wrapper's own srcref — it points into cacheFile.R, not the
    # user's code — and record the original for printing instead.
    attr(f, "srcref") <- NULL
    attr(f, "original_fn") <- original
  }

  attr(f, "decorators") <- decorator_calls
  class(f) <- unique(c("decorated", class(f)))
  f
}

#' Get a "pretty" code representation for a function.
#' @param f A decorated function.
#' @return The source reference or body of the function.
#' @export
pretty_code <- function(f) {
  srcref <- attr(f, "srcref", exact = TRUE)
  if (!is.null(srcref)) return(srcref)
  orig <- attr(f, "original_fn", exact = TRUE)
  if (!is.null(orig)) return(body(orig))
  body(f)
}

#' Combine two decorators lazily into a new decorator.
#' @keywords internal
.delayed_decorate <- function(d1, d2, decorator_calls) {
  stopifnot(inherits(d1, "decorator"), inherits(d2, "decorator"))

  structure(
    decorator(function(f) d1(d2(f))),
    calls = decorator_calls
  )
}
