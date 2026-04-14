#' Convert Input to a Mapping Function
#'
#' Converts a formula, existing function, or atomic vector into a
#' function suitable for use in the \code{map}, \code{map2}, and
#' \code{pmap} families.
#'
#' @param .f A function, one-sided formula, or atomic vector.
#'   \describe{
#'     \item{Function}{Returned unchanged.}
#'     \item{Formula}{A one-sided formula (e.g., \code{~ .x + 1}) is
#'       converted to a function.
#'       The right-hand side is evaluated in an environment where
#'       positional pronouns \code{.x}, \code{.y}, \code{.z} and
#'       numbered arguments \code{..1}, \code{..2}, \ldots are bound to
#'       the corresponding elements of \code{...}.}
#'     \item{Atomic vector}{Returned unchanged (intended for use as an
#'       extractor with \code{\link{pluck}}).}
#'   }
#'
#' @return A function.
#'   When \code{.f} is already a function or an atomic vector it is
#'   returned as-is.
#'   When \code{.f} is a formula the returned function accepts
#'   \code{...} and evaluates the formula's right-hand side with the
#'   positional bindings described above.
#'
#' @details
#' This helper mirrors the behaviour of
#' \code{purrr::\link[purrr]{as_mapper}} for the formula and function
#' cases, providing a dependency-free alternative for internal use.
#'
#' @examples
#' \dontrun{
#' f <- as_mapper(~ .x + 1)
#' f(10)
#' # [1] 11
#'
#' g <- as_mapper(~ .x + .y)
#' g(2, 3)
#' # [1] 5
#' }
#'
#' @seealso \code{\link{map}}, \code{\link{map2}}, \code{\link{pmap}}
#'
#' @keywords internal
as_mapper <- function(.f) {
  if (inherits(.f, "formula")) {
    .formula <- .f
    fn <- function(...) {
      dots <- list(...)
      local_env <- new.env(parent = environment(.formula))

      if (length(dots) >= 1) assign(".x", dots[[1]], envir = local_env)
      if (length(dots) >= 2) assign(".y", dots[[2]], envir = local_env)
      if (length(dots) >= 3) assign(".z", dots[[3]], envir = local_env)

      # Replace ..1, ..2, etc. with .x, .y, .z or .__i__ placeholders
      expr <- .formula[[2]]
      expr <- replace_dotdot(expr, dots, local_env)

      eval(expr, envir = local_env)
    }
    return(fn)
  } else if (is.character(.f) || is.numeric(.f)) {
    # String/numeric extractors: pluck shorthand (like purrr)
    .key <- .f
    extractor <- function(.x, ...) pluck(.x, .key)
    return(extractor)
  }
  .f
}

#' Replace ..1, ..2, etc. in a Formula Expression
#'
#' @param expr An R expression (language object) to process.
#' @param dots A list of arguments passed to the formula function, used to determine how many ..i placeholders to replace.
#' @param env An environment where the ..i placeholders will be assigned their corresponding values from dots.
#'
#' @returns The modified expression with ..1, ..2, etc. replaced by .x, .y, .z or unique placeholders.
#' @noRd
replace_dotdot <- function(expr, dots, env) {
  if (is.symbol(expr)) {
    nm <- as.character(expr)
    if (grepl("^\\.\\.[0-9]+$", nm)) {
      idx <- as.integer(sub("^\\.\\.", "", nm))
      placeholder <- paste0("..__", idx, "__")
      assign(placeholder, dots[[idx]], envir = env)
      return(as.symbol(placeholder))
    }
    return(expr)
  }
  if (is.call(expr)) {
    expr[] <- lapply(expr, replace_dotdot, dots = dots, env = env)
    return(expr)
  }
  expr
}



#' Apply a Function to Each Element of a List or Vector
#'
#' A family of lightweight mapping functions modelled after
#' \code{purrr::\link[purrr]{map}}.
#' \code{map()} always returns a list; the typed variants
#' (\code{map_chr}, \code{map_dbl}, \code{map_int}, \code{map_lgl})
#' return atomic vectors of the indicated type; and the data-frame
#' variants (\code{map_dfr}, \code{map_dfc}) row-bind or column-bind
#' the results into a single \code{data.frame}.
#'
#' @param .x A list or atomic vector.
#' @param .f A function, one-sided formula, or atomic vector.
#'   Formulas are converted via \code{\link{as_mapper}}.
#' @param ... Additional arguments passed to \code{.f} after the
#'   element of \code{.x}.
#'
#' @return
#' \describe{
#'   \item{\code{map}}{A list the same length as \code{.x}.}
#'   \item{\code{map_chr}}{A character vector the same length as
#'     \code{.x}.}
#'   \item{\code{map_dbl}}{A double (numeric) vector the same length as
#'     \code{.x}.}
#'   \item{\code{map_int}}{An integer vector the same length as
#'     \code{.x}.}
#'   \item{\code{map_lgl}}{A logical vector the same length as
#'     \code{.x}.}
#'   \item{\code{map_dfr}}{A \code{data.frame} formed by
#'     \code{\link{rbind}}-ing the per-element results.}
#'   \item{\code{map_dfc}}{A \code{data.frame} formed by
#'     \code{\link{cbind}}-ing the per-element results.}
#' }
#'
#' @details
#' These functions provide a dependency-free subset of the
#' \pkg{purrr} mapping interface.
#' \code{map()} is a thin wrapper around \code{\link{lapply}};
#' the typed variants use \code{\link{vapply}} with an appropriate
#' \code{FUN.VALUE} template.
#'
#' @examples
#' \dontrun{
#' map(1:3, ~ .x * 2)
#' # list(2, 4, 6)
#'
#' map_dbl(1:3, ~ .x^2)
#' # [1] 1 4 9
#'
#' map_chr(letters[1:3], toupper)
#' # [1] "A" "B" "C"
#' }
#'
#' @family map
#' @seealso \code{\link{as_mapper}}, \code{\link{map2}},
#'   \code{\link{pmap}}, \code{\link{imap}}, \code{\link{walk}}
#'
#' @keywords internal
map <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  lapply(.x, .f, ...)
}

#' @rdname map
#' @return A character vector.
#' @keywords internal
map_chr <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  vapply(.x, .f, FUN.VALUE = character(1), ...)
}

#' @rdname map
#' @return A numeric (double) vector.
#' @keywords internal
map_dbl <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  vapply(.x, .f, FUN.VALUE = numeric(1), ...)
}

#' @rdname map
#' @return An integer vector.
#' @keywords internal
map_int <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  vapply(.x, .f, FUN.VALUE = integer(1), ...)
}

#' @rdname map
#' @return A logical vector.
#' @keywords internal
map_lgl <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  vapply(.x, .f, FUN.VALUE = logical(1), ...)
}

#' @rdname map
#' @return A \code{data.frame} created by row-binding per-element results.
#' @keywords internal
map_dfr <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  result_list <- lapply(.x, .f, ...)
  do.call(rbind, lapply(result_list, as.data.frame))
}

#' @rdname map
#' @return A \code{data.frame} created by column-binding per-element
#'   results.
#' @keywords internal
map_dfc <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  result_list <- lapply(.x, .f, ...)
  do.call(cbind, lapply(result_list, as.data.frame))
}



# ======================================================================
# MAP2
# ======================================================================

#' Apply a Function to Pairs of Elements from Two Lists
#'
#' A family of mapping functions that iterate over two inputs in
#' parallel, modelled after \code{purrr::\link[purrr]{map2}}.
#' \code{map2()} returns a list; the typed variants return atomic
#' vectors; and the data-frame variants row-bind or column-bind the
#' results.
#'
#' @param .x,.y Two vectors or lists of the same length (or length one,
#'   which is recycled).
#' @param .f A function or one-sided formula taking (at least) two
#'   arguments.
#'   Formulas are converted via \code{\link{as_mapper}};
#'   \code{.x} is bound to the first argument and \code{.y} to the
#'   second.
#' @param ... Additional arguments passed to \code{.f} after the pair
#'   of elements.
#'
#' @return
#' \describe{
#'   \item{\code{map2}}{A list the same length as \code{.x}.}
#'   \item{\code{map2_chr}}{A character vector.}
#'   \item{\code{map2_dbl}}{A double (numeric) vector.}
#'   \item{\code{map2_int}}{An integer vector.}
#'   \item{\code{map2_lgl}}{A logical vector.}
#'   \item{\code{map2_dfr}}{A \code{data.frame} formed by
#'     \code{\link{rbind}}-ing per-pair results.}
#'   \item{\code{map2_dfc}}{A \code{data.frame} formed by
#'     \code{\link{cbind}}-ing per-pair results.}
#' }
#'
#' @details
#' All variants are thin wrappers around \code{\link{mapply}} with
#' \code{SIMPLIFY = FALSE}.
#' The typed variants coerce the unlisted result to the target type.
#'
#' @examples
#' \dontrun{
#' map2(1:3, 4:6, ~ .x + .y)
#' # list(5, 7, 9)
#'
#' map2_dbl(1:3, 4:6, `+`)
#' # [1] 5 7 9
#' }
#'
#' @family map2
#' @seealso \code{\link{as_mapper}}, \code{\link{map}},
#'   \code{\link{pmap}}, \code{\link{walk2}}
#'
#' @keywords internal
map2 <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)
}

#' @rdname map2
#' @return A character vector.
#' @keywords internal
map2_chr <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  unlist(mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE))
}

#' @rdname map2
#' @return A numeric (double) vector.
#' @keywords internal
map2_dbl <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  as.numeric(unlist(mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)))
}

#' @rdname map2
#' @return An integer vector.
#' @keywords internal
map2_int <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  as.integer(unlist(mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)))
}

#' @rdname map2
#' @return A logical vector.
#' @keywords internal
map2_lgl <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  as.logical(unlist(mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)))
}

#' @rdname map2
#' @return A \code{data.frame} created by row-binding per-pair results.
#' @keywords internal
map2_dfr <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  result_list <- mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)
  do.call(rbind, lapply(result_list, as.data.frame))
}

#' @rdname map2
#' @return A \code{data.frame} created by column-binding per-pair
#'   results.
#' @keywords internal
map2_dfc <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  result_list <- mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)
  do.call(cbind, lapply(result_list, as.data.frame))
}



# ======================================================================
# PMAP
# ======================================================================

#' Apply a Function to Multiple Lists in Parallel
#'
#' A family of mapping functions that iterate over an arbitrary number
#' of inputs in parallel, modelled after
#' \code{purrr::\link[purrr]{pmap}}.
#' \code{pmap()} returns a list; the typed variants return atomic
#' vectors; and the data-frame variants row-bind or column-bind the
#' results.
#'
#' @param .l A list of vectors or lists, all of the same length.
#'   Each element of \code{.l} supplies one argument to \code{.f} at
#'   each position.
#'   If \code{.l} is named, the names are matched to the formal
#'   arguments of \code{.f}.
#' @param .f A function or one-sided formula.
#'   The function should accept as many arguments as there are elements
#'   in \code{.l}.
#'   Formulas are converted via \code{\link{as_mapper}}.
#' @param ... Additional arguments passed to \code{.f} after the
#'   elements drawn from \code{.l}.
#'
#' @return
#' \describe{
#'   \item{\code{pmap}}{A list whose length equals the common length of
#'     the elements of \code{.l}.}
#'   \item{\code{pmap_chr}}{A character vector.}
#'   \item{\code{pmap_dbl}}{A double (numeric) vector.}
#'   \item{\code{pmap_int}}{An integer vector.}
#'   \item{\code{pmap_lgl}}{A logical vector.}
#'   \item{\code{pmap_dfr}}{A \code{data.frame} formed by
#'     \code{\link{rbind}}-ing per-index results.}
#'   \item{\code{pmap_dfc}}{A \code{data.frame} formed by
#'     \code{\link{cbind}}-ing per-index results.}
#' }
#'
#' @details
#' All variants delegate to \code{\link{mapply}} via
#' \code{\link{do.call}}, passing the elements of \code{.l} as
#' parallel arguments.
#'
#' @examples
#' \dontrun{
#' pmap(list(1:3, 4:6, 7:9), ~ ..1 + ..2 + ..3)
#' # list(12, 15, 18)
#'
#' pmap_dbl(list(a = 1:3, b = 4:6), function(a, b) a * b)
#' # [1]  4 10 18
#' }
#'
#' @family pmap
#' @seealso \code{\link{as_mapper}}, \code{\link{map}},
#'   \code{\link{map2}}, \code{\link{pwalk}}
#'
#' @keywords internal
pmap <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  n <- length(.l[[1]])
  lapply(seq_len(n), function(i) {
    args <- lapply(.l, `[[`, i)
    do.call(.f, c(args, list(...)))
  })
}

#' @rdname pmap
#' @return A character vector.
#' @keywords internal
pmap_chr <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  result <- do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  as.character(unlist(result))
}

#' @rdname pmap
#' @return A numeric (double) vector.
#' @keywords internal
pmap_dbl <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  result <- do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  as.numeric(unlist(result))
}

#' @rdname pmap
#' @return An integer vector.
#' @keywords internal
pmap_int <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  result <- do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  as.integer(unlist(result))
}

#' @rdname pmap
#' @return A logical vector.
#' @keywords internal
pmap_lgl <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  result <- do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  as.logical(unlist(result))
}

#' @rdname pmap
#' @return A \code{data.frame} created by row-binding per-index results.
#' @keywords internal
pmap_dfr <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  result_list <- do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  do.call(rbind, lapply(result_list, as.data.frame))
}

#' @rdname pmap
#' @return A \code{data.frame} created by column-binding per-index
#'   results.
#' @keywords internal
pmap_dfc <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  result_list <- do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  do.call(cbind, lapply(result_list, as.data.frame))
}



# ======================================================================
# WALK
# ======================================================================

#' Apply a Function for Side Effects
#'
#' Execute \code{.f} on each element (or pair / tuple of elements) for
#' its side effects, returning the input invisibly.
#' \code{walk()} iterates over a single input, \code{walk2()} over two
#' inputs in parallel, and \code{pwalk()} over an arbitrary number of
#' inputs stored in a list.
#'
#' These functions are the side-effect counterparts of \code{\link{map}},
#' \code{\link{map2}}, and \code{\link{pmap}}, respectively.
#'
#' @inheritParams map
#' @param .y A vector or list the same length as \code{.x}
#'   (used by \code{walk2} only).
#' @param .l A list of vectors or lists of equal length
#'   (used by \code{pwalk} only).
#'
#' @return
#' \describe{
#'   \item{\code{walk}}{Invisibly returns \code{.x}.}
#'   \item{\code{walk2}}{Invisibly returns \code{.x}.}
#'   \item{\code{pwalk}}{Invisibly returns \code{.l}.}
#' }
#'
#' @examples
#' \dontrun{
#' walk(1:3, print)
#' # prints 1, 2, 3; returns 1:3 invisibly
#'
#' walk2(letters[1:3], 1:3, function(l, n) cat(l, "=", n, "\n"))
#' }
#'
#' @family walk
#' @seealso \code{\link{map}}, \code{\link{map2}}, \code{\link{pmap}}
#'
#' @keywords internal
walk <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  lapply(.x, .f, ...)
  invisible(.x)
}

#' @rdname walk
#' @return Invisibly returns \code{.x}.
#' @keywords internal
walk2 <- function(.x, .y, .f, ...) {
  .f <- as_mapper(.f)
  mapply(.f, .x, .y, MoreArgs = list(...), SIMPLIFY = FALSE)
  invisible(.x)
}

#' @rdname walk
#' @return Invisibly returns \code{.l}.
#' @keywords internal
pwalk <- function(.l, .f, ...) {
  .f <- as_mapper(.f)
  do.call(mapply, c(FUN = .f, .l, MoreArgs = list(...), SIMPLIFY = FALSE))
  invisible(.l)
}



# ======================================================================
# IMAP
# ======================================================================

#' Apply a Function to Each Element with Its Index or Name
#'
#' A family of indexed mapping functions modelled after
#' \code{purrr::\link[purrr]{imap}}.
#' \code{.f} receives two arguments: the element value and its name
#' (if \code{.x} is named) or its integer position (if \code{.x} is
#' unnamed).
#'
#' @param .x A list or atomic vector.
#' @param .f A function or one-sided formula taking two arguments:
#'   the element value (\code{.x} / \code{..1}) and the index or name
#'   (\code{.y} / \code{..2}).
#'   Formulas are converted via \code{\link{as_mapper}}.
#' @param ... Additional arguments passed to \code{.f}.
#'
#' @return
#' \describe{
#'   \item{\code{imap}}{A list the same length as \code{.x}.}
#'   \item{\code{imap_chr}}{A character vector.}
#'   \item{\code{imap_dbl}}{A double (numeric) vector.}
#'   \item{\code{imap_dfr}}{A \code{data.frame} formed by
#'     \code{\link{rbind}}-ing per-element results.}
#' }
#'
#' @details
#' When \code{.x} has names, the second argument to \code{.f} is the
#' element name (a character string).
#' When \code{.x} is unnamed, the second argument is the positional
#' index (an integer).
#'
#' @examples
#' \dontrun{
#' imap_chr(c(a = 1, b = 2), ~ paste(.y, "=", .x))
#' # [1] "a = 1" "b = 2"
#'
#' imap_dbl(10:12, ~ .x + .y)
#' # [1] 11 13 15
#' }
#'
#' @family imap
#' @seealso \code{\link{map}}, \code{\link{as_mapper}}
#'
#' @keywords internal
imap <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  idx <- if (is.null(names(.x))) seq_along(.x) else names(.x)
  mapply(.f, .x, idx, MoreArgs = list(...), SIMPLIFY = FALSE)
}

#' @rdname imap
#' @return A character vector.
#' @keywords internal
imap_chr <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  idx <- if (is.null(names(.x))) seq_along(.x) else names(.x)
  as.character(unlist(mapply(.f, .x, idx, MoreArgs = list(...), SIMPLIFY = FALSE)))
}

#' @rdname imap
#' @return A numeric (double) vector.
#' @keywords internal
imap_dbl <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  idx <- if (is.null(names(.x))) seq_along(.x) else names(.x)
  as.numeric(unlist(mapply(.f, .x, idx, MoreArgs = list(...), SIMPLIFY = FALSE)))
}

#' @rdname imap
#' @return A \code{data.frame} created by row-binding per-element
#'   results.
#' @keywords internal
imap_dfr <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  idx <- if (is.null(names(.x))) seq_along(.x) else names(.x)
  result_list <- mapply(.f, .x, idx, MoreArgs = list(...), SIMPLIFY = FALSE)
  do.call(rbind, lapply(result_list, as.data.frame))
}

#' @rdname imap
#' @return Invisibly returns \code{.x} (called for side effects).
#' @keywords internal
iwalk <- function(.x, .f, ...) {
  .f <- as_mapper(.f)
  idx <- if (is.null(names(.x))) seq_along(.x) else names(.x)
  mapply(.f, .x, idx, MoreArgs = list(...), SIMPLIFY = FALSE)
  invisible(.x)
}


#' Extract an Element from a Nested Structure
#'
#' Safely navigates into a nested list or vector using a sequence of
#' accessors (names, integer positions, or functions), returning a
#' default value when any accessor fails.
#'
#' @param .x A list, vector, or other sub-settable object.
#' @param ... A sequence of accessors applied left-to-right to
#'   progressively drill into \code{.x}.
#'   Each accessor may be:
#'   \describe{
#'     \item{Integer or double}{Used as a positional index via
#'       \code{[[}.
#'       Out-of-range indices return \code{.default}.}
#'     \item{Character}{Used as a name-based index via \code{[[}.
#'       Missing names return \code{.default}.}
#'     \item{Function}{Called with the current intermediate value as its
#'       sole argument.
#'       The return value becomes the new intermediate value.}
#'   }
#' @param .default The value to return if any accessor fails (index out
#'   of bounds, name not found, intermediate or final value is
#'   \code{NULL}).
#'   Defaults to \code{NULL}.
#'
#' @return The value found at the end of the accessor chain, or
#'   \code{.default} if any step along the way fails.
#'
#' @details
#' This function provides a dependency-free equivalent of
#' \code{purrr::\link[purrr]{pluck}}.
#' It is intentionally strict: accessor types other than integer,
#' character, or function cause an error.
#'
#' When no accessors are supplied (\code{...} is empty), \code{.x}
#' itself is returned.
#'
#' @examples
#' \dontrun{
#' x <- list(a = list(b = list(c = 42)))
#'
#' pluck(x, "a", "b", "c")
#' # [1] 42
#'
#' pluck(x, "a", "z", .default = NA)
#' # [1] NA
#'
#' pluck(x, "a", "b", "c", sqrt)
#' # [1] 6.480741
#'
#' # Positional access
#' pluck(list(10, 20, 30), 2)
#' # [1] 20
#'
#' # Out-of-range returns .default
#' pluck(list(10, 20), 5, .default = -1)
#' # [1] -1
#' }
#'
#' @seealso \code{\link{map}}, \code{\link{as_mapper}}
#'
#' @keywords internal
pluck <- function(.x, ..., .default = NULL) {

  accessors <- list(...)

  # if no accessors return the object itself
  if (length(accessors) == 0) return(.x)

  result <- .x

  for (accessor in accessors) {

    # if at any point result is NULL return .default
    if (is.null(result)) return(.default)

    # ---- Integer or Double index ----
    if (is.numeric(accessor)) {
      accessor <- as.integer(accessor)
      if (accessor > length(result) || accessor < 1) return(.default)
      result <- result[[accessor]]

      # ---- Character (name) index ----
    } else if (is.character(accessor)) {
      if (!accessor %in% names(result)) return(.default)
      result <- result[[accessor]]

      # ---- Function accessor ----
    } else if (is.function(accessor)) {
      result <- accessor(result)

    } else {
      stop("Accessor must be an integer, character, or function")
    }
  }

  # return .default if result is NULL
  if (is.null(result)) return(.default)

  result
}

