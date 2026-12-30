# ---------------------------------------------------------------------------
# Versions: which engine produced a result, and has it changed since?
#
# A `ggcpt` recorded the method, the penalty, the call and the runtime, and
# not which version of the engine computed it. With thirty-five engines
# maintained by other people that is the reproducibility story failing at
# the last step: 0.5.0 already met three version-specific upstream
# behaviours (HDCD's threshold bug, binsegRcpp's cost set, ChangePointTaylor's
# bootstrap range), so the package reasoned about versions in its code and
# never recorded them in its results.
# ---------------------------------------------------------------------------

# Internal: the installed version of a package as a string, or NA. Reads the
# DESCRIPTION rather than loading the namespace, for the reason
# engine_installed() gives: loading is not free and can fail for reasons
# that have nothing to do with the version.
#' @noRd
engine_version <- function(pkg) {
  if (length(pkg) != 1L || is.na(pkg) || !nzchar(pkg)) return(NA_character_)
  if (identical(pkg, "ggchangepoint")) {
    return(as.character(utils::packageVersion("ggchangepoint")))
  }
  path <- suppressWarnings(find.package(pkg, quiet = TRUE))
  if (length(path) == 0L) return(NA_character_)
  v <- tryCatch(read.dcf(file.path(path[1], "DESCRIPTION"),
                         fields = "Version")[1, 1],
                error = function(e) NA_character_)
  if (is.null(v) || length(v) == 0L) NA_character_ else as.character(v)
}

# Internal: the version stamp a result carries. Built once, when the result
# is made, so it records the engine that ran rather than the one installed
# when the object is later read.
#' @noRd
version_stamp <- function(method, engine = NULL) {
  if (is.null(engine)) {
    reg <- full_registry()
    engine <- reg$engine[match(method, reg$method)]
  }
  engine <- if (length(engine) == 1L && !is.na(engine)) engine else NA_character_
  list(
    engine = engine,
    engine_version = engine_version(engine),
    ggchangepoint = cached("own_version", as.character(
      utils::packageVersion("ggchangepoint"))),
    r = paste(R.version$major, R.version$minor, sep = "."),
    created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  )
}

# Internal: a one-line note when the engine installed now is not the one
# that produced a result, or NULL when they agree (or there is nothing to
# compare). print() shows it; a result that reproduces needs no comment.
#' @noRd
version_drift <- function(object) {
  v <- object$versions
  if (is.null(v) || is.null(v$engine) || is.na(v$engine) ||
      is.null(v$engine_version) || is.na(v$engine_version)) {
    return(NULL)
  }
  now <- engine_version(v$engine)
  if (identical(now, v$engine_version)) return(NULL)
  paste0(v$engine, " ", v$engine_version, " made this result; ",
         if (is.na(now)) "it is not installed now" else
           paste0(now, " is installed now"),
         ". See cpt_verify().")
}

#' Re-run a result against the engines installed now
#'
#' A result records which version of its engine produced it (see
#' \code{glance()}'s \code{engine_version}). \code{cpt_verify()} answers the
#' question that record exists for: \emph{does the answer still hold?} It
#' re-runs the same method on the same series with the settings the result
#' recorded, using whatever engines are installed today, and reports whether
#' the changepoints moved and which versions changed in between.
#'
#' Upstream engines change: a default is revised, a bug is fixed, a
#' tie-breaking rule moves. None of that raises an error, so a result
#' produced last year and re-run today can differ without anything saying
#' so. This is the check to run when re-opening an analysis, and before
#' quoting an old result as current.
#'
#' @param object A \code{ggcpt} object from \code{\link{cpt_detect}()}.
#' @param ... Further arguments for the re-run, overriding what was recovered
#'   from the result (for instance an engine argument the recorded call held
#'   as a variable, which cannot be recovered from the object).
#' @param tolerance Positions a changepoint may move and still count as
#'   the same. Defaults to \code{0}: an exact match.
#'
#' @details
#' The re-run uses the series stored on the result (and the covariates of a
#' regression), its method, the change
#' type it can be asked for, its penalty and family, the missing-value
#' handling and constraints it recorded (\code{na_action}, \code{fixed},
#' \code{within}, \code{min_segment}, \code{min_effect}), and every engine
#' argument of the original call that was written as a literal (\code{seed = 42},
#' \code{n_intervals = 500}). An argument written as a variable cannot be
#' recovered from the object, and is listed in \code{not_recovered}; pass
#' it again through \code{...} if it mattered. A result read back with
#' \code{\link{cpt_import}()} from JSON keeps the call it was written with,
#' so it replays the same way; one made by anything but \code{cpt_detect()}
#' or a wrapper (\code{\link{as_ggcpt}()}, the fit
#' \code{\link{cpt_select}()} returns) is refused, since re-running
#' \code{cpt_detect()} would not reproduce how it was made.
#'
#' @return A \code{ggcpt_verification} object: a list with \code{verified}
#'   (\code{TRUE} when every changepoint reproduces within
#'   \code{tolerance}; \code{NA} when they do not but the method draws
#'   random numbers and was run without a \code{seed}, so that no re-run
#'   could tell a changed engine from different draws), \code{then} and
#'   \code{now} (the two sets of
#'   locations), \code{added} and \code{removed} (locations in one set with
#'   no partner in the other), \code{versions} (a tibble with
#'   \code{component}, \code{then}, \code{now} and \code{changed}),
#'   \code{not_recovered} (call arguments that could not be replayed),
#'   \code{unseeded} (does the method take a \code{seed} that the fit was
#'   not given?) and \code{refit}, the new \code{ggcpt}. With a
#'   \code{print()} method.
#' @seealso \code{\link{glance.ggcpt}()} for the recorded
#'   \code{engine_version}.
#' @export
#' @family result class
#' @examples
#' set.seed(2026)
#' fit <- cpt_detect(c(rnorm(80), rnorm(80, 4)), method = "pelt")
#' cpt_verify(fit)
cpt_verify <- function(object, ..., tolerance = 0) {
  if (!is_ggcpt(object)) {
    cpt_abort("`object` must be a ggcpt object.", class = "bad_argument")
  }
  validate_scalar(tolerance, "tolerance", min = 0)
  if (!bootstrap_possible(object)) {
    cpt_abort("`cpt_verify()` re-runs the detector, but `",
              scalar_chr(object$method), "` is not a method cpt_detect() ",
              "knows, so there is nothing to re-run. A result built with ",
              "as_ggcpt() records someone else's changepoints; register the ",
              "detector with cpt_register_method() to make it re-runnable.",
              class = "capability_absent",
              data = list(method = scalar_chr(object$method)))
  }
  # The replay rebuilds a cpt_detect() call, which only reproduces a result
  # a cpt_detect() call (or a wrapper) made. A cpt_select() fit was chosen
  # from a ladder of segmentations and came back "CHANGED" against the
  # default penalty; an as_ggcpt() result is someone else's changepoints.
  maker <- called_function(object$call)
  if (!is.na(maker) && !identical(maker, "cpt_detect") &&
      !grepl("_wrapper$", maker)) {
    cpt_abort("`cpt_verify()` re-runs cpt_detect(), and this result was made ",
              "by `", maker, "()`, so re-running cpt_detect() would not ",
              "reproduce how it was made. ",
              if (identical(maker, "as_ggcpt")) {
                "Its changepoints were found elsewhere: re-run whatever found them."
              } else {
                paste0("Call `", maker, "()` again to check it.")
              }, class = "capability_absent",
              data = list(method = scalar_chr(object$method)))
  }
  distances <- if (isTRUE(object$from_dist)) stored_distances(object)
  if (is.null(distances) && input_not_kept(object)) {
    cpt_abort("This result cannot be re-run from the object alone: ",
              not_rerunnable_because(object), ". Run cpt_detect() on them ",
              "again.", class = "capability_absent",
              data = list(method = scalar_chr(object$method)))
  }
  # A regression is run again on the covariates it carries.
  stored <- if (!rerun_matches_result(object)) regression_request(object)
  if (is.null(distances) && is.null(stored) && !rerun_matches_result(object)) {
    cpt_abort("This result is a regression on covariates that are not stored ",
              "on it, so it cannot be re-run from the object alone. Make the ",
              "original call again.", class = "capability_absent",
              data = list(method = scalar_chr(object$method)))
  }
  method <- scalar_chr(object$method)
  dots <- list(...)
  if (is.null(dots$covariates)) dots$covariates <- stored$covariates
  replay <- replayable_call_args(object$call)
  # What the result recorded wins over what the call happens to show: it is
  # the value, not the expression.
  args <- replay_engine_args(object, dots, "cpt_verify()")
  for (nm in setdiff(names(replay$args), names(args))) {
    args[[nm]] <- replay$args[[nm]]
  }
  # The constraints the result recorded, in positions. They win over the
  # call's literals for `fixed` and `within`, which may be index values
  # (`fixed = 1898` on a ts) that mean nothing to a refit given the bare
  # series, and they recover what the call wrote as a variable.
  cons <- rerun_constraints(object)
  for (nm in setdiff(names(cons), names(dots))) {
    if (nm %in% c("fixed", "within") || is.null(args[[nm]])) {
      args[[nm]] <- cons[[nm]]
    }
  }
  replay$not_recovered <- setdiff(replay$not_recovered,
                                  c(names(cons), names(object$engine_args),
                                    names(dots)))
  if (is.null(args[["change_in", exact = TRUE]]) && is.null(stored$formula)) {
    ci <- rerun_change_in(object)
    if (!is.null(ci)) args$change_in <- ci
  }
  if (is.null(args[["penalty", exact = TRUE]])) {
    pen <- rerun_penalty(object)
    if (!is.null(pen)) {
      args$penalty <- pen
      replay$not_recovered <- setdiff(replay$not_recovered, "penalty")
    }
  }
  if (is.null(args[["family", exact = TRUE]]) && !is.null(object$family) &&
      is.null(registry_get(method))) {
    args$family <- object$family
    replay$not_recovered <- setdiff(replay$not_recovered, "family")
  }
  series <- stored$formula %||% distances %||%
    if (n_coordinates(object) > 1L) wide_values(object) else object$data$value
  args$data <- stored$data
  refit <- do.call(cpt_detect, c(list(series, method = method), args))

  then <- object$changepoints$cp
  now <- refit$changepoints$cp
  m <- match_changepoints(now, then, tolerance)
  added <- setdiff(now, m$pred)
  removed <- setdiff(then, m$truth)
  vt <- object$versions %||% list()
  vn <- refit$versions %||% list()
  comp <- c("engine_version", "ggchangepoint", "r")
  versions <- tibble::tibble(
    component = c(paste0(vt$engine %||% method, " (engine)"),
                  "ggchangepoint", "R"),
    then = vapply(comp, function(k) scalar_chr(vt[[k]] %||% NA_character_),
                  character(1)),
    now = vapply(comp, function(k) scalar_chr(vn[[k]] %||% NA_character_),
                 character(1))
  )
  versions$changed <- !is.na(versions$then) & !is.na(versions$now) &
    versions$then != versions$now
  same <- length(added) == 0L && length(removed) == 0L
  unseeded <- method_takes_seed(method) && is.null(args$seed)
  structure(
    list(verified = if (!same && unseeded) NA else same,
         then = then, now = now, added = added, removed = removed,
         tolerance = tolerance, versions = versions,
         not_recovered = replay$not_recovered, unseeded = unseeded,
         refit = refit, method = method),
    class = "ggcpt_verification"
  )
}

# Internal: does this method draw random numbers it can be given a seed for?
#' @noRd
method_takes_seed <- function(method) {
  entry <- registry_get(method)
  if (!is.null(entry)) return("seed" %in% names(formals(args(entry$fn))))
  reg <- builtin_registry_core()
  w <- reg$wrapper[match(method, reg$method)]
  !is.na(w) &&
    "seed" %in% names(formals(get(w, asNamespace("ggchangepoint"))))
}

# Internal: the name of the function a recorded call calls
# (`ggchangepoint::cpt_detect(...)` gives "cpt_detect"), or NA.
#' @noRd
called_function <- function(call) {
  if (!is.call(call)) return(NA_character_)
  head <- call[[1]]
  if (is.call(head) && length(head) == 3L &&
      (identical(head[[1]], as.name("::")) ||
         identical(head[[1]], as.name(":::")))) {
    head <- head[[3]]
  }
  if (is.name(head)) as.character(head) else NA_character_
}

# Internal: the arguments of a recorded cpt_detect() call that can be
# replayed from the call alone: the ones written as literals. `x`, `method`,
# `index`, `y` and `data` describe the series and are supplied from the
# object instead.
#' @noRd
replayable_call_args <- function(call) {
  out <- list(args = list(), not_recovered = character(0))
  if (!is.call(call)) return(out)
  a <- as.list(call)[-1]
  if (length(a) == 0L) return(out)
  nms <- names(a) %||% rep("", length(a))
  skip <- c("", "x", "method", "index", "y", "data", "group")
  for (i in seq_along(a)) {
    nm <- nms[i]
    if (nm %in% skip) next
    v <- a[[i]]
    if (is.atomic(v) && length(v) >= 1L) {
      out$args[[nm]] <- v
    } else if (is.call(v) && identical(v[[1]], as.name("c")) &&
               all(vapply(as.list(v)[-1], is.atomic, logical(1)))) {
      out$args[[nm]] <- eval(v, baseenv())
    } else if (is.call(v) && identical(v[[1]], as.name("-")) &&
               length(v) == 2L && is.atomic(v[[2]])) {
      out$args[[nm]] <- eval(v, baseenv())
    } else {
      out$not_recovered <- c(out$not_recovered, nm)
    }
  }
  out
}

#' @rdname cpt_verify
#' @param x A \code{ggcpt_verification} object.
#' @export
print.ggcpt_verification <- function(x, ...) {
  cat("ggcpt_verification (method: ", x$method, ")\n", sep = "")
  cat_field("Verdict", if (is.na(x$verified)) {
    paste0("cannot tell: `", x$method, "` draws random numbers, and this ",
           "fit was made without a `seed`")
  } else if (x$verified) {
    "reproduces with the engines installed now"
  } else {
    "CHANGED with the engines installed now"
  })
  cat_field("Changepoints then", if (length(x$then)) {
    paste(x$then, collapse = ", ")
  } else "none")
  cat_field("Changepoints now", if (length(x$now)) {
    paste(x$now, collapse = ", ")
  } else "none")
  if (!isTRUE(x$verified)) {
    if (length(x$removed)) cat_field("No longer found", paste(x$removed,
                                                             collapse = ", "))
    if (length(x$added)) cat_field("Newly found", paste(x$added,
                                                       collapse = ", "))
  }
  cat("\nVersions:\n")
  print(x$versions, n = 5)
  if (length(x$not_recovered)) {
    cat("\nNot replayed (written as variables in the original call): ",
        paste0("`", x$not_recovered, "`", collapse = ", "),
        ".\nPass them through `...` if they affect the answer.\n", sep = "")
  }
  invisible(x)
}

# Internal note: one row per location in either run, and what became of it.
#' @rdname cpt_verify
#' @export
tidy.ggcpt_verification <- function(x, ...) {
  kept <- setdiff(x$then, x$removed)
  out <- tibble::tibble(
    cp = c(kept, x$removed, x$added),
    status = rep(c("reproduced", "removed", "added"),
                 c(length(kept), length(x$removed), length(x$added))))
  out[order(out$cp), , drop = FALSE]
}
