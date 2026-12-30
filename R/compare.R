#' Compare multiple changepoint detection methods
#'
#' Runs several detectors on the same data, or takes fits already made, and
#' draws them side by side. \code{ggcpt_compare_table()} returns the same
#' comparison as a tibble. Both take what \code{\link{cpt_detect}()} takes: a
#' time series object or an \code{index}, missing values (with
#' \code{na_action}), several coordinates (for methods that accept them).
#' Respects \code{future::plan()} for parallel execution if the
#' \pkg{future.apply} package is available.
#'
#' @param x The series: anything \code{\link{cpt_detect}()} accepts as one
#'   series. Or a \code{ggcpt} fit, which is shown first and whose series the
#'   \code{methods} are run on; or a list of fits of one series, in which case
#'   no method is run unless \code{methods} is given.
#' @param methods Character vector of method names, or a list that mixes
#'   names and finished fits: \code{list("pelt", tuned = my_fit)}. Names of
#'   the list label the panels.
#' @param layout Layout type. \code{"facet"} (default) shows one panel per method;
#'   \code{"overlay"} draws all changepoints in one panel, colour-coded.
#'   The overlay \strong{dodges} the rules horizontally so that two methods
#'   agreeing on an index are both visible, which moves each rule by up to
#'   half an observation, so read positions off \code{"facet"}, or off
#'   \code{tidy()}, and treat the overlay as a picture of agreement rather
#'   than of location.
#' @param change_in What to detect change in. Passed to each detector.
#' @param seed Optional seed for reproducible parallelism. Passed to
#'   \code{future.apply::future_lapply()} as \code{future.seed}, and to
#'   \code{set.seed()} when running sequentially. Left \code{NULL} under a
#'   parallel plan, \code{future.seed = TRUE} is used, so the workers get
#'   parallel-safe streams but the run is not reproducible. The seed is
#'   scoped to this call: \code{.Random.seed} is saved and restored, so a
#'   seeded call inside a simulation loop does not pin the loop's own
#'   stream.
#' @param index Optional time index, one value per observation.
#' @param ... Additional arguments passed to each detector.
#'
#' @section A method that does not run:
#' An engine that is not installed, or that fails on this series, does not
#' stop the comparison. Its panel, or its row, says so and why. The call
#' fails only when no method runs, or when the data or an argument is wrong
#' for all of them.
#'
#' @section Choosing the method by its answer:
#' Running several methods and reporting the one that found a change, as
#' if it were the only one run, is a garden of forking paths with a plot
#' attached, and 56 methods behind one call make it easier here than
#' anywhere else. A method chosen because of its answer carries no valid
#' p-value, and neither does any test at its changepoints: the selection
#' across methods is a second selection on top of the one each method
#' already makes (see \code{\link{cpt_test}()}'s \code{selection_adjusted}).
#' Choose the method before seeing the data (\code{\link{cpt_recommend}()}
#' answers from what you know about the problem, not from the series), or
#' report every method you ran. Agreement across methods, as
#' \code{\link{cpt_consensus}()} counts it, is a robustness display, not a
#' correction: the methods share engines, costs and assumptions.
#'
#' @return For \code{ggcpt_compare()}, a ggplot object. For
#'   \code{ggcpt_compare_table()}, a tibble with one row per changepoint and
#'   columns \code{method}, \code{cp}, \code{cp_index} (when the series has a
#'   time index), \code{cp_value}, \code{status} and \code{message}. A method
#'   that found nothing has one row with \code{cp = NA} and \code{status =
#'   "none"}; one that did not run has \code{status = "failed"} and the
#'   reason in \code{message}; the others have \code{status = "found"}.
#' @export
#'
#' @examples
#' set.seed(2022)
#' x <- c(rnorm(100, 0, 1), rnorm(100, 10, 1))
#' ggcpt_compare(x, methods = c("pelt", "binseg"))
#'
#' # A fit of your own next to two other methods
#' mine <- cpt_detect(x, method = "pelt", penalty = 40)
#' ggcpt_compare_table(mine, methods = c("binseg", "amoc"))
ggcpt_compare <- function(x,
                          methods = c("pelt", "binseg", "amoc"),
                          layout = c("facet", "overlay"),
                          change_in = "mean",
                          seed = NULL,
                          index = NULL,
                          ...) {

  layout <- cpt_match_arg(layout)
  if (missing(methods) && is_fit_list(x)) methods <- character(0)
  fits <- fan_fits(x, methods, change_in = change_in, index = index,
                   seed = seed, caller = "ggcpt_compare", ...)
  if (layout == "facet") {
    ggcpt_compare_facet(fits)
  } else {
    ggcpt_compare_overlay(fits)
  }
}

#' @rdname ggcpt_compare
#' @export
#' @family plotting
ggcpt_compare_table <- function(x,
                                methods = c("pelt", "binseg", "amoc"),
                                change_in = "mean",
                                seed = NULL,
                                index = NULL,
                                ...) {
  if (missing(methods) && is_fit_list(x)) methods <- character(0)
  fits <- fan_fits(x, methods, change_in = change_in, index = index,
                   seed = seed, caller = "ggcpt_compare_table", ...)
  idx <- first_fit(fits)$index
  out <- do.call(rbind, lapply(names(fits), function(m) {
    f <- fits[[m]]
    failed <- inherits(f, "cpt_failed")
    cp <- if (failed || !nrow(f$changepoints)) NA_integer_ else
      f$changepoints$cp
    row <- tibble::tibble(
      method = m, cp = cp,
      cp_value = if (anyNA(cp)) NA_real_ else f$changepoints$cp_value,
      status = if (failed) "failed" else if (anyNA(cp)) "none" else "found",
      message = if (failed) as.character(f) else NA_character_)
    if (!is.null(idx)) {
      row <- tibble::add_column(row, cp_index = idx[cp], .after = "cp")
    }
    row
  }))
  out
}

# Internal: is `x` a list of fits, and nothing else?
#' @noRd
is_fit_list <- function(x) {
  is.list(x) && !is.data.frame(x) && !is_ggcpt(x) && length(x) > 0L &&
    all(vapply(x, is_ggcpt, logical(1)))
}

# Internal: the first of several fits that ran.
#' @noRd
first_fit <- function(fits) {
  Find(function(f) !inherits(f, "cpt_failed"), fits)
}

# Internal: a fit's series as cpt_detect() takes it: a vector, a matrix, or
# the distances themselves.
#' @noRd
fit_series <- function(fit) {
  if (isTRUE(fit$from_dist)) return(stored_distances(fit))
  if (input_not_kept(fit)) {
    cpt_abort("No other method can be run beside this `",
              scalar_chr(fit$method), "` result: ",
              not_rerunnable_because(fit), ". Pass them as `x`, and the ",
              "result through `methods`.", class = "capability_absent",
              data = list(method = scalar_chr(fit$method)))
  }
  if (n_coordinates(fit) > 1L) wide_values(fit) else fit$data$value
}

# Internal: was `fit` made on these observations? `rows` has one column per
# coordinate, or is the distances between them. The whole input is compared:
# the functional engines report the mean over the coordinates as `value`, not
# the first one.
#' @noRd
fitted_to <- function(fit, rows) {
  same <- function(a, b) {
    a <- unname(as.matrix(a))
    b <- unname(as.matrix(b))
    identical(dim(a), dim(b)) && isTRUE(all.equal(a, b))
  }
  own <- wide_values(fit) %||% fit$data$value
  if (inherits(rows, "dist")) {
    return(isTRUE(fit$from_dist) &&
             same(own, principal_coordinate(as.matrix(rows))))
  }
  # A network fit keeps the average edge weight of the networks.
  same(own, rows) || (input_not_kept(fit) && !isTRUE(fit$from_dist) &&
                        same(own, rowMeans(as.matrix(rows))))
}

# Internal: run several detectors on one series, for the tools that set
# methods side by side, and put fits already made among them. The series and
# `...` go to cpt_detect() as they are, so whatever it takes is taken here: a
# ts, gaps, several coordinates, an index. A method that fails comes back as
# the "cpt_failed" message fanout_failure() makes; bad data, a bad argument
# or a bug stops the call.
#' @noRd
fan_fits <- function(x, methods, change_in = "mean", index = NULL,
                     seed = NULL, caller = "ggcpt_compare", ...) {
  given <- list()
  if (is_ggcpt(x)) {
    given <- stats::setNames(list(x), scalar_chr(x$method))
  } else if (is_fit_list(x)) {
    given <- x
    if (is.null(names(given))) names(given) <- rep("", length(given))
  }
  items <- if (is_ggcpt(methods)) list(methods) else as.list(methods)
  bad <- !vapply(items, function(m) {
    is_ggcpt(m) || (is.character(m) && length(m) == 1L && !is.na(m))
  }, logical(1))
  if (any(bad)) {
    cpt_abort("`methods` takes method names and `ggcpt` fits; element ",
              which(bad)[1], " is neither.", class = "bad_argument")
  }
  if (is.null(names(items))) names(items) <- rep("", length(items))
  items <- items[!duplicated(items)]
  items <- c(given, items)
  if (!length(items)) {
    cpt_abort("`methods` is empty: `", caller, "()` needs at least one ",
              "method or fit.", class = "bad_argument")
  }
  named <- nzchar(names(items))
  labels <- names(items)
  labels[!named] <- vapply(items[!named], function(m) {
    if (is_ggcpt(m)) scalar_chr(m$method) else m
  }, character(1))
  names(items) <- make.unique(labels, sep = " ")
  is_fit <- vapply(items, is_ggcpt, logical(1))

  # The series: `x` itself, or the one the fits were made on.
  reference <- if (is_ggcpt(x) || is_fit_list(x)) {
    if (is_ggcpt(x)) x else x[[1]]
  }
  dots <- list(...)
  series <- if (is.null(reference)) x else if (!all(is_fit)) {
    fit_series(reference)
  }
  if (!is.null(reference)) {
    index <- index %||% reference$index
    if (is.null(dots[["na_action", exact = TRUE]])) {
      dots$na_action <- rerun_constraints(reference)$na_action
    }
  } else if (!inherits(x, "dist")) {
    # Before any method runs, so bad data are reported once and not as the
    # first method's failure.
    validate_for_detect(as_cpt_series(x, index = index)$values, dots)
  }
  if (any(is_fit)) {
    rows <- if (!is.null(reference)) {
      wide_values(reference) %||% reference$data$value
    } else if (inherits(x, "dist")) x else {
      as_cpt_series(x, index = index, check_regular = FALSE)$values
    }
    same <- vapply(items[is_fit], fitted_to, logical(1), rows = rows)
    if (!all(same)) {
      cpt_abort("`", caller, "()` compares answers about one series, and `",
                names(items)[is_fit][!same][1], "` was fitted to another.",
                class = "bad_argument")
    }
  }

  has_future <- requireNamespace("future", quietly = TRUE) &&
    requireNamespace("future.apply", quietly = TRUE) &&
    !inherits(future::plan(), "sequential")

  # Above the branch: future.apply forwards the caller's RNG state one step
  # for every `future.seed` value except FALSE/NULL, so the parallel path
  # perturbs `.Random.seed` as well and needs the same restore. See the note
  # in cpt_batch(). `future.seed` takes a logical, an integer or a list of
  # seeds, and NULL is none of them: TRUE asks for parallel-safe streams.
  local_seed(seed)
  run_one <- function(m) {
    if (is_ggcpt(m)) return(m)
    tryCatch(
      do.call(cpt_detect, c(list(series, method = m, change_in = change_in,
                                 index = index), dots)),
      error = function(e) fanout_failure(e, "Method `", m, "`: "))
  }
  fits <- if (has_future) {
    future.apply::future_lapply(items, with_session_registry(run_one),
                                future.seed = seed %||% TRUE)
  } else {
    lapply(items, run_one)
  }
  names(fits) <- names(items)
  failed <- vapply(fits, inherits, logical(1), "cpt_failed")
  if (all(failed)) {
    cls <- unique(vapply(fits, function(f) attr(f, "condition_class"),
                         character(1)))
    class <- if (length(cls) == 1L) {
      sub("^ggchangepoint_", "", cls)
    } else "engine_error"
    cpt_abort("No method ran on this series. ",
              paste0(names(fits), ": ", vapply(fits, as.character,
                                               character(1)),
                     collapse = " "),
              if (identical(cls, "ggchangepoint_wrong_dimension")) {
                paste0(" To run a univariate detector over every column, use ",
                       "cpt_batch().")
              }, class = class)
  }
  fits
}

# Internal: vertical extent used to pad changepoint rules. A flat series has
# zero range, which would collapse the rules to invisible zero-height
# segments; fall back to 1 as ggcptplot_internal() does.
#' @noRd
pad_range <- function(v) {
  r <- diff(range(v, na.rm = TRUE))
  if (!is.finite(r) || r == 0) 1 else r
}

# Internal: the series of a fit as rows of index, value and coordinate.
#' @noRd
series_rows <- function(fit) {
  idx <- plot_index(fit)
  if (n_coordinates(fit) <= 1L) {
    return(tibble::tibble(index = idx, value = fit$data$value,
                          coordinate = ""))
  }
  w <- fit$data_wide
  vars <- setdiff(names(w), c("index", "index_value"))
  out <- do.call(rbind, lapply(vars, function(v) {
    tibble::tibble(index = idx, value = as.numeric(w[[v]]), coordinate = v)
  }))
  out$coordinate <- factor(out$coordinate, levels = vars)
  out
}

# Internal: why a method has no changepoints to draw, short enough for a
# panel: the first sentence of the error.
#' @noRd
failure_note <- function(f, width = 48) {
  s <- sub("^(.*?[.;:])( .*)?$", "\\1", as.character(f), perl = TRUE)
  paste(strwrap(paste0("Did not run. ", s), width), collapse = "\n")
}

# Internal: the changepoints of several fits as rows, in plotting units.
#' @noRd
compare_rules <- function(fits, idx) {
  do.call(rbind, lapply(names(fits), function(m) {
    f <- fits[[m]]
    if (inherits(f, "cpt_failed") || !nrow(f$changepoints)) return(NULL)
    tibble::tibble(index = idx[f$changepoints$cp], method = m)
  }))
}

ggcpt_compare_facet <- function(fits) {
  methods <- names(fits)
  ref <- first_fit(fits)
  idx <- plot_index(ref)
  rows <- series_rows(ref)
  many <- n_coordinates(ref) > 1L
  # One panel per method, whether or not it found changepoints: a method
  # that ran and found nothing is a result, not a missing panel.
  plot_data <- do.call(rbind, lapply(methods, function(m) {
    d <- rows
    d$method <- m
    d
  }))
  plot_data$method <- factor(plot_data$method, levels = methods)
  cp_data <- compare_rules(fits, idx)

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(index, value)) +
    ggplot2::geom_line(color = "grey50", na.rm = TRUE) +
    # `free_y` is a no-op for one coordinate -- every panel plots the SAME
    # series, so every panel's free range is identical -- and it is
    # deliberately left in: the changepoint linerange below uses one global
    # ymin/ymax, which lines up only because the ranges coincide.
    (if (many) {
      ggplot2::facet_grid(coordinate ~ method, scales = "free_y")
    } else {
      ggplot2::facet_wrap(~method, ncol = 1, scales = "free_y")
    }) +
    ggplot2::labs(x = plot_index_label(ref), y = "Value",
                  title = "Changepoint Detection Comparison")

  if (!is.null(cp_data)) {
    cp_data$method <- factor(cp_data$method, levels = methods)
    if (many) {
      p <- p + ggplot2::geom_vline(
        data = cp_data, ggplot2::aes(xintercept = index), color = "blue",
        linewidth = 0.5)
    } else {
      v <- ref$data$value
      pad <- 0.05 * pad_range(v)
      cp_data$.ymin <- min(v, na.rm = TRUE) - pad
      cp_data$.ymax <- max(v, na.rm = TRUE) + pad
      p <- p + ggplot2::geom_linerange(
        data = cp_data,
        ggplot2::aes(x = index, ymin = .ymin, ymax = .ymax),
        inherit.aes = FALSE, color = "blue", linewidth = 0.5
      )
    }
  }

  failed <- vapply(fits, inherits, logical(1), "cpt_failed")
  if (any(failed)) {
    top <- rows[rows$coordinate == rows$coordinate[1], , drop = FALSE]
    note <- tibble::tibble(
      index = idx[1], value = max(top$value, na.rm = TRUE),
      coordinate = rows$coordinate[1],
      method = factor(methods[failed], levels = methods),
      label = vapply(fits[failed], failure_note, character(1)))
    p <- p + ggplot2::geom_label(
      data = note, ggplot2::aes(label = label), hjust = 0, vjust = 1,
      size = 3, colour = "grey20", fill = "white")
  }
  p
}

ggcpt_compare_overlay <- function(fits) {
  ref <- first_fit(fits)
  idx <- plot_index(ref)
  plot_data <- series_rows(ref)
  many <- n_coordinates(ref) > 1L
  v <- ref$data$value
  pad <- 0.05 * pad_range(v)
  cp_data <- compare_rules(fits, idx)

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(index, value)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::labs(x = plot_index_label(ref), y = "Value",
                  title = "Changepoint Detection Comparison",
                  color = "Method")
  if (many) {
    p <- p + ggplot2::facet_wrap(~coordinate, ncol = 1, scales = "free_y")
  }

  if (!is.null(cp_data)) {
    if (many) {
      ranges <- lapply(split(plot_data$value, plot_data$coordinate),
                       function(z) {
                         pz <- 0.05 * pad_range(z)
                         range(z, na.rm = TRUE) + c(-pz, pz)
                       })
      cp_data <- do.call(rbind, lapply(names(ranges), function(cl) {
        d <- cp_data
        d$coordinate <- factor(cl, levels = levels(plot_data$coordinate))
        d$.ymin <- ranges[[cl]][1]
        d$.ymax <- ranges[[cl]][2]
        d
      }))
    } else {
      cp_data$.ymin <- min(v, na.rm = TRUE) - pad
      cp_data$.ymax <- max(v, na.rm = TRUE) + pad
    }
    spacing <- stats::median(abs(diff(as.numeric(idx))))
    p <- p + ggplot2::geom_linerange(
      data = cp_data,
      ggplot2::aes(x = index, ymin = .ymin, ymax = .ymax, color = method,
                   linetype = method),
      inherit.aes = FALSE, linewidth = 0.5,
      # Deliberate, and documented in @param layout: two methods that agree
      # on an index would otherwise draw one rule on top of the other. The
      # cost is that a dodged rule is up to half an observation off its
      # reported position, which is why the facet layout is the default.
      position = ggplot2::position_dodge(
        width = if (is.finite(spacing) && spacing > 0) spacing else 1)
    ) +
      # Colour-vision-safe hues, with linetype carrying the same information
      # so the panel is readable in greyscale and to a colour-blind reader.
      scale_colour_cpt(name = "Method") +
      scale_linetype_cpt(name = "Method")
  }

  failed <- vapply(fits, inherits, logical(1), "cpt_failed")
  if (any(failed)) {
    p <- p + ggplot2::labs(caption = paste0(
      "Did not run: ", paste(names(fits)[failed], collapse = ", "),
      ". See ggcpt_compare_table() for the reasons."))
  }
  p
}
