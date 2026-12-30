#' Batch changepoint detection over many series
#'
#' Runs one detector over every series in a collection: the panel-data loop
#' that methodological and applied work both need constantly. Accepts a
#' matrix/data frame (one column per series) or a named list of numeric
#' vectors. Honours \code{future::plan()} for parallel execution when the
#' \pkg{future.apply} package is available, with parallel-safe RNG.
#'
#' @param x For \code{cpt_batch()}, a numeric matrix or data frame (columns
#'   are series) or a list of numeric vectors. Series that bring their own
#'   time stamps (\code{ts}, \code{xts}, \code{zoo}, \code{tsibble}) keep
#'   them, as in \code{\link{cpt_detect}()}. For the \code{print()} and
#'   \code{tidy()} methods, a \code{ggcpt_batch} object.
#' @param method Detection method, passed to \code{\link{cpt_detect}()}.
#' @param change_in What to detect change in, passed to
#'   \code{\link{cpt_detect}()}.
#' @param index Optional time index shared by every series in the panel (a
#'   vector of dates, say), or a named list of one index per series. A list
#'   has to cover every series, with indices of one type, because
#'   \code{tidy()} and \code{autoplot()} stack them into one table and one
#'   axis. Carried onto each result and used by \code{tidy()} and
#'   \code{autoplot()}, so a faceted plot of fifty series shows dates rather
#'   than positions. Replaces the time stamps the series bring themselves.
#' @param seed Optional seed for reproducible parallel execution (passed to
#'   \code{future.apply::future_lapply()} as \code{future.seed}; applied via
#'   \code{set.seed()} when running sequentially). The seed is scoped to
#'   this call: \code{.Random.seed} is saved and restored, so a seeded call
#'   inside a simulation loop does not pin the loop's own stream.
#' @param keep_fit Keep each engine's raw fit in \code{result[[i]]$fit}?
#'   Defaults to \code{TRUE}, which is what makes a batch result as
#'   inspectable as a single one. Set it to \code{FALSE} for a large panel:
#'   a few engines return fits far bigger than the data they were given.
#'   \code{strucchange} keeps a triangular \eqn{O(n^2)} RSS matrix, so a
#'   single 2000-point series costs about 135 MB, and \code{bfast} and
#'   \code{bocpd} are in the tens of MB, and a panel multiplies that by the
#'   number of series. Everything else on the object, including
#'   \code{tidy()} and \code{autoplot()}, is unaffected; only accessors
#'   that read \code{$fit} (\code{\link{cpt_statistic}()},
#'   \code{\link{ggcpt_posterior}()},
#'   \code{\link{cpt_confint}(type = "native")}) need it.
#' @param on_error What to do about a series that cannot be segmented (too
#'   short for the method, missing values without \code{na_action}, an engine
#'   that fails on it): \code{"stop"} (the default) ends the run and names
#'   the series; \code{"record"} keeps its row, with \code{NA} for the
#'   number of changepoints and the message in an \code{error} column, and
#'   carries on. A member that is not a numeric series, and a request that
#'   could not work for any series (an unknown method, an engine that is not
#'   installed, a change type the method does not offer), stop either way.
#' @param ... Additional arguments passed to every \code{cpt_detect()} call.
#' @return A \code{ggcpt_batch} object: a tibble with one row per series and
#'   columns \code{series}, \code{n_changepoints}, \code{changepoints} (a
#'   list-column of tidy tibbles), and \code{result} (a list-column of
#'   \code{ggcpt} objects), plus \code{error} under \code{on_error =
#'   "record"} (\code{NA} for a series that was segmented; one that was not
#'   has \code{NULL} for its \code{result}). Methods: \code{print()},
#'   \code{tidy()} (one row per changepoint across all series, with columns
#'   \code{series}, \code{cp} and \code{cp_value}, and \code{cp_index} when
#'   the series carry a time index), and \code{autoplot()} (faceted
#'   small-multiples with each series' changepoints; a series that was not
#'   segmented is named in the caption instead of drawn).
#' @export
#' @examples
#' set.seed(2026)
#' X <- cbind(a = c(rnorm(60), rnorm(60, 4)), b = rnorm(120))
#' batch <- cpt_batch(X, method = "pelt")
#' batch
#' tidy(batch)
#' ggplot2::autoplot(batch)
#'
#' # One bad series need not cost the other 99
#' cpt_batch(list(a = X[, "a"], b = c(1, 2)), on_error = "record")
cpt_batch <- function(x, method = "pelt", change_in = "mean", index = NULL,
                      seed = NULL, keep_fit = TRUE,
                      on_error = c("stop", "record"), ...) {
  validate_flag(keep_fit, "keep_fit")
  on_error <- cpt_match_arg(on_error)
  series_list <- batch_series_list(x)
  # Members with time stamps of their own go to the detector as they are.
  # Reduced to bare numbers they lost the dates, and a monthly `ts` its
  # frequency, which is the season `bfast` fits.
  source <- batch_sources(series_list, index_given = !is.null(index))

  has_future <- requireNamespace("future", quietly = TRUE) &&
    requireNamespace("future.apply", quietly = TRUE) &&
    !inherits(future::plan(), "sequential")

  # Name the offending series when one of them fails. A panel can hold
  # hundreds; "`x` must have at least 3 observations" on its own leaves the
  # user to bisect the list to find which.
  # One index for the whole panel, or one per series. A named list is
  # matched by name so the caller does not have to keep the order straight.
  #
  # A POSIXlt is a list internally, so is.list() read a shared POSIXlt
  # index as a per-series list and handed each series one of its
  # components (seconds, minutes, ...). Converted up front, it is the
  # vector it means to be.
  if (inherits(index, "POSIXlt")) index <- as.POSIXct(index)
  index_for <- function(i) {
    if (is.null(index)) return(NULL)
    if (is.list(index)) {
      nm <- names(series_list)[i]
      if (!is.null(names(index)) && nm %in% names(index)) return(index[[nm]])
      if (length(index) >= i) return(index[[i]])
      return(NULL)
    }
    index
  }

  # A per-series list that skips a series, or mixes index types, cannot be
  # stacked: tidy() and autoplot() both failed on it with base R's
  # "numbers of columns of arguments do not match", naming nothing. Refuse
  # it here, where the series can be named.
  if (is.list(index)) {
    have <- vapply(seq_along(series_list),
                   function(i) !is.null(index_for(i)), logical(1))
    if (!all(have)) {
      miss <- names(series_list)[!have]
      cpt_abort("`index` is a list, so it gives one index per series, but it ",
                 "has ", "none for ", length(miss), " of ", length(series_list),
                ": ", paste(utils::head(miss, 3), collapse = ", "),
                if (length(miss) > 3) ", ..." else "", ". Supply one for ",
                 "every ", "series, or pass one vector shared by the whole ",
                 "panel.", class = "bad_argument")
    }
    kinds <- unique(vapply(seq_along(series_list), function(i) {
      class(index_for(i))[1]
    }, character(1)))
    if (length(kinds) > 1L) {
      cpt_abort("`index` mixes index types across series (",
                paste(kinds, collapse = ", "), "); tidy() and autoplot() ",
                 "stack ", "them into one column and one axis, so they must ",
                 "share one.", class = "bad_argument")
    }
  }

  run_one <- function(i) {
    where <- paste0("Series `", names(series_list)[i], "` (", i, " of ",
                    length(series_list), "): ")
    tryCatch(
      withCallingHandlers(
        cpt_detect(source[[i]] %||% series_list[[i]], method = method,
                   change_in = change_in, index = index_for(i), ...),
        # Named like an error from the same series: in a panel of fifty, a
        # warning that "`x` has only 3 observations" said what and not
        # which. Re-raised with its class and fields intact.
        warning = function(w) {
          w$message <- paste0(where, conditionMessage(w))
          warning(w)
          invokeRestart("muffleWarning")
        }),
      error = function(e) {
        if (on_error == "record" && is_series_failure(e)) {
          return(structure(conditionMessage(e), class = "cpt_failed",
                           condition_class = class(e)[1]))
        }
        cpt_rethrow(e, "Series `", names(series_list)[i], "` (", i, " of ",
                    length(series_list), "): ")
      }
    )
  }

  # Above the branch, not inside the sequential one. future.apply documents
  # that for every `future.seed` value except FALSE/NULL "the RNG state of
  # the calling R process after this function returns is guaranteed to be
  # forwarded one step" -- so the parallel path perturbs `.Random.seed` too,
  # and `@param seed` promises the opposite ("scoped to this call ...  a
  # seeded call inside a simulation loop does not pin the loop's own
  # stream"). local_seed() registers the restore on the caller's frame, so
  # registering it here covers both paths.
  local_seed(seed)
  results <- if (has_future) {
    future.apply::future_lapply(seq_along(series_list),
                                with_session_registry(run_one),
                                future.seed = seed %||% TRUE)
  } else {
    lapply(seq_along(series_list), run_one)
  }
  names(results) <- names(series_list)
  failed <- vapply(results, inherits, logical(1), what = "cpt_failed")
  errors <- rep(NA_character_, length(results))
  errors[failed] <- vapply(results[failed], as.character, character(1))
  results[failed] <- list(NULL)
  if (!keep_fit) {
    results <- lapply(results, function(r) {
      if (!is.null(r)) r$fit <- NULL
      r
    })
  }

  no_cp <- tibble::tibble(cp = integer(0), cp_value = numeric(0))
  out <- tibble::tibble(
    series = names(series_list),
    n_changepoints = unname(vapply(results, function(r) {
      if (is.null(r)) NA_integer_ else nrow(r$changepoints)
    }, integer(1))),
    changepoints = lapply(results, function(r) r$changepoints %||% no_cp),
    result = results
  )
  if (on_error == "record") out$error <- errors
  class(out) <- c("ggcpt_batch", class(out))
  attr(out, "method") <- method
  attr(out, "change_in") <- change_in
  out
}

#' @rdname cpt_batch
#' @param object A \code{ggcpt_batch} object (for \code{autoplot()}).
#' @export
print.ggcpt_batch <- function(x, ...) {
  cat("ggcpt_batch (", nrow(x), " series, method: ",
      attr(x, "method") %||% "?", ")\n", sep = "")
  err <- x[["error", exact = TRUE]]
  bad <- which(!is.na(err))
  if (length(bad) > 0) {
    cat("Not segmented: ", length(bad), " of ", nrow(x), " series (first: `",
        x$series[bad[1]], "`: ", err[bad[1]], ")\n", sep = "")
  }
  cat("\n")
  cols <- intersect(c(attr(x, "group_vars"), "series", "n_changepoints",
                      if (length(bad) > 0) "error"), names(x))
  print(tibble::as_tibble(x)[, cols], n = 20)
  invisible(x)
}

#' @rdname cpt_batch
#' @export
tidy.ggcpt_batch <- function(x, ...) {
  has_index <- any(vapply(x$result, function(r) !is.null(r$index),
                          logical(1)))
  keep <- if (has_index) c("cp", "cp_index", "cp_value") else {
    c("cp", "cp_value")
  }
  out <- do.call(rbind, lapply(seq_len(nrow(x)), function(i) {
    cp <- x$changepoints[[i]]
    if (nrow(cp) == 0) return(NULL)
    cols <- intersect(keep, names(cp))
    tibble::add_column(cp[, cols, drop = FALSE], series = x$series[i],
                       .before = 1)
  }))
  out <- out %||% tibble::tibble(series = character(), cp = integer(),
                                 cp_value = numeric())
  # A batch built from grouped data carries its grouping columns, so the
  # changepoints join back to the frame they came from.
  groups <- intersect(attr(x, "group_vars"), names(x))
  if (length(groups)) {
    keys <- tibble::as_tibble(x)[match(out$series, x$series), groups,
                                 drop = FALSE]
    out <- dplyr::bind_cols(keys, out)
  }
  out
}

#' @rdname cpt_batch
#' @export
autoplot.ggcpt_batch <- function(object, ...) {
  failed <- vapply(object$result, is.null, logical(1))
  if (all(failed)) {
    cpt_abort("None of the ", nrow(object), " series was segmented, so there ",
              "is nothing to draw; the `error` column says why.",
              class = "capability_absent")
  }
  not_drawn <- object$series[failed]
  object <- object[!failed, , drop = FALSE]
  panel_data <- do.call(rbind, lapply(seq_len(nrow(object)), function(i) {
    res <- object$result[[i]]
    d <- tibble::tibble(index = plot_index(res), value = res$data$value)
    d$series <- object$series[i]
    d
  }))
  series_levels <- make.unique(as.character(object$series))
  panel_data$series <- factor(panel_data$series, levels = series_levels)
  x_lab <- plot_index_label(object$result[[1]])

  cp_data <- tidy.ggcpt_batch(object)

  p <- ggplot2::ggplot(panel_data, ggplot2::aes(index, value)) +
    ggplot2::geom_line(color = "grey40") +
    ggplot2::facet_wrap(~series, scales = "free_y") +
    ggplot2::labs(x = x_lab, y = "Value",
                  title = paste0("Batch changepoint detection (",
                                 attr(object, "method") %||% "?", ")"),
                  caption = if (length(not_drawn) > 0) {
                    paste0("Not segmented: ",
                           paste(utils::head(not_drawn, 5), collapse = ", "),
                           if (length(not_drawn) > 5) {
                             paste0(" and ", length(not_drawn) - 5, " more")
                           })
                  })

  if (nrow(cp_data) > 0) {
    cp_data$series <- factor(cp_data$series, levels = series_levels)
    # The rule has to be on the same scale as the panel, which is the time
    # index when the results carry one.
    cp_data$.at <- if ("cp_index" %in% names(cp_data)) {
      cp_data$cp_index
    } else {
      cp_data$cp
    }
    p <- p + ggplot2::geom_vline(
      data = cp_data,
      ggplot2::aes(xintercept = .at),
      color = "blue", linewidth = 0.4
    )
  }
  p
}

# Internal: did this series fail, or could the request not have worked for
# any series? Only the first is recorded under `on_error = "record"`: a table
# of fifty rows that all say "no such method" is a typo reported fifty times.
#' @noRd
is_series_failure <- function(e) {
  inherits(e, "ggchangepoint_error") &&
    !inherits(e, c("ggchangepoint_unsupported",
                   "ggchangepoint_engine_missing",
                   "ggchangepoint_wrong_dimension",
                   "ggchangepoint_internal_error"))
}

# Internal: does this object carry time stamps of its own?
#' @noRd
has_own_index <- function(x) {
  stats::is.ts(x) || inherits(x, c("xts", "zoo", "tbl_ts"))
}

# Internal: the members of a panel in the form they were given, for those
# with time stamps of their own (see batch_series_list(), which records
# them), or NULL when there are none to use. tidy() and autoplot() stack the
# indices into one column and one axis, so a panel in which only some
# series have one, or in which they are of different types, is reported in
# positions, and says so. With `index` given the time stamps are replaced
# anyway and only the rest of the object (a `ts` frequency) is used.
#' @noRd
batch_sources <- function(series_list, index_given = FALSE) {
  source <- attr(series_list, "source")
  if (is.null(source) || index_given) return(source)
  kinds <- vapply(source, function(s) {
    if (is.null(s)) "none" else {
      class(as_cpt_series(s, check_regular = FALSE)$index)[1]
    }
  }, character(1))
  if (length(unique(kinds)) == 1L) return(source)
  has <- kinds != "none"
  cpt_warn("The series do not share one kind of time index (",
           if (!all(has)) {
             paste0(sum(!has), " of ", length(has), " have none")
           } else {
             paste(unique(kinds), collapse = ", ")
           }, "), so results are reported in observation positions. Give ",
           "`index =` to use dates.", class = "argument_ignored")
  NULL
}

# Internal: a panel as a named list of numeric vectors, from a list of
# series, a matrix or a data frame (one column per series). Shared by
# cpt_batch(), cpt_screen() and cpt_panel(), so all refuse the same inputs
# in the same words. Members with time stamps of their own are kept in the
# attribute `source`, NULL for the others.
#' @noRd
batch_series_list <- function(x, caller = "cpt_batch()") {
  # A fit is a list too, and its parts are not series: say how to pass its own.
  if (is_ggcpt(x)) coerce_series_values(x)
  source <- if (is.list(x) && !is.data.frame(x)) {
    lapply(x, function(xi) if (has_own_index(xi)) xi)
  } else if (is.matrix(x) && has_own_index(x)) {
    lapply(seq_len(ncol(x)), function(j) x[, j])
  }
  if (all(vapply(source, is.null, logical(1)))) source <- NULL
  series_list <- if (is.list(x) && !is.data.frame(x)) {
    if (length(x) == 0L) {
      cpt_abort("`x` is empty: `", caller, "` needs at least one series.",
                class = "bad_argument")
    }
    # coerce_series_values(), not a bare as.numeric(): a factor coerces to
    # its LEVEL CODES -- an alphabetical ordering of the labels rather than
    # the data -- and a character vector to NAs, both silently. cpt_detect()
    # has refused those since 0.4.0; cpt_batch() reached the engine through
    # `as.numeric()` and so accepted a whole panel of them, reporting
    # changepoints in the label ordering. The series name goes into the
    # message because a panel is exactly where "which one?" is the question.
    stats::setNames(lapply(seq_along(x), function(i) {
      nm <- names(x)[i] %||% ""
      label <- paste0("Series ", if (nzchar(nm)) paste0("`", nm, "` ") else "",
                      "(", i, " of ", length(x), ")")
      xi <- x[[i]]
      if (has_own_index(xi)) {
        xi <- withCallingHandlers(
          as_cpt_series(xi, check_regular = FALSE)$values,
          error = function(e) {
            cpt_rethrow(e, label, ": ")
          })
      }
      # A panel is documented as "a list of numeric vectors", and that is
      # load-bearing: as.numeric() on a matrix unrolls it column after
      # column, so an 80x2 member became a 160-point series and reported a
      # changepoint at index 80 -- the seam where the second column was
      # appended, which the data does not contain. One column is exempt
      # because unrolling it changes nothing.
      if (is.matrix(xi) || is.data.frame(xi)) {
        withCallingHandlers(
          reject_multicolumn(xi, "x",
                             paste("Pass a multivariate series to",
                                   "cpt_detect() directly, or split the",
                                   "columns into separate panel members.")),
          error = function(e) {
            cpt_rethrow(e, label, ": ")
          })
        return(withCallingHandlers(
          as_mv_matrix(xi, arg = "x")[, 1],
          error = function(e) {
            cpt_rethrow(e, label, ": ")
          }))
      }
      withCallingHandlers(
        coerce_series_values(xi),
        error = function(e) {
          cpt_rethrow(e, label, ": ")
        })
    }), names(x))
  } else {
    X <- as_mv_matrix(x)
    stats::setNames(lapply(seq_len(ncol(X)), function(j) X[, j]),
                    colnames(X))
  }
  # Fill in only the missing names, keeping any the user supplied.
  nms <- names(series_list) %||% rep("", length(series_list))
  nms[is.na(nms)] <- ""
  missing_nm <- !nzchar(nms)
  nms[missing_nm] <- paste0("series_", which(missing_nm))
  # De-duplicate so downstream factor levels (in autoplot()/tidy()) are
  # unique; duplicate column names otherwise crash factor construction.
  names(series_list) <- make.unique(as.character(nms))
  attr(series_list, "source") <- source
  series_list
}
