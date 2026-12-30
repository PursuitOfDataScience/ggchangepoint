# ---------------------------------------------------------------------------
# Theme AK (0.7.0): screening many series. "I have ten thousand series and
# I want the ones that changed" is the panel question cpt_batch() answers
# without a correction: a test at 0.05 on ten thousand stable series flags
# five hundred of them. cpt_screen() computes one p-value per series for
# "did anything change?" (cpt_test_null()'s tests), adjusts across the
# panel, and orders the answer by evidence.
# ---------------------------------------------------------------------------

#' Which of many series changed? Screening with error control across the panel
#'
#' Tests every series in a panel for a change anywhere, with one of
#' \code{\link{cpt_test_null}()}'s tests, adjusts the p-values across the
#' panel, and returns the series ordered by evidence with the ones that
#' survive flagged. Optionally runs a detector on the flagged series, so
#' the segmentation is spent only where there is something to segment.
#'
#' @param x A list of numeric vectors, or a matrix or data frame with one
#'   column per series, as for \code{\link{cpt_batch}()}. A series with
#'   missing values is tested on the values it has. For \code{print()},
#'   \code{tidy()} and \code{glance()}, a \code{ggcpt_screen} object.
#' @param test Which test gives each series its p-value:
#'   \code{"pettitt"} (default), \code{"cusum"} or \code{"supF"}; see
#'   \code{\link{cpt_test_null}()}. Pettitt's rank test is the default: it
#'   needs no estimate of the noise, and an outlier does not move it. On
#'   independent observations the CUSUM does as well: in panels of 100
#'   series of 120 observations, ten of them with a shift of one standard
#'   deviation, the false discovery rate at \code{alpha = 0.05} was 0.023
#'   with Pettitt and 0.031 with the CUSUM, and the share of shifts found
#'   0.98 and 0.97 (600 panels). At 500 observations the rates were 0.034
#'   and 0.032.
#' @param alpha Error level across the panel. Defaults to \code{0.05}.
#' @param control \code{"fdr"} (default): Benjamini-Hochberg control of the
#'   false discovery rate, valid for independent series (and positively
#'   dependent ones); \code{"fdr_dependent"}: Benjamini and Yekutieli's
#'   version, valid under any dependence between series; \code{"fwer"}:
#'   Holm control of the family-wise error rate; \code{"none"}: no
#'   adjustment, which is what running each test on its own amounts to.
#' @param method Optional detection method. When given, every flagged
#'   series is segmented with \code{\link{cpt_detect}()} and the result kept
#'   in a \code{result} column. Defaults to \code{NULL} (screen only).
#' @param variance The noise scale of \code{test = "cusum"}, as in
#'   \code{\link{cpt_test_null}()}. Defaults to \code{"longrun"}.
#' @param ... Passed to \code{\link{cpt_detect}()} when \code{method} is
#'   given. A flagged series with missing values is segmented with
#'   \code{na_action = "omit"} unless this says otherwise.
#'
#' @section Why the panel needs its own correction:
#' Each series' p-value is valid for that series. Across a panel of
#' \eqn{m} stable series, testing each at \code{alpha} flags about
#' \eqn{m \alpha} of them, and nothing in a per-series answer says so. The
#' adjustment is over the series, so its guarantee is about the panel:
#' under \code{"fdr"}, of the series flagged, the expected share that did
#' not change is at most \code{alpha}.
#'
#' @section Series correlated in time:
#' Pettitt's test and sup-F assume independent observations within a
#' series, and autocorrelation makes both reject too often. For such panels
#' use \code{test = "cusum"}, whose noise scale allows for it, and
#' \code{variance = "selfnorm"} when the series are short. In the panels
#' above with autocorrelated noise (lag-one correlation 0.4) the false
#' discovery rate at 500 observations was 0.62 with Pettitt, 0.055 with the
#' CUSUM and 0.049 with the self-normalised one (shifts found: 1.00, 1.00
#' and 0.96). At 120 observations it was 0.53, 0.19 and 0.08 (0.95, 0.61 and
#' 0.33): little can be said there. \code{\link{cpt_assumptions}()} checks a
#' single fit.
#'
#' @section Series that cannot be tested:
#' One bad series does not cost the panel its answer. A series too short for
#' the test, or with infinite values, keeps its row, with \code{NA} for the
#' p-value and the reason in \code{message}. It is left out of the
#' adjustment, which is over the series tested.
#'
#' @return A \code{ggcpt_screen} tibble with one row per series, ordered by
#'   p-value: \code{series}, \code{rank}, \code{n} (observations tested,
#'   missing values not counted), \code{statistic}, \code{p_value},
#'   \code{p_adjusted}, \code{flagged}, \code{location} (where the test
#'   statistic peaks, as a position in the series given) and \code{message}
#'   (\code{NA} unless the series could not be tested or segmented), plus
#'   \code{location_index} after \code{location} when every series brings
#'   time stamps of its own (a \code{ts}, say), and \code{n_changepoints}
#'   and \code{result} (a list-column of \code{ggcpt} fits, \code{NULL} for
#'   series not flagged) when \code{method} is given. \code{print()},
#'   \code{autoplot()} (the sorted p-values against the rejection line),
#'   \code{tidy()} and \code{glance()} work on it.
#' @seealso \code{\link{cpt_batch}()}, which segments every series and
#'   adjusts nothing; \code{\link{cpt_test_null}()}.
#' @family inference
#' @export
#' @examples
#' set.seed(2026)
#' panel <- c(lapply(1:15, function(i) rnorm(120)),
#'            lapply(1:5, function(i) c(rnorm(60), rnorm(60, 1.5))))
#' names(panel) <- paste0("store", 1:20)
#' sc <- cpt_screen(panel)
#' sc
#' ggplot2::autoplot(sc)
cpt_screen <- function(x, test = c("pettitt", "cusum", "supF"),
                       alpha = 0.05,
                       control = c("fdr", "fdr_dependent", "fwer", "none"),
                       method = NULL,
                       variance = c("longrun", "segment", "selfnorm"), ...) {
  test <- cpt_match_arg(test)
  control <- cpt_match_arg(control)
  variance_given <- !missing(variance)
  variance <- cpt_match_arg(variance)
  if (variance_given && test != "cusum") {
    cpt_abort("`variance` is the noise scale of `test = \"cusum\"`, and this ",
              "is `test = \"", test, "\"`.", class = "bad_argument")
  }
  validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  if (!is.null(method) && (!is.character(method) || length(method) != 1L ||
                           is.na(method))) {
    cpt_abort("`method` must be one method name, or NULL to screen only.",
              class = "bad_argument")
  }
  # A mistyped method used to surface after every series had been tested,
  # as a complaint about the first one flagged.
  if (!is.null(method)) {
    method <- check_detect_request(method, list(...)$change_in %||% "mean")
  }
  series <- batch_series_list(x, caller = "cpt_screen()")
  source <- batch_sources(series)
  # A series that cannot be tested or segmented is a row that says so: one
  # gap in one series used to stop a panel of ten thousand.
  or_message <- function(expr, i) {
    tryCatch(expr, error = function(e) {
      if (is_series_failure(e)) {
        return(structure(conditionMessage(e), class = "cpt_failed"))
      }
      cpt_rethrow(e, "Series `", names(series)[i], "`: ")
    })
  }
  # Every dependent series would warn, a hundred times over; the panel is
  # told once, below.
  dependent <- 0L
  rows <- lapply(seq_along(series), function(i) {
    v <- series[[i]]
    # Tested on the values it has; the peak goes back to its position in
    # the series given.
    seen <- which(!is.na(v))
    res <- or_message(withCallingHandlers(
      if (test == "cusum") {
        cpt_test_null(v[seen], method = test, variance = variance)
      } else {
        cpt_test_null(v[seen], method = test)
      },
      ggchangepoint_dependence = function(w) {
        dependent <<- dependent + 1L
        invokeRestart("muffleWarning")
      }), i)
    failed <- inherits(res, "cpt_failed")
    tibble::tibble(
      series = names(series)[i], n = length(seen),
      statistic = if (failed) NA_real_ else res$statistic,
      p_value = if (failed) NA_real_ else res$p_value,
      location = if (failed) NA_integer_ else seen[res$location],
      message = if (failed) as.character(res) else NA_character_)
  })
  out <- do.call(rbind, rows)
  # About one independent series in forty looks dependent by chance, so the
  # bar is a count that a panel of independent ones would hardly reach.
  tested <- sum(!is.na(out$p_value))
  if (dependent > stats::qbinom(0.99, tested, 0.05)) {
    cpt_warn(dependent, " of the ", tested, " series tested are ",
             "autocorrelated around their own levels, and this test assumes ",
             "independent observations, so it flags too many of them. ",
             if (test == "cusum") {
               "`variance = \"longrun\"`"
             } else {
               "`test = \"cusum\"`"
             }, " allows for it.", class = "dependence",
             data = list(n_dependent = dependent, n_tested = tested))
  }
  if (!is.null(source)) {
    at <- lapply(seq_along(source), function(i) {
      idx <- as_cpt_series(source[[i]], check_regular = FALSE)$index
      idx[out$location[i]]
    })
    out$location_index <- do.call(c, at)
  }
  out$p_adjusted <- switch(control,
    fdr = stats::p.adjust(out$p_value, method = "BH"),
    fdr_dependent = stats::p.adjust(out$p_value, method = "BY"),
    fwer = stats::p.adjust(out$p_value, method = "holm"),
    none = out$p_value
  )
  out$flagged <- !is.na(out$p_adjusted) & out$p_adjusted <= alpha
  ord <- order(out$p_value, out$series)
  out <- out[ord, , drop = FALSE]
  out$rank <- ifelse(is.na(out$p_value), NA_integer_, seq_len(nrow(out)))
  out <- out[, c("series", "rank", "n", "statistic", "p_value", "p_adjusted",
                 "flagged", "location",
                 if (!is.null(source)) "location_index", "message")]
  if (!is.null(method)) {
    dots <- list(...)
    fits <- lapply(seq_len(nrow(out)), function(i) {
      if (!out$flagged[i]) return(NULL)
      j <- ord[i]
      args <- c(list(source[[j]] %||% series[[j]], method = method), dots)
      if (anyNA(series[[j]]) && is.null(dots$na_action)) {
        args$na_action <- "omit"
      }
      or_message(do.call(cpt_detect, args), j)
    })
    failed <- vapply(fits, inherits, logical(1), what = "cpt_failed")
    out$message[failed] <- vapply(fits[failed], as.character, character(1))
    # The call do.call() leaves on a fit holds the whole series.
    fits <- lapply(seq_along(fits), function(i) {
      if (failed[i] || is.null(fits[[i]])) return(NULL)
      f <- fits[[i]]
      f$call <- NULL
      f
    })
    out$n_changepoints <- vapply(fits, function(f) {
      if (is.null(f)) NA_integer_ else nrow(f$changepoints)
    }, integer(1))
    out$result <- fits
  }
  structure(out, class = c("ggcpt_screen", class(tibble::tibble())),
            test = test, alpha = alpha, control = control,
            method = method)
}

#' @rdname cpt_screen
#' @param object A \code{ggcpt_screen} object, for \code{autoplot()}.
#' @export
print.ggcpt_screen <- function(x, ...) {
  ctl <- switch(attr(x, "control") %||% "fdr",
    fdr = "false discovery rate (Benjamini-Hochberg)",
    fdr_dependent = "false discovery rate (Benjamini-Yekutieli)",
    fwer = "family-wise error (Holm)",
    none = "nothing (each series at its own level)")
  cat("ggcpt_screen (", attr(x, "test"), " test on each series)\n", sep = "")
  cat_field("Series", nrow(x))
  untested <- sum(is.na(x$p_value))
  if (untested > 0) {
    cat_field("Not tested", paste0(untested, " (see `message`), left out of ",
                                   "the adjustment"))
  }
  cat_field("Controls", paste0(ctl, " at ", format(attr(x, "alpha"))))
  cat_field("Flagged", sum(x$flagged))
  cat("\n")
  hide <- c("result", if (all(is.na(x$message))) "message")
  print(tibble::as_tibble(x[, setdiff(names(x), hide)]), n = 10)
  invisible(x)
}

#' @rdname cpt_screen
#' @export
tidy.ggcpt_screen <- function(x, ...) {
  tibble::as_tibble(x[, setdiff(names(x), "result")])
}

#' @rdname cpt_screen
#' @export
glance.ggcpt_screen <- function(x, ...) {
  tibble::tibble(n_series = nrow(x), n_tested = sum(!is.na(x$p_value)),
                 n_flagged = sum(x$flagged),
                 alpha = attr(x, "alpha") %||% NA_real_,
                 control = attr(x, "control") %||% NA_character_,
                 test = attr(x, "test") %||% NA_character_)
}

#' @rdname cpt_screen
#' @export
autoplot.ggcpt_screen <- function(object, ...) {
  d <- tibble::as_tibble(object[, setdiff(names(object), "result")])
  not_tested <- d$series[is.na(d$p_value)]
  d <- d[!is.na(d$p_value), , drop = FALSE]
  if (nrow(d) == 0L) {
    cpt_abort("None of the ", nrow(object), " series could be tested, so ",
              "there is nothing to draw; the `message` column says why.",
              class = "capability_absent")
  }
  m <- nrow(d)
  a <- attr(object, "alpha")
  line <- switch(attr(object, "control") %||% "fdr",
    fdr = a * seq_len(m) / m,
    fdr_dependent = a * seq_len(m) / (m * sum(1 / seq_len(m))),
    fwer = a / (m - seq_len(m) + 1),
    none = rep(a, m))
  d$line <- line
  d$status <- ifelse(d$flagged, "flagged", "not flagged")
  ggplot2::ggplot(d, ggplot2::aes(x = rank, y = p_value)) +
    ggplot2::geom_line(ggplot2::aes(y = line), colour = "#D55E00",
                       linetype = "dashed") +
    ggplot2::geom_point(ggplot2::aes(colour = status), size = 2) +
    ggplot2::scale_colour_manual(values = c(flagged = "#5e3c99",
                                            `not flagged` = "grey60"),
                                 name = NULL) +
    ggplot2::scale_y_log10() +
    ggplot2::labs(x = "Series, by evidence", y = "p-value (log scale)",
                  title = "Screening the panel",
                  subtitle = paste0("Dashed: the rejection line; ",
                                    sum(d$flagged), " of ", m,
                                    " series flagged"),
                  caption = if (length(not_tested) > 0) {
                    paste0(length(not_tested), " series could not be tested")
                  }) +
    theme_ggcpt()
}
