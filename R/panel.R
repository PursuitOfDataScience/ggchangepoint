# ---------------------------------------------------------------------------
# Theme Y (0.8.0): panels. cpt_batch() runs N independent detections and
# stacks the answers; the questions a panel actually poses are different.
# Did the series change together, and when? Which of them changed with the
# rest? Is there a shift too small for any one series to show that is plain
# in all of them together? Independent detection has no power for the last
# and no way to say the first two.
#
# The pooled search is optimal partitioning (with PELT pruning) over the sum
# of the series' Gaussian costs, computed on each series' normal scores
# rather than its values. Scores have exactly unit variance, so no noise
# scale is estimated, and that is what keeps the penalty honest: with each
# series standardised by an estimated scale instead, the false positive rate
# on panels of 400 pure-noise series of length 50 was 0.78 (measured, 300
# panels), because 1 / sigma-hat^2 is biased upwards and the bias is summed
# over every series. With scores it was 0.027, and 0.04 at 1,000 series of
# length 30.
# ---------------------------------------------------------------------------

#' Changepoints in a panel of related series: shared, partly shared, or not
#'
#' Detects changepoints across a panel of related series (stores, sensors,
#' hospitals, the cells of an experiment) by borrowing strength across them.
#' A change the series share is found from all of them at once, so a shift
#' too small for any one series to show is found when enough series carry
#' it; each common changepoint is then tested series by series, so the
#' answer says which members of the panel moved with it; and, under partial
#' pooling, each series is searched again for changes of its own.
#'
#' @param x The panel. Wide: a numeric matrix or data frame with one column
#'   per series, or a list of numeric vectors, as for
#'   \code{\link{cpt_batch}()}. Long: a data frame with \code{group} naming
#'   the column(s) that identify each series, a \pkg{dplyr}-grouped data
#'   frame, or a keyed \code{tsibble}, as for \code{\link{cpt_detect}()};
#'   \code{y} and \code{index} then select the value and time columns. For
#'   the \code{print()}, \code{tidy()}, \code{glance()} and \code{autoplot()}
#'   methods, a \code{ggcpt_panel} object.
#' @param method Detection method for each series' own search (pooling
#'   \code{"partial"} and \code{"none"}): any method
#'   \code{\link{cpt_detect}()} takes. Defaults to \code{"pelt"}. The common
#'   changepoints come from the pooled search whatever this is.
#' @param pooling How much the series share:
#'   \describe{
#'     \item{\code{"partial"}}{(default) the common changepoints from the
#'       pooled search, each kept for the series that support it, plus
#'       every series' own changepoints found by \code{method} around them
#'       (they are passed to \code{\link{cpt_detect}()} as \code{fixed}).}
#'     \item{\code{"common"}}{the common changepoints only: one
#'       segmentation for the panel, with each series' support tested.}
#'     \item{\code{"none"}}{every series on its own, as
#'       \code{\link{cpt_batch}()} does; changepoints of different series
#'       within \code{tolerance} of each other are then reported together
#'       as aligned events, each with the probability that chance alone
#'       lines up as many (see the section on aligned events). Nothing is
#'       pooled, and series may differ in length.}
#'   }
#' @param alpha Error level of the support tests. Defaults to \code{0.05}.
#' @param control How the support tests of one common changepoint are
#'   adjusted across the series: \code{"fdr"} (default, Benjamini-Hochberg),
#'   \code{"fdr_dependent"} (Benjamini-Yekutieli), \code{"fwer"} (Holm) or
#'   \code{"none"}, as in \code{\link{cpt_screen}()}.
#' @param change_in What changes. The pooled search finds changes in level,
#'   so pooling \code{"partial"} and \code{"common"} take \code{"mean"}
#'   only; under \code{"none"}, anything \code{method} supports.
#' @param common_penalty Penalty per common changepoint in the pooled
#'   search. Defaults to \eqn{p + 2\sqrt{p \log n} + 2 \log n} for \eqn{p}
#'   series (constant ones are not counted) of length \eqn{n}; see the
#'   section on the pooled search.
#' @param min_segment Shortest segment the pooled search allows. Defaults
#'   to 2. When given, it is also passed to every series' own
#'   \code{\link{cpt_detect}()} call.
#' @param tolerance How far apart, in positions, two changepoints can be and
#'   still be one event. Under pooling \code{"partial"} and \code{"common"},
#'   a series whose support test cannot be located by the other series is
#'   located within this distance of the common changepoint (see the
#'   section on support); under \code{"none"}, it is the widest an aligned
#'   event can be. Defaults to 5, the margin \code{\link{cpt_metrics}()} and
#'   \code{\link{cpt_consensus}()} use.
#' @param y,index,group For a long \code{x}: the value column, the time
#'   column and the column(s) identifying each series, as bare names or
#'   strings, as in \code{\link{cpt_detect}()}. For a wide \code{x},
#'   \code{index} is a time index shared by every series (a vector of
#'   dates, say), and \code{y} and \code{group} do not apply.
#' @param seed Optional seed, scoped to the call, for the series' own fits
#'   and for the random shifts
#'   (passed to \pkg{future.apply} as \code{future.seed} under a parallel
#'   \code{future::plan()}, as in \code{\link{cpt_batch}()}).
#' @param keep_fit Keep each engine's raw fit on the series' results?
#'   Defaults to \code{FALSE}, because a panel multiplies whatever an engine
#'   keeps by the number of series.
#' @param ... Passed to every series' own \code{\link{cpt_detect}()} call
#'   (\code{penalty}, \code{family}, ...).
#' @param n_shift Under pooling \code{"none"}, how many times the series'
#'   changepoints are shifted at random for the p-values of the aligned
#'   events. Defaults to 999.
#' @param object A \code{ggcpt_panel} object, for \code{autoplot()}.
#' @param type For \code{autoplot()}: \code{"raster"} (default; every series
#'   as a row of colour, the common changepoints ruled across the panel
#'   and each series' own changepoints marked on its row),
#'   \code{"support"} (common changepoint by series, coloured by the size
#'   of each series' shift, with the supporting series outlined), or
#'   \code{"series"} (small multiples, for a small panel).
#'
#' @section The pooled search:
#' Each series is replaced by its normal scores, the standard normal
#' quantiles of its ranks, scaled to unit variance. That makes the search
#' blind to each series' level, scale and marginal distribution (counts and
#' heavy tails included) and lets the penalty be calibrated exactly. The
#' common changepoints minimise the sum over series of the within-segment
#' sum of squares of the scores, plus a penalty per changepoint; the search
#' is exact (optimal partitioning, with PELT pruning). Under no change, the
#' gain from a split at one location is a sum of \eqn{p} independent
#' \eqn{\chi^2_1} variables, and the default penalty bounds its maximum over
#' the \eqn{n} locations by the Laurent-Massart tail bound: for one series
#' it is close to the MBIC, and for many it grows as \eqn{p + 2\sqrt{p \log
#' n}}, the order of the maximum of a \eqn{\chi^2_p} process.
#'
#' Measured on panels of independent noise, 300 panels per cell, with 1 to
#' 1,000 series of 30 to 500 observations and Gaussian, \eqn{t_3} and
#' Poisson noise alike: the share of panels reporting any common
#' changepoint was at most 0.053 in every cell, at most 0.017 with 20
#' series or fewer, and at most 0.013 at length 500. Power for a common
#' shift of a quarter of a noise standard deviation after observation 100
#' of 200 (200 panels per cell): found within 5 positions in 81\% of panels
#' of 20 series and 99.5\% of panels of 100, where the same series segmented
#' one at a time (\code{pooling = "none"}) found it 0.3\% and 0.4\% of the
#' time.
#'
#' @section Which series support a common changepoint:
#' Within the window between its neighbouring common changepoints, a
#' series is tested with a Wilcoxon rank-sum test for a shift, at a
#' location chosen by the \emph{other} series: where their pooled gain
#' peaks in the window when they see the change themselves (their gain
#' clears the penalty for a panel of their size), and otherwise where it
#' peaks within \code{tolerance} of the common changepoint. A series
#' therefore does not choose the split it is tested at, which keeps the
#' test near its level; and when the series under test is the only one that
#' moved, the search stays near the common changepoint instead of following
#' the others' noise, which keeps its power. Measured on 1,000 panels of
#' 200 observations per setting: an unchanged series was rejected at a
#' nominal 0.05 in 5.2\% of tests with three series of which one was
#' shifted by one standard deviation, 6.0\% with two (one shifted by 1.5),
#' and 5.9\% with five (one shifted by 0.8), while the shifted series was
#' found in at least 99.7\% of panels in all three. The p-values of one
#' changepoint are then adjusted across the series by \code{control}: on 300
#' panels of 40 series, 20 of them shifted by half a standard deviation,
#' the false discovery rate of the support calls was 0.025 at \code{alpha =
#' 0.05}, with 86\% of the shifted series found.
#'
#' A common changepoint no series supports on its own is not a
#' contradiction: it is the case pooling exists for, a shift the panel
#' shows and no single member can certify.
#'
#' @section Aligned events:
#' With enough series, some of their changepoints fall close together
#' whether or not anything happened to all of them: of 40 series with one
#' changepoint each, at a place of its own among 200, two or more usually
#' lie within five observations of each other. So under pooling
#' \code{"none"} every event carries a \code{p_value}: the probability that
#' any stretch of \code{tolerance} observations would hold the
#' changepoints of as many series if each series had changed at times
#' unrelated to the others'. It is found by shifting every series'
#' changepoints around the series by a random amount of its own, which
#' keeps their number and spacing, and recording the most series any one
#' stretch then holds. Because that maximum is over the whole panel, the
#' p-values need no further adjustment for the number of events.
#'
#' Series that bring time stamps of their own are compared by date: an
#' event's \code{cp} is then a position among all the time stamps in the
#' panel, sorted, and \code{cp_index} is its date.
#'
#' @section Assumptions:
#' The series are taken to be independent of each other given their
#' changes. A shock that moves every series at once without being a change
#' (correlated noise across the panel) adds to every series' gain together
#' and raises the false positive rate, as does autocorrelation within a
#' series, which inflates every changepoint method's statistic
#' (\code{\link{cpt_assumptions}()} checks a single fit for it).
#'
#' @return A \code{ggcpt_panel} object, a list with:
#' \describe{
#'   \item{\code{common}}{one row per common changepoint: \code{cp} (and
#'     \code{cp_index} with a time index), \code{n_support}, \code{share}
#'     (of the series), \code{support} (a list-column of the supporting
#'     series' names), \code{statistic} (the pooled gain of the split, on
#'     the score scale) and \code{source} (\code{"pooled"}, or
#'     \code{"aligned"} under pooling \code{"none"}, where \code{statistic}
#'     is \code{NA} and \code{p_value} says how likely chance is to line up
#'     as many series).}
#'   \item{\code{support}}{one row per common changepoint and series:
#'     \code{cp}, \code{series}, \code{location} (where that series was
#'     tested), \code{statistic} (the Wilcoxon z), \code{p_value},
#'     \code{p_adjusted}, \code{supported}, \code{shift} (the difference of
#'     the series' means after and before \code{location}, in its own
#'     units) and \code{shift_sd} (the same in noise standard deviations).
#'     \code{NULL} under pooling \code{"none"}.}
#'   \item{\code{series}}{one row per series and changepoint: \code{series},
#'     \code{cp} (and \code{cp_index}), \code{type} (\code{"common"} or
#'     \code{"own"}) and \code{common_id} (the row of \code{common} it
#'     belongs to, \code{NA} for a series' own).}
#'   \item{\code{fits}}{each series' \code{ggcpt} result, named by series
#'     (\code{NULL} under pooling \code{"common"}).}
#'   \item{\code{data}}{the panel in long form: \code{series}, \code{position},
#'     \code{index} (the time index, or the position), \code{value} and
#'     \code{std} (the value less the series' median, in its noise standard
#'     deviations).}
#'   \item{\code{keys}}{for a long \code{x}, the grouping columns of each
#'     series, with a \code{series} column to join on; otherwise
#'     \code{NULL}.}
#' }
#' and the settings: \code{pooling}, \code{method}, \code{change_in},
#' \code{alpha}, \code{control}, \code{common_penalty}, \code{min_segment},
#' \code{tolerance}, \code{n_series}, \code{n} (\code{NA} when the series
#' differ in length), \code{index_label} and \code{call}. \code{print()},
#' \code{tidy()} (the \code{series} table, with the grouping columns for a
#' long \code{x}), \code{glance()}, \code{autoplot()} and \code{plot()} work
#' on it.
#'
#' @references
#' \insertRef{laurent2000massart}{ggchangepoint}
#'
#' \insertRef{killick2012pelt}{ggchangepoint}
#' @seealso \code{\link{cpt_batch}()}, which segments every series and
#'   shares nothing; \code{\link{cpt_screen}()}, which asks which series
#'   changed at all; the multivariate methods of \code{\link{cpt_detect}()}
#'   (\code{subset(cpt_methods(), multivariate)$method}), which treat the
#'   columns as one object with one set of changepoints.
#' @family panels and regimes
#' @export
#' @examples
#' set.seed(2026)
#' # 30 stores: all shift a little after week 60, five more after week 90
#' panel <- sapply(1:30, function(i) {
#'   rnorm(120) + 0.6 * (seq_len(120) > 60) + 2 * (i <= 5) * (seq_len(120) > 90)
#' })
#' colnames(panel) <- paste0("store", 1:30)
#' pan <- cpt_panel(panel)
#' pan
#' tidy(pan)
#' ggplot2::autoplot(pan)
#' ggplot2::autoplot(pan, type = "support")
cpt_panel <- function(x, method = "pelt",
                      pooling = c("partial", "common", "none"),
                      alpha = 0.05,
                      control = c("fdr", "fdr_dependent", "fwer", "none"),
                      change_in = "mean", common_penalty = NULL,
                      min_segment = NULL, tolerance = 5,
                      y = NULL, index = NULL, group = NULL,
                      seed = NULL, keep_fit = FALSE, ..., n_shift = 999) {
  user_call <- match.call()
  y_expr <- substitute(y)
  index_expr <- substitute(index)
  group_expr <- substitute(group)
  caller <- parent.frame()
  pooling <- cpt_match_arg(pooling)
  control <- cpt_match_arg(control)
  validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  validate_scalar(tolerance, "tolerance", min = 0)
  validate_scalar(n_shift, "n_shift", min = 1)
  validate_flag(keep_fit, "keep_fit")
  if (!is.null(min_segment)) validate_scalar(min_segment, "min_segment", min = 1)
  if (!is.null(common_penalty)) {
    validate_scalar(common_penalty, "common_penalty", min = 0)
  }
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !nzchar(method)) {
    cpt_abort("`method` must be one method name; see cpt_methods().",
              class = "bad_argument")
  }
  change_in <- cpt_match_arg(change_in, cpt_change_in_levels())
  if (pooling != "none" && !identical(change_in, "mean")) {
    cpt_abort("The pooled search finds changes in level, so pooling = \"",
              pooling, "\" takes change_in = \"mean\" only. Use pooling = ",
              "\"none\" to segment every series for a change in ",
              change_in, " on its own.", class = "unsupported",
              data = list(requested = change_in, pooling = pooling))
  }
  dots <- list(...)
  if ("fixed" %in% names(dots)) {
    cpt_abort("cpt_panel() decides which changepoints each series keeps ",
              "fixed (the common ones it supports), so `fixed` cannot be ",
              "passed through `...`. Run cpt_detect() on the series for ",
              "changepoints known in advance.", class = "bad_argument")
  }

  inp <- panel_input(x, y_expr, index_expr, group_expr, caller,
                     index_value = if (is.data.frame(x) &&
                                       !is.null(detect_groups(x, group_expr,
                                                              caller))) {
                       NULL
                     } else {
                       index
                     })
  series <- inp$series
  idx <- same_stamps(inp$index)
  nms <- names(series)
  ns <- lengths(series)
  m <- as.integer(min_segment %||% 2L)

  common <- panel_empty_common(idx)
  support <- NULL
  beta <- NA_real_
  n_common <- NA_integer_
  if (pooling != "none") {
    al <- panel_align_check(series, idx)
    X <- do.call(cbind, series)
    colnames(X) <- nms
    n <- nrow(X)
    Z <- panel_scores(X)
    live <- attr(Z, "live")
    p_eff <- sum(live)
    beta <- if (!is.null(common_penalty)) {
      as.numeric(common_penalty)
    } else {
      panel_penalty(p_eff, n)
    }
    cps <- if (p_eff == 0L || n < 2L * m) {
      integer(0)
    } else {
      pooled_pelt(Z[, live, drop = FALSE], beta, m)
    }
    support <- panel_support(X, Z, cps, m = m, alpha = alpha,
                             control = control, tolerance = tolerance)
    gains <- panel_gains(Z, cps, m)
    common <- tibble::tibble(
      cp = as.integer(cps),
      n_support = vapply(cps, function(cp) {
        sum(support$supported[support$cp == cp] %in% TRUE)
      }, integer(1)),
      share = NA_real_,
      support = lapply(cps, function(cp) {
        support$series[support$cp == cp & support$supported %in% TRUE]
      }),
      statistic = gains,
      source = rep("pooled", length(cps)),
      p_value = rep(NA_real_, length(cps))
    )
    common$share <- common$n_support / length(series)
    if (!is.null(al$index)) {
      common <- tibble::add_column(common, cp_index = al$index[common$cp],
                                   .after = "cp")
      support <- tibble::add_column(support,
                                    cp_index = al$index[support$cp],
                                    .after = "cp")
    }
    n_common <- nrow(common)
  }

  fits <- NULL
  if (pooling != "common") {
    fixed_for <- function(i) {
      if (pooling != "partial" || !nrow(common)) return(NULL)
      keep <- support$series == nms[i] & support$supported %in% TRUE
      sort(unique(support$cp[keep]))
    }
    fits <- panel_fits(series, idx, method = method, change_in = change_in,
                       fixed_for = fixed_for, min_segment = min_segment,
                       keep_fit = keep_fit, seed = seed, dots = dots)
  }

  series_tab <- panel_series_table(pooling, fits, common, support, nms)
  if (pooling == "none") {
    local_seed(seed)
    al <- panel_align_events(series_tab, panel_grid(idx), ns, tolerance, nms,
                             n_shift)
    common <- al$common
    series_tab <- al$series
  }
  if (!is.null(idx)) {
    at <- if (nrow(series_tab)) {
      do.call(c, lapply(seq_len(nrow(series_tab)), function(r) {
        idx[[series_tab$series[r]]][series_tab$cp[r]]
      }))
    } else {
      idx[[1L]][0L]
    }
    series_tab <- tibble::add_column(series_tab, cp_index = at, .after = "cp")
  }

  structure(list(
    common = common,
    support = support,
    series = series_tab,
    fits = fits,
    data = panel_long_data(series, idx),
    keys = inp$keys,
    pooling = pooling,
    method = if (pooling == "common") NA_character_ else method,
    change_in = change_in,
    alpha = alpha,
    control = control,
    common_penalty = beta,
    min_segment = m,
    tolerance = tolerance,
    n_series = length(series),
    n = if (length(unique(ns)) == 1L) unname(ns[1]) else NA_integer_,
    index_label = inp$index_label,
    call = record_call(user_call, "cpt_panel")
  ), class = "ggcpt_panel")
}

# ---- input --------------------------------------------------------------------

# Internal: the panel as a named list of numeric series, with per-series
# time indices (or NULL) and, for a long frame, the group keys.
#' @noRd
panel_input <- function(x, y_expr, index_expr, group_expr, caller,
                        index_value = NULL) {
  groups <- if (is.data.frame(x)) detect_groups(x, group_expr, caller) else {
    if (!is.null(group_expr)) {
      cpt_abort("`group` selects a column of a long data frame, and `x` is ",
                "a ", class(x)[1], ".", class = "bad_argument")
    }
    NULL
  }
  if (!is.null(groups)) {
    parts <- split_grouped_frame(x, groups, y_expr, index_expr, caller)
    series <- lapply(parts$series, as.numeric)
    keys <- tibble::as_tibble(parts$keys)
    keys <- tibble::add_column(keys, series = names(series))
    return(list(series = series, index = parts$index, keys = keys,
                index_label = parts$index_name %||% "Index"))
  }
  if (!is.null(y_expr)) {
    cpt_abort("`y` selects the value column of a long data frame (one with ",
              "`group`, a grouped data frame or a keyed tsibble). This `x` ",
              "is read as wide, one series per column.",
              class = "bad_argument")
  }
  series <- batch_series_list(x, caller = "cpt_panel()")
  idx <- NULL
  if (!is.null(index_value)) {
    if (inherits(index_value, "POSIXlt")) {
      index_value <- as.POSIXct(index_value)
    }
    ns <- lengths(series)
    if (length(unique(ns)) != 1L || length(index_value) != ns[1]) {
      cpt_abort("`index` is shared by every series, so it needs one value ",
                "per observation (", paste(unique(ns), collapse = " or "),
                "); it has ", length(index_value), ".",
                class = "bad_argument")
    }
    idx <- stats::setNames(rep(list(index_value), length(series)),
                           names(series))
  } else if (!is.null(source <- batch_sources(series))) {
    # Series that bring their own time stamps (a list of `ts`) keep them.
    idx <- stats::setNames(lapply(source, function(s) {
      as_cpt_series(s, check_regular = FALSE)$index
    }), names(series))
  }
  attr(series, "source") <- NULL
  list(series = series, index = idx, keys = NULL,
       index_label = if (!is.null(index_expr)) deparse(index_expr) else
         "Index")
}

# Internal: the series' time indices with one value for one time. Two `ts`
# put the same month a rounding error apart (2010 + 1/12 and 2000 + 121/12):
# taken as two times, it stretched the axis the events are measured on by up
# to a half, and pooling refused the series as differently dated. Stamps
# closer than a millionth of the usual step are one.
#' @noRd
same_stamps <- function(idx) {
  if (is.null(idx) || all(vapply(idx[-1L], identical, logical(1), idx[[1L]]))) {
    return(idx)
  }
  stamps <- unique(do.call(c, unname(idx)))
  if (is.character(stamps) || is.factor(stamps)) return(idx)
  num <- lapply(idx, as.numeric)
  steps <- unlist(lapply(num, function(v) stats::median(abs(diff(v)))))
  steps <- steps[is.finite(steps)]
  if (!length(steps)) return(idx)
  same <- 1e-6 * min(steps)
  stamps <- sort(stamps)
  first <- c(TRUE, diff(as.numeric(stamps)) > same)
  if (all(first)) return(idx)
  stamps <- stamps[first]
  lapply(num, function(v) stamps[findInterval(v + same, as.numeric(stamps))])
}

# Internal: pooling needs the series on one grid. Returns the shared index
# (or NULL).
#' @noRd
panel_align_check <- function(series, idx) {
  ns <- lengths(series)
  if (length(unique(ns)) != 1L) {
    tab <- table(ns)
    cpt_abort("Pooling needs every series on the same time points, and ",
              "these differ in length (",
              paste0(names(tab), " observations: ", tab, " series",
                     collapse = "; "),
              "). Use pooling = \"none\" for series of different lengths.",
              class = "bad_argument")
  }
  if (ns[1] < 3L) {
    cpt_abort("Each series needs at least 3 observations; these have ",
              ns[1], ".", class = "short_series", data = list(n = ns[1]))
  }
  for (i in seq_along(series)) {
    v <- series[[i]]
    bad <- !is.finite(v)
    if (any(bad)) {
      cpt_abort("Series `", names(series)[i], "` has ", sum(bad),
                " missing or infinite value(s). The pooled search needs ",
                "every series complete; use pooling = \"none\", which ",
                "passes `na_action` to each series' cpt_detect() call.",
                class = "non_finite", data = list(series = names(series)[i]))
    }
  }
  shared <- NULL
  if (!is.null(idx)) {
    shared <- idx[[1]]
    same <- vapply(idx, function(v) {
      length(v) == length(shared) && all(as.numeric(v) == as.numeric(shared))
    }, logical(1))
    if (!all(same)) {
      odd <- names(idx)[!same]
      cpt_abort("Pooling needs every series on the same time points, and ",
                length(odd), " series have a different index from `",
                names(idx)[1], "` (", paste(utils::head(odd, 3),
                                            collapse = ", "),
                if (length(odd) > 3) ", ..." else "", "). Align them ",
                "first, or use pooling = \"none\".", class = "bad_argument")
    }
  }
  list(index = shared)
}

# ---- the pooled search ----------------------------------------------------------

# Internal: each column's normal scores, Phi^-1((rank - 0.5) / n) with ties
# averaged, centred and scaled to unit SAMPLE variance. That last detail is
# not cosmetic: under exchangeability the expected gain of a split of
# scores scaled to unit population variance is n / (n - 1), and summed over
# 1,000 series of length 30 the excess took the false positive rate from
# 0.04 to 0.33. A constant column has no scores (all zero) and is marked
# not live.
#' @noRd
panel_scores <- function(X) {
  n <- nrow(X)
  Z <- matrix(0, n, ncol(X), dimnames = dimnames(X))
  live <- logical(ncol(X))
  for (j in seq_len(ncol(X))) {
    s <- stats::qnorm((rank(X[, j], ties.method = "average") - 0.5) / n)
    s <- s - mean(s)
    ss <- sum(s^2)
    if (ss > 0) {
      Z[, j] <- s / sqrt(ss / (n - 1))
      live[j] <- TRUE
    }
  }
  attr(Z, "live") <- live
  Z
}

# Internal: the default penalty per common changepoint for p series of
# length n: the Laurent-Massart bound on a chi-square(p) tail,
# p + 2 sqrt(p x) + 2 x, at x = log(n).
#' @noRd
panel_penalty <- function(p, n) {
  p + 2 * sqrt(p * log(n)) + 2 * log(n)
}

# Internal: optimal partitioning of the rows of Z (n x p) under the summed
# Gaussian mean cost, with PELT pruning and a minimum segment length m.
#
# The pruning is delayed by m - 1 steps. A candidate s that loses to t
# (F(s) + C(s, t) > F(t)) is dominated only for ends T with (t, T] a legal
# segment, i.e. T >= t + m, so pruning it at t (as plain PELT does) can drop
# the optimum for t < T < t + m. Pruning at t against t' = t - m + 1 is
# safe. Checked against the unpruned recursion on 300 random problems: the
# objective agreed in all of them, where pruning at t disagreed in 2 of 40.
#' @noRd
pooled_pelt <- function(Z, beta, m = 2L) {
  n <- nrow(Z)
  m <- max(1L, as.integer(m))
  if (n < 2L * m) return(integer(0))
  S1 <- rbind(0, apply(Z, 2, cumsum))
  S2 <- c(0, cumsum(rowSums(Z * Z)))
  cost <- function(s, t) {
    D <- S1[rep(t + 1L, length(s)), , drop = FALSE] - S1[s + 1L, , drop = FALSE]
    (S2[t + 1L] - S2[s + 1L]) - rowSums(D * D) / (t - s)
  }
  F <- rep(Inf, n + 1L)
  F[1L] <- -beta
  last <- integer(n + 1L)
  R <- 0L
  for (t in m:n) {
    v <- F[R + 1L] + cost(R, t) + beta
    i <- which.min(v)
    F[t + 1L] <- v[i]
    last[t + 1L] <- R[i]
    tp <- t - m + 1L
    if (tp >= m) {
      chk <- R < tp
      if (any(chk)) {
        lose <- logical(length(R))
        lose[chk] <- F[R[chk] + 1L] + cost(R[chk], tp) > F[tp + 1L]
        R <- R[!lose]
      }
    }
    s_new <- t + 1L - m
    if (s_new >= m && t < n) R <- c(R, s_new)
  }
  cps <- integer(0)
  t <- n
  while (t > 0L) {
    s <- last[t + 1L]
    if (s > 0L) cps <- c(s, cps)
    t <- s
  }
  as.integer(cps)
}

# Internal: the gain of a split at every location of the window (a, b] for
# every column: n1 n2 / w * (mean_left - mean_right)^2, on the score scale.
# Returns the locations (in series positions) and a matrix, one row per
# location.
#' @noRd
panel_window_lr <- function(Z, a, b, m = 2L) {
  w <- b - a
  ts <- seq.int(m, w - m)
  if (w < 2L * m || !length(ts)) return(NULL)
  C <- apply(Z[(a + 1L):b, , drop = FALSE], 2, cumsum)
  if (!is.matrix(C)) C <- matrix(C, ncol = ncol(Z))
  tot <- C[w, ]
  n1 <- ts
  n2 <- w - ts
  M1 <- C[ts, , drop = FALSE] / n1
  M2 <- sweep(-C[ts, , drop = FALSE], 2, tot, "+") / n2
  list(t = a + ts, lr = (n1 * n2 / w) * (M1 - M2)^2)
}

# Internal: the pooled gain at each common changepoint, within the window
# its neighbours bound.
#' @noRd
panel_gains <- function(Z, cps, m) {
  if (!length(cps)) return(numeric(0))
  n <- nrow(Z)
  bounds <- c(0L, cps, n)
  vapply(seq_along(cps), function(k) {
    wl <- panel_window_lr(Z, bounds[k], bounds[k + 2L], m)
    if (is.null(wl)) return(NA_real_)
    sum(wl$lr[match(cps[k], wl$t), ])
  }, numeric(1))
}

# Internal: the support table. For common changepoint k, within the window
# (previous, next], each series is tested at the location that maximises
# the OTHER series' pooled gain (see the comment inside for where it is
# searched), with a Wilcoxon rank-sum test (normal approximation, tie and
# continuity corrected), and the p-values of one changepoint are adjusted
# across the series.
#' @noRd
panel_support <- function(X, Z, cps, m, alpha, control, tolerance = 5) {
  nms <- colnames(X)
  empty <- tibble::tibble(cp = integer(), series = character(),
                          location = integer(), statistic = numeric(),
                          p_value = numeric(), p_adjusted = numeric(),
                          supported = logical(), shift = numeric(),
                          shift_sd = numeric())
  if (!length(cps)) return(empty)
  n <- nrow(X)
  p <- ncol(X)
  sig <- apply(X, 2, noise_sd)
  bounds <- c(0L, cps, n)
  rows <- lapply(seq_along(cps), function(k) {
    a <- bounds[k]
    b <- bounds[k + 2L]
    wl <- panel_window_lr(Z, a, b, m)
    loc <- rep(cps[k], p)
    if (!is.null(wl) && p > 1L) {
      # The other series choose the location. Where they see the change
      # themselves (their gain clears the penalty for a panel of their
      # size), they choose it anywhere in the window, which leaves the
      # series under test no say at all. Where they do not, the series
      # under test is likely the one carrying the change, and the others'
      # peak is searched only within `tolerance` of the common changepoint:
      # left to roam the window, it landed wherever their noise peaked, and
      # in panels of three with one series shifted that series was found in
      # 57% of panels instead of all of them.
      tot <- rowSums(wl$lr)
      near <- abs(wl$t - cps[k]) <= tolerance
      if (!any(near)) near <- wl$t == cps[k]
      thr <- panel_penalty(max(1L, sum(colSums(wl$lr) > 0) - 1L), b - a)
      loc <- vapply(seq_len(p), function(j) {
        oth <- tot - wl$lr[, j]
        if (max(oth) > thr) {
          wl$t[which.max(oth)]
        } else {
          wl$t[near][which.max(oth[near])]
        }
      }, numeric(1))
    }
    stat <- pv <- shift <- numeric(p)
    for (j in seq_len(p)) {
      left <- X[(a + 1L):loc[j], j]
      right <- X[(loc[j] + 1L):b, j]
      wt <- wilcox_z(left, right)
      stat[j] <- wt[1]
      pv[j] <- wt[2]
      shift[j] <- mean(right) - mean(left)
    }
    padj <- panel_adjust(pv, control)
    tibble::tibble(cp = rep(as.integer(cps[k]), p), series = nms,
                   location = as.integer(loc), statistic = stat,
                   p_value = pv, p_adjusted = padj,
                   supported = !is.na(padj) & padj <= alpha,
                   shift = shift,
                   shift_sd = ifelse(is.finite(sig) & sig > 0, shift / sig,
                                     NA_real_))
  })
  dplyr::bind_rows(rows)
}

# Internal: the two-sided Wilcoxon rank-sum test of `left` against `right`
# by its normal approximation, with the tie and continuity corrections
# stats::wilcox.test(exact = FALSE) applies: c(z, p). NA when every value
# in the window is tied.
#' @noRd
wilcox_z <- function(left, right) {
  n1 <- length(left)
  n2 <- length(right)
  nn <- n1 + n2
  r <- rank(c(left, right))
  w <- sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2
  mu <- n1 * n2 / 2
  ties <- table(r)
  v <- n1 * n2 / 12 * ((nn + 1) - sum(ties^3 - ties) / (nn * (nn - 1)))
  if (!is.finite(v) || v <= 0) return(c(NA_real_, NA_real_))
  d <- w - mu
  z <- (d - sign(d) * 0.5) / sqrt(v)
  c(z, 2 * stats::pnorm(-abs(z)))
}

# Internal: adjust one changepoint's p-values across the series.
#' @noRd
panel_adjust <- function(p, control) {
  switch(control,
    fdr = stats::p.adjust(p, method = "BH"),
    fdr_dependent = stats::p.adjust(p, method = "BY"),
    fwer = stats::p.adjust(p, method = "holm"),
    none = p)
}

# ---- each series' own search ----------------------------------------------------

# Internal: cpt_detect() on every series, with that series' supported common
# changepoints fixed under partial pooling. Parallel and seeded the way
# cpt_batch() is, and an error or warning names its series.
#' @noRd
panel_fits <- function(series, idx, method, change_in, fixed_for,
                       min_segment, keep_fit, seed, dots) {
  nms <- names(series)
  run_one <- function(i) {
    where <- paste0("Series `", nms[i], "` (", i, " of ", length(series),
                    "): ")
    args <- c(list(series[[i]], method = method, change_in = change_in,
                   keep_fit = keep_fit),
              if (!is.null(idx)) list(index = idx[[i]]),
              if (length(fx <- fixed_for(i))) list(fixed = fx),
              if (!is.null(min_segment)) list(min_segment = min_segment),
              dots)
    tryCatch(
      withCallingHandlers(
        do.call(cpt_detect, args),
        warning = function(w) {
          w$message <- paste0(where, conditionMessage(w))
          warning(w)
          invokeRestart("muffleWarning")
        }),
      error = function(e) cpt_rethrow(e, where))
  }
  has_future <- requireNamespace("future", quietly = TRUE) &&
    requireNamespace("future.apply", quietly = TRUE) &&
    !inherits(future::plan(), "sequential")
  local_seed(seed)
  # A panel of fifty raw-scale series earned fifty identical advisories;
  # each kind now reaches the caller once (see once_per_kind()).
  fits <- once_per_kind(if (has_future) {
    future.apply::future_lapply(seq_along(series),
                                with_session_registry(run_one),
                                future.seed = seed %||% TRUE)
  } else {
    lapply(seq_along(series), run_one)
  })
  # A fit records the call that made it, and here that call is do.call()'s,
  # holding the series itself; the panel's own call is on the panel.
  stats::setNames(lapply(fits, function(f) {
    f$call <- NULL
    f
  }), nms)
}

# Internal: one row per series and changepoint.
#' @noRd
panel_series_table <- function(pooling, fits, common, support, nms) {
  empty <- tibble::tibble(series = character(), cp = integer(),
                          type = character(), common_id = integer())
  if (pooling == "common") {
    if (!nrow(common)) return(empty)
    keep <- support$supported %in% TRUE
    out <- tibble::tibble(series = support$series[keep],
                          cp = as.integer(support$cp[keep]),
                          type = "common",
                          common_id = match(support$cp[keep], common$cp))
    out <- out[order(match(out$series, nms), out$cp), , drop = FALSE]
    return(out)
  }
  rows <- lapply(seq_along(fits), function(i) {
    cp <- fits[[i]]$changepoints
    if (!nrow(cp)) return(NULL)
    fixed <- if ("fixed" %in% names(cp)) cp$fixed %in% TRUE else
      rep(FALSE, nrow(cp))
    loc <- as.integer(cp$cp)
    tibble::tibble(series = nms[i], cp = loc,
                   type = ifelse(fixed, "common", "own"),
                   common_id = ifelse(fixed, match(loc, common$cp),
                                      NA_integer_))
  })
  dplyr::bind_rows(empty, dplyr::bind_rows(rows))
}

# Internal: the time axis the series are compared on: `stamps`, every time
# stamp in the panel in order, and `at`, where each series' observations
# fall among them. NULL stamps when the series have none, and then position
# is all there is. Two shops that opened five years apart did not change
# together because both changed at their 60th observation.
#' @noRd
panel_grid <- function(idx) {
  if (is.null(idx)) return(list(stamps = NULL, at = NULL))
  stamps <- sort(unique(do.call(c, unname(idx))))
  list(stamps = stamps, at = lapply(idx, match, table = stamps))
}

# Internal: under pooling "none", the changepoints of two or more series
# within `tolerance` of each other become aligned events, each with the
# probability that chance lines up as many.
#' @noRd
panel_align_events <- function(tab, grid, ns, tolerance, nms, n_shift) {
  common <- panel_empty_common(if (is.null(grid$stamps)) NULL else
    list(grid$stamps))
  tab$type <- rep("own", nrow(tab))
  tab$common_id <- rep(NA_integer_, nrow(tab))
  if (!nrow(tab)) return(list(common = common, series = tab))
  who <- match(tab$series, nms)
  on_grid <- function(who, cp) {
    if (is.null(grid$at)) return(cp)
    starts <- c(0L, cumsum(lengths(grid$at)))
    unlist(grid$at, use.names = FALSE)[starts[who] + cp]
  }
  at <- on_grid(who, tab$cp)
  events <- panel_events(at, who, tolerance)
  if (length(events)) {
    size <- vapply(events, function(r) length(unique(who[r])), integer(1))
    chance <- panel_chance(tab$cp, who, ns, on_grid, tolerance, n_shift)
    mid <- vapply(events, function(r) {
      as.integer(round(stats::median(at[r])))
    }, integer(1))
    common <- tibble::tibble(
      cp = mid, n_support = size, share = size / length(nms),
      support = lapply(events, function(r) nms[sort(unique(who[r]))]),
      statistic = NA_real_, source = "aligned",
      p_value = vapply(size, function(k) {
        (1 + sum(chance >= k)) / (n_shift + 1)
      }, numeric(1)))
    if (!is.null(grid$stamps)) {
      common <- tibble::add_column(common, cp_index = grid$stamps[mid],
                                   .after = "cp")
    }
    for (k in seq_along(events)) {
      tab$type[events[[k]]] <- "common"
      tab$common_id[events[[k]]] <- k
    }
  }
  tab <- tab[order(who, tab$cp), , drop = FALSE]
  list(common = common, series = tab)
}

# Internal: the events among changepoints at positions `at` of series `who`:
# a list of row numbers, in time order. The stretch of `tolerance` positions
# that holds the most series is the first event, its changepoints are set
# aside, and so on until no stretch holds two.
#
# They used to be chains, each changepoint within `tolerance` of the next,
# and a chain has no limit: 40 unrelated changepoints among 200 positions
# made events up to 20 wide, reported as being "within 5".
#' @noRd
panel_events <- function(at, who, tolerance) {
  ord <- order(at, who)
  # Nothing reaches across a gap wider than `tolerance`, and nothing left
  # over reaches across an event once it is taken out, so every piece is
  # searched on its own.
  todo <- unname(split(ord, cumsum(c(TRUE, diff(at[ord]) > tolerance))))
  events <- list()
  while (length(todo)) {
    r <- todo[[length(todo)]]
    todo[[length(todo)]] <- NULL
    if (length(unique(who[r])) < 2L) next
    p <- at[r]
    last <- findInterval(p + tolerance, p)
    size <- vapply(seq_along(r), function(i) {
      length(unique(who[r[i:last[i]]]))
    }, integer(1))
    best <- order(-size, p[last] - p)[1L]
    if (size[best] < 2L) next
    inside <- best:last[best]
    events[[length(events) + 1L]] <- r[inside]
    todo <- c(todo, list(r[seq_len(best - 1L)], r[-seq_len(last[best])]))
  }
  events[order(vapply(events, function(r) min(at[r]), numeric(1)))]
}

# Internal: what chance lines up. For each of `n_shift` draws every series'
# changepoints are moved around that series by one random shift of its own,
# and the most series any stretch of `tolerance` positions holds is kept.
#
# A stretch starting at t holds series i when i has a changepoint in
# [t, t + tolerance], so each changepoint covers a run of starts; a run is
# cut at the series' previous changepoint, so that no series counts twice,
# and the answer is the deepest overlap of the runs.
#' @noRd
panel_chance <- function(cp, who, ns, on_grid, tolerance, n_shift) {
  ord <- order(who, cp)
  cp <- cp[ord]
  who <- who[ord]
  room <- as.numeric(ns[who] - 1L)
  tol <- floor(tolerance)
  repeated <- anyDuplicated(who) > 0L
  step <- rep(c(1, -1), each = length(cp))
  vapply(seq_len(n_shift), function(b) {
    shift <- floor(stats::runif(length(ns)) * (ns - 1L))
    p <- on_grid(who, (cp - 1 + shift[who]) %% room + 1)
    from <- p - tol
    if (repeated) {
      o <- order(who, p)
      p <- p[o]
      before <- c(-Inf, p[-length(p)])
      before[!duplicated(who)] <- -Inf
      from <- pmax(p - tol, before + 1)
    }
    # An end is taken off before a start at the same place is counted.
    max(cumsum(step[order(c(2 * from + 1, 2 * (p + 1)))]))
  }, numeric(1))
}

# Internal: a zero-row common table, with the time column a table with rows
# would have.
#' @noRd
panel_empty_common <- function(idx) {
  out <- tibble::tibble(cp = integer(), n_support = integer(),
                        share = numeric(), support = list(),
                        statistic = numeric(), source = character(),
                        p_value = numeric())
  if (!is.null(idx)) {
    out <- tibble::add_column(out, cp_index = idx[[1L]][0L], .after = "cp")
  }
  out
}

# Internal: the panel in long form, with each value standardised by its
# series' median and noise standard deviation for the raster.
#' @noRd
panel_long_data <- function(series, idx) {
  nms <- names(series)
  ns <- lengths(series)
  std <- unlist(lapply(series, function(v) {
    s <- noise_sd(v)
    if (!is.finite(s) || s == 0) return(rep(0, length(v)))
    (v - stats::median(v, na.rm = TRUE)) / s
  }), use.names = FALSE)
  # Taken out first: inside tibble() `series` is the column being made, and
  # `value` used to come out as the series' names.
  value <- as.numeric(unlist(series, use.names = FALSE))
  out <- tibble::tibble(
    series = factor(rep(nms, ns), levels = nms),
    position = unlist(lapply(ns, seq_len), use.names = FALSE),
    value = value,
    std = std)
  out$index <- if (!is.null(idx)) {
    do.call(c, unname(idx[nms]))
  } else {
    out$position
  }
  out[, c("series", "position", "index", "value", "std")]
}

# ---- methods --------------------------------------------------------------------

#' @rdname cpt_panel
#' @export
print.ggcpt_panel <- function(x, ...) {
  shape <- if (is.na(x$n)) {
    paste0(x$n_series, " series of different lengths")
  } else {
    paste0(x$n_series, " series of ", x$n, " observations")
  }
  cat("ggcpt_panel (", shape, ", pooling = \"", x$pooling, "\")\n",
      sep = "")
  if (x$pooling == "none") {
    cat_field("Changepoints", paste0(nrow(x$series), " in ",
                                     length(unique(x$series$series)),
                                     " series (", x$method, ")"))
    beyond <- sum(panel_beyond_chance(x))
    cat_field("Aligned events", paste0(
      nrow(x$common), " (2 or more series within ", format(x$tolerance), ")",
      if (nrow(x$common)) {
        paste0(", ", if (beyond) beyond else "none", " beyond chance at ",
               format(x$alpha))
      }))
  } else {
    cat_field("Common changepoints",
              paste0(nrow(x$common), " (pooled search, penalty ",
                     format(signif(x$common_penalty, 4)), ")"))
    cat_field("Support tested", paste0(panel_control_label(x$control),
                                       " at ", format(x$alpha)))
  }
  if (x$pooling == "partial") {
    own <- x$series[x$series$type == "own", , drop = FALSE]
    cat_field("Own changepoints",
              paste0(nrow(own), " in ", length(unique(own$series)),
                     " series (", x$method, ")"))
  }
  if (nrow(x$common)) {
    cat("\n")
    show <- x$common[, setdiff(names(x$common), c(
      "support", if (x$pooling == "none") "statistic" else "p_value")),
      drop = FALSE]
    show$n_support <- paste0(x$common$n_support, " of ", x$n_series)
    print(tibble::as_tibble(show), n = 10)
  }
  invisible(x)
}

#' @rdname cpt_panel
#' @export
tidy.ggcpt_panel <- function(x, ...) {
  out <- x$series
  if (!is.null(x$keys)) {
    keys <- x$keys[match(out$series, x$keys$series),
                   setdiff(names(x$keys), "series"), drop = FALSE]
    out <- dplyr::bind_cols(keys, out)
  }
  out
}

#' @rdname cpt_panel
#' @export
glance.ggcpt_panel <- function(x, ...) {
  tibble::tibble(
    n_series = x$n_series,
    n = x$n,
    pooling = x$pooling,
    method = x$method,
    n_common = nrow(x$common),
    n_supported = if (is.null(x$support)) NA_integer_ else
      sum(x$support$supported %in% TRUE),
    n_own = sum(x$series$type == "own"),
    common_penalty = x$common_penalty,
    alpha = x$alpha,
    control = x$control
  )
}

#' @rdname cpt_panel
#' @export
autoplot.ggcpt_panel <- function(object, type = c("raster", "support",
                                                  "series"), ...) {
  type <- cpt_match_arg(type)
  switch(type,
    raster = panel_plot_raster(object),
    support = panel_plot_support(object),
    series = panel_plot_series(object))
}

#' @noRd
panel_control_label <- function(control) {
  switch(control,
    fdr = "false discovery rate (Benjamini-Hochberg)",
    fdr_dependent = "false discovery rate (Benjamini-Yekutieli)",
    fwer = "family-wise error (Holm)",
    none = "each series at its own level")
}

#' @noRd
panel_at <- function(tab) {
  if ("cp_index" %in% names(tab)) tab$cp_index else tab$cp
}

# Internal: which rows of `$common` are more than coincidence. Every pooled
# changepoint is, by its penalty; an aligned event by its p-value.
#' @noRd
panel_beyond_chance <- function(object) {
  cm <- object$common
  if (object$pooling != "none" || is.null(cm$p_value)) {
    return(rep(TRUE, nrow(cm)))
  }
  cm$p_value <= object$alpha
}

# Internal: the vertical rules of the common changepoints, dashed, and of
# the events chance explains, dotted and paler.
#' @noRd
panel_rules <- function(object, colour, linewidth) {
  cm <- object$common
  if (!nrow(cm)) return(NULL)
  cm$.at <- panel_at(cm)
  beyond <- panel_beyond_chance(object)
  rule <- function(d, colour, linetype) {
    if (!nrow(d)) return(NULL)
    ggplot2::geom_vline(data = d, ggplot2::aes(xintercept = .at),
                        colour = colour, linewidth = linewidth,
                        linetype = linetype)
  }
  list(rule(cm[!beyond, , drop = FALSE], "grey55", "dotted"),
       rule(cm[beyond, , drop = FALSE], colour, "dashed"))
}

# Internal: what those rules say, for a subtitle.
#' @noRd
panel_rules_label <- function(object) {
  beyond <- panel_beyond_chance(object)
  parts <- c(if (any(beyond)) "dashed: events of more series than chance explains",
             if (any(!beyond)) "dotted: events it does explain")
  if (length(parts)) paste(parts, collapse = "; ") else
    "no two series changed together"
}

#' @noRd
panel_plot_raster <- function(object) {
  d <- object$data
  d$series <- factor(d$series, levels = rev(levels(d$series)))
  d$fill <- pmax(pmin(d$std, 3), -3)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = index, y = series, fill = fill)) +
    heat_cells(d$index) +
    ggplot2::scale_fill_distiller(palette = "RdBu", limits = c(-3, 3),
                                  name = "Standardised\nvalue") +
    ggplot2::scale_y_discrete(expand = c(0, 0))
  p <- p + panel_rules(object, "black", 0.5)
  st <- object$series
  if (nrow(st)) {
    st$.at <- panel_at(st)
    st$series <- factor(st$series, levels = levels(d$series))
    shared <- st[st$type == "common", , drop = FALSE]
    own <- st[st$type == "own", , drop = FALSE]
    if (nrow(shared) && object$pooling != "none") {
      # A short solid bar on each supporting row, over the dashed rule: the
      # rule reads solid where a series moved with the panel.
      span <- diff(range(as.numeric(d$index)))
      p <- p + ggplot2::geom_tile(
        data = shared, ggplot2::aes(x = .at, y = series),
        width = max(span / 150, 1e-8), height = 0.9, fill = "black",
        inherit.aes = FALSE)
    }
    if (object$pooling == "none") own <- st
    if (nrow(own)) {
      p <- p + ggplot2::geom_point(
        data = own, ggplot2::aes(x = .at, y = series), shape = 24,
        colour = "black", fill = "white", size = 1.8, stroke = 0.6,
        inherit.aes = FALSE)
    }
  }
  sub <- if (object$pooling == "none") {
    paste0("Triangles: each series on its own (", object$method, "); ",
           panel_rules_label(object))
  } else {
    paste0("Dashed: common changepoints, solid where a series supports ",
           "them; triangles: series' own")
  }
  p + ggplot2::labs(x = object$index_label %||% "Index", y = NULL,
                    title = paste0("Changepoints across ", object$n_series,
                                   " series"),
                    subtitle = sub) +
    theme_ggcpt()
}

#' @noRd
panel_plot_support <- function(object) {
  if (is.null(object$support)) {
    cpt_abort("Under pooling = \"none\" no support is tested, so there is ",
              "no support map; autoplot(type = \"raster\") shows each ",
              "series' own changepoints.", class = "capability_absent")
  }
  d <- object$support
  if (!nrow(d)) {
    return(ggplot2::ggplot() +
             ggplot2::labs(title = "No common changepoints, so no support to show") +
             theme_ggcpt())
  }
  lab <- if ("cp_index" %in% names(d)) {
    paste0(d$cp, " (", format(d$cp_index), ")")
  } else {
    as.character(d$cp)
  }
  d$.label <- factor(lab, levels = unique(lab))
  d$series <- factor(d$series, levels = rev(unique(object$data$series)))
  d$fill <- pmax(pmin(d$shift_sd, 3), -3)
  sup <- d[d$supported %in% TRUE, , drop = FALSE]
  ggplot2::ggplot(d, ggplot2::aes(x = .label, y = series, fill = fill)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.4) +
    ggplot2::geom_tile(data = sup, colour = "black", linewidth = 0.9,
                       fill = NA) +
    ggplot2::scale_fill_distiller(palette = "RdBu", limits = c(-3, 3),
                                  name = "Shift (sd)") +
    ggplot2::labs(x = "Common changepoint", y = NULL,
                  title = "Which series support each common changepoint",
                  subtitle = paste0("Outlined: supported, ",
                                    panel_control_label(object$control),
                                    " at ", format(object$alpha))) +
    theme_ggcpt()
}

#' @noRd
panel_plot_series <- function(object) {
  d <- object$data
  p <- ggplot2::ggplot(d, ggplot2::aes(x = index, y = value)) +
    ggplot2::geom_line(colour = "grey40") +
    ggplot2::facet_wrap(~series, scales = "free_y")
  p <- p + panel_rules(object, "grey30", 0.4)
  st <- object$series
  if (nrow(st)) {
    st$.at <- panel_at(st)
    st$series <- factor(st$series, levels = levels(d$series))
    p <- p + ggplot2::geom_vline(data = st, ggplot2::aes(xintercept = .at),
                                 colour = "#0072B2", linewidth = 0.5)
  }
  p + ggplot2::labs(x = object$index_label %||% "Index", y = "Value",
                    title = paste0("Changepoints across ", object$n_series,
                                   " series"),
                    subtitle = if (object$pooling == "none") {
                      paste0("Solid: each series on its own; ",
                             panel_rules_label(object))
                    } else {
                      "Dashed: common; solid: each series' own"
                    }) +
    theme_ggcpt()
}
