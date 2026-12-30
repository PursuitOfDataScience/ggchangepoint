# ---------------------------------------------------------------------------
# Theme B: choosing the number of changepoints.
#
# cpt_penalty() builds a penalty and cpt_crops() draws the path; neither
# *selects*. cpt_select() does, over one candidate ladder shared by every
# criterion, so "BIC says 3, cross-validation says 5" is a comparison of
# criteria and not of two different searches.
# ---------------------------------------------------------------------------

#' Choose the number of changepoints
#'
#' Builds a ladder of candidate segmentations with \eqn{K = 0, 1, \ldots}
#' changepoints and scores each one, returning the chosen \eqn{K}, the
#' criterion curve behind the choice, and the fitted result at that \eqn{K}.
#' Five criteria are available, including the consistent sample-splitting
#' cross-validation of Zou, Wang and Li (2020) and the segment-length mBIC of
#' Zhang and Siegmund (2007).
#'
#' @param x A numeric vector, or a \code{ggcpt} object (its series and method
#'   are used).
#' @param method Detection method used to build the candidate ladder.
#'   Defaults to \code{"pelt"}. Taken from \code{x} when it is a
#'   \code{ggcpt}. Every rung is a segmentation the method itself returns;
#'   see the section on the ladder.
#' @param criterion Which criterion selects \eqn{K}:
#'   \describe{
#'     \item{\code{"bic"}}{BIC over the ladder: the \code{cost} column
#'       (\eqn{-2\log L} up to an additive constant) plus \eqn{\log n} for
#'       each parameter, the \eqn{K} locations included. For a change in
#'       mean that is \eqn{n\log(\mathrm{RSS}/n) + (2K + 1)\log n}:
#'       \eqn{K} locations and \eqn{K + 1} segment means. The section on
#'       the score gives the other change types. Stated because the
#'       \code{value} column is otherwise not reproducible: both the cost
#'       convention and the parameter count vary between authors.}
#'     \item{\code{"mbic"}}{the modified BIC of Zhang and Siegmund (2007),
#'       \eqn{3K\log n + \sum_i \log(l_i/n)} on the \strong{deviance}
#'       (\eqn{-2\log L}) scale, which is the scale the \code{cost} column
#'       is on; the same criterion is \eqn{1.5K\log n + 0.5\sum_i
#'       \log(l_i/n)} on the log-likelihood scale, which is how
#'       \code{\link{cpt_penalty}()} states it. It depends on the segment
#'       lengths \eqn{l_i} and so cannot be expressed by
#'       \code{cpt_penalty()}'s function of \eqn{n} and \eqn{k} alone.
#'       This is the one place in the package where the real
#'       Zhang-Siegmund penalty is computed. It is derived for a change in
#'       mean; where a segment has two parameters the \eqn{3} becomes
#'       \eqn{4}, as in the \pkg{changepoint} package.}
#'     \item{\code{"aic"}}{AIC over the ladder: the same cost and the
#'       same parameter count as \code{"bic"}, with \eqn{2} in place of
#'       \eqn{\log n}. That penalty does not grow with \eqn{n}, so it
#'       over-selects changepoints, often taking every rung offered: on a
#'       300-point series with changes at 100 and 200, \code{"bic"} and
#'       \code{"mbic"} both choose \eqn{K = 2} and \code{"aic"} chooses
#'       the largest \eqn{K} available. Included because people ask for it
#'       and because seeing the curve is instructive; \code{"bic"} or
#'       \code{"mbic"} is the better default.}
#'     \item{\code{"crops_elbow"}}{the knee of the CROPS cost-against-\eqn{K}
#'       curve, made an explicit rule (maximum distance from the chord
#'       joining the endpoints, the standard Kneedle construction) rather
#'       than something eyeballed off a plot. An elbow needs \eqn{K \ge 1},
#'       so this criterion \strong{cannot return} \eqn{K = 0}.}
#'     \item{\code{"cv"}}{order-preserved sample-splitting cross-validation
#'       (COPPS) via \pkg{crossvalidationCP}. This is the criterion with a
#'       consistency guarantee. It chooses \eqn{K} with that package's own
#'       least-squares estimator (a change in the \emph{mean}), not by
#'       re-running \code{method}, which then supplies the segmentation at
#'       that \eqn{K} (the least-squares one where \code{method} returns
#'       none with \eqn{K} changepoints). Note that \code{cpss}, the
#'       authors' own package, was removed from CRAN;
#'       \pkg{crossvalidationCP} is the supportable route.}
#'     \item{\code{"stability"}}{the largest \eqn{K} whose changepoints
#'       are all re-detected, within five positions, in at least 95\% of
#'       within-segment bootstrap replicates; where no \eqn{K} reaches
#'       that, the one whose least stable changepoint does best. That
#'       lowest re-detection rate is the \code{value} column. A robustness
#'       criterion, not a model-selection one; use it to cross-check the
#'       others. It \strong{cannot return} \eqn{K = 0}.}
#'   }
#'   \code{"bic"}, \code{"mbic"} and \code{"cv"} can return \eqn{K = 0};
#'   \code{"aic"} in principle can and in practice (measured at
#'   \eqn{n = 400}) picked \code{k_max} or next to it at every true
#'   \eqn{K}. \code{cpt_select()} warns (class
#'   \code{ggchangepoint_selection_unadjusted}) when \code{"aic"} lands at
#'   the top of the ladder, and when \code{"crops_elbow"} or
#'   \code{"stability"} returns its smallest candidate.
#' @param k_max Largest number of changepoints considered. Defaults to
#'   \code{20}, capped at \code{floor(n / 4)}.
#' @param folds Folds for \code{criterion = "cv"}. Defaults to \code{5};
#'   \code{2} gives the original COPPS split.
#' @param B Bootstrap replicates for \code{criterion = "stability"}.
#'   Defaults to \code{100}.
#' @param change_in Passed to the detector, and inherited from \code{x}
#'   when \code{x} is a \code{ggcpt} (an explicit value still wins).
#'   Defaults to \code{"mean"}.
#' @param index Optional time index (a vector of dates, or a \code{ts},
#'   \code{xts}, \code{zoo} or \code{tsibble} passed as \code{x}), carried
#'   onto the chosen fit so \code{tidy()} and \code{autoplot()} report the
#'   changepoint on your scale rather than as a position. Inherited from
#'   \code{x} when \code{x} is an indexed \code{ggcpt}.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param ... Additional arguments for \code{\link{cpt_detect}()}:
#'   \code{family}, \code{min_segment} and the engine's own. A fit passed
#'   as \code{x} brings the ones it was made with. \code{penalty} is what
#'   the ladder varies, so a value given here is used only where
#'   \code{criterion = "stability"} runs the detector again.
#'
#' @section The ladder:
#' A rung is a segmentation the method returns, so what a ladder holds
#' depends on the method:
#' \itemize{
#'   \item \code{"segneigh"}: the optimal segmentation with exactly
#'     \eqn{K} changepoints, for every \eqn{K}.
#'   \item \code{"binseg"} and \code{"binsegrcpp"}: the nested path of
#'     binary segmentation, one split at a time.
#'   \item The methods with a penalty (\code{"pelt"}, \code{"fpop"},
#'     \code{"np"}, \code{"cpop"}, ...): every segmentation with up to
#'     \code{k_max} changepoints that is returned as the penalty moves over
#'     its range, found by interval subdivision as CROPS does (Haynes,
#'     Eckley and Fearnhead 2017). Some values of \eqn{K} are optimal under
#'     no penalty and are absent. The fit chosen from such a ladder records
#'     the penalty that gives it, so tools that run it again find the same
#'     changepoints.
#'   \item \code{"amoc"}: no change, or its one change.
#'   \item Methods that tune themselves in another way return one
#'     segmentation; the function warns that there is nothing to choose.
#' }
#'
#' @section The score:
#' The criteria score a candidate with the model it was found under. With
#' \eqn{l_i} the length of segment \eqn{i}, the \code{cost} column is
#' \itemize{
#'   \item change in mean: \eqn{n\log(\mathrm{RSS}/n)}, \eqn{2K + 1}
#'     parameters;
#'   \item change in variance: \eqn{\sum_i l_i\log s_i^2} about the mean of
#'     the series, \eqn{2K + 1} parameters;
#'   \item change in mean and variance: the same about each segment's own
#'     mean, \eqn{3K + 2} parameters;
#'   \item change in slope: \eqn{n\log(\mathrm{RSS}/n)} of the best
#'     continuous broken line, \eqn{2K + 2} parameters;
#'   \item \code{family = "poisson"} and the others: minus twice that
#'     family's log-likelihood, \eqn{2K + 1} parameters.
#' }
#' For any other change type (a change in distribution, say) the score is
#' the one for a change in mean and the function warns;
#' \code{criterion = "stability"} scores by re-detection and carries no
#' such assumption. \code{"cv"} always looks for changes in the mean.
#'
#' @return A \code{ggcpt_selection} object: a list with
#'   \code{criterion_table} (one row per candidate \eqn{K}: \code{k},
#'   \code{value}, \code{cost}, \code{chosen}, and a \code{cpts}
#'   list-column), \code{k} (the chosen number), \code{fit} (the
#'   \code{ggcpt} at that \eqn{K}), \code{criterion} and \code{data}.
#'   Methods: \code{print()}, \code{tidy()} and \code{autoplot()} with
#'   \code{plot_type = "criterion"}, \code{"segmentation"} or
#'   \code{"ladder"}.
#' @references
#' \insertRef{zou2020copps}{ggchangepoint}
#'
#' \insertRef{zhang2007mbic}{ggchangepoint}
#'
#' \insertRef{haynes2017crops}{ggchangepoint}
#' @seealso \code{\link{cpt_crops}()}, \code{\link{cpt_penalty}()},
#'   \code{\link{cpt_sensitivity}()}.
#' @export
#' @examples
#' set.seed(2026)
#' x <- c(rnorm(80), rnorm(80, 4), rnorm(80, 1))
#' sel <- cpt_select(x, criterion = "bic", k_max = 6)
#' sel
#' ggplot2::autoplot(sel)
#' ggplot2::autoplot(sel, plot_type = "ladder")
cpt_select <- function(x, method = "pelt",
                       criterion = c("bic", "mbic", "aic", "crops_elbow",
                                     "cv", "stability"),
                       k_max = 20, folds = 5, B = 100, change_in = "mean",
                       index = NULL, seed = NULL, ...) {
  criterion <- cpt_match_arg(criterion)
  dots <- list(...)
  if (is_ggcpt(x)) {
    method <- x$method
    # The request the fit was made with: its change type (left at this
    # function's own default of "mean" before 0.6.0), family, minimum
    # segment and engine arguments. rerun_dots() also refuses a multivariate
    # result and a change type cpt_detect() cannot be asked for.
    dots <- rerun_dots(
      x, c(if (!missing(change_in)) list(change_in = change_in), dots),
      "cpt_select()")
    change_in <- dots$change_in
    dots[c("change_in", "na_action")] <- NULL
    method <- check_detect_request(method, change_in)
    series <- x$data$value
    # A selection made from an indexed fit has to stay on the user's scale:
    # dropping the index here would hand back a result plotted in positions
    # when the input was plotted in dates.
    if (is.null(index)) index <- x$index
    index_label <- x$index_label %||% "Index"
  } else {
    # Up front, because every rung of the ladder calls cpt_detect() inside
    # tryCatch(): a typo'd method or an unsupported change type used to
    # come back as a K = 0 "selection" labelled with the typo, and
    # `method = "fpop", change_in = "var"` silently built a changepoint
    # variance ladder under the fpop label.
    method <- check_detect_request(method, change_in)
    # `na_action = "omit"` is what is done with the gaps below. It was
    # refused here, with the advice to pass `na_action = "omit"`.
    validate_for_detect(x, dots, c("error", "omit"))
    dots$na_action <- NULL
    parts <- as_cpt_series(x, index = index)
    series <- as_uni_vector(parts$values, method)
    index <- parts$index
    index_label <- parts$index_label %||% "Index"
  }
  # A candidate is one segmentation out of a family of them, and these three
  # act on the answer to a single request, so they have no meaning for a
  # ladder. Say so rather than comparing segmentations the fit would not
  # have allowed in silence.
  held <- intersect(names(dots), c("fixed", "within", "min_effect"))
  if (length(held)) {
    cpt_warn("`cpt_select()` compares unconstrained segmentations, so ",
             paste0("`", held, "`", collapse = ", "), " ",
             if (length(held) == 1L) "is" else "are", " not applied to ",
             "the candidates.", class = "constraint",
             data = list(constraints = held))
    dots[held] <- NULL
  }
  # Refused here as well, for the same reason as a mistyped method.
  family <- NULL
  if (!is.null(dots$family) && is.null(registry_get(method)) &&
      dots$family %in% family_levels()) {
    family <- resolve_family(method, change_in, dots$family)$family
    check_family_data(series, family, method)
    if (criterion == "stability") {
      refuse_resampling_family(list(family = family, change_in = change_in),
                               "cpt_select(criterion = \"stability\")")
    }
  }
  if (!is.null(index) && length(index) != length(series)) {
    cpt_abort("`index` must have one entry per observation: ", length(index),
              " supplied for a series of ", length(series), ".",
              class = "bad_argument")
  }
  # A fit with gaps (`na_action = "omit"`): the ladder and every criterion
  # see the observed values, and the answer is put back in the original
  # positions at the end. The raw series used to reach them, and the
  # selection stopped in base R with "missing value where TRUE/FALSE
  # needed".
  full_series <- series
  na_keep <- if (anyNA(series)) !is.na(series) else NULL
  if (!is.null(na_keep)) series <- series[na_keep]
  n <- length(series)
  validate_scalar(k_max, "k_max", min = 0)
  validate_scalar(folds, "folds", min = 2)
  validate_scalar(B, "B", min = 1)
  k_max <- min(as.integer(k_max), max(1L, floor(n / 4)))
  local_seed(seed)

  # The score belongs to the model the candidates were found under. Every
  # ladder used to be scored as a change in the mean: a real variance change
  # at n = 200 chose K = 0 under "bic", and a slope change K = 19, the mean
  # cost's staircase of steps along the line.
  score <- segmentation_score(change_in, family, dots)
  if (criterion != "stability" &&
      (is.null(score) || (criterion == "cv" &&
                          (change_in != "mean" || !is.null(family))))) {
    cpt_warn("`criterion = \"", criterion, "\"` scores every candidate as a ",
             "change in the mean", if (!is.null(family)) " of Gaussian data",
             ", but this ladder's `change_in` is \"", change_in, "\"",
             if (!is.null(family)) paste0(" with `family = \"", family, "\"`"),
             ", so the chosen K answers a different question ",
             "from the one the candidates were found for. ",
             if (is.null(score)) {
               paste0("`criterion = \"stability\"` scores by re-detection ",
                      "with the same change type.")
             } else {
               "`\"bic\"` and `\"mbic\"` score the change that was looked for."
             }, class = "assumption",
             data = list(criterion = criterion, change_in = change_in))
  }
  score <- score %||% segmentation_score("mean")
  # The ladder and the re-detection criteria re-fit many times; each
  # advisory once.
  seen <- new.env(parent = emptyenv())
  ladder <- once_per_kind(candidate_ladder(series, method, change_in, k_max,
                                           dots, score, family), seen)
  costs <- vapply(ladder$cpts, function(cp) score$cost(series, cp),
                  numeric(1))
  ks <- ladder$k
  # A method that is not tuned by a penalty (most of the search-based ones
  # tune themselves by an internal criterion) has one segmentation to
  # offer, so there is no ladder to score. Say so rather than reporting a
  # "chosen" K off a one- or two-point curve.
  if (length(ks) < 3 && method != "amoc" && k_max > 1L) {
    cpt_warn("`", method, "` produced only ", length(ks),
             " distinct segmentation(s) over the candidate range, so there ",
             "is little for `criterion = \"", criterion, "\"` to choose ",
             "between. Methods with an explicit penalty ", "(pelt, binseg, ",
             "segneigh, fpop) give a full ladder; the ", "search-based ",
             "methods tune themselves and largely ignore ", "`penalty`.",
             class = "collapsed_ladder")
  }

  n_par <- score$parameters(ks)
  value <- switch(criterion,
    bic = costs + n_par * log(n),
    aic = costs + 2 * n_par,
    mbic = costs + vapply(seq_along(ks), function(i) {
      zhang_siegmund_penalty(ladder$cpts[[i]], n, score$per_segment)
    }, numeric(1)),
    crops_elbow = costs,
    cv = rep(NA_real_, length(ks)),
    stability = rep(NA_real_, length(ks))
  )

  chosen_k <- once_per_kind(switch(criterion,
    bic = ks[which.min(value)],
    aic = ks[which.min(value)],
    mbic = ks[which.min(value)],
    crops_elbow = ks[knee_point(ks, costs)],
    cv = select_by_cv(series, k_max, folds),
    stability = {
      value <- do.call(stability_curve,
                       c(list(series, ladder, method, B,
                              change_in = change_in), dots))
      ks[stable_rung(value)]
    }
  ), seen)
  # `cv` and `stability` are the two criteria whose answer comes from a
  # separate search rather than from `value`, and each can come back with
  # nothing usable: stability_curve() is NA at every rung with no
  # changepoints, so an all-NA curve makes which.max() return integer(0),
  # and `if (integer(0) %in% ks)` then failed with base R's "argument is of
  # length zero"; VfoldCV() returning nothing usable gives NA, which sent
  # `0:NA` into candidate_ladder(). Neither message names the criterion or
  # the series.
  if (length(chosen_k) != 1L || is.na(chosen_k)) {
    cpt_abort("`criterion = \"", criterion, "\"` could not score the ",
               "candidate ", "segmentations for `", method, "`: it scores by ",
               "re-detection, and ", "every rung on the ladder (K = ",
              paste(ks, collapse = ", "), ") came back undefined. Use ",
               "`criterion = \"bic\"`, `\"aic\"` or ", "`\"mbic\"`, which are ",
               "closed-form, or a method with an explicit ", "penalty (pelt, ",
               "binseg, segneigh, amoc, fpop).", class = "engine_error")
  }
  if (!chosen_k %in% ks) {
    # Cross-validation searches its own segmentations, so its answer can
    # exceed `k_max` or be a K the method's penalty never returns. The
    # least-squares segmentation with that K is the one it scored.
    cps <- exact_segmentation(series, chosen_k)
    ladder <- list(k = c(ks, chosen_k), cpts = c(ladder$cpts, cps[chosen_k]),
                   penalty = c(ladder$penalty, NA_real_))
    ks <- ladder$k
    costs <- c(costs, score$cost(series, ladder$cpts[[length(ks)]]))
    value <- c(value, NA_real_)
  }

  # Two ways the answer can be forced rather than chosen, each said once.
  # AIC's penalty does not grow with n, so it is not consistent for the
  # number of changepoints: measured at n = 400, it picked k_max or next to
  # it at every true K from 0 to 5. And an elbow or a re-detection ladder is
  # defined only for K >= 1, so crops_elbow and stability cannot answer "no
  # changepoints"; returning their smallest candidate is the only sign the
  # answer was the floor of the question rather than the data's.
  if (criterion == "aic" && chosen_k >= max(ks) - 1L && max(ks) > 1L) {
    cpt_warn("`criterion = \"aic\"` chose K = ", chosen_k, " of at most ",
             max(ks), ". AIC's penalty does not grow with the series, so it ",
             "is not consistent for the number of changepoints and tends to ",
             "`k_max` whatever the data; `\"bic\"` or `\"mbic\"` recovered ",
             "the true K in 90% of measured cases.", class = "selection",
             data = list(criterion = criterion, k = chosen_k))
  }
  if (criterion %in% c("crops_elbow", "stability") &&
      chosen_k == min(ks[ks >= 1L])) {
    cpt_warn("`criterion = \"", criterion, "\"` chose K = ", chosen_k,
             ", its smallest candidate, and it cannot choose K = 0 at all: ",
             "the answer may be the edge of what it can say rather than ",
             "what the data say. `\"bic\"`, `\"mbic\"` and `\"cv\"` can ",
             "return no changepoints; cpt_test_null() tests for any.",
             class = "selection",
             data = list(criterion = criterion, k = chosen_k))
  }

  chosen_i <- match(chosen_k, ks)
  tab <- tibble::tibble(
    k = ks,
    value = value,
    cost = costs,
    chosen = seq_along(ks) == chosen_i,
    cpts = ladder$cpts,
    penalty = ladder$penalty
  )

  fit <- as_ggcpt(ladder$cpts[[chosen_i]], series, method = method,
                  change_in = change_in,
                  fitted = if (is.null(family)) {
                    score$fitted(series, ladder$cpts[[chosen_i]])
                  },
                  penalty = list(type = paste0("selected by ", criterion),
                                 value = ladder$penalty[chosen_i]))
  fit$family <- family
  # What the ladder was built with, so a tool that re-runs the chosen fit
  # runs the same detector.
  own <- dots[setdiff(names(dots), c(
    "penalty", "min_segment", "Q", "keep_fit",
    if (!is.null(family)) "family"))]
  if (is.null(family) && is.null(registry_get(method))) {
    own <- utils::modifyList(request_args(method, change_in), own)
  }
  fit$engine_args <- record_engine_args(own, n)
  if (!is.null(dots$min_segment)) {
    fit$constraints$min_segment <- dots$min_segment
  }
  # What made it, rather than the as_ggcpt() line above.
  fit$call <- record_call(match.call(), "cpt_select")
  if (!is.null(na_keep)) {
    pos <- which(na_keep)
    fit <- restore_missing(fit, list(keep = na_keep, pos = pos,
                                     n = length(na_keep), full = full_series))
    tab$cpts <- lapply(tab$cpts, function(cp) {
      if (length(cp) && !anyNA(cp)) pos[cp] else cp
    })
  }
  fit <- attach_index(fit, index, index_label)

  structure(
    list(criterion_table = tab, k = chosen_k, fit = fit,
         criterion = criterion, method = method, data = full_series,
         index = index, index_label = index_label),
    class = "ggcpt_selection"
  )
}

# Internal: candidate segmentations with at most `k_max` changepoints, each
# one a segmentation `method` returns. Every ladder used to be binary
# segmentation's, whatever the method: for `segneigh`, which is exact, the
# rung was worse than the method's own optimum at some K up to 6 in 51 of 60
# series. `penalty` is the penalty that gives a rung, where there is one.
#' @noRd
candidate_ladder <- function(series, method, change_in, k_max, dots, score,
                             family = NULL) {
  n <- length(series)
  dots[c("penalty", "Q", "n_segments", "keep_fit")] <- NULL
  detect <- function(...) {
    # The low end of a sweep over-segments on purpose, so the
    # implausible-count warning each such rung raises is about the ladder,
    # not the data: a cpop slope ladder printed twelve of them.
    withCallingHandlers(
      do.call(cpt_detect, c(list(series, method = method,
                                 change_in = change_in, ...), dots)),
      ggchangepoint_implausible_count = function(w) {
        invokeRestart("muffleWarning")
      })
  }
  locations <- function(...) {
    tryCatch(detect(...)$changepoints$cp, error = function(e) NULL)
  }
  registered <- !is.null(registry_get(method))
  out <- if (method %in% c("binseg", "segneigh") && !registered) {
    # Both return the whole ladder from one run.
    q <- if (method == "binseg") {
      max(1L, min(k_max, floor(n / 2) - 1L))
    } else {
      max(3L, k_max + 1L)
    }
    fit <- detect(penalty = "None", Q = q, keep_fit = TRUE)$fit
    full <- changepoint::cpts.full(fit)
    full <- if (is.null(dim(full))) matrix(full, nrow = 1L) else full
    cpts <- lapply(seq_len(nrow(full)), function(i) {
      v <- as.integer(full[i, ])
      sort(v[!is.na(v) & v >= 1L & v < n])
    })
    list(cpts = cpts)
  } else if (method == "amoc" && !registered) {
    list(cpts = list(locations(penalty = "None")))
  } else if (method == "binsegrcpp" && !registered) {
    list(cpts = lapply(seq_len(k_max), function(k) {
      locations(n_segments = k + 1L)
    }))
  } else if (method %in% penalty_methods() || registered) {
    # In the engine's own units, a rung's cost is what subdivision needs.
    # pelt and fpop minimise the residual sum of squares for a change in
    # mean, and minus twice the log-likelihood otherwise.
    own_cost <- if (method %in% c("pelt", "fpop")) {
      if (identical(change_in, "mean") && is.null(family)) {
        function(cp) mean_rss(series, cp)
      } else {
        function(cp) score$cost(series, cp)
      }
    }
    scale <- if (method %in% c("pelt", "fpop", "gfpop") && is.null(family) &&
                 identical(change_in, "mean")) {
      s <- stats::mad(diff(series)) / sqrt(2)
      if (is.finite(s) && s > 0) s^2 else max(stats::var(series), 1e-12)
    } else {
      1
    }
    penalty_ladder(function(p) locations(penalty = p), k_max,
                   start = 2 * log(n) * scale, cost = own_cost)
  } else {
    list(cpts = list(tryCatch(detect()$changepoints$cp,
                              error = function(e) NULL)))
  }
  cpts <- c(list(integer(0)), out$cpts)
  pens <- c(NA_real_, out$penalty %||% rep(NA_real_, length(out$cpts)))
  k <- lengths(cpts)
  # A penalised ladder brings its own K = 0 rung, with its penalty.
  pens[1] <- pens[-1][match(0L, k[-1])]
  keep <- !vapply(cpts, is.null, logical(1)) & !duplicated(k) & k <= k_max
  o <- order(k[keep])
  list(k = k[keep][o], cpts = cpts[keep][o], penalty = pens[keep][o])
}

# Internal: every segmentation with at most `k_max` changepoints that a
# penalised method returns as its penalty moves over its range. `run(p)`
# gives the changepoints at penalty `p`, NULL when the engine failed.
#
# With the engine's cost known this is CROPS (Haynes, Eckley and Fearnhead
# 2017): two segmentations are equally good at the penalty where their
# penalised costs cross, and if neither gives way to a third there, there is
# none in between. Without it, an interval is halved on the log scale until
# it is narrower than 2%.
#' @noRd
penalty_ladder <- function(run, k_max, start, cost = NULL,
                           max_runs = if (is.null(cost)) 60L else 150L) {
  pens <- numeric(0)
  segs <- list()
  runs <- 0L
  at <- function(p) {
    j <- match(p, pens)
    if (!is.na(j)) return(j)
    runs <<- runs + 1L
    cp <- run(p)
    if (is.null(cp)) return(NA_integer_)
    pens <<- c(pens, p)
    segs[[length(pens)]] <<- as.integer(cp)
    length(pens)
  }
  size <- function(j) length(segs[[j]])

  first <- at(start)
  # Up to a penalty under which nothing is found...
  hi <- first
  p <- start
  while (!is.na(hi) && size(hi) > 0L && runs < 30L) {
    p <- p * 8
    hi <- at(p)
  }
  # ...and down to one under which too much is, or the engine stops.
  lo <- first
  p <- start
  while (!is.na(lo) && size(lo) < k_max && runs < 45L) {
    p <- p / 4
    lo <- at(p)
  }

  split <- function(a, b) {
    ka <- size(a)
    kb <- size(b)
    if (ka - kb <= 1L || kb >= k_max || runs >= max_runs) return(invisible())
    if (is.null(cost)) {
      if (log(pens[b] / pens[a]) < 0.02) return(invisible())
      p <- sqrt(pens[a] * pens[b])
    } else {
      p <- (cost(segs[[b]]) - cost(segs[[a]])) / (ka - kb)
      if (!is.finite(p) || p <= pens[a] || p >= pens[b]) return(invisible())
    }
    m <- at(p)
    if (is.na(m) || (!is.null(cost) && size(m) %in% c(ka, kb))) {
      return(invisible())
    }
    # The large penalties first: the small models are the ones a criterion
    # chooses between.
    split(m, b)
    split(a, m)
  }
  o <- order(pens)
  for (i in rev(seq_along(o)[-1])) split(o[i - 1L], o[i])

  if (!length(pens)) return(list(cpts = list(), penalty = numeric(0)))
  k <- lengths(segs)
  ks <- sort(unique(k[k <= k_max]))
  # The middle of the penalties that gave a rung, away from both edges.
  list(cpts = lapply(ks, function(v) segs[[match(v, k)]]),
       penalty = vapply(ks, function(v) exp(mean(range(log(pens[k == v])))),
                        numeric(1)))
}

# Internal: the boundaries of a segmentation, 0 and n included.
#' @noRd
segment_bounds <- function(cp, n) {
  cp <- sort(unique(as.integer(cp)))
  c(0L, cp[cp >= 1L & cp < n], as.integer(n))
}

# Internal: the residual sum of squares about the segment means.
#' @noRd
mean_rss <- function(y, cp) {
  b <- segment_bounds(cp, length(y))
  sum(vapply(seq_len(length(b) - 1L), function(i) {
    seg <- y[seq.int(b[i] + 1L, b[i + 1L])]
    sum((seg - mean(seg))^2)
  }, numeric(1)))
}

# Internal: -2 log-likelihood of a Gaussian change-in-mean model with a
# common unknown variance, up to a constant.
#' @noRd
gaussian_cost <- function(y, cp) {
  n <- length(y)
  rss <- mean_rss(y, cp)
  if (rss <= 0) rss <- .Machine$double.eps
  n * log(rss / n)
}

# Internal: how a candidate is scored: `cost(y, cp)`, minus twice the
# maximised log-likelihood up to a constant, under the segment model of a
# change type or family; `parameters(k)`, the number a model with `k`
# changepoints estimates, the locations included; `per_segment`, the number
# each further segment adds; and `fitted(y, cp)`, the signal where it is not
# the segment means. NULL for a change type with no such model here.
#' @noRd
segmentation_score <- function(change_in, family = NULL, dots = list()) {
  spec <- function(cost, per_segment = 1L, base = per_segment,
                   fitted = function(y, cp) NULL) {
    list(cost = cost, per_segment = per_segment, fitted = fitted,
         parameters = function(k) k + per_segment * k + base)
  }
  # Sums over segments, and a floor for a spread of exactly zero, which a
  # short run of equal values has and whose logarithm is -Inf.
  by_segment <- function(y, cp, f) {
    b <- segment_bounds(cp, length(y))
    vapply(seq_len(length(b) - 1L), function(i) {
      f(y[seq.int(b[i] + 1L, b[i + 1L])])
    }, numeric(1))
  }
  log_floor <- function(v, whole) {
    log(pmax(v, max(1e-10 * whole, .Machine$double.eps)))
  }
  ylogy <- function(s, m) ifelse(s > 0, s * log(m), 0)
  if (!is.null(family) && !identical(family, "gaussian")) {
    len <- function(y, cp) diff(segment_bounds(cp, length(y)))
    return(switch(family,
      poisson = spec(function(y, cp) {
        s <- by_segment(y, cp, sum)
        2 * (sum(y) - sum(ylogy(s, s / len(y, cp))))
      }),
      binomial = spec(function(y, cp) {
        s <- by_segment(y, cp, sum)
        l <- len(y, cp)
        -2 * sum(ylogy(s, s / l) + ylogy(l - s, 1 - s / l))
      }),
      exponential = spec(function(y, cp) {
        2 * sum(len(y, cp) * log(by_segment(y, cp, mean)))
      }),
      gamma = spec(function(y, cp) {
        2 * (dots$shape %||% 1) *
          sum(len(y, cp) * log(by_segment(y, cp, mean)))
      }),
      l1 = spec(function(y, cp) {
        n <- length(y)
        dev <- sum(by_segment(y, cp, function(s) sum(abs(s - stats::median(s)))))
        2 * n * log_floor(dev / n, mean(abs(y - stats::median(y))))
      }),
      laplace = spec(function(y, cp) {
        b <- by_segment(y, cp, function(s) mean(abs(s - stats::median(s))))
        2 * sum(len(y, cp) * log_floor(b, mean(abs(y - stats::median(y)))))
      }, per_segment = 2L)))
  }
  sq <- function(y) mean((y - mean(y))^2)
  switch(change_in,
    mean = spec(gaussian_cost),
    var = spec(function(y, cp) {
      y <- y - mean(y)
      l <- diff(segment_bounds(cp, length(y)))
      sum(l * log_floor(by_segment(y, cp, function(s) mean(s^2)), mean(y^2)))
    }),
    meanvar = spec(function(y, cp) {
      l <- diff(segment_bounds(cp, length(y)))
      sum(l * log_floor(by_segment(y, cp, sq), sq(y)))
    }, per_segment = 2L),
    slope = {
      # A line per segment where the engine was asked for one that may jump.
      line <- if (identical(dots$contrast, "pcwsLinMean")) {
        function(y, cp) {
          b <- segment_bounds(cp, length(y))
          segment_lines(y, b[-length(b)] + 1L, b[-1],
                        rep_segment_means(y, cp))
        }
      } else {
        broken_line
      }
      jumps <- identical(dots$contrast, "pcwsLinMean")
      spec(function(y, cp) {
        n <- length(y)
        rss <- sum((y - line(y, cp))^2)
        n * log(max(rss, .Machine$double.eps) / n)
      }, per_segment = if (jumps) 2L else 1L, base = 2L, fitted = line)
    },
    NULL)
}

# Internal: the least-squares continuous line that bends at each of `cp`.
#' @noRd
broken_line <- function(y, cp) {
  at <- seq_along(y)
  X <- cbind(1, at, vapply(as.numeric(cp), function(k) pmax(at - k, 0),
                           numeric(length(y))))
  as.numeric(y - stats::lm.fit(X, y)$residuals)
}

# Internal: the least-squares segmentations with exactly 1, ..., `k_max`
# changepoints, by dynamic programming over all of them (Auger and Lawrence
# 1989). Quadratic in the length of the series.
#' @noRd
exact_segmentation <- function(y, k_max) {
  n <- length(y)
  k_max <- min(as.integer(k_max), n - 1L)
  if (k_max < 1L) return(list())
  y <- y - mean(y)
  s <- c(0, cumsum(y))
  s2 <- c(0, cumsum(y^2))
  # best[t]: the smallest cost of y[1..t] with the current number of
  # changepoints; last[k, t]: where its last changepoint is.
  best <- s2[-1] - s[-1]^2 / seq_len(n)
  last <- matrix(0L, k_max, n)
  for (k in seq_len(k_max)) {
    nxt <- rep(Inf, n)
    for (t in seq.int(k + 1L, n)) {
      from <- seq.int(k, t - 1L)
      v <- best[from] + (s2[t + 1L] - s2[from + 1L]) -
        (s[t + 1L] - s[from + 1L])^2 / (t - from)
      j <- which.min(v)
      nxt[t] <- v[j]
      last[k, t] <- from[j]
    }
    best <- nxt
  }
  lapply(seq_len(k_max), function(k) {
    cp <- integer(k)
    t <- n
    for (j in rev(seq_len(k))) {
      t <- last[j, t]
      cp[j] <- t
    }
    cp
  })
}

# Internal: Zhang & Siegmund's (2007) modified BIC penalty, on the DEVIANCE
# (-2 log L) scale to match gaussian_cost(). ?cpt_penalty states the same
# criterion on the log-likelihood scale, i.e. half of this -- both pages now
# name their scale, because a reader comparing them without that would
# conclude one of the two was a factor-of-two bug. Unlike the `"MBIC"` of
# cpt_penalty(), this one reads the segment lengths, which is exactly what
# makes it unavailable as a function of n and k.
#' @noRd
zhang_siegmund_penalty <- function(cp, n, per_segment = 1L) {
  lens <- diff(segment_bounds(cp, n))
  k <- length(lens) - 1L
  if (k == 0) return(0)
  (2 + per_segment) * k * log(n) + sum(log(lens / n))
}

# Internal: the knee of a decreasing cost curve -- the point furthest from
# the chord joining the two endpoints (Satopaa et al.'s Kneedle rule). Both
# axes are scaled to [0, 1] first, so the answer does not depend on the units
# of the cost.
#' @noRd
knee_point <- function(k, cost) {
  if (length(k) < 3) return(length(k))
  kx <- (k - min(k)) / max(diff(range(k)), 1)
  cy <- (cost - min(cost)) / max(diff(range(cost)), .Machine$double.eps)
  x1 <- kx[1]; y1 <- cy[1]
  x2 <- kx[length(kx)]; y2 <- cy[length(cy)]
  denom <- sqrt((y2 - y1)^2 + (x2 - x1)^2)
  if (denom == 0) return(1L)
  d <- abs((y2 - y1) * kx - (x2 - x1) * cy + x2 * y1 - y2 * x1) / denom
  which.max(d)
}

# Internal: COPPS / V-fold cross-validation for the number of changepoints.
#' @noRd
select_by_cv <- function(series, k_max, folds) {
  need_pkg("crossvalidationCP")
  out <- tryCatch(
    crossvalidationCP::VfoldCV(series, V = as.integer(folds),
                               Kmax = as.integer(max(1L, k_max)),
                               output = "param"),
    error = function(e) NULL
  )
  if (is.null(out)) {
    cpt_abort("crossvalidationCP could not select a number of changepoints ",
               "for ", "this series. Try a different `criterion`, or a larger ",
               "`k_max`.", class = "engine_error")
  }
  as.integer(out)[1]
}

# Internal: the rung a re-detection curve chooses. Ties used to go to the
# smallest K, and every rung up to the true K is a tie when the changes are
# clear: two clear changes gave K = 1 and five gave K = 4.
#' @noRd
stable_rung <- function(value, enough = 0.95) {
  ok <- which(value >= enough)
  if (!length(ok)) ok <- which(value == suppressWarnings(max(value, na.rm = TRUE)))
  if (length(ok)) max(ok) else integer(0)
}

# Internal: for each candidate segmentation, how often its least stable
# changepoint is re-detected under within-segment residual resampling.
#
# `change_in` is passed on explicitly. It used to be left to cpt_detect()'s
# default of "mean", so on a `change_in = "var"` ladder the re-detection
# looked for mean changes -- while @param change_in recommended this
# criterion precisely because it re-detects with the same change type. A
# re-run that ERRORS is counted apart from one that finds nothing, and if
# every one errors the criterion stops with the engine's message instead of
# reporting a curve of zeros.
#' @noRd
stability_curve <- function(series, ladder, method, B, change_in = "mean",
                            ...) {
  n <- length(series)
  n_tried <- 0L
  n_failed <- 0L
  first_error <- NULL
  curve <- vapply(seq_along(ladder$k), function(i) {
    cp <- ladder$cpts[[i]]
    if (length(cp) == 0) return(NA_real_)
    fitted_step <- rep_segment_means(series, cp)
    # A slope ladder resamples around a line per segment, as the
    # bootstrap does (see resampling_signal()).
    if (identical(change_in, "slope")) {
      b <- c(0L, cp, n)
      fitted_step <- segment_lines(series, b[-length(b)] + 1L, b[-1],
                                   fitted_step)
    }
    # Counts and the like as observed; see resampling_parts().
    if (holds_family_values(list(...)$family)) fitted_step <- rep(0, n)
    resid <- series - fitted_step
    seg_id <- rep(seq_len(length(cp) + 1L), diff(c(0L, cp, n)))
    hits <- numeric(length(cp))
    for (b in seq_len(B)) {
      resampled <- resid
      for (s in unique(seg_id)) {
        # Observed positions only: a gap stays where it is, rather than
        # being resampled into the replicate as a missing residual.
        idx <- which(seg_id == s & !is.na(resid))
        # `sample.int()` on the index, not `sample()` on the values: R's
      # classic pitfall is that `sample(x, n)` means `sample.int(x, n)` when
      # `x` is a single number >= 1, so a one-observation segment resamples
      # `1:round(resid)` instead of the residual itself. It is currently
      # safe only by accident -- a length-1 segment's residual against its
      # own mean is exactly 0, and `0 >= 1` is FALSE -- which couples this
      # bootstrap to `param_estimate` staying the exact segment mean.
      resampled[idx] <- resid[idx][sample.int(length(idx), length(idx),
                                              replace = TRUE)]
      }
      n_tried <<- n_tried + 1L
      rep_cp <- tryCatch(
        cpt_detect(fitted_step + resampled, method = method,
                   change_in = change_in, ...)$changepoints$cp,
        error = function(e) {
          n_failed <<- n_failed + 1L
          if (is.null(first_error)) first_error <<- conditionMessage(e)
          integer(0)
        }
      )
      if (length(rep_cp) == 0) next
      # One re-detection answers for one changepoint. A rung one past the
      # truth often splits a real change in two, a few positions apart, and
      # the one re-detection counted for both: K was one too large in 15% of
      # series with clear changes.
      found <- match_locations(rep_cp, cp, 5)$truth
      hits[found] <- hits[found] + 1
    }
    min(hits / B)
  }, numeric(1))
  if (n_tried > 0L && n_failed == n_tried) {
    cpt_abort("`criterion = \"stability\"` could not re-run `", method,
              "` on any bootstrap replicate. The first error was: ",
              first_error, class = "engine_error")
  }
  curve
}

#' @noRd
rep_segment_means <- function(y, cp) {
  n <- length(y)
  bounds <- c(0L, sort(cp), n)
  out <- numeric(n)
  for (i in seq_len(length(bounds) - 1)) {
    idx <- seq.int(bounds[i] + 1L, bounds[i + 1L])
    out[idx] <- mean(y[idx])
  }
  out
}

#' @rdname cpt_select
#' @param object A \code{ggcpt_selection} object (for \code{autoplot()}).
#' @export
print.ggcpt_selection <- function(x, ...) {
  cat("ggcpt_selection (criterion: ", x$criterion, ", method: ", x$method,
      ")\n", sep = "")
  # A penalised method cannot return every number of changes, so its ladder
  # has gaps, and "0 to 8" claimed rungs that were never scored.
  ks <- sort(unique(x$criterion_table$k))
  cat("  Candidates scored: K = ", if (all(diff(ks) == 1)) {
    paste(unique(range(ks)), collapse = " to ")
  } else {
    paste(ks, collapse = ", ")
  }, "\n", sep = "")
  cat("  Chosen K:          ", x$k, "\n", sep = "")
  cat("  Locations:         ",
      if (x$k == 0) "none" else paste(x$fit$changepoints$cp, collapse = ", "),
      "\n", sep = "")
  if (x$criterion == "crops_elbow") {
    cat("\nNote: the elbow is the point of maximum distance from the chord\n",
        "      joining the endpoints of the cost curve. It is a heuristic,\n",
        "      not a consistent selector; `criterion = \"cv\"` has a proof.\n",
        sep = "")
  }
  cat("\n")
  print(x$criterion_table[, c("k", "value", "cost", "chosen")], n = 12)
  invisible(x)
}

#' @rdname cpt_select
#' @export
tidy.ggcpt_selection <- function(x, ...) {
  x$criterion_table[, c("k", "value", "cost", "chosen")]
}

#' @rdname cpt_select
#' @param plot_type \code{"criterion"} (the criterion against \eqn{K}, with
#'   the choice marked), \code{"segmentation"} (the series with the chosen
#'   segmentation) or \code{"ladder"} (small multiples showing how the
#'   segmentation coarsens as \eqn{K} falls, the display that makes the
#'   choice inspectable rather than asserted).
#' @param max_facets Maximum number of rungs drawn by
#'   \code{plot_type = "ladder"}. Defaults to \code{12}.
#' @export
autoplot.ggcpt_selection <- function(object,
                                     plot_type = c("criterion",
                                                   "segmentation", "ladder"),
                                     max_facets = 12, ...) {
  plot_type <- cpt_match_arg(plot_type)
  tab <- object$criterion_table

  if (plot_type == "criterion") {
    d <- tab[is.finite(tab$value), , drop = FALSE]
    if (nrow(d) == 0) {
      d <- tab
      d$value <- d$cost
    }
    return(
      ggplot2::ggplot(d, ggplot2::aes(k, value)) +
        ggplot2::geom_line(colour = "grey55") +
        ggplot2::geom_point(ggplot2::aes(colour = chosen, size = chosen)) +
        ggplot2::scale_colour_manual(values = c(`FALSE` = "grey30",
                                                `TRUE` = "#D55E00"),
                                     guide = "none") +
        ggplot2::scale_size_manual(values = c(`FALSE` = 1.6, `TRUE` = 3.4),
                                   guide = "none") +
        ggplot2::labs(x = "Number of changepoints (K)",
                      y = paste0(object$criterion, " criterion"),
                      title = paste0("Selecting K by ", object$criterion),
                      subtitle = paste0("Chosen K = ", object$k))
    )
  }

  if (plot_type == "segmentation") {
    return(autoplot.ggcpt(object$fit, show_segments = TRUE) +
             ggplot2::labs(title = paste0("Chosen segmentation (K = ",
                                          object$k, ", ", object$criterion,
                                          ")")))
  }

  # plot_type == "ladder"
  rungs <- utils::head(tab[order(-tab$k), , drop = FALSE], max_facets)
  rungs <- rungs[order(rungs$k), , drop = FALSE]
  # On the selection's own time index when it carries one, as the
  # "segmentation" view (autoplot() of the chosen fit) already is: the two
  # views of one selection disagreed about the x axis.
  idx_vals <- object$index %||% seq_along(object$data)
  series <- tibble::tibble(index = idx_vals, value = object$data)
  panels <- do.call(rbind, lapply(seq_len(nrow(rungs)), function(i) {
    d <- series
    d$panel <- paste0("K = ", rungs$k[i], if (rungs$chosen[i]) "  *" else "")
    d$.order <- rungs$k[i]
    d
  }))
  panels$panel <- stats::reorder(panels$panel, panels$.order)
  cp_panels <- do.call(rbind, lapply(seq_len(nrow(rungs)), function(i) {
    cp <- rungs$cpts[[i]]
    if (length(cp) == 0) return(NULL)
    data.frame(panel = paste0("K = ", rungs$k[i],
                              if (rungs$chosen[i]) "  *" else ""),
               cp = idx_vals[cp])
  }))

  p <- ggplot2::ggplot(panels, ggplot2::aes(index, value)) +
    ggplot2::geom_line(colour = "grey55") +
    ggplot2::facet_wrap(~panel, ncol = 1, strip.position = "right") +
    ggplot2::labs(x = if (is.null(object$index)) "Index" else {
                    object$index_label %||% "Index"
                  }, y = "Value",
                  title = "Segmentation ladder",
                  subtitle = "* marks the chosen K")
  if (!is.null(cp_panels)) {
    cp_panels$panel <- factor(cp_panels$panel, levels = levels(panels$panel))
    p <- p + ggplot2::geom_vline(data = cp_panels,
                                 ggplot2::aes(xintercept = cp),
                                 colour = "#0072B2", linewidth = 0.4)
  }
  p
}
