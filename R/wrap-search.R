#' WBS wrapper: Wild Binary Segmentation
#'
#' Wraps the \code{wbs} package for randomised changepoint detection via
#' Wild Binary Segmentation.
#'
#' @param x A numeric vector.
#' @param n_intervals Number of random intervals. Defaults to \code{5000}.
#' @param threshold Manual threshold for detection. If \code{NULL}, model
#'   selection uses the strengthened Schwarz Information Criterion (sSIC).
#' @param seed Optional seed for reproducibility. The seed is scoped to this
#'   call: \code{.Random.seed} is saved and restored, so a seeded call
#'   inside a simulation loop does not pin the loop's own stream.
#' @param ... Additional arguments passed to \code{wbs::wbs()}.
#' @return A \code{ggcpt} object.
#' @references
#' \insertRef{fryzlewicz2014wild}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("wbs", quietly = TRUE)
#' set.seed(2026)
#' res <- wbs_wrapper(c(rnorm(60), rnorm(60, 4)), n_intervals = 200)
#' res$changepoints
#' res$penalty$type   # sSIC selection, because `threshold` was not supplied
wbs_wrapper <- function(x, n_intervals = 5000, threshold = NULL, seed = NULL, ...) {

  need_pkg("wbs")
  reject_renamed_args(list(...), "wbs")
  validate_scalar(n_intervals, "n_intervals", min = 1)
  validate_data(x)
  data_vec <- as_uni_vector(x, "wbs")

  local_seed(seed)

  # The engine errors on constant input; a constant series simply has no
  # changepoints, so normalise to the empty-ggcpt contract.
  fit <- tryCatch(
    wbs::wbs(data_vec, M = n_intervals, ...),
    error = function(e) {
      if (grepl("constant", conditionMessage(e), fixed = TRUE)) NULL
      else rethrow_short_series(e, "wbs", length(data_vec))
    }
  )
  if (is.null(fit)) {
    return(ggcpt_build(data_vec, integer(0), method = "wbs",
                       change_in = "mean",
                       penalty = list(type = "sSIC", value = NA_real_),
                       call = match.call()))
  }
  if (!is.null(threshold)) {
    # A string or `NA` ran and reported no changepoints, a vector used its
    # first element, and a negative value flagged every observation.
    validate_scalar(threshold, "threshold", min = 0)
    penalty <- list(type = "threshold", value = as.numeric(threshold))
    # A manual threshold that finds nothing errors ("no change-poinst found,
    # choose larger Kmax"); a series with no detected changepoints is a valid
    # result, so normalise that to the empty-ggcpt contract.
    cp <- tryCatch(
      wbs::changepoints(fit, th = threshold),
      error = function(e) {
        msg <- conditionMessage(e)
        if (grepl("no change-poinst found", msg, fixed = TRUE) ||
            grepl("choose larger Kmax", msg, fixed = TRUE)) {
          NULL
        } else {
          stop(e)
        }
      }
    )
    cp_indices <- if (is.null(cp)) integer(0) else as.integer(cp$cpt.th[[1]])
  } else {
    cp <- wbs::changepoints(fit, penalty = "ssic.penalty")
    # The sSIC model selection lives in cpt.ic; cpt.th holds the
    # (different) default-threshold selection.
    cp_indices <- as.integer(cp$cpt.ic$ssic.penalty)
    penalty <- list(type = "sSIC", value = NA_real_)
  }
  cp_indices <- cp_indices[!is.na(cp_indices)]

  ggcpt_build(
    data_vec, cp_indices,
    method = "wbs",
    change_in = "mean",
    penalty = penalty,
    fit = fit,
    call = match.call()
  )
}

#' WBS2 wrapper: Wild Binary Segmentation 2
#'
#' Wraps the \code{breakfast} package's WBS2 solution path with
#' steepest-drop-to-low-levels (SDLL) model selection.
#'
#' @param x A numeric vector.
#' @param ... Additional arguments passed to \code{breakfast::breakfast()}.
#' @return A \code{ggcpt} object.
#' @section Reproducibility:
#' This engine is \strong{not reproducible call to call within an R
#' session}, and no argument here can make it so. On a 200-point series with
#' one change at 100, repeated identical calls (same input,
#' \code{set.seed()} re-run beforehand so that \code{.Random.seed} is
#' byte-identical on entry) return a last changepoint of either 183 or
#' 188, roughly evenly split. The variation is therefore not driven by R's
#' random number stream, which is why this wrapper has no \code{seed}
#' argument to offer: there is no stream to pin.
#'
#' It is upstream, not in this package. Calling
#' \code{breakfast::breakfast(x, solution.path = "wbs2",
#' model.selection = "sdll")} directly (\pkg{breakfast} 2.5) reproduces it
#' exactly. A \emph{fresh} R session is deterministic (five separate
#' sessions agreed), so what varies is state the engine carries between
#' calls.
#'
#' In practice this is rare, and needs a series whose model selection sits
#' near a tie. Measured over eight other series with three identical calls
#' each, \code{wbs2} was stable on all eight; the flip above reproduces
#' only on that one configuration. \code{tguh}, which uses the same
#' package, was stable throughout, as were the other 35 of the 50 wired
#' methods this experiment covered (the rest need an engine that was not
#' installed when it was run). If you need a segmentation you can reproduce
#' exactly, take the result of the first call in a session, or use an
#' engine with a \code{seed} argument (\code{\link{cpt_methods}()}
#' reports which wrappers have one).
#' @references
#' \insertRef{fryzlewicz2020detecting}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("breakfast", quietly = TRUE)
#' set.seed(2026)
#' res <- wbs2_wrapper(c(rnorm(60), rnorm(60, 4)))
#' res$changepoints
wbs2_wrapper <- function(x, ...) {

  need_pkg("breakfast")
  reject_managed_args(list(...), "wbs2", c(
    solution.path = paste("it is what selects WBS2 rather than one of",
                          "breakfast's other solution paths; use",
                          "`cpt_detect(method = \"tguh\")` or another",
                          "method for a different one"),
    model.selection = paste("the wrapper pins breakfast's selector so the",
                            "result does not depend on the engine's own",
                            "default")))
  validate_data(x)
  data_vec <- as_uni_vector(x, "wbs2")

  fit <- breakfast::breakfast(data_vec, solution.path = "wbs2",
                              model.selection = "sdll", ...)
  cp_indices <- breakfast_cpts(fit)

  ggcpt_build(
    data_vec, cp_indices,
    method = "wbs2",
    change_in = "mean",
    penalty = list(type = "SDLL", value = NA_real_),
    fit = fit,
    call = match.call()
  )
}

# Internal: extract changepoints from a breakfast fit, handling the empty
# cptmodel.list of very short inputs and the scalar-0 "no changepoints"
# sentinel some selectors use.
#' @noRd
breakfast_cpts <- function(fit) {
  if (length(fit$cptmodel.list) == 0) return(integer(0))
  cpts <- as.integer(fit$cptmodel.list[[1]]$cpts)
  cpts[!is.na(cpts) & cpts > 0]
}

#' NOT wrapper: Narrowest-Over-Threshold
#'
#' Wraps the \code{not} package for changepoint detection via the
#' Narrowest-Over-Threshold method. The contrast determines what change is
#' detected: piecewise-constant mean (default), mean and variance, or
#' (continuous or discontinuous) piecewise-linear trend.
#'
#' @param x A numeric vector.
#' @param contrast Contrast type. One of \code{"pcwsConstMean"},
#'   \code{"pcwsLinContMean"}, \code{"pcwsLinMean"},
#'   \code{"pcwsConstMeanVar"}. Defaults to \code{"pcwsConstMean"}.
#' @param seed Optional seed for reproducibility. The seed is scoped to this
#'   call: \code{.Random.seed} is saved and restored, so a seeded call
#'   inside a simulation loop does not pin the loop's own stream.
#' @param ... Additional arguments passed to \code{not::not()}.
#' @return A \code{ggcpt} object whose \code{change_in} reflects the
#'   contrast: \code{"mean"}, \code{"meanvar"}, or \code{"slope"}.
#' @references
#' \insertRef{baranowski2019narrowest}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("not", quietly = TRUE)
#' set.seed(2026)
#' not_wrapper(c(rnorm(60), rnorm(60, 4)))$changepoints
#' # a change in slope, not in level: pick the contrast to match
#' trend <- c(1:60, 60 - 1:60) / 10 + rnorm(120)
#' not_wrapper(trend, contrast = "pcwsLinContMean")$changepoints
not_wrapper <- function(x, contrast = "pcwsConstMean", seed = NULL, ...) {

  need_pkg("not")

  contrast <- cpt_match_arg(contrast, c("pcwsConstMean", "pcwsLinContMean",
                                     "pcwsLinMean", "pcwsConstMeanVar"))

  validate_data(x)
  data_vec <- as_uni_vector(x, "not")

  local_seed(seed)

  change_in <- switch(contrast,
    pcwsConstMean = "mean",
    pcwsConstMeanVar = "meanvar",
    pcwsLinContMean = "slope",
    pcwsLinMean = "slope"
  )

  # The engine errors on (essentially) constant input; a constant series
  # simply has no changepoints.
  fit <- tryCatch(
    not::not(data_vec, contrast = contrast, ...),
    error = function(e) {
      if (grepl("constant", conditionMessage(e), fixed = TRUE)) NULL
      else rethrow_short_series(e, "not", length(data_vec))
    }
  )
  if (is.null(fit)) {
    return(ggcpt_build(data_vec, integer(0), method = "not",
                       change_in = change_in,
                       penalty = list(type = "sSIC", value = NA_real_),
                       call = match.call()))
  }
  feat <- not::features(fit)
  cp_indices <- as.integer(feat$cpt)
  cp_indices <- cp_indices[!is.na(cp_indices)]

  ggcpt_build(
    data_vec, cp_indices,
    method = "not",
    change_in = change_in,
    penalty = list(type = "sSIC", value = NA_real_),
    fit = fit,
    call = match.call()
  )
}

#' MOSUM wrapper: Moving Sum
#'
#' Wraps the \code{mosum} package for moving-sum-based changepoint
#' detection, either at a single bandwidth or (with
#' \code{multiscale = TRUE}) across a bandwidth grid with localised pruning.
#'
#' @param x A numeric vector.
#' @param G Bandwidth. If \code{NULL}, automatically selected
#'   (\code{min(n/10, 100)}, but never below 2, for the single-bandwidth
#'   procedure; the engine's default bandwidth grid for the multiscale
#'   procedure). A bandwidth of 1 leaves the engine's local variance
#'   estimate undefined, so the automatic choice is floored at 2.
#' @param multiscale Logical. Use the multiscale MOSUM procedure
#'   (\code{mosum::multiscale.localPrune()}) instead of a single bandwidth?
#'   Defaults to \code{FALSE}.
#' @param seed Optional seed for reproducibility. The seed is scoped to this
#'   call: \code{.Random.seed} is saved and restored, so a seeded call
#'   inside a simulation loop does not pin the loop's own stream.
#' @param ... Additional arguments passed to \code{mosum::mosum()} or
#'   \code{mosum::multiscale.localPrune()}.
#' @return A \code{ggcpt} object.
#' @references
#' \insertRef{eichinger2018mosum}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("mosum", quietly = TRUE)
#' set.seed(2026)
#' x <- c(rnorm(100), rnorm(100, 3))
#' mosum_wrapper(x, G = 20)$changepoints
#' mosum_wrapper(x, multiscale = TRUE)$changepoints
mosum_wrapper <- function(x, G = NULL, multiscale = FALSE, seed = NULL, ...) {

  need_pkg("mosum")
  validate_flag(multiscale, "multiscale")
  validate_data(x)
  data_vec <- as_uni_vector(x, "mosum")

  # A bandwidth is a number of observations or, below 1, a fraction of the
  # series; multiscale mode takes a set of them. `NA` failed with "missing
  # value where TRUE/FALSE needed", a string with "Please use bandwidth
  # smaller than length(x)/2".
  if (!is.null(G)) {
    if (isTRUE(multiscale)) {
      validate_grid(G, "G", min = 0, min_open = TRUE)
    } else {
      validate_scalar(G, "G", min = 0, min_open = TRUE)
    }
  }

  local_seed(seed)

  if (isTRUE(multiscale)) {
    fit <- if (is.null(G)) {
      mosum::multiscale.localPrune(data_vec, ...)
    } else {
      mosum::multiscale.localPrune(data_vec, G = G, ...)
    }
    cp_indices <- as.integer(fit$cpts)
    thresh_val <- NA_real_
  } else {
    if (is.null(G)) {
      # A single-observation window has no within-window variability, so the
      # engine's studentised statistic divides by zero and it returns a
      # "NaNs produced" warning with garbage changepoints rather than
      # failing. n / 10 falls to 1 for every n < 20, so floor the automatic
      # bandwidth at 2.
      G <- max(2L, as.integer(ceiling(min(length(data_vec) / 10, 100))))
      if (length(data_vec) <= 2L * G) {
        cpt_abort("`mosum` needs a moving-sum window on each side of a ",
                   "candidate ", "changepoint (bandwidth ", G,
                  " requires more than ", 2L * G, " observations), but `x` ",
                   "has ", length(data_vec), ". Use a longer series, or see ",
                   "cpt_methods() for a method that ", "suits short series.",
                  class = "short_series")
      }
    }
    fit <- mosum::mosum(data_vec, G = G, ...)
    cp_indices <- as.integer(fit$cpts)
    # $threshold holds the threshold *type* string; the numeric value used
    # for detection is $threshold.value.
    thresh_val <- as.numeric(fit$threshold.value %||% NA_real_)
  }

  ggcpt_build(
    data_vec, cp_indices,
    method = "mosum",
    change_in = "mean",
    penalty = list(type = "threshold", value = thresh_val),
    fit = fit,
    call = match.call()
  )
}

#' Isolate-Detect wrapper
#'
#' Wraps the \code{IDetect} package. Requires the \code{IDetect} package.
#'
#' @param x A numeric vector.
#' @param seed Optional seed for reproducibility. The seed is scoped to this
#'   call: \code{.Random.seed} is saved and restored, so a seeded call
#'   inside a simulation loop does not pin the loop's own stream.
#' @param contrast What changes: \code{"mean"} (the default) for a piecewise
#'   constant level, \code{"slope"} for a continuous, piecewise linear one,
#'   where a changepoint is the observation at the kink.
#' @param ... Additional arguments passed to \code{IDetect::ID()}.
#' @return A \code{ggcpt} object. When the engine finds no changepoints
#'   (including when it signals "No change-points found"), an empty result
#'   is returned rather than an error. A constant series likewise returns the
#'   empty result; see the note below.
#'
#' @section Constant input:
#' \code{IDetect::ID()} does not treat a flat series consistently: its
#' statistics become \eqn{0/0}, and what comes back depends on the value and
#' the length. \code{rep(3, 200)} yields \emph{126} changepoints, at
#' 1, 3, 4, 6, 7, ...; \code{rep(0, 100)} raises "No change-points found";
#' \code{rep(-2.5, 60)} returns the sentinel 0. A constant series plainly has
#' no changepoint, and every other search wrapper here reports none, so this
#' one short-circuits to the empty result. Constancy is decided by exact
#' equality, so a series with tiny but genuine variation still reaches the
#' engine.
#' @references
#' \insertRef{anastasiou2022idetect}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("IDetect", quietly = TRUE)
#' set.seed(2026)
#' idetect_wrapper(c(rnorm(60), rnorm(60, 4)))$changepoints
#' # a flat series has no changepoint; see "Constant input" above
#' nrow(idetect_wrapper(rep(3, 100))$changepoints)
idetect_wrapper <- function(x, seed = NULL, contrast = c("mean", "slope"),
                            ...) {

  need_pkg("IDetect")
  contrast <- cpt_match_arg(contrast)
  validate_data(x)
  data_vec <- as_uni_vector(x, "idetect")

  # See the "Constant input" section: on a flat series the engine invents
  # changepoints instead of reporting none.
  if (is_constant(data_vec)) {
    return(ggcpt_build(data_vec, integer(0), method = "idetect",
                       change_in = contrast,
                       penalty = list(type = "threshold", value = NA_real_),
                       call = match.call()))
  }

  local_seed(seed)

  # IDetect::ID() errors (rather than returning an empty set) when it finds
  # no changepoints; normalise that to the empty-ggcpt contract every other
  # wrapper follows.
  fit <- tryCatch(
    IDetect::ID(data_vec, contrast = contrast, ...),
    error = function(e) {
      msg <- conditionMessage(e)
      # No changepoints, or the engine choking on a short valid series, are
      # both "no changepoints" outcomes, not user errors.
      if (grepl("No change-points found", msg, fixed = TRUE) ||
          grepl("wrong sign in 'by' argument", msg, fixed = TRUE) ||
          grepl("Sample size is too small", msg, fixed = TRUE)) {
        NULL
      } else {
        stop(e)
      }
    }
  )

  cp_indices <- if (is.null(fit)) integer(0) else as.integer(fit$cpt)
  cp_indices <- cp_indices[!is.na(cp_indices)]

  ggcpt_build(
    data_vec, cp_indices,
    method = "idetect",
    change_in = contrast,
    penalty = list(type = "threshold", value = NA_real_),
    fit = fit,
    call = match.call()
  )
}

#' TGUH wrapper
#'
#' Wraps the \code{breakfast} package for Tail-Greedy Unbalanced-Haar
#' detection, with information-criterion model selection.
#'
#' @param x A numeric vector.
#' @param ... Additional arguments passed to \code{breakfast::breakfast()}.
#' @return A \code{ggcpt} object.
#' @references
#' \insertRef{fryzlewicz2018tail}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("breakfast", quietly = TRUE)
#' set.seed(2026)
#' res <- tguh_wrapper(c(rnorm(60), rnorm(60, 4)))
#' res$changepoints
#' res$penalty$type
tguh_wrapper <- function(x, ...) {

  need_pkg("breakfast")
  reject_managed_args(list(...), "tguh", c(
    solution.path = paste("it is what selects the tail-greedy",
                          "unbalanced-Haar path rather than one of",
                          "breakfast's others, and a `tguh` result with a",
                          "different path is not tguh"),
    model.selection = paste("the wrapper pins \"ic\", the selector the",
                            "TGUH paper pairs with this path")))
  validate_data(x)
  data_vec <- as_uni_vector(x, "tguh")

  # Pin the model selector to "ic" (strengthened SIC), which is the
  # selector the TGUH paper pairs with this solution path. Pinning it also
  # makes the result independent of breakfast's own default, which is
  # `model.selection = NULL` -- the engine then chooses for itself, so an
  # upstream change of mind would silently change our answers. (On the
  # installed version "lp", "ic" and the NULL default agree on the cases
  # tested: none of the three reports a changepoint in constant,
  # near-constant or pure-noise data, and all three find the single step at
  # 100 in a two-segment series. The pin is for reproducibility, not to
  # work around a misfire.)
  fit <- suppressWarnings(
    breakfast::breakfast(data_vec, solution.path = "tguh",
                         model.selection = "ic", ...)
  )
  cp_indices <- breakfast_cpts(fit)

  ggcpt_build(
    data_vec, cp_indices,
    method = "tguh",
    change_in = "mean",
    penalty = list(type = "sSIC", value = NA_real_),
    fit = fit,
    call = match.call()
  )
}
