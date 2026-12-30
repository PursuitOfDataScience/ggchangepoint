#' Changepoint wrapper
#'
#' This function wraps a number of \code{cpt} functions from the changepoint
#' package and the \code{cpt.np()} function from the changepoint.np package.
#' It is handy that users can use this function to get the same changepoint
#' results as these functions output individually. Moreover, it returns a tibble
#' that inherits the tidyverse style. Functions from the changepoint package do
#' require data normality assumption by default, yet changepoint.np is a
#' non-parametric way to detect changepoints and let data speak by itself.
#' If user sets \code{change_in} as \code{np} (or \code{cpt_np}), a seed should
#' be set before using the function for the sake of reproducibility. For more
#' details on the changepoint and changepoint.np packages, please refer to
#' their documentation.
#'
#' @param data A numeric vector.
#' @param change_in Choice of \code{mean_var}, \code{mean}, \code{var}, and
#'   \code{np} (or \code{cpt_np} for backward compatibility). Each choice
#'   corresponds to \code{cpt.meanvar()}, \code{cpt.mean()}, \code{cpt.var()}
#'   and \code{cpt.np()} respectively. The default is \code{mean_var}.
#' @param cp_method A wide range of choices (i.e., \code{AMOC}, \code{PELT},
#'   \code{SegNeigh} or \code{BinSeg}). Please note when \code{change_in} is
#'   \code{np} or \code{cpt_np}, \code{PELT} is the only option.
#' @param ... Extra arguments for each \code{cpt} function mentioned in the
#'   \code{change_in} section. For a change in mean (and for \code{np})
#'   \code{minseglen} defaults to \code{2} rather than the engine's
#'   \code{1}, so no segment is a single observation; pass it to choose
#'   another value. SegNeigh keeps the engine's default, which is the only
#'   one it implements.
#'
#' @section Standardise the data for a change in mean:
#' With \code{change_in = "mean"} the upstream Normal cost assumes a noise
#' standard deviation of 1 and the penalty is compared against the raw
#' residual sum of squares, so a series with wider noise is under-penalised
#' and over-segmented: about 26 changepoints instead of 1 at
#' \eqn{\sigma = 3} on 200 observations with one shift of five noise
#' standard deviations (mean over 200 draws). Standardise the series first,
#' or use \code{change_in = "mean_var"}, which estimates a variance per
#' segment and is unaffected (1.04). See the scale-sensitivity section of
#' \code{\link{cpt_detect}}.
#'
#' @return A tibble including which point(s) is/are the changepoint along with
#'   raw changepoint value corresponding to that changepoint. Changepoint
#'   locations follow the convention of the \code{changepoint} package: the
#'   last index of the left segment. The upstream \code{cpt} object is
#'   attached as the \code{"ggcpt_fit"} attribute, which is what
#'   \code{\link{cpt_detect}()} stores in the result's \code{$fit}.
# `@import changepoint` is load-bearing and must stay. `broom-methods.R`
# calls bare `logLik(fit)` to fill glance()'s `cost` column, and the method
# for class `cpt` is an **S4** method owned by changepoint: measured,
# `isGeneric("logLik", where = asNamespace("changepoint"))` is TRUE with one
# `cpt` method, while `stats::logLik` has no S3 method for it and errors
# with "no applicable method". Only the full import puts that S4 generic in
# this package's imports environment, so plain dispatch finds it.
#
# The other six full imports were removed as dead weight (see below); this
# is the one that is not, and the audit note is here so it survives the next
# sweep for unqualified calls -- a grep for `changepoint::` finds nothing
# for `logLik` precisely because qualifying it is what breaks it.
#' @import changepoint
#' @references
#' \insertRef{killick2014changepoint}{ggchangepoint}
#' @export
#'
#' @examples
#' set.seed(2022)
#' cpt_wrapper(c(rnorm(100,0,1),rnorm(100,0,10)))
#' cpt_wrapper(c(rnorm(100,0,1),rnorm(100,10,1)))
#'
#' @family changepoint engines
cpt_wrapper <- function(data,
                        change_in = "mean_var",
                        cp_method = "PELT",
                        ...){

  change_in <- cpt_match_arg(change_in,
                             c("mean_var", "mean", "var", "np", "cpt_np"))

  # `...` reaches changepoint::cpt.*(), whose `method` this function renames
  # to `cp_method`; passing the engine's own name gave R's raw "formal
  # argument \"method\" matched by multiple actual arguments".
  reject_renamed_args(list(...), "cpt_wrapper")

  reject_multicolumn(data, "data",
                     paste("`cpt_wrapper()` wraps the univariate changepoint",
                           "package; use `ecp_wrapper()` for a multivariate",
                           "series."))
  if (!is.numeric(data)) {
    cpt_abort("`data` must be numeric.", nonnumeric_columns_note(data),
              class = "bad_type")
  }
  data <- as.numeric(data)
  if (anyNA(data) || any(!is.finite(data))) {
    stop_nonfinite(data, "data")
  }
  if (length(data) < 3) {
    cpt_abort("`data` must have at least 3 observations.",
              class = "short_series")
  }

  cp_method <- cpt_match_arg(cp_method, c("AMOC", "PELT", "SegNeigh", "BinSeg"))

  # changepoint.np::cpt.np() implements PELT only: it rejects "AMOC" outright
  # and has no `Q` argument, so BinSeg/SegNeigh die on the segment-count clamp
  # below with "unused argument (Q = ...)". Refuse up front with the reason.
  is_np <- change_in %in% c("np", "cpt_np")
  if (is_np && cp_method != "PELT") {
    cpt_abort("`change_in = \"", change_in, "\"` uses changepoint.np, which ",
              "implements `cp_method = \"PELT\"` only (got \"", cp_method,
              "\").", class = "unsupported")
  }

  cpt_fun <- switch(change_in,
    mean_var = changepoint::cpt.meanvar,
    mean     = changepoint::cpt.mean,
    var      = changepoint::cpt.var,
    np       = changepoint.np::cpt.np,
    cpt_np   = changepoint.np::cpt.np
  )

  # The changepoint package's default penalty (MBIC) is not implemented for
  # SegNeigh; fall back to SIC unless the caller supplied a penalty.
  args <- list(data, method = cp_method, ...)

  # A learned or calibrated penalty (see cpt_learn_penalty() and
  # cpt_calibrate()) is an object, not a number; resolve it against this
  # series before anything else looks at it.
  args$penalty <- resolve_penalty_model(
    args$penalty, data,
    if (is_np) "np" else tolower(cp_method),
    switch(change_in, mean_var = "meanvar", np = , cpt_np = "distribution",
           change_in))

  args$penalty <- check_penalty_name(args$penalty)

  # A numeric penalty is not a valid changepoint-package penalty name; the
  # engine requires penalty = "Manual" together with pen.value = <number>.
  if (is.numeric(args$penalty)) {
    args$pen.value <- args$penalty
    args$penalty <- "Manual"
  }

  if (cp_method == "SegNeigh" && !"penalty" %in% names(args)) {
    args$penalty <- "SIC"
  }

  # BinSeg/SegNeigh use a default Q (max segments) that can exceed what a
  # short series admits, which the engine rejects. Clamp Q to a length-safe
  # value when the caller has not supplied one.
  if (cp_method %in% c("BinSeg", "SegNeigh") && !"Q" %in% names(args)) {
    n <- length(data)
    if (cp_method == "SegNeigh") {
      # Segment Neighbourhood is valid only for 3 <= Q <= q_hi: it indexes
      # Q - 2 internally, so Q < 3 is rejected outright (whatever the series
      # length), and the upper bound is the number of segments the data admit
      # -- n - 2 for a change in mean, floor(n / 2) + 1 once a variance is
      # estimated per segment.
      q_hi <- if (change_in == "mean") n - 2L else as.integer(floor(n / 2) + 1L)
      if (q_hi < 3L) {
        cpt_abort("SegNeigh requires at least Q = 3 maximum segments, but ", n,
                  " observations admit at most Q = ", q_hi, ". Use `cp_method ",
                   "= \"PELT\"` or \"BinSeg\" for a series this short.",
                  class = "short_series")
      }
      args$Q <- max(3L, min(5L, q_hi))
    } else {
      q_cap <- max(1L, floor(n / 2) - 1L)
      args$Q <- min(5L, q_cap)
    }
  }

  # A floor of two observations per segment for a change in mean, where the
  # engine's own default is one: with one, `pelt` put a changepoint after
  # every observation of `c(1, 5, 9)`, and on binary data an unconstrained
  # engine marks nearly every 0/1 transition (roadmap §172.1, §246.2). The
  # variance costs already default to two. SegNeigh implements no minimum
  # segment length, and a series under four observations cannot hold two
  # segments of two, so both keep the engine's default.
  if (!"minseglen" %in% names(args) &&
      change_in %in% c("mean", "np", "cpt_np") && cp_method != "SegNeigh" &&
      length(data) >= 4L) {
    args$minseglen <- 2L
  }

  # The engine says "SegNeigh is computationally slow, use PELT instead" on
  # every call. The help page says it once.
  fit <- withCallingHandlers(do.call(cpt_fun, args), warning = function(w) {
    if (cp_method == "SegNeigh" &&
        grepl("computationally slow", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  })
  cp <- changepoint::cpts(fit)

  out <- bare_tibble(cp = cp, cp_value = data[cp])
  # Carry the upstream `cpt` object along so cpt_detect() can store it on the
  # ggcpt result's `$fit`, the way every other engine's wrapper does. It rides
  # as an attribute rather than a column so this function's documented return
  # value -- a two-column tibble -- is unchanged.
  attr(out, "ggcpt_fit") <- fit
  out
}

# The penalty names the changepoint package takes, checked before the engine
# sees them. It answers any other name with "Unknown Penalty", an error of its
# own that cpt_benchmark() then recorded as a finding about the engine. It
# does take "CROPS", and returns the segmentations at every penalty in a
# range; that object was read as a fit with no changepoints.
check_penalty_name <- function(penalty) {
  if (!is.character(penalty)) return(penalty)
  if (length(penalty) == 1L && identical(toupper(penalty), "CROPS")) {
    cpt_abort("`penalty = \"CROPS\"` asks for the segmentations at every ",
              "penalty in a range, which are many results and not one. ",
              "cpt_crops(x) returns and plots them, and cpt_select(x, ",
              "criterion = \"crops_elbow\") picks one.",
              class = "bad_argument", data = list(requested = penalty))
  }
  cpt_match_arg(penalty, c("MBIC", "BIC", "SIC", "AIC", "Hannan-Quinn",
                           "None", "Asymptotic", "Manual", "BIC0", "SIC0",
                           "AIC0", "Hannan-Quinn0"), name = "penalty")
}


#' Plot for the changepoint package
#'
#' The plot for changepoints detected by the changepoint package is a line plot
#' for the raw data and the vertical lines representing each changepoint. The
#' x-axis is the row number of the raw data in the original data vector. The
#' plot inherits ggplot2, meaning users can add ggplot2 functions on top the
#' changepoint plot for customization.
#'
#' @inheritParams  cpt_wrapper
#' @param cptline_alpha The value of alpha for the vertical changepoint line(s),
#'   default is 1, meaning no transparency.
#' @param cptline_color The color for the vertical changepoint line(s), default
#'   is \code{blue}.
#' @param cptline_type The linetype for the vertical changepoint line(s),
#'   default is \code{solid}.
#' @param cptline_linewidth The linewidth for the vertical changepoint line(s),
#'   default is \code{0.5}.
#' @param cptline_size Deprecated. Use \code{cptline_linewidth} instead.
#' @param index Optional. A vector of x-axis labels (e.g. dates) of the same
#'   length as \code{data}.
#' @param show_points Logical. Whether to draw data points. Defaults to
#'   \code{TRUE} when \code{length(data) <= 500}, \code{FALSE} otherwise.
#' @param show_line Logical. Whether to draw the line. Defaults to \code{TRUE}.
#'
#' @return A line plot with data points along with the vertical lines
#'   representing changepoints.
#' @export
# `@import ggplot2`, `dplyr` and `tibble` removed: every call into all
# three is namespace-qualified, so the full imports bought nothing and
# `import(dplyr)` cost something. It rebinds base's `setdiff`, `intersect`,
# `union`, `filter`, `lag` and `n` inside the namespace, and this package
# calls the bare set operations at eighteen sites meaning base semantics.
# They agree today because dplyr's generics dispatch to base for atomic
# vectors -- but `dplyr::setdiff.data.frame` is row-wise, so the first time
# one of those sites is handed a data frame the meaning changes with no diff
# to point at. `autoplot` is still available: it comes in through
# `importFrom(ggplot2, autoplot)`, which is what re-exports the generic.
#
# Measured before removing: `R CMD INSTALL` emitted no "replacing previous
# import" warning for the dplyr/ggplot2 `vars` collision, so this is not a
# check finding -- it is a latent-semantics one.
#' @examples
#' ggcptplot(c(rnorm(100,0,1),rnorm(100,0,10)))
#' ggcptplot(c(rnorm(100,0,1),rnorm(100,10,1)))
#'
#' @family plotting
ggcptplot <- function(data,
                      change_in = "mean_var",
                      cp_method = "PELT",
                      ...,
                      cptline_alpha = 1,
                      cptline_color = "blue",
                      cptline_type = "solid",
                      cptline_linewidth = 0.5,
                      cptline_size = lifecycle::deprecated(),
                      index = NULL,
                      show_points = NULL,
                      show_line = TRUE){

  # Same rename as cpt_wrapper() below it, and the same collision: `...`
  # reaches changepoint::cpt.*(), whose `method` is this function's
  # `cp_method`.
  reject_renamed_args(list(...), "cpt_wrapper", label = "ggcptplot")

  if (lifecycle::is_present(cptline_size)) {
    lifecycle::deprecate_soft("0.2.0", "ggcptplot(cptline_size)", "ggcptplot(cptline_linewidth)")
    cptline_linewidth <- cptline_size
  }

  # The line plot is univariate, and as.numeric() on a matrix concatenates
  # its columns -- so a 120x2 input drew 240 points with a seam at 120 and
  # a changepoint reported there. ggecpplot() already had the convention for
  # this: draw the first column and say so. `show_points` below depends on
  # the observation count, so the reduction has to come first (length() on
  # the matrix would be rows times columns).
  if (is.matrix(data) || is.data.frame(data)) {
    if (ncol(as.matrix(data)) > 1) {
      cpt_inform("Multivariate input: plotting the first column. ",
                 "Use autoplot(cpt_detect(data, method = \"pelt\")) for a ",
                 "faceted multivariate plot.")
    }
    data <- as.numeric(as.matrix(data)[, 1])
  }

  if (is.null(show_points)) {
    show_points <- length(data) <= 500
  }

  result <- cpt_wrapper(data, change_in, cp_method, ...)
  ggcptplot_internal(data, result, cptline_alpha, cptline_color,
                     cptline_type, cptline_linewidth, index,
                     show_points, show_line)
}
