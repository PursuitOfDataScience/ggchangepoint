# ---------------------------------------------------------------------------
# Binary segmentation of many series that share their changes,
# promised by cpt_methods() since 0.6.0. hdbinseg needs R >= 4.5, which is
# why it waited: it sits in Suggests and is tested where it installs.
# ---------------------------------------------------------------------------

#' SBS wrapper: binary segmentation of many series at once
#'
#' Wraps \code{hdbinseg::sbs.alg()} (Cho and Fryzlewicz, 2015) and
#' \code{hdbinseg::dcbs.alg()} (Cho, 2016): binary segmentation of a set of
#' series whose changepoints are shared, in the mean or in the covariance.
#' Both combine the CUSUM statistics of all series at each location, and
#' differ in how they keep the series that do not change from drowning the
#' ones that do.
#'
#' @param x A numeric matrix or data frame, rows as time points and columns
#'   as coordinates; at least two columns that vary.
#' @param aggregate How the series are combined. \code{"sbs"} (default,
#'   \emph{sparsified} binary segmentation) adds up the CUSUMs that exceed a
#'   threshold for their series. \code{"dcbs"} (the \emph{double CUSUM})
#'   orders the CUSUMs at each location and compares the largest with the
#'   rest, so no series needs a threshold of its own; it takes about ten
#'   times as long.
#' @param change_in \code{"mean"} (default), or \code{"covariance"} for the
#'   variances, covariances and short-lag autocovariances, which is a panel
#'   of \eqn{p(p + 1)/2} wavelet series.
#' @param alpha Level of the bootstrap thresholds. Defaults to \code{0.01},
#'   the engine's own. For \code{"sbs"} it is shared between the series.
#' @param B Bootstrap samples. Defaults to \code{1000}.
#' @param trim Observations left out at either end when a stretch is
#'   searched for a change, so every segment is longer than \code{trim}.
#'   Defaults to \code{NULL}, the engine's \code{round(log(n)^1.5)} (10 for
#'   100 observations). \code{"sbs"} leaves out twice as many at the ends of
#'   the series.
#' @param seed Optional seed for the bootstrap, scoped to the call.
#' @param ... Passed to the engine: \code{thr}, \code{height}, \code{tau},
#'   \code{temporal}, \code{scales}, \code{diag}, and \code{phi} for
#'   \code{"dcbs"}. Its \code{do.parallel} is set to 0 here: the engine's
#'   default starts four R processes for every fit.
#'
#' @section Measured:
#' Twenty series of 200 observations at \code{B = 500}, 200 repeats each. A
#' shift of one standard deviation half way was the only change reported,
#' within 5 positions, in 96\% of repeats when 2 of the 20 series carried it
#' and in all of them when 10 did. Without a change none was reported in
#' independent noise and one in 1.5\% of repeats at a lag-one correlation of
#' 0.5; there the shift was found in 46\% and 93\%. \code{"dcbs"} did the
#' same within two points. A correlation that rises from 0 to 0.7 between 3
#' of 5 series of 300 observations was located within 15 positions in 84\%.
#'
#' @section Requires a recent R:
#' \pkg{hdbinseg} 1.0.3 installs on R 4.5 or later.
#'
#' @return A \code{ggcpt} object. The changepoints carry \code{statistic},
#'   the combined CUSUM at the change, and \code{depth}, the level of the
#'   search that found it.
#' @references
#' \insertRef{cho2015sbs}{ggchangepoint}
#'
#' \insertRef{cho2016dcbs}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examplesIf requireNamespace("hdbinseg", quietly = TRUE)
#' set.seed(2026)
#' X <- matrix(rnorm(120 * 10), nrow = 120)
#' X[61:120, 1:3] <- X[61:120, 1:3] + 2
#' sbs_wrapper(X, B = 200, seed = 1)$changepoints
sbs_wrapper <- function(x, aggregate = c("sbs", "dcbs"),
                        change_in = c("mean", "covariance"), alpha = 0.01,
                        B = 1000, trim = NULL, seed = NULL, ...) {
  need_pkg("hdbinseg")
  aggregate <- cpt_match_arg(aggregate)
  change_in <- cpt_match_arg(change_in)
  validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  validate_scalar(B, "B", min = 1)
  if (!is.null(trim)) validate_scalar(trim, "trim", min = 1)
  dots <- list(...)
  reject_managed_args(dots, "sbs", list(
    cp.type = "use `change_in`.",
    q = "use `alpha`.",
    do.parallel = "the package parallelises across series, not inside a fit."))
  engine <- if (aggregate == "sbs") hdbinseg::sbs.alg else hdbinseg::dcbs.alg
  unknown <- setdiff(names(dots), names(formals(engine)))
  if (length(unknown)) {
    cpt_abort("`sbs` with `aggregate = \"", aggregate, "\"` does not take ",
              paste0("`", unknown, "`", collapse = ", "), ". The engine's ",
              "arguments are ", paste0("`", setdiff(
                names(formals(engine)),
                c("x", "cp.type", "q", "do.parallel", "B", "trim")), "`",
                collapse = ", "), ".", class = "bad_argument")
  }
  validate_data(x)
  X_in <- as_mv_matrix(x)
  n <- nrow(X_in)
  X <- drop_constant_cols(X_in, "sbs")
  if (is.null(X)) {
    return(ggcpt_build(as.numeric(X_in[, 1]), integer(0), method = "sbs",
                       change_in = change_in,
                       penalty = list(type = "bootstrap level",
                                      value = alpha),
                       call = match.call(), data_wide = mv_data_wide(X_in)))
  }
  if (ncol(X) < 2L) {
    cpt_abort("Method `sbs` combines the evidence of several series and ",
              "needs at least two that vary, but `x` has ", ncol(X), ". See ",
              "cpt_methods() for univariate methods.",
              class = "wrong_dimension")
  }
  trim_used <- as.integer(trim %||% max(1, round(log(n)^1.5)))
  if (n < 2L * trim_used + 2L || n < 10L) {
    cpt_abort("`sbs` leaves out ", trim_used, " observations (`trim`) on ",
              "either side of a change and needs at least ",
              max(10L, 2L * trim_used + 2L), " of them; got ", n, ".",
              class = "short_series", data = list(n = n))
  }
  local_seed(seed)
  # The engine wants coordinates in rows. foreach's %do% announces that no
  # parallel backend is registered; none is wanted.
  fit <- suppressMessages(do.call(engine, c(
    list(x = unname(t(X)), cp.type = if (change_in == "mean") 1 else 2,
         B = as.integer(B), q = alpha, trim = trim_used, do.parallel = 0),
    dots)))
  # Locations are already the last observation before the change: a shift
  # after row 100 of 200 is reported as 100.
  cp <- sort(unique(as.integer(fit$ecp)))
  at <- match(cp, as.integer(fit$mat[4L, ]))
  ggcpt_build(
    as.numeric(X_in[, 1]), cp, method = "sbs", change_in = change_in,
    penalty = list(type = "bootstrap level", value = alpha),
    fit = fit, call = match.call(),
    extra_cp_cols = if (length(cp)) {
      list(statistic = as.numeric(fit$mat[6L, at]),
           depth = as.integer(fit$mat[1L, at]))
    },
    data_wide = mv_data_wide(X_in))
}
