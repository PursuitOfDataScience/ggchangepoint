# ---------------------------------------------------------------------------
# Engine wave #2, part 2: functional data and network structure.
#
#   fmean, fcov  (fChange)        functional mean / covariance changes
#   kwc          (KWCChangepoint) robust depth-based changes
#   fabisearch   (fabisearch)     changes in network structure via NMF
#
# A functional series is one curve per time point, which in matrix form is
# one ROW per time point and one column per grid location -- the same
# orientation as every other multivariate method here, so nothing new is
# asked of the user.
# ---------------------------------------------------------------------------

#' Functional mean changepoints
#'
#' Wraps \code{fChange::fchange()} for changes in the \emph{mean function} of
#' a functional time series: each observation is a curve, and the question is
#' when the average curve shape changes. The binary-segmentation
#' (\code{"segmentation"}) mode finds multiple changes; the \code{"single"}
#' mode runs the one-change test and reports its p-value.
#'
#' @param x A numeric matrix or data frame with one row per time point and
#'   one column per grid location (the curve's resolution).
#' @param statistic Test statistic: \code{"Tn"} (integrated, the default) or
#'   \code{"Mn"} (maximum).
#' @param critical How critical values are obtained: \code{"simulation"}
#'   (default), \code{"resample"} or \code{"welch"}. The first two draw
#'   random numbers and there is no \code{seed} argument, so call
#'   \code{set.seed()} first when the answer has to be reproducible.
#' @param type \code{"segmentation"} (default, multiple changes) or
#'   \code{"single"} (one change).
#' @param alpha Significance level. Defaults to \code{0.05}.
#' @param robust Use the robust (\code{"robustmean"}) statistic instead of
#'   the classical mean one? Defaults to \code{FALSE}.
#' @param ... Additional arguments passed to \code{fChange::fchange()}.
#' @return A \code{ggcpt} object; the changepoints tibble carries the
#'   engine's \code{p_value} for each location. Multivariate input is
#'   reduced to \strong{one series per observation by taking the
#'   cross-sectional mean} of the columns, and that is the series stored on
#'   the result: \code{autoplot()} draws it, \code{tidy()}'s
#'   \code{cp_value} reads it, and \code{$segments$param_estimate} and
#'   \code{augment()}'s \code{.fitted}/\code{.resid} are computed from it.
#'   It is not any one column of the input. The full input is kept in
#'   \code{$data_wide} for \code{autoplot(type = "coordinates")}.
#' @references
#' \insertRef{aue2018fchange}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("fChange", quietly = TRUE)
#' \donttest{
#' set.seed(2026)
#' # 60 curves observed at 10 points each; the level moves after the 30th
#' X <- matrix(rnorm(60 * 10), nrow = 60)
#' X[31:60, ] <- X[31:60, ] + 2
#' fmean_wrapper(X, M = 50)
#' }
#' @family changepoint engines
fmean_wrapper <- function(x, statistic = c("Tn", "Mn"),
                          critical = c("simulation", "resample", "welch"),
                          type = c("segmentation", "single"), alpha = 0.05,
                          robust = FALSE, ...) {
  need_pkg("fChange")
  # Forwarded to the engine, which reported a bad value from deep inside
  # itself -- "missing value where TRUE/FALSE needed", "negative length
  # vectors are not allowed", "NAs in foreign function call" and the like,
  # none of which names the argument. Measured across all 64 wrapper
  # argument slots; these are the ones that needed it.
  validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE, max_open = TRUE)
  statistic <- cpt_match_arg(statistic)
  critical <- cpt_match_arg(critical)
  type <- cpt_match_arg(type)
  validate_flag(robust, "robust")
  fchange_run(x, method = if (robust) "robustmean" else "mean",
              statistic = statistic, critical = critical, type = type,
              alpha = alpha, change_in = "mean",
              method_name = "fmean", call = match.call(), ...)
}

#' Functional covariance changepoints
#'
#' Wraps \code{fChange::fchange()} for changes in the covariance operator,
#' eigenstructure or trace of a functional time series: the changes that
#' leave the mean curve untouched.
#'
#' @inheritParams fmean_wrapper
#' @param target What to test: \code{"covariance"} (default), \code{"trace"},
#'   \code{"eigenjoint"} or \code{"eigensingle"}. This is also by far the
#'   biggest lever on run time (see the timing section below), and note
#'   that the four answer different questions, so a cheaper one is a
#'   different test rather than a faster route to the same answer.
#' @return A \code{ggcpt} object with \code{change_in = "covariance"}. Multivariate input is
#'   reduced to \strong{one series per observation by taking the
#'   cross-sectional mean} of the columns, and that is the series stored on
#'   the result: \code{autoplot()} draws it, \code{tidy()}'s
#'   \code{cp_value} reads it, and \code{$segments$param_estimate} and
#'   \code{augment()}'s \code{.fitted}/\code{.resid} are computed from it.
#'   It is not any one column of the input. The full input is kept in
#'   \code{$data_wide} for \code{autoplot(type = "coordinates")}.
#'
#'   For a covariance change this matters when reading the plot: a change in
#'   the covariance structure need not move the cross-sectional mean at all,
#'   so \code{autoplot()} can legitimately show changepoint rules on a
#'   series with no visible change in it. That is the detector working, not
#'   misfiring; use \code{autoplot(type = "coordinates")} to see the
#'   columns the change is in.
#' @section How long this takes:
#' \strong{Minutes, not seconds, on a series of a hundred points}: by a
#' wide margin the most expensive engine in the package, and slow enough
#' that a first call looks like a hung session. Timed on one Linux x86-64
#' machine, against \code{\link{fmean_wrapper}()} on the identical input
#' so the comparison is the same package and the same data:
#'
#' \tabular{lrr}{
#'   \strong{input} \tab \strong{fmean} \tab \strong{fcov} \cr
#'   \eqn{n = 60}, \eqn{p = 5}  \tab 4.5 s \tab \strong{316 s} \cr
#'   \eqn{n = 120}, \eqn{p = 5} \tab 2.9 s \tab \strong{598 s}
#' }
#'
#' The cost is roughly linear in the number of time points and it is in the
#' engine's own estimation rather than in this wrapper. It is, however,
#' dominated by \code{target}, which the rest of this section used to deny.
#' Measured at \eqn{n = 60}, \eqn{p = 6}, \code{M = 50} on one Linux
#' x86-64 machine:
#'
#' \tabular{lrl}{
#'   \strong{target} \tab \strong{time} \tab \strong{changepoints found} \cr
#'   \code{"covariance"} (default) \tab \strong{477 s} \tab none \cr
#'   \code{"eigenjoint"}  \tab 21.7 s \tab none \cr
#'   \code{"eigensingle"} \tab 21.7 s \tab none \cr
#'   \code{"trace"}       \tab \strong{2.1 s} \tab 16, 30, 38
#' }
#'
#' So the default is some two hundred times the cost of \code{"trace"}, and
#' the example below uses \code{"trace"} for that reason. Read that as a
#' choice of test and not as a free speedup: the trace is a scalar summary
#' of the covariance operator, so it is a weaker instrument that happens to
#' be cheap, and the row above is one series rather than a comparison of
#' power. If a covariance change matters and the full operator test is the
#' one you want, budget for it.
#'
#' Two practical consequences either way: size the call before starting it,
#' and do not put the default in a loop: a twelve-replicate study at
#' \eqn{n = 120} is two hours. Another machine will give different
#' absolute numbers; the ratios are the part to plan around.
#' The \dQuote{Benchmarks} article compares the engines that do scale.
#' @references
#' \insertRef{aue2020covariance}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("fChange", quietly = TRUE)
#' \donttest{
#' set.seed(2026)
#' # 60 curves observed at 10 points each; the spread grows after the 30th
#' X <- matrix(rnorm(60 * 10), nrow = 60)
#' X[31:60, ] <- X[31:60, ] * 3
#' fcov_wrapper(X, target = "trace", M = 50)
#' }
#' @family changepoint engines
fcov_wrapper <- function(x,
                         target = c("covariance", "trace", "eigenjoint",
                                    "eigensingle"),
                         statistic = c("Tn", "Mn"),
                         critical = c("simulation", "resample", "welch"),
                         type = c("segmentation", "single"), alpha = 0.05,
                         ...) {
  need_pkg("fChange")
  # fmean_wrapper() checks this and fcov did not: `alpha = 2` failed inside
  # the engine with "NA/NaN argument", which fchange_run() then blamed on
  # the grid resolution, and `alpha = -1` ran and reported no changepoints.
  validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE, max_open = TRUE)
  target <- cpt_match_arg(target)
  statistic <- cpt_match_arg(statistic)
  critical <- cpt_match_arg(critical)
  type <- cpt_match_arg(type)
  fchange_run(x, method = target, statistic = statistic, critical = critical,
              type = type, alpha = alpha, change_in = "covariance",
              method_name = "fcov", call = match.call(), ...)
}

# Internal: shared fChange plumbing. The engine narrates its search to the
# console and returns either a data frame of (location, pvalue) or NULL when
# nothing is found, so both are normalised here.
#' @noRd
fchange_run <- function(x, method, statistic, critical, type, alpha,
                        change_in, method_name, call, ...) {
  validate_data(x)
  X <- as_mv_matrix(x)
  if (ncol(X) < 2) {
    cpt_abort("`", method_name, "` needs functional observations: one row per ",
              "time point and one column per grid location. `x` has a single ",
              "column, which is a scalar series; see cpt_methods() for the ",
              "univariate engines.", class = "wrong_dimension")
  }
  n <- nrow(X)
  data_vec <- as.numeric(rowMeans(X))

  # fChange takes curves down the columns (grid x time).
  #
  # Exactly two columns satisfy the ncol >= 2 guard above and can still be
  # too coarse a grid for the basis expansion: fChange then stops with base
  # R's "subscript out of bounds", which names neither the argument nor the
  # shape. Re-measured per engine at 60 time points, because this helper is
  # shared and the two do NOT behave alike: `fcov` fails at two columns and
  # returns a fit at three, four and six, while `fmean` returns a fit at two
  # as well. So the guard above cannot be raised to cover the fcov case
  # without refusing grids that fmean handles. The upstream message is
  # passed through verbatim rather than replaced -- the grid is the usual
  # cause, not the only one.
  # A change in the mean function or the covariance operator is unchanged by
  # rescaling every grid value by one constant, but fChange's estimates are
  # not numerically: measured on pure noise, `fcov` found 104 changepoints
  # in 120 curves at a millionth of the units and none at unit scale, and
  # `fmean`'s answer moved with the units too. The curves are divided by
  # their overall spread before the engine sees them; the result keeps the
  # data as given.
  spread <- stats::sd(as.numeric(X))
  Xs <- if (is.finite(spread) && spread > 0) X / spread else X
  fit <- tryCatch(
    {
      utils::capture.output(
        f <- fChange::fchange(t(Xs), method = method, statistic = statistic,
                              critical = critical, type = type,
                              alpha = alpha, ...)
      )
      f
    },
    error = function(e) {
      cpt_abort("`", method_name, "` failed on ", n, " time point(s) x ",
                ncol(X), " grid point(s). fChange reported: ",
                conditionMessage(e), ". A functional observation is a curve ",
                 "sampled on a grid, so `x` ", "wants one column per grid ",
                 "location; a handful of columns is ", "usually too coarse ",
                 "for the basis expansion.", class = "engine_error")
    }
  )

  loc <- integer(0)
  pval <- numeric(0)
  # The p-value vector's length was taken on trust when the engine supplied
  # one, so a mismatch recycled or truncated it silently and p-values
  # attached to the WRONG changepoints. as_ggcpt() refuses exactly this by
  # name for a user-supplied column; the same rule belongs here.
  pval_for <- function(v, loc) {
    if (is.null(v)) return(rep(NA_real_, length(loc)))
    v <- as.numeric(v)
    if (length(v) == length(loc)) return(v)
    cpt_warn("`", method_name, "` returned ", length(v), " p-value(s) for ",
             length(loc), " changepoint(s), so they cannot be matched up ",
             "and are dropped rather than recycled onto the wrong ",
             "locations.", class = "dropped_input")
    rep(NA_real_, length(loc))
  }
  if (is.data.frame(fit) && nrow(fit) > 0) {
    loc <- as.integer(fit$location)
    pval <- pval_for(fit[["pvalue"]], loc)
  } else if (is.list(fit) && !is.null(fit$location)) {
    loc <- as.integer(fit$location)
    pval <- pval_for(fit[["pvalue"]], loc)
  }
  keep <- !is.na(loc)
  loc <- loc[keep]; pval <- pval[keep]
  ord <- order(loc)
  loc <- loc[ord]; pval <- pval[ord]
  # `type = "single"` is one test, and the engine returns the place where its
  # statistic peaks whether or not the test rejects. On pure noise that came
  # back as a changepoint at 67 with a p-value of 0.94 beside it. A test that
  # does not reject reports none, as pettitt, buishand and snht do; where it
  # peaked is kept in the diagnostics.
  candidate <- NULL
  if (type == "single" && length(loc)) {
    candidate <- list(single_test = tibble::tibble(cp = loc, p_value = pval,
                                                   alpha = alpha))
    ok <- !is.na(pval) & pval <= alpha
    loc <- loc[ok]; pval <- pval[ok]
  }

  ggcpt_build(
    data_vec, loc,
    method = method_name,
    change_in = change_in,
    penalty = list(type = "alpha", value = alpha),
    fit = fit,
    call = call,
    extra_cp_cols = if (length(loc) > 0) list(p_value = pval),
    data_wide = mv_data_wide(X),
    diagnostics = candidate
  )
}

#' Robust depth-based changepoints for functional and multivariate data
#'
#' Wraps \pkg{KWCChangepoint} (Ramsay and Chenouri): the functional
#' Kruskal-Wallis covariance test, which ranks observations by statistical
#' \emph{depth} and segments on the ranks. Because it never touches the
#' values themselves it is insensitive to heavy tails and outlying curves,
#' which is exactly where the moment-based functional tests degrade.
#'
#' @param x A numeric matrix or data frame with one row per observation
#'   (time point) and one column per grid location or coordinate.
#' @param algorithm \code{"fkwc"} (default; pruned exact linear time over the
#'   depth ranks) or \code{"dwbs"} (depth-based wild binary segmentation).
#' @param depth Depth function. For \code{"fkwc"} one of \code{"RPD"}
#'   (default), \code{"FM"}, \code{"LTR"}, \code{"FMd"}, \code{"RPDd"}; for
#'   \code{"dwbs"} one of \code{"spat"}, \code{"hs"}, \code{"mahal"},
#'   \code{"mahal75"}.
#' @param change_in Reported change type: \code{"covariance"} (default) or
#'   \code{"distribution"}. The test is sensitive to both; this only labels
#'   the result.
#' @param seed Optional seed: the random-projection depths and the wild
#'   binary segmentation both randomise. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param ... Additional arguments passed to the engine.
#' @return A \code{ggcpt} object. Multivariate input is
#'   reduced to \strong{one series per observation by taking the
#'   cross-sectional mean} of the columns, and that is the series stored on
#'   the result: \code{autoplot()} draws it, \code{tidy()}'s
#'   \code{cp_value} reads it, and \code{$segments$param_estimate} and
#'   \code{augment()}'s \code{.fitted}/\code{.resid} are computed from it.
#'   It is not any one column of the input. The full input is kept in
#'   \code{$data_wide} for \code{autoplot(type = "coordinates")}.
#' @references
#' \insertRef{ramsay2024kwc}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("KWCChangepoint", quietly = TRUE)
#' set.seed(2026)
#' X <- matrix(rnorm(100 * 20), nrow = 100)
#' X[51:100, ] <- X[51:100, ] * 3
#' kwc_wrapper(X, seed = 1)
#' @family changepoint engines
kwc_wrapper <- function(x, algorithm = c("fkwc", "dwbs"), depth = NULL,
                        change_in = c("covariance", "distribution"),
                        seed = NULL, ...) {
  need_pkg("KWCChangepoint")
  algorithm <- cpt_match_arg(algorithm)
  change_in <- cpt_match_arg(change_in)
  validate_data(x)
  X <- as_mv_matrix(x)
  # The engine fails on a single column with a message that names nothing
  # ("dim(X) must have a positive length"), while ocd, geomcp, fmean, fcov and
  # fabisearch all name the requirement. Match them.
  if (ncol(X) < 2) {
    cpt_abort("Method `kwc` is high-dimensional and needs at least two ",
              "coordinates, but `x` has ", ncol(X), ". See cpt_methods() for ",
               "univariate methods.", class = "wrong_dimension")
  }
  data_vec <- as.numeric(rowMeans(X))
  local_seed(seed)

  if (is.null(depth)) {
    depth <- if (algorithm == "fkwc") "RPD" else "spat"
  }
  fit <- if (algorithm == "fkwc") {
    KWCChangepoint::fkwc(X, depth = depth, ...)
  } else {
    suppressWarnings(KWCChangepoint::dwbs(X, depth = depth, ...))
  }
  cp <- sort(as.integer(fit$changepoints))
  cp <- cp[!is.na(cp)]

  ggcpt_build(
    data_vec, cp,
    method = "kwc",
    change_in = change_in,
    penalty = list(type = algorithm, value = NA_real_),
    fit = fit,
    call = match.call(),
    data_wide = mv_data_wide(X)
  )
}

#' Network-structure changepoints via non-negative matrix factorisation
#'
#' Wraps \code{fabisearch::detect.cps()} (Ondrus, Olds and Cribben, 2024):
#' factorised binary search for changes in the \emph{network structure} of a
#' high-dimensional series. Each candidate split is scored by how much better
#' a rank-\eqn{r} non-negative matrix factorisation fits the two halves
#' separately than together, and significance is assessed by permutation.
#'
#' @param x A non-negative numeric matrix or data frame with rows as time
#'   points and columns as nodes. Non-negativity is a hard requirement of
#'   NMF, not a preference; see the section below.
#' @param min_dist Minimum distance between changepoints. Defaults to
#'   \code{35} (the engine's default), lowered automatically when the series
#'   is too short for it.
#' @param n_runs NMF runs per candidate split. Defaults to \code{50}.
#' @param n_reps Replicates on each side of the significance test: the
#'   split is refitted \code{n_reps} times and the rows permuted
#'   \code{n_reps} times. Defaults to \code{100}; at least \code{2}, because
#'   the test compares two samples of this size.
#' @param alpha Significance level applied to the p-value each candidate
#'   split receives. Defaults to \code{0.05}. That p-value is a two-sample
#'   test of the refitted losses against the permuted ones (a t-test unless
#'   \code{testtype} is passed through \code{...}), adjusted by
#'   Benjamini-Hochberg across the candidate splits. It is not a permutation
#'   p-value, so it has no \code{1 / n_reps} floor; the exact rank tests
#'   (\code{testtype = "wilcox"} or \code{"ks"}) do have one, and the
#'   wrapper warns when it is above \code{alpha}.
#' @param rank NMF rank, a positive whole number. \code{NULL} estimates it
#'   with \code{fabisearch::opt.rank()}, which is expensive; supplying a rank
#'   is much faster.
#' @param n_core Cores for the permutation stage. Defaults to \code{1}.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param ... Additional arguments passed to \code{fabisearch::detect.cps()}.
#'
#' @section Non-negativity, cost, and the attached namespace:
#' Three practical notes. (1) NMF is undefined for negative entries, so this
#' wrapper refuses them rather than letting the engine fail deep inside a
#' factorisation; shift or rescale the series first if it has negatives.
#' (2) It is by far the most expensive engine here (\code{n_runs} times
#' \code{n_reps} factorisations per candidate split), so the defaults are
#' lowered in the examples. The engine's own progress output is suppressed,
#' so a long call is silent until it returns. (3) \pkg{fabisearch} calls
#' \pkg{NMF}'s multi-run machinery, which resolves helpers through the
#' search path and fails with "none of the packages are loaded" when
#' \pkg{NMF} is merely loaded; this wrapper therefore attaches \pkg{NMF} for
#' the duration of the call and detaches it again afterwards.
#'
#' @return A \code{ggcpt} object with \code{change_in = "network"}. Multivariate input is
#'   reduced to \strong{one series per observation by taking the
#'   cross-sectional mean} of the columns, and that is the series stored on
#'   the result: \code{autoplot()} draws it, \code{tidy()}'s
#'   \code{cp_value} reads it, and \code{$segments$param_estimate} and
#'   \code{augment()}'s \code{.fitted}/\code{.resid} are computed from it.
#'   It is not any one column of the input. The full input is kept in
#'   \code{$data_wide} for \code{autoplot(type = "coordinates")}.
#' @references
#' \insertRef{ondrus2024fabisearch}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("fabisearch", quietly = TRUE)
#' \donttest{
#' # A change in *structure*, not in scale: two latent factors drive
#' # different halves of the node set before and after the change.
#' # The settings keep the example short: every candidate split costs
#' # n_runs x n_reps factorisations. Use the defaults on real data.
#' set.seed(2026)
#' block <- function(n, cols) {
#'   f <- abs(stats::rnorm(n)) + 0.5
#'   Y <- matrix(abs(stats::rnorm(n * 5)) * 0.2 + 0.1, n, 5)
#'   Y[, cols] <- Y[, cols] + f
#'   Y
#' }
#' Y <- rbind(block(12, 1:2), block(12, 3:5))
#' fabisearch_wrapper(Y, min_dist = 10, n_runs = 1, n_reps = 2,
#'                    alpha = 0.25, rank = 2)
#' }
#' @family changepoint engines
# The example is at its floor. `n_reps = 1` fails inside fabisearch ("not
# enough 'x' observations": the permutation test needs two), and a smaller
# matrix is not reliably cheaper, because the search then evaluates more
# splits relative to `min_dist` (2 x 10 at min_dist = 8 took 6.6 s, this one
# 5 to 6 s in a fresh session).
fabisearch_wrapper <- function(x, min_dist = 35, n_runs = 50, n_reps = 100,
                               alpha = NULL, rank = NULL, n_core = 1,
                               seed = NULL, ...) {
  # Recorded before need_pkg(): loading fabisearch is itself what attaches
  # Biobase and BiocGenerics, so a baseline taken afterwards contains them
  # and they are never given back.
  before_path <- search()
  on.exit({
    for (pkg in setdiff(search(), before_path)) {
      try(detach(pkg, character.only = TRUE, unload = FALSE), silent = TRUE)
    }
  }, add = TRUE)
  need_pkg("fabisearch")
  reject_renamed_args(list(...), "fabisearch")
  validate_data(x)
  X <- as_mv_matrix(x)
  n <- nrow(X)
  if (any(X < 0)) {
    cpt_abort("`fabisearch` factorises the series with non-negative matrix ",
              "factorisation, which is undefined for negative values (",
              sum(X < 0), " of ", length(X), " entries are negative). Shift ",
               "or rescale the ", "series first.", class = "input_error")
  }
  # NMF also rejects an all-zero row, and the engine's own message names
  # neither the rows nor the reason. Catching it here keeps the wrapper's
  # preconditions in one place.
  zero_rows <- which(rowSums(X) == 0)
  if (length(zero_rows) > 0) {
    cpt_abort("`fabisearch` cannot factorise a series with an all-zero time ",
              "point: row", if (length(zero_rows) > 1) "s " else " ",
              paste(utils::head(zero_rows, 5), collapse = ", "),
              if (length(zero_rows) > 5) ", ..." else "", " (",
              length(zero_rows), " of ", nrow(X), ") ",
              if (length(zero_rows) > 1) "sum" else "sums", " to zero. Drop ",
               "those rows or add a small positive offset.",
              class = "input_error")
  }
  data_vec <- as.numeric(rowMeans(X))
  validate_scalar(min_dist, "min_dist", min = 2)
  min_dist <- min(as.integer(min_dist), max(2L, floor(n / 3)))
  # n_reps = 1 used to run the whole search and then fail inside the
  # significance test with base R's "not enough 'x' observations".
  validate_scalar(n_runs, "n_runs", min = 1)
  validate_scalar(n_reps, "n_reps", min = 2)
  validate_scalar(n_core, "n_core", min = 1)
  # NMF refuses a rank below 1 itself, but only after this call has
  # attached NMF and its Bioconductor stack; refuse it here, by this
  # argument's name, before any of that.
  if (!is.null(rank)) {
    validate_scalar(rank, "rank", min = 1)
    if (rank != round(rank)) {
      cpt_abort("`rank` must be a whole number of NMF components (got ", rank,
                ").", class = "bad_argument")
    }
  }
  if (!is.null(alpha)) {
    validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE,
                    max_open = TRUE)
  }
  level <- alpha %||% 0.05
  # The engine scores each split by a two-sample test of `n_reps` refitted
  # losses against `n_reps` permuted ones, a t-test unless `testtype` says
  # otherwise, then BH-adjusts across the splits. This used to be read as a
  # permutation p-value with a 1 / n_reps floor, which the t-test does not
  # have: the warning fired on the documented example (`n_reps = 2`,
  # `alpha = 0.25`) and said no split could be significant, and the call
  # then returned one. The exact rank tests do have a floor, the smallest
  # one-sided p-value for two untied samples of n_reps, and below it no
  # split can be significant whatever the data. Checked before the search
  # rather than after it, since the search is the expensive part.
  testtype <- list(...)[["testtype"]] %||% "t-test"
  if (testtype %in% c("wilcox", "ks")) {
    p_floor <- 1 / choose(2 * n_reps, n_reps)
    if (p_floor > level) {
      cpt_warn("With `testtype = \"", testtype, "\"` and `n_reps = ", n_reps,
               "` the smallest attainable p-value is ", format(p_floor),
               ", which is above `alpha = ", format(level), "`, so no split ",
               "can be significant whatever the data. Raise `n_reps` or ",
               "`alpha`, or use the default t-test.", class = "warning")
    }
  }
  local_seed(seed)

  # See the "attached namespace" note in the docs. The on.exit above gives
  # back everything this call attached -- NMF, its Depends, and the
  # foreach/doParallel/doRNG stack the engine registers -- where detaching
  # NMF alone left eight packages on the caller's search path.
  if (!"package:NMF" %in% search()) {
    suppressPackageStartupMessages(attachNamespace("NMF"))
  }

  # The engine prints its search progress, loads foreach and rngtools with
  # a "Loading required package" message each, and with ncore = 1 foreach
  # warns once per call that no parallel backend is registered. None of it
  # is information the caller asked for; a genuine warning still gets
  # through.
  # The engine's %dorng% runs on whatever foreach has registered, so a
  # registration left pointing at a stopped cluster failed here with
  # "invalid connection"; kcpRS left exactly that, and kcp_wrapper() now
  # gives it back. With `n_core > 1` the engine registers a backend of its
  # own, which is undone here the same way.
  utils::capture.output(
    suppressPackageStartupMessages(withCallingHandlers(
      fit <- with_foreach_restored(
        fabisearch::detect.cps(X, mindist = min_dist, nruns = n_runs,
                               nreps = n_reps, alpha = alpha,
                               rank = rank, ncore = n_core, ...)),
      warning = function(w) {
        if (grepl("no parallel backend registered", conditionMessage(w),
                  fixed = TRUE)) {
          invokeRestart("muffleWarning")
        }
      }
    ))
  )

  # `change_points$stat_test` has TWO shapes, and confusing them is a silent
  # wrong answer either way:
  #   alpha = NULL  -> each candidate split's (BH-adjusted) p-value, so
  #                    the wrapper thresholds it;
  #   alpha = <num> -> the engine has already thresholded, and the column is
  #                    a logical verdict.
  # Reading the logical form as a number turns FALSE into 0, which clears
  # any p-value threshold -- so every candidate the search ever proposed
  # would come back as a changepoint. Branch on the type.
  cps <- fit$change_points
  cp <- if (is.data.frame(cps) && nrow(cps) > 0) {
    st <- cps$stat_test
    keep <- if (is.logical(st)) {
      !is.na(st) & st
    } else {
      pv <- suppressWarnings(as.numeric(st))
      if (all(is.na(pv))) rep(TRUE, nrow(cps)) else !is.na(pv) & pv <= level
    }
    sort(as.integer(cps$T[keep]))
  } else {
    integer(0)
  }
  cp <- cp[!is.na(cp)]

  ggcpt_build(
    data_vec, cp,
    method = "fabisearch",
    change_in = "network",
    penalty = list(
      type = if (is.null(alpha)) "split test p <=" else "engine alpha",
      value = level
    ),
    fit = fit,
    call = match.call(),
    data_wide = mv_data_wide(X)
  )
}
