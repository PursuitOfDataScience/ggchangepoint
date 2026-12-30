#' Changepoint accuracy metrics
#'
#' Computes standard accuracy metrics comparing predicted changepoints to
#' ground truth, including precision/recall/F1 with margin, covering metric,
#' Hausdorff distance, adjusted Rand index, annotation error, and MAE/RMSE
#' of matched locations.
#'
#' @param pred Predicted changepoint indices (integer vector), or a
#'   \code{ggcpt} fit, whose changepoints and length are used. A
#'   \code{\link{cpt_monitor}()} object is accepted with a warning: its
#'   alarm times are \emph{detection} times, which lag each change by the
#'   detection delay, so the location metrics score the delay as an error;
#'   \code{\link{cpt_delay}()} is the evaluation built for a monitor.
#' @param truth Ground truth changepoint indices (integer vector).
#' @param n Length of the series. Taken from \code{pred} when it is a fit or
#'   a monitor.
#' @param margin Tolerance margin for matching (default 5).
#'
#' @details Precision/recall use a one-to-one matching: each truth may be
#' claimed by at most one prediction. As many pairs as possible within
#' \code{margin} are matched, and among the matchings of that size the one
#' with the smallest total distance is used, so a prediction that is exactly
#' right is never passed over for one that is merely close. The covering metric
#' follows van den Burg and Williams (2020): the prediction-side partition is
#' always well defined, so an empty \code{pred} scores the covering of the
#' trivial single-segment partition rather than 0.
#'
#' @section Degenerate cases, and which way each metric resolves them:
#' Three of the twelve columns are ratios with a zero denominator when one
#' side is empty, and the row does not resolve them all the same way, so the
#' conventions are worth stating rather than inferring from a benchmark
#' table:
#' \itemize{
#'   \item \strong{Both empty.} The segmentation is exactly right:
#'     \code{precision}, \code{recall}, \code{f1}, \code{covering} and
#'     \code{rand_index} are all 1 and \code{annotation_error} is 0. (A
#'     metric that scored this 0 was a 0.4.0 bug.)
#'   \item \strong{One side empty.} \code{precision} and \code{recall} are
#'     \emph{0} rather than \code{NA} (finding nothing where there was a
#'     change, and finding a change where there was none, both score badly),
#'     and so is \code{f1}. \code{rand_index} is 0 for the same reason.
#'   \item \strong{Nothing matched.} \code{hausdorff},
#'     \code{mae_matched} and \code{rmse_matched} are \code{NA}, because
#'     they are distances and there is no pair to measure. They are also
#'     \code{NA} whenever either side is empty. This is the one place the
#'     row mixes conventions: an all-wrong answer gives
#'     \code{f1 = 0} and \code{mae_matched = NA} in the same row.
#'     \code{\link{cpt_benchmark}()} treats an \code{NA} as the worst rank
#'     rather than dropping it.
#' }
#' An index outside \code{1..(n - 1)} is dropped with a warning: locations
#' follow the \code{"left"} convention, and an out-of-range one would
#' corrupt the partition metrics rather than merely miss.
#'
#' @return A tibble with one row and the columns below. \dQuote{Higher} and
#'   \dQuote{lower} mark which direction is better, the same directions
#'   \code{\link{cpt_benchmark}()} ranks by.
#'   \describe{
#'     \item{\code{n}, \code{n_pred}, \code{n_truth}}{the series length
#'       and the two changepoint counts, after out-of-range indices are
#'       dropped.}
#'     \item{\code{precision}, \code{recall}, \code{f1}}{higher is
#'       better. The fraction of predictions that matched a truth, the
#'       fraction of truths that were matched, and their harmonic mean,
#'       all under the one-to-one matching within \code{margin}, so they
#'       score \emph{whether} a change was found, not how precisely it was
#'       located.}
#'     \item{\code{covering}}{higher is better, in \eqn{[0, 1]}. The
#'       segmentation covering metric: each true segment's best Jaccard
#'       overlap with a predicted segment, averaged weighted by segment
#'       length. Unlike F1 it needs no margin and degrades smoothly with
#'       location error. It has a \strong{floor}: an empty prediction
#'       scores about \eqn{1/(K+1)} for \eqn{K} true changepoints (0.5
#'       for one change in the middle), so covering is not comparable across
#'       problems with different \eqn{K} and should not be averaged over
#'       them.
#'       \code{\link{cpt_benchmark}()} ranks within each dataset instead
#'       for exactly that reason.}
#'     \item{\code{covering_floor}, \code{covering_scaled}}{the covering
#'       an empty prediction scores on this truth (the sum of the squared
#'       true segment shares, \eqn{1/(K+1)} when the segments are equal),
#'       and covering rescaled so that the floor is 0 and a perfect
#'       segmentation 1, \eqn{(covering - floor)/(1 - floor)}: comparable
#'       across problems with different \eqn{K}. \code{NA} when
#'       \eqn{K = 0}, where the floor is already 1.}
#'     \item{\code{hausdorff}}{lower is better, in observations. The
#'       largest distance from any changepoint on either side to the nearest
#'       one on the other: a worst-case location error, so one badly placed
#'       changepoint dominates it.}
#'     \item{\code{rand_index}}{higher is better. The \emph{adjusted}
#'       Rand index between the two segment labellings: 1 for identical
#'       partitions, 0 for chance agreement, and negative for worse than
#'       chance.}
#'     \item{\code{annotation_error}}{lower is better. \strong{A count
#'       difference only}: \code{abs(n_pred - n_truth)}. It says nothing
#'       about location, so a segmentation with the right \emph{number} of
#'       changepoints in entirely the wrong \emph{places} scores a perfect
#'       0. Read it beside \code{covering} or \code{hausdorff}, never
#'       alone.}
#'     \item{\code{mae_matched}, \code{rmse_matched}}{lower is better, in
#'       observations. Mean absolute and root-mean-square location error over
#'       the matched pairs only, so they describe how well the changepoints
#'       that were found are placed and ignore the ones that were missed.
#'       \code{NA} when nothing matched.}
#'   }
#'   \code{precision}, \code{recall} and \code{f1} are
#'   \strong{thresholded} at \code{margin}: a changepoint off by
#'   \code{margin} counts as found and one off by \code{margin + 1} as
#'   missed, so they can move from 1 to 0 on a one-observation change.
#'   \code{covering}, \code{hausdorff}, \code{rand_index} and the matched
#'   errors are continuous in the location.
#' @seealso \code{\link{cpt_metrics_annotated}()} for scoring against
#'   multiple annotators, and \code{\link{cpt_benchmark}()} to run a
#'   method-by-dataset grid on these metrics.
#' @export
#'
#' @examples
#' cpt_metrics(c(100, 200), c(100, 200), n = 300)
#' cpt_metrics(c(101, 205), c(100, 200), n = 300, margin = 5)
cpt_metrics <- function(pred, truth, n = NULL, margin = 5) {

  from <- metric_prediction(pred, n)
  pred <- from$pred
  n <- from$n
  if (is.null(n)) {
    cpt_abort("`n` (the series length) is required when `pred` is a vector ",
              "of locations.", class = "bad_argument")
  }
  # The sort below drops a missing location silently, so `truth = NA` was
  # scored as "no true changepoints": precision 0 against nothing, no word.
  n_missing <- sum(is.na(pred)) + sum(is.na(truth))
  if (n_missing > 0L) {
    cpt_warn("Dropping ", n_missing, " missing changepoint location(s) from ",
             "`pred` and `truth`.", class = "dropped_input")
  }
  pred <- as_cp_locations(pred, "pred", sort = TRUE)
  truth <- as_cp_locations(truth, "truth", sort = TRUE)
  validate_scalar(n, "n", min = 1)
  validate_scalar(margin, "margin", min = 0)
  n <- as.integer(n)

  # Changepoints follow the "left" convention, so valid locations are
  # 1..(n-1); out-of-range entries would corrupt the partition metrics.
  bad_pred <- pred[pred < 1 | pred >= n]
  bad_truth <- truth[truth < 1 | truth >= n]
  if (length(bad_pred) > 0 || length(bad_truth) > 0) {
    cpt_warn("Dropping changepoint indices outside 1..(n-1): ",
             paste(unique(c(bad_pred, bad_truth)), collapse = ", "),
             class = "dropped_input")
    pred <- pred[pred >= 1 & pred < n]
    truth <- truth[truth >= 1 & truth < n]
  }

  m <- match_changepoints(pred, truth, margin)
  tp <- nrow(m)

  both_empty <- length(pred) == 0 && length(truth) == 0
  precision <- if (both_empty) 1 else if (length(pred) == 0) 0 else tp / length(pred)
  recall    <- if (both_empty) 1 else if (length(truth) == 0) 0 else tp / length(truth)
  f1        <- if (precision + recall == 0) 0 else 2 * precision * recall / (precision + recall)

  covering <- calc_covering(pred, truth, n)
  hausdorff <- calc_hausdorff(pred, truth)
  rand_index <- calc_adjusted_rand(pred, truth, n)
  annotation_error <- abs(length(pred) - length(truth))

  if (tp > 0) {
    errors <- abs(m$pred - m$truth)
    mae_matched <- mean(errors)
    rmse_matched <- sqrt(mean(errors^2))
  } else {
    mae_matched <- NA_real_
    rmse_matched <- NA_real_
  }

  # The covering an empty prediction gets: the sum of the squared true
  # segment shares, which is 1/(K+1) when the K + 1 segments are equal.
  floor_cov <- calc_covering(integer(0), truth, n)
  tibble::tibble(
    n = n,
    n_pred = length(pred),
    n_truth = length(truth),
    precision = precision,
    recall = recall,
    f1 = f1,
    covering = covering,
    covering_floor = floor_cov,
    covering_scaled = if (floor_cov < 1) {
      (covering - floor_cov) / (1 - floor_cov)
    } else {
      NA_real_
    },
    hausdorff = hausdorff,
    rand_index = rand_index,
    annotation_error = annotation_error,
    mae_matched = mae_matched,
    rmse_matched = rmse_matched
  )
}

#' Multi-annotator evaluation
#'
#' The covering and F1 scores of the Turing Change Point Dataset benchmark
#' (van den Burg and Williams 2020), for one prediction against several
#' annotators, so a number computed here can be set beside the ones in that
#' paper.
#'
#' @param pred Predicted changepoint indices, or a \code{ggcpt} fit (see
#'   \code{\link{cpt_metrics}()}).
#' @param annotations A list of ground-truth annotation vectors.
#' @param n Length of the series; taken from \code{pred} when it is a fit.
#' @param margin Tolerance margin (default 5).
#'
#' @section How the scores are defined:
#' These are the definitions of the benchmark's own \code{metrics.py}, and
#' they are not averages of \code{\link{cpt_metrics}()} over annotators:
#' \itemize{
#'   \item \strong{Precision} is the share of predictions matched by a
#'     changepoint that \emph{any} annotator marked, so disagreeing with one
#'     annotator while agreeing with another is not a false positive.
#'   \item \strong{Recall} is computed for each annotator and averaged, so
#'     finding what only one annotator marked is rewarded in proportion.
#'   \item \strong{F1} is the harmonic mean of those two.
#'   \item The start of the series, position 0, is added to the prediction
#'     and to every annotator, which keeps all of it defined when somebody
#'     marked nothing.
#'   \item \strong{Covering} is the average over annotators of the covering
#'     metric in \code{\link{cpt_metrics}()}.
#' }
#' Up to version 0.8.0 the first three were averages of the per-annotator
#' scores, which is stricter wherever annotators disagree: a prediction
#' that agrees with one of three annotators scored 0.33 where the benchmark
#' gives 0.91.
#'
#' @return A tibble with one row: \code{n}, \code{n_annotators},
#'   \code{n_pred}, \code{precision}, \code{recall}, \code{f1} and
#'   \code{covering}.
#'
#'   \strong{This is a narrower table than \code{\link{cpt_metrics}()}
#'   returns}, so a call moved from one to the other loses columns:
#'   \code{n_truth} (there is no single truth), and the location metrics
#'   \code{hausdorff}, \code{mae_matched}, \code{rmse_matched},
#'   \code{rand_index} and \code{annotation_error}.
#'
#'   The three distance metrics are omitted for a reason worth stating,
#'   because it is not obvious: they are \code{NA} whenever an annotator
#'   shares no matched pair with the prediction, so averaging them would
#'   quietly divide by fewer annotators than \code{n_annotators} reports.
#'   Measured on three annotators against one prediction
#'   (\code{list(c(100, 200), integer(0), 150)} at \eqn{n = 300}),
#'   \code{mae_matched} was available for \strong{one} of the three and
#'   \code{hausdorff} for two, while \code{f1} and \code{covering} were
#'   finite for all three. Score those per annotator with
#'   \code{\link{cpt_metrics}()} and combine them yourself if you want
#'   them, so the divisor is yours to choose.
#'
#'   \code{covering} and \code{f1} are the pair the benchmark reports;
#'   \code{precision} and \code{recall} come along as F1's parts.
#' @references
#' van den Burg, G. J. J. and Williams, C. K. I. (2020). An evaluation of
#' change point detection algorithms. arXiv:2003.06222.
#' @seealso \code{\link{cpt_metrics}()} for the full single-truth table
#'   and what each column means.
#' @export
#' @examples
#' # two annotators who disagree slightly about where the change is
#' cpt_metrics_annotated(c(100, 200),
#'                       annotations = list(c(98, 200), c(100, 203)),
#'                       n = 300, margin = 5)
cpt_metrics_annotated <- function(pred, annotations, n = NULL, margin = 5) {
  from <- metric_prediction(pred, n)
  pred <- from$pred
  n <- from$n
  if (is.null(n)) {
    cpt_abort("`n` (the series length) is required when `pred` is a vector ",
              "of locations.", class = "bad_argument")
  }

  # A `ggcpt` is a list, so it would be read as a set of annotators and its
  # own fields scored one by one.
  if (is_ggcpt(annotations)) {
    cpt_abort("`annotations` takes changepoint indices, not a `ggcpt` object. ",
              "Pass the locations instead, e.g. `fit$changepoints$cp` or ",
              "`tidy(fit)$cp`.", class = "bad_type")
  }
  # A data frame IS a list, so `cpt_metrics_annotated(pred, tidy(fit), n)`
  # read each COLUMN as an annotator -- scoring `cp_value`, which holds raw
  # data values, as changepoint locations. It emitted "Dropping changepoint
  # indices outside 1..(n-1)" and then produced plausible-looking numbers.
  # cpt_metrics() refuses a data frame for either argument.
  if (is.data.frame(annotations)) {
    cpt_abort("`annotations` is a data frame, and a data frame is a list, so ",
              "each COLUMN would be read as one annotator's changepoints. Pass ",
              "a list of index vectors, one per annotator, e.g. ",
              "`split(df$cp, df$annotator)` or `list(df$cp)`.",
              class = "bad_argument")
  }
  # With no annotators there is nothing to average, and the arithmetic below
  # does not notice: `do.call(rbind, list())` is NULL, `NULL$n_pred[1]` is
  # NULL, tibble() drops a NULL argument, and the caller got a one-row
  # tibble with the `n_pred` column MISSING, four NA metrics and four base-R
  # warnings about a non-numeric argument to mean().
  if (length(annotations) == 0L) {
    cpt_abort("`annotations` is empty, so there is no ground truth to score ",
              "against. Pass one vector of changepoint indices per annotator, ",
              "e.g. `annotations = list(c(98, 200), c(100, 203))`.",
              class = "bad_argument")
  }
  if (!is.list(annotations)) {
    annotations <- list(annotations)
  }
  # Checked here as well as inside cpt_metrics(), so the message names the
  # argument the caller actually passed rather than the loop variable.
  annotations <- lapply(annotations, as_cp_locations, arg = "annotations",
                        sort = TRUE)

  results <- lapply(annotations, function(truth) {
    cpt_metrics(pred, truth, n, margin)
  })

  avg <- do.call(rbind, results)
  # The same range rule cpt_metrics() just applied (and warned about).
  inside <- function(v) v[v >= 1 & v < n]
  f <- benchmark_f1(inside(as_cp_locations(pred, "pred", sort = TRUE)),
                    lapply(annotations, inside), margin)

  tibble::tibble(
    # As cpt_metrics() reports it: an integer whether it came from the
    # caller or from the fit.
    n = as.integer(n),
    n_annotators = length(annotations),
    n_pred = avg$n_pred[1],
    precision = f[["precision"]],
    recall = f[["recall"]],
    f1 = f[["f1"]],
    covering = mean(avg$covering, na.rm = TRUE)
  )
}

# Internal: the benchmark's F-measure (TCPDBench, analysis/scripts/metrics.py,
# f_measure() with alpha = 0.5). Its locations are 0-based first observations
# of a new segment, which is the same number as our 1-based last observation
# of the old one, so its index 0 is 0 here too. Its matching is greedy
# over the true locations, each taking the closest free prediction; in
# increasing order here, where the original follows a Python set's order.
#' @noRd
benchmark_f1 <- function(pred, annotations, margin) {
  X <- sort(unique(c(0, pred)))
  sets <- lapply(annotations, function(a) sort(unique(c(0, a))))
  n_matched <- function(truth) {
    free <- rep(TRUE, length(X))
    for (tau in truth) {
      d <- abs(X - tau)
      d[!free] <- Inf
      j <- which.min(d)
      if (d[j] <= margin) free[j] <- FALSE
    }
    sum(!free)
  }
  precision <- n_matched(sort(unique(unlist(sets)))) / length(X)
  recall <- mean(vapply(sets, function(s) n_matched(s) / length(s),
                        numeric(1)))
  # Neither can be 0: position 0 is in every set.
  c(precision = precision, recall = recall,
    f1 = 2 * precision * recall / (precision + recall))
}

#' Evaluation visualization
#'
#' Overlays predictions and ground truth on the series with tolerance windows,
#' colouring true positives, false positives, and misses. Uses the same
#' one-to-one matching as \code{\link{cpt_metrics}()}, so the plot and the
#' metrics agree.
#'
#' @param pred Predicted changepoint indices, or a \code{ggcpt} fit (whose
#'   changepoints and series are used).
#' @param truth Ground truth changepoint indices.
#' @param data_vec The original data vector (for context). Taken from
#'   \code{pred} when it is a fit.
#' @param margin Tolerance margin (default 5).
#'
#' @return A ggplot object.
#' @export
#' @family plotting
#' @examples
#' set.seed(2026)
#' x <- c(rnorm(100), rnorm(100, 5))
#' fit <- cpt_detect(x, method = "pelt")
#' ggcpt_eval(fit$changepoints$cp, truth = 100, data_vec = x)
ggcpt_eval <- function(pred, truth, data_vec = NULL, margin = 5) {

  # cpt_metrics() validates `margin` and this plot is meant to agree with
  # it; a negative margin also draws its tolerance rectangles inside out
  # (xmin > xmax).
  validate_scalar(margin, "margin", min = 0)
  if (is_ggcpt(pred)) {
    data_vec <- data_vec %||% pred$data$value
    pred <- pred$changepoints$cp
  }
  if (is.null(data_vec)) {
    cpt_abort("`data_vec` (the series) is required when `pred` is a vector ",
              "of locations.", class = "bad_argument")
  }
  pred <- as_cp_locations(pred, "pred", sort = TRUE)
  truth <- as_cp_locations(truth, "truth", sort = TRUE)

  data_tbl <- tibble::tibble(
    index = seq_along(data_vec),
    value = as.numeric(data_vec)
  )

  # One-to-one matching, shared with cpt_metrics()
  m <- match_changepoints(pred, truth, margin)
  pred_class <- ifelse(pred %in% m$pred, "TP", "FP")
  truth_class <- ifelse(truth %in% m$truth, "TP", "FN")

  pred_df <- tibble::tibble(x = pred, type = pred_class)
  fn_df <- tibble::tibble(x = truth[truth_class == "FN"],
                          type = rep("FN", sum(truth_class == "FN")))

  yrange <- diff(range(data_vec, na.rm = TRUE))
  if (yrange == 0) yrange <- 1
  ymin <- min(data_vec, na.rm = TRUE) - 0.1 * yrange
  ymax <- max(data_vec, na.rm = TRUE) + 0.1 * yrange

  p <- ggplot2::ggplot(data_tbl, ggplot2::aes(index, value)) +
    ggplot2::geom_line() +
    ggplot2::labs(x = "Index", y = "Value", title = "Changepoint Evaluation")

  # Add tolerance windows around truth
  for (t in truth) {
    p <- p + ggplot2::annotate("rect",
      xmin = t - margin, xmax = t + margin,
      ymin = ymin, ymax = ymax,
      fill = "green", alpha = 0.1
    )
  }

  # Vertical lines for predictions (TP/FP) and misses (FN), all mapped to
  # `type` so the legend shows every class that appears.
  lines_df <- rbind(pred_df, fn_df)
  if (nrow(lines_df) > 0) {
    lines_df <- dplyr::mutate(lines_df, .ymin = ymin, .ymax = ymax)
    p <- p + ggplot2::geom_linerange(
      data = lines_df,
      ggplot2::aes(x = x, ymin = .ymin, ymax = .ymax, color = type,
                   linetype = type),
      inherit.aes = FALSE, linewidth = 1
    )
  }

  # The manual scales only make sense once something is mapped to `type`;
  # adding them to a plot with no prediction and no miss makes ggplot warn
  # ("No shared levels found ...") on what is a perfectly good evaluation.
  if (nrow(lines_df) == 0) return(p)

  p +
    ggplot2::scale_color_manual(
      values = c(TP = "blue", FP = "orange", FN = "red"),
      labels = c(TP = "True Positive", FP = "False Positive", FN = "Miss"),
      name = "type"
    ) +
    ggplot2::scale_linetype_manual(
      values = c(TP = "solid", FP = "solid", FN = "dashed"),
      labels = c(TP = "True Positive", FP = "False Positive", FN = "Miss"),
      name = "type"
    )
}


# Internal helpers --------------------------------------------------------

# One-to-one matching of predictions to truths within a margin.
#' @noRd
match_changepoints <- function(pred, truth, margin) {
  m <- match_locations(pred, truth, margin)
  data.frame(pred = pred[m$pred], truth = truth[m$truth])
}

# Internal: the largest one-to-one matching within `margin`, and among those
# the one with the smallest total distance, as row numbers into `pred` and
# `truth`. Up to 0.8.0 predictions were scanned in order and took the
# earliest free truth in range. That gives the largest matching too, but the
# wrong pairs: with 96 and 100 predicted and a truth at 100, it paired 96,
# so an exact hit was scored as a miss of 4 (and, for events, an event on
# the changepoint itself was listed as one the detector did not find).
#
# For points on a line some best matching never crosses, so a dynamic
# programme over the two sorted sets finds it. `lean` moves the distances
# used to choose between pairs, never the margin: cpt_annotate_events() uses
# it to break ties toward the observation after a changepoint.
#' @noRd
match_locations <- function(pred, truth, margin, lean = 0) {
  op <- order(pred)
  ot <- order(truth)
  p <- pred[op]
  tr <- truth[ot]
  out_p <- integer(0)
  out_t <- integer(0)
  if (length(p) && length(tr)) {
    # Points further apart than `margin` cannot be matched across the gap,
    # which cuts the line into short independent stretches.
    pts <- sort(c(p, tr))
    cuts <- c(-Inf, pts[which(diff(pts) > margin) + 1L])
    gp <- split(seq_along(p), findInterval(p, cuts))
    gt <- split(seq_along(tr), findInterval(tr, cuts))
    for (g in intersect(names(gp), names(gt))) {
      m <- match_stretch(p[gp[[g]]], tr[gt[[g]]], margin, lean)
      out_p <- c(out_p, op[gp[[g]][m$pred]])
      out_t <- c(out_t, ot[gt[[g]][m$truth]])
    }
  }
  o <- order(pred[out_p], truth[out_t])
  list(pred = out_p[o], truth = out_t[o])
}

#' @noRd
match_stretch <- function(p, tr, margin, lean) {
  m <- length(p)
  k <- length(tr)
  # A pair is worth more than any total distance, so more pairs always win.
  worth <- (margin + abs(lean) + 1) * min(m, k) + 1
  best <- numeric(k)
  move <- matrix(as.raw(0), m, k)
  for (i in seq_len(m)) {
    gain <- ifelse(abs(p[i] - tr) <= margin,
                   worth - abs(p[i] - tr + lean), -Inf)
    new <- cummax(pmax(best, c(0, best[-k]) + gain))
    move[i, ] <- as.raw(ifelse(new == best, 0L,
                               ifelse(new == c(0, new[-k]), 1L, 2L)))
    best <- new
  }
  i <- m
  j <- k
  out_p <- integer(0)
  out_t <- integer(0)
  while (i > 0L && j > 0L) {
    step <- as.integer(move[i, j])
    if (step == 2L) {
      out_p <- c(i, out_p)
      out_t <- c(j, out_t)
    }
    if (step != 1L) i <- i - 1L
    if (step != 0L) j <- j - 1L
  }
  list(pred = out_p, truth = out_t)
}

calc_covering <- function(pred, truth, n) {
  # Both partitions are always well defined: an empty changepoint set is the
  # trivial single-segment partition, not a zero score.
  truth_breaks <- sort(unique(c(0, truth, n)))
  pred_breaks <- sort(unique(c(0, pred, n)))

  b_start <- pred_breaks[-length(pred_breaks)] + 1
  b_end <- pred_breaks[-1]

  covering <- 0
  for (i in seq_len(length(truth_breaks) - 1)) {
    a_start <- truth_breaks[i] + 1
    a_end <- truth_breaks[i + 1]
    a_len <- a_end - a_start + 1

    # Only prediction segments that actually overlap this truth segment can
    # win: a disjoint pair has intersection 0, so its Jaccard is 0, and both
    # partitions tile 1..n so at least one overlapping segment always exists.
    # Both break vectors are sorted, so the overlapping range is two
    # findInterval() lookups. Scanning every prediction segment for every
    # truth segment instead made the metric quadratic -- 7.5 s for 3000
    # changepoints, against a few hundredths here -- for identical numbers.
    j_lo <- findInterval(a_start - 1, b_end) + 1L
    j_hi <- findInterval(a_end, b_start)
    if (j_lo > j_hi) next

    j <- j_lo:j_hi
    inter <- pmax(0, pmin(a_end, b_end[j]) - pmax(a_start, b_start[j]) + 1)
    union <- pmax(a_end, b_end[j]) - pmin(a_start, b_start[j]) + 1
    covering <- covering + a_len * max(inter / union)
  }

  covering / n
}

calc_hausdorff <- function(pred, truth) {
  if (length(pred) == 0 || length(truth) == 0) return(NA_real_)

  d1 <- max(vapply(pred, function(p) min(abs(p - truth)), numeric(1)))
  d2 <- max(vapply(truth, function(t) min(abs(t - pred)), numeric(1)))
  max(d1, d2)
}

calc_adjusted_rand <- function(pred, truth, n) {
  # Build segment labelling vectors
  pred_labels <- label_segments(pred, n)
  truth_labels <- label_segments(truth, n)

  # Contingency table
  tbl <- table(pred_labels, truth_labels)
  n_points <- sum(tbl)

  if (n_points <= 1) return(1)

  # Sum of combinations
  sum_comb <- function(x) sum(x * (x - 1) / 2)

  a <- sum_comb(rowSums(tbl))
  b <- sum_comb(colSums(tbl))
  index <- sum_comb(tbl)

  expected <- a * b / sum_comb(n_points)
  max_index <- (a + b) / 2

  # Identical partitions (including two trivial ones) have a degenerate
  # denominator; they agree perfectly. Any other case uses the ARI formula
  # directly: index == expected is chance-level agreement (ARI 0), not 1.
  if (abs(max_index - expected) < 1e-15) return(1)

  (index - expected) / (max_index - expected)
}

label_segments <- function(cp, n) {
  cp <- cp[cp >= 1 & cp < n]
  breaks <- sort(unique(c(0, cp, n)))
  labels <- rep(seq_len(length(breaks) - 1), diff(breaks))
  labels
}

# Internal: the prediction a metric scores. A fit is scored on its
# changepoints and its own length; a monitor on its alarm times, with the
# caveat that they are detection times. `cpt_metrics(fit, truth)` used to
# reach as.integer() on a list and fail with "'list' object cannot be
# coerced to type 'integer'", although every other tool in the package
# takes the fit.
#' @noRd
metric_prediction <- function(pred, n) {
  if (is_ggcpt(pred)) {
    return(list(pred = pred$changepoints$cp, n = n %||% nrow(pred$data)))
  }
  if (inherits(pred, "ggcpt_monitor")) {
    cpt_warn("`pred` is a monitor, so it is scored on its alarm times, which ",
             "are detection times: each lags its change by the detection ",
             "delay, and the location metrics count that delay as error. ",
             "cpt_delay() evaluates a monitor on delay and false alarms, ",
             "which is what an alarm time measures.", class = "warning")
    return(list(pred = pred$alarms$time, n = n %||% max(pred$t, 1L)))
  }
  list(pred = pred, n = n)
}
