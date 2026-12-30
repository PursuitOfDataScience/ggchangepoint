# ---------------------------------------------------------------------------
# How many changes are beyond doubt.
#
# Every detector returns a number of changepoints and none says how many of
# them the data insist on. An upper bound needs assumptions (a change can
# always be too small to see); a lower bound needs only that observations
# between two changes are exchangeable (Hore and Ramdas, 2026).
#
# For K changes to be compatible with the data there must be a way to cut the
# series into K + 1 stretches none of which shows a change of its own. Each
# stretch is tested by a rank scan whose null distribution depends on its
# length and on nothing else, the p-values are combined, and the most
# favourable cut is found by dynamic programming. The p-values are combined
# by their minimum, where the paper takes Fisher's product: a product dilutes
# one clear change among many quiet stretches. With five changes of three
# standard deviations in 300 observations the product found 3.06 of them on
# average and the minimum all five.
# ---------------------------------------------------------------------------

#' How many changes are certain
#'
#' A lower confidence bound on the number of changes in a series: the
#' smallest number compatible with the data, whatever their distribution. It
#' uses no model, no penalty and no noise estimate, so it is the number to
#' set beside a detector's answer when someone asks how many of its
#' changepoints would survive scrutiny.
#'
#' The only assumption is that observations between two changes are
#' exchangeable: their order carries no information. Independent
#' observations with one distribution are, whatever that distribution, heavy
#' tails and counts included. Autocorrelated observations are not, and the
#' bound is then too high; a warning of class
#' \code{ggchangepoint_dependence} says when the series looks like that.
#'
#' The bound says how many changes there are, not where. It is a lower
#' bound: changes too small, or too close to one another, to be certain
#' about are not counted, so a detector that reports more is not thereby
#' wrong.
#'
#' Changes are looked for on a grid of about 100 steps, and the few
#' observations between two grid points where a change could lie are left
#' out, so the guarantee does not depend on the grid.
#'
#' @section How often it is wrong:
#' In 2,000 series of 200 observations without a change, the 95\% bound was
#' above zero in 4.0\% of them for Gaussian noise, 4.2\% for Student t noise
#' with two degrees of freedom, 4.0\% for Cauchy noise and 4.6\% for Poisson
#' counts with many ties (\code{\link{cpt_calibration}}). With three changes
#' of two standard deviations in Gaussian noise it was above three in 0.6\%
#' and equal to three in 96\%.
#'
#' @param x A numeric vector or time series, or a \code{ggcpt} fit: then its
#'   number of changepoints is set beside the bound.
#' @param level Confidence level. Defaults to \code{0.95}: the bound exceeds
#'   the true number of changes in at most 5\% of series.
#' @param score What counts as a change: \code{"location"} (the default), a
#'   stretch whose values are higher or lower than before, or \code{"both"},
#'   location or spread, at some cost in power for location.
#' @param seed Seed for breaking ties between equal observations, which is
#'   done at random. Without ties the answer does not depend on it.
#' @return A \code{ggcpt_count_bound} object: a list with \code{bound},
#'   \code{level}, \code{p_values} (a tibble with the p-value of "there are
#'   exactly this many changes", \code{n_changes}, \code{p_value} and
#'   \code{ruled_out}, up to the bound), \code{score}, \code{n}, and
#'   \code{method} and \code{n_reported} from the fit, if one was given.
#'   \code{tidy()} returns \code{p_values}, \code{glance()} one row, and
#'   \code{autoplot()} draws the p-values against the number of changes.
#' @references
#' \insertRef{hore2026count}{ggchangepoint}
#' @seealso \code{\link{cpt_test_null}()} for a test of no change at all,
#'   \code{\link{cpt_stability}()} for which of a fit's changepoints come
#'   back on resampled data.
#' @export
#' @family inference
#' @examples
#' set.seed(1)
#' x <- c(rnorm(40), rnorm(40, 3), rnorm(40))
#' cpt_count_bound(x)
#' cpt_count_bound(cpt_detect(x, method = "pelt"))
cpt_count_bound <- function(x, level = 0.95, score = c("location", "both"),
                            seed = NULL) {
  score <- cpt_match_arg(score)
  validate_scalar(level, "level", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  fit <- NULL
  if (is_ggcpt(x)) {
    if (n_coordinates(x) > 1L) {
      cpt_abort("`cpt_count_bound()` is for one series; this fit has ",
                n_coordinates(x), " coordinates.", class = "wrong_dimension")
    }
    fit <- x
    v <- x$data$value[!is.na(x$data$value)]
  } else {
    s <- as_cpt_series(x)
    if (NCOL(s$values) > 1L) {
      cpt_abort("`cpt_count_bound()` is for one series; `x` has ",
                NCOL(s$values), " columns.", class = "wrong_dimension")
    }
    v <- as.numeric(as.matrix(s$values))
  }
  validate_data(v)
  n <- length(v)
  if (!is_constant(v)) {
    rho <- level_noise(v)$rho
    if (looks_dependent(rho, n)) {
      cpt_warn("The observations are autocorrelated around the series' own ",
               "levels (", format(round(rho, 2)), " at lag one). The bound ",
               "assumes that their order carries no information, so it is ",
               "too high.", class = "dependence",
               data = list(autocorrelation = rho))
    }
  }
  local_seed(seed)
  # One random order for the whole series breaks every tie, so within any
  # stretch the ranks are a random permutation and the table holds.
  ord <- order(v, stats::runif(n))
  r <- integer(n)
  r[ord] <- seq_len(n)
  p <- count_bound_p(r, 1 - level, score)
  k <- length(p) - 1L
  structure(
    list(bound = k, level = level,
         p_values = tibble::tibble(n_changes = 0:k, p_value = p,
                                   ruled_out = p <= 1 - level),
         score = score, n = n,
         method = if (is.null(fit)) NA_character_ else scalar_chr(fit$method),
         n_reported = if (is.null(fit)) NA_integer_ else
           nrow(fit$changepoints)),
    class = "ggcpt_count_bound")
}

# Internal: the p-value of "exactly K changes" for K = 0, 1, ... up to the
# first that is above `alpha`. `r` is the series' ranks, without ties.
#' @noRd
count_bound_p <- function(r, alpha, score, step = NULL) {
  n <- length(r)
  step <- step %||% max(1L, ceiling(n / 100))
  b <- unique(c(seq(0L, n, by = step), n))
  q <- length(b)
  # p[i, j]: does the stretch from b[i] to b[j] look like one segment?
  p <- matrix(1, q, q)
  for (i in seq_len(q - 1L)) {
    for (j in (i + 1L):q) {
      m <- b[j] - b[i]
      if (m < 5L) next
      p[i, j] <- rank_scan_tail(
        rank_scan(rank(r[(b[i] + 1L):b[j]]), score), m, score)
    }
  }
  # best[j]: the largest smallest p-value over the ways to cut the first
  # b[j] observations into the current number of stretches. A change lies
  # somewhere in one grid cell, and that cell belongs to neither side.
  best <- p[1L, ]
  out <- numeric(0)
  k <- 0L
  repeat {
    pk <- 1 - (1 - min(1, best[q]))^(k + 1)
    out <- c(out, pk)
    if (pk > alpha || k >= q - 2L) return(out)
    nxt <- rep(0, q)
    for (j in 2:q) {
      i <- seq_len(j - 1L)
      nxt[j] <- max(pmin(best[i], p[cbind(i + 1L, j)]))
    }
    best <- nxt
    k <- k + 1L
  }
}

# Internal: the largest standardised rank sum over the splits of a stretch,
# and with "both" of squared centred ranks (Mood's statistic) as well. At
# least two observations on each side.
#' @noRd
rank_scan <- function(r, score) {
  m <- length(r)
  k <- 2:(m - 2L)
  s <- cumsum(r)[k]
  size <- as.numeric(k) * (m - k)
  t <- max(abs(s - k * (m + 1) / 2) / sqrt(size * (m + 1) / 12))
  if (score == "location") return(t)
  a <- (r - (m + 1) / 2)^2
  mean_a <- (m^2 - 1) / 12
  var_a <- m * (m + 1) * (m^2 - 4) / 180
  max(t, max(abs(cumsum(a)[k] - k * mean_a) / sqrt(var_a * size / m)))
}

# Internal: how often a stretch of `m` exchangeable observations scans at
# `stat` or above, from the table data-raw/rank_scan_table.R builds. A length
# between two rows uses the longer one (the largest of more splits is
# larger), and a statistic between two points the lower one, so both err on
# the safe side.
#' @noRd
rank_scan_tail <- function(stat, m, score) {
  row <- match(TRUE, rank_scan_table$length >= m,
               nomatch = length(rank_scan_table$length))
  at <- findInterval(stat + 1e-9, rank_scan_table$at)
  if (at == 0L) 1 else rank_scan_table[[score]][row, at]
}

#' @rdname cpt_count_bound
#' @param object A \code{ggcpt_count_bound} object.
#' @param ... Ignored.
#' @export
print.ggcpt_count_bound <- function(x, ...) {
  pct <- paste0(format(100 * x$level), "%")
  what <- if (x$score == "both") " in level or spread" else " in level"
  s <- function(k) if (k == 1L) "" else "s"
  cat("ggcpt_count_bound (n = ", x$n, ")\n", sep = "")
  cat(if (x$bound == 0L) {
    paste0("No change", what, " is certain: the data are compatible with ",
           "none (", pct, ").\n")
  } else {
    paste0("At least ", x$bound, " change", s(x$bound), what, " (", pct,
           " confidence).\n")
  })
  if (!is.na(x$n_reported)) {
    k <- x$n_reported
    cat("`", x$method, "` reports ", k, ": ", if (k < x$bound) {
      "fewer than the data show.\n"
    } else if (k == x$bound) {
      "none beyond what is certain.\n"
    } else {
      paste0(k - x$bound, " more than ", if (x$bound == 1L) "is" else "are",
             " certain.\n")
    }, sep = "")
  }
  invisible(x)
}

#' @rdname cpt_count_bound
#' @export
tidy.ggcpt_count_bound <- function(x, ...) {
  x$p_values
}

#' @rdname cpt_count_bound
#' @export
glance.ggcpt_count_bound <- function(x, ...) {
  tibble::tibble(bound = x$bound, level = x$level, score = x$score, n = x$n,
                 method = x$method, n_reported = x$n_reported)
}

#' @rdname cpt_count_bound
#' @export
autoplot.ggcpt_count_bound <- function(object, ...) {
  d <- object$p_values
  ggplot2::ggplot(d, ggplot2::aes(n_changes, p_value)) +
    ggplot2::geom_hline(yintercept = 1 - object$level, linetype = "dashed",
                        colour = "grey40") +
    ggplot2::geom_segment(ggplot2::aes(xend = n_changes, yend = 0),
                          linewidth = 0.7) +
    ggplot2::geom_point(ggplot2::aes(shape = ruled_out), size = 2.6,
                        fill = "white") +
    ggplot2::scale_shape_manual(
      values = c(`TRUE` = 21, `FALSE` = 19),
      labels = c(`TRUE` = "ruled out", `FALSE` = "compatible"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = function(l) {
      unique(round(pretty(l)))
    }) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = "Number of changes", y = "p-value",
                  title = paste0("At least ", object$bound, " change",
                                 if (object$bound != 1L) "s"),
                  subtitle = paste0("Dashed: ", format(1 - object$level),
                                    ", below which a number is ruled out")) +
    theme_ggcpt()
}
