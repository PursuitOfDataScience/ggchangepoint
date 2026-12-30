# ---------------------------------------------------------------------------
# "No changepoints detected" is not an answer.
#
# An empty result means one of two things that call for opposite actions:
# the series is stable, or the analysis had no power to see a change of the
# size that matters. The package knew enough to tell them apart
# (cpt_min_detectable() answers the second question) and said neither. It
# also offered no test of the question an empty answer raises, "is there a
# change anywhere at all?", which is better posed than any test of a
# located change because nothing was selected.
# ---------------------------------------------------------------------------

#' Test for a change anywhere in a series
#'
#' A test of the global null hypothesis "the series has no changepoint",
#' the question an empty detection raises. Nothing is located first, so
#' nothing is selected, and the p-value means what it says.
#'
#' @param x A numeric series, or a \code{ggcpt} fit (its series is used).
#' @param method Which test:
#'   \describe{
#'     \item{\code{"cusum"}}{(the default) the CUSUM test for a change in
#'       mean: the largest standardised cumulative-sum deviation, referred to
#'       the Kolmogorov distribution of the supremum of a Brownian bridge.
#'       \code{variance} says how the noise is measured.}
#'     \item{\code{"pettitt"}}{Pettitt's rank test, distribution-free, for a
#'       shift in location (approximate p-value).}
#'     \item{\code{"supF"}}{Andrews' sup-F structural change test for a
#'       change in mean, with 15\% trimming, through \pkg{strucchange}.}
#'   }
#' @param index Optional time index for a bare series.
#' @param variance The noise scale of the CUSUM test:
#'   \describe{
#'     \item{\code{"longrun"}}{(the default) the long-run variance, which is
#'       what the CUSUM of autocorrelated noise varies by. It is estimated
#'       from an autoregression of up to order five, fitted to the residuals
#'       around the series' own levels.}
#'     \item{\code{"segment"}}{the variance around those levels, for
#'       independent observations.}
#'     \item{\code{"selfnorm"}}{no estimate at all: the statistic is divided
#'       by the variability of the cumulative sums on either side of the
#'       split (Shao and Zhang, 2010), from which the noise scale and its
#'       dependence cancel.}
#'   }
#' @return A tibble with one row: \code{method}, \code{statistic},
#'   \code{p_value}, \code{location} (where the statistic peaks: the most
#'   likely changepoint, reported for orientation only), \code{n},
#'   \code{selection_adjusted} (\code{TRUE}), \code{variance} (\code{NA}
#'   for the tests that take none) and \code{autocorrelation} (at lag one,
#'   around the series' own levels), plus \code{location_index} when there
#'   is a time index.
#' @section How well it holds its level:
#' How often each test rejected at a nominal 5\% in 2,000 series without a
#' change:
#' \itemize{
#'   \item Independent observations, normal or with the heavy tails of a
#'     \eqn{t} distribution on two or three degrees of freedom: between 2\%
#'     and 6\% for every test, at every length from 30 to 600. A standard
#'     deviation that doubles half way raises that to at most 8\%, and to
#'     10\% for \code{"supF"}.
#'   \item Autocorrelated observations, 200 of them with a lag-one
#'     correlation of 0.6: 6\% for \code{variance = "longrun"} and 7\% for
#'     \code{"selfnorm"}, against 68\% for \code{"segment"}, 58\% for
#'     \code{"pettitt"} and 65\% for \code{"supF"}. Those three warn (class
#'     \code{ggchangepoint_dependence}) when the series looks dependent.
#'   \item Short series leave little to measure the dependence by: with 60
#'     such observations \code{"longrun"} rejected 16\% and
#'     \code{"selfnorm"} 13\%. Below about 100 correlated observations ask
#'     for a smaller p-value than usual.
#' }
#' \code{"selfnorm"} sees only a change that lasts. A shift of three
#' standard deviations over the middle third of the series was never found
#' by it, at any length, where the other tests found it nearly always: the
#' return raises the variability it divides by.
#' @references
#' \insertRef{shao2010testing}{ggchangepoint}
#'
#' \insertRef{andrews1993tests}{ggchangepoint}
#' @seealso \code{\link{cpt_null_power}()} for what an empty answer could
#'   have detected, \code{\link{cpt_test_at}()} for a pre-specified date.
#' @export
#' @family inference
#' @examplesIf requireNamespace("strucchange", quietly = TRUE)
#' set.seed(1)
#' cpt_test_null(rnorm(200))
#' shifted <- c(rnorm(100), rnorm(100, 0.6))
#' cpt_test_null(shifted, method = "pettitt")
#' cpt_test_null(shifted, method = "supF")
cpt_test_null <- function(x, method = c("cusum", "pettitt", "supF"),
                          index = NULL,
                          variance = c("longrun", "segment", "selfnorm")) {
  method <- cpt_match_arg(method)
  if (!missing(variance) && method != "cusum") {
    cpt_abort("`variance` is the noise scale of the CUSUM test; `method = \"",
              method, "\"` has its own.", class = "bad_argument")
  }
  variance <- cpt_match_arg(variance)
  observed <- NULL
  if (is_ggcpt(x)) {
    if (n_coordinates(x) > 1L) {
      cpt_abort("`cpt_test_null()` tests one series; this fit has ",
                n_coordinates(x), " coordinates.",
                class = "wrong_dimension")
    }
    v <- x$data$value
    idx <- x$index
    # A fit made with `na_action = "omit"` keeps its gaps; the tests run on
    # the observed values and the peak is reported in original positions.
    if (anyNA(v)) {
      observed <- which(!is.na(v))
      v <- v[observed]
      idx <- if (!is.null(idx)) idx[observed] else NULL
    }
  } else {
    s <- as_cpt_series(x, index = index)
    if (is.matrix(s$values) || is.data.frame(s$values)) {
      cpt_abort("`cpt_test_null()` tests one series; `x` has several ",
                "columns.", class = "wrong_dimension")
    }
    v <- as.numeric(s$values)
    idx <- s$index
  }
  validate_data(v)
  n <- length(v)
  rho <- NA_real_
  res <- if (is_constant(v)) {
    # No variation, so nothing to test: CUSUM divided 0 by 0 and returned no
    # row at all, and sup-F reported p = 1e-05 for a flat line.
    list(method = switch(method, cusum = cusum_label(variance),
                         pettitt = "Pettitt rank test",
                         supF = "sup-F (Andrews, 15% trimming)"),
         statistic = 0, p_value = 1, location = NA_integer_)
  } else {
    noise <- level_noise(v, dependent = !(method == "cusum" &&
                                            variance == "segment"))
    rho <- noise$rho
    switch(method,
      cusum = cusum_test(v, variance, noise),
      pettitt = pettitt_test(v),
      supF = supf_test(v)
    )
  }
  warn_dependent_null(method, variance, rho, n)
  location <- as.integer(res$location)
  if (!is.null(observed) && !is.na(location)) {
    location <- observed[location]
  }
  scale <- if (method == "cusum") variance else NA_character_
  out <- tibble::tibble(method = res$method, statistic = res$statistic,
                        p_value = res$p_value, location = location,
                        n = n, selection_adjusted = TRUE,
                        variance = scale, autocorrelation = rho)
  if (!is.null(idx) && is.finite(res$location)) {
    out$location_index <- idx[res$location]
  }
  out
}

#' @noRd
cusum_test <- function(v, variance = "longrun",
                       noise = level_noise(v, variance != "segment")) {
  n <- length(v)
  if (variance == "selfnorm") {
    path <- selfnorm_path(v)
    k <- which.max(path)
    return(list(method = cusum_label(variance), statistic = path[k],
                p_value = selfnorm_tail(path[k], n), location = k))
  }
  s <- abs(cumsum(v - mean(v))[-n])
  k <- which.max(s)
  sigma <- sqrt(noise[[variance]])
  stat <- if (is.finite(sigma) && sigma > 0) s[k] / (sigma * sqrt(n)) else Inf
  list(method = cusum_label(variance), statistic = stat,
       p_value = kolmogorov_tail(stat), location = k)
}

#' @noRd
cusum_label <- function(variance) {
  switch(variance,
    longrun = "CUSUM (Kolmogorov limit, long-run variance)",
    segment = "CUSUM (Kolmogorov limit)",
    selfnorm = "Self-normalised CUSUM (Shao and Zhang)")
}

# Internal: tell the caller when the test they chose assumes independent
# observations and the series does not look it.
#' @noRd
warn_dependent_null <- function(method, variance, rho, n) {
  assumes <- method != "cusum" || variance == "segment"
  if (!assumes || !looks_dependent(rho, n)) return(invisible(FALSE))
  cpt_warn("The observations are autocorrelated around the series' own ",
           "levels (", format(round(rho, 2)), " at lag one), and this test ",
           "assumes they are independent, so it rejects too often. ",
           if (method == "cusum") {
             "`variance = \"longrun\"`"
           } else {
             "`method = \"cusum\"`, with its default variance,"
           }, " allows for it.", class = "dependence",
           data = list(autocorrelation = rho))
  invisible(TRUE)
}

# Internal: is a lag-one correlation of `rho` around the levels of `n`
# observations worth a warning? The bar is two standard errors of that of
# independent noise, and never below 0.05: in a long series a correlation
# of 0.02 is significant and changes nothing.
#' @noRd
looks_dependent <- function(rho, n) {
  isTRUE(rho > max(2 / sqrt(n), 0.05))
}

# ---- how large is the noise? -----------------------------------------------

# Internal: the noise variance of a series around its own levels, without
# being told where the levels change: `segment`, for independent
# observations, and `longrun`, the variance of sqrt(n) times their mean when
# they depend on one another. A list, with the lag-one autocorrelation
# `rho` and the number of `splits`.
#
# A test for "any change" needs its noise from residuals around the change
# it is testing for, or a real change passes for noise and hides itself. One
# split is not enough. With a level that rises and returns, one split leaves
# a change in the residuals, a change left in looks like strong dependence,
# and the CUSUM with a long-run variance then never rejected: 0 of 2,000
# series with levels 0, 3, 0, at 120 to 600 observations. So the levels are
# searched for (binary splits, each at the largest CUSUM of its segment) and
# the data choose how many.
#
# The choice is between two explanations of the same wandering, more levels
# or more dependence, so both are fitted: the autoregression is refitted for
# every number of levels, and a level has to earn 2.5 log(n) on the scale of
# its AICc. At 2 log(n) short correlated series are split too readily (15%
# false rejections at AR(0.6), n = 60); at 3 log(n) five alternating changes
# in 120 observations are found in half the series instead of nine tenths.
# A split counts as three parameters: its two levels, and that its place was
# chosen.
#' @noRd
level_noise <- function(v, dependent = TRUE) {
  fits <- level_fits(v, dependent)
  # Never fewer than one: the statistic has a split of its own. (Below 8
  # observations there is no room for one, and the variance around the mean
  # errs on the safe side.)
  if (length(fits) > 1L) fits <- fits[-1L]
  fits[[which.min(vapply(fits, `[[`, numeric(1), "score"))]]
}

# Internal: the residuals of `v` around 0, 1, ... levels found by binary
# splits, each with the autoregression fitted to it and its score (smaller
# is better).
#' @noRd
level_fits <- function(v, dependent = TRUE, max_splits = 8L) {
  n <- length(v)
  order_max <- if (dependent) min(5L, n %/% 12L) else 0L
  path <- level_path(v, max(1L, min(max_splits, n %/% 15L)))
  lapply(seq_along(path), function(i) {
    g <- findInterval(seq_len(n), path[[i]], left.open = TRUE)
    score_residuals(v - stats::ave(v, g), i - 1L, order_max, g)
  })
}

#' @noRd
score_residuals <- function(e, splits, order_max, group = NULL) {
  f <- ar_long_run(e, order_max, 3L * splits)
  f$e <- e
  f$group <- group
  f$splits <- splits
  f$score <- f$score + 2.5 * splits * log(length(e))
  f$score0 <- f$score0 + 2.5 * splits * log(length(e))
  f
}

# Internal: the segment boundaries (0 and n included) after 0, 1, ...,
# `splits` binary splits, each made where it reduces the residual sum of
# squares most.
#' @noRd
level_path <- function(v, splits) {
  n <- length(v)
  shortest <- max(4L, n %/% 20L)
  best_split <- function(a, b) {
    m <- b - a
    if (m < 2L * shortest) return(c(gain = 0, at = NA))
    k <- shortest:(m - shortest)
    y <- v[(a + 1L):b]
    # as.numeric(): the product of two integers overflows at 100,000.
    gain <- cumsum(y - mean(y))[k]^2 * m / (as.numeric(k) * (m - k))
    w <- which.max(gain)
    c(gain = gain[w], at = a + k[w])
  }
  out <- list(c(0L, n))
  segs <- list(c(0L, n))
  cand <- list(best_split(0L, n))
  for (j in seq_len(splits)) {
    w <- which.max(vapply(cand, `[[`, numeric(1), "gain"))
    if (cand[[w]][["gain"]] <= 0) break
    at <- as.integer(cand[[w]][["at"]])
    ends <- segs[[w]]
    segs[[w]] <- c(ends[1L], at)
    segs[[length(segs) + 1L]] <- c(at, ends[2L])
    cand[[w]] <- best_split(ends[1L], at)
    cand[[length(cand) + 1L]] <- best_split(at, ends[2L])
    out[[j + 1L]] <- sort(c(out[[j]], at))
  }
  out
}

# Internal: residual and long-run variance of `e`, residuals around levels
# that cost `used` parameters. The long-run variance is that of the
# autoregression (order 1 to `order_max`, by AICc) that fits `e` best:
# innovation variance over (1 - sum of coefficients)^2. The sum is biased
# down in a short series, by about (1 + 3r) per parameter over n (Marriott
# and Pope, 1954, for one level and one lag), and squared in a denominator
# that is what made short correlated series reject; it is corrected for the
# levels too. Never below the plain variance: negative dependence would
# make the test sharper, on the strength of one estimated coefficient.
#' @noRd
ar_long_run <- function(e, order_max, used) {
  n <- length(e)
  plain <- sum(e^2) / max(1, n - 1 - used)
  out <- list(segment = plain, longrun = plain,
              rho = sum(e[-1L] * e[-n]) / sum(e^2),
              score = n * log(max(sum(e^2), 1e-300) / n))
  out$score0 <- out$score
  if (order_max < 1L || !(plain > 0)) return(out)
  lagged <- stats::embed(e, order_max + 1L)
  y <- lagged[, 1L]
  m <- length(y)
  # The score of no dependence at all, on the same observations.
  out$score0 <- m * log(max(sum(y^2), 1e-300) / m)
  best <- NULL
  for (p in seq_len(order_max)) {
    f <- stats::.lm.fit(lagged[, 1L + seq_len(p), drop = FALSE], y)
    rss <- max(sum(f$residuals^2), 1e-300)
    aicc <- m * log(rss / m) + 2 * p * m / (m - p - 1)
    if (is.null(best) || aicc < best$aicc) {
      best <- list(aicc = aicc, sum = sum(f$coefficients), p = p, rss = rss,
                   ar = f$coefficients)
    }
  }
  r <- best$sum
  r <- min(0.95, r + (1 + 3 * r) * max(best$p, used) / n)
  innovation <- best$rss / max(1, m - best$p - 1 - used)
  out$longrun <- max(plain, innovation / (1 - r)^2)
  out$score <- best$aicc
  out$ar <- best$ar
  out$persistence <- r
  out
}

# ---- the self-normalised statistic -------------------------------------------

# Internal: Shao and Zhang's (2010) statistic at every split 1..n - 1:
# n S_k^2 over the sum of squares of the cumulative sums tied down at both
# ends of each side. By running sums, in O(n).
#' @noRd
selfnorm_path <- function(v) {
  n <- length(v)
  t <- as.numeric(seq_len(n))
  tied_down <- function(x) {
    s <- cumsum(x)
    slope <- s / t
    cumsum(s^2) - 2 * slope * cumsum(s * t) + slope^2 * cumsum(t^2)
  }
  x <- v - mean(v)
  k <- seq_len(n - 1L)
  denominator <- pmax(tied_down(x)[k] + tied_down(rev(x))[n - k], 0)
  stat <- n * cumsum(x)[k]^2 / denominator
  # Two flat stretches: a change with no noise around it.
  stat[is.nan(stat)] <- 0
  stat
}

# Internal: its upper tail under no change, from the table below by
# interpolation: log p is close to linear in the square root of the
# statistic (the exponent of the limit's tail), and the length enters
# through 1/n. Beyond 1 in 10,000, where the table ends, the last slope is
# carried on.
#' @noRd
selfnorm_tail <- function(stat, n) {
  if (is.na(stat)) return(NA_real_)
  if (!is.finite(stat)) return(0)
  upper <- as.numeric(colnames(selfnorm_table))
  lengths_n <- as.numeric(rownames(selfnorm_table))
  log_p <- function(row) {
    q <- c(0, sqrt(selfnorm_table[row, ]))
    lp <- c(0, log(upper))
    m <- length(q)
    if (sqrt(stat) > q[m]) {
      slope <- (lp[m] - lp[m - 2L]) / (q[m] - q[m - 2L])
      return(lp[m] + slope * (sqrt(stat) - q[m]))
    }
    stats::approx(q, lp, xout = sqrt(stat))$y
  }
  at <- min(max(n, lengths_n[1L]), lengths_n[length(lengths_n)])
  i <- findInterval(at, lengths_n, rightmost.closed = TRUE)
  w <- (1 / lengths_n[i] - 1 / at) / (1 / lengths_n[i] - 1 / lengths_n[i + 1L])
  exp((1 - w) * log_p(i) + w * log_p(i + 1L))
}

# Quantiles of the largest value over all splits of independent normal
# series, 400,000 per length: data-raw/selfnorm_quantiles.R. The limit does
# not depend on the noise, so one table serves every series. (Shao and
# Zhang give 40.1 for the 5% point of the limit.)
#' @noRd
selfnorm_table <- matrix(c(
  1.703, 1.906, 1.99, 2.086, 2.178, 2.233, 2.282, 2.305, 2.323,
  2.087, 2.269, 2.354, 2.442, 2.526, 2.583, 2.632, 2.652, 2.67,
  2.44, 2.608, 2.692, 2.777, 2.865, 2.914, 2.965, 2.981, 3,
  3.244, 3.378, 3.447, 3.532, 3.624, 3.658, 3.715, 3.739, 3.745,
  4.277, 4.374, 4.414, 4.495, 4.584, 4.615, 4.677, 4.691, 4.696,
  5.653, 5.655, 5.687, 5.778, 5.86, 5.88, 5.951, 5.972, 5.974,
  7.494, 7.364, 7.399, 7.498, 7.598, 7.614, 7.691, 7.729, 7.712,
  9.968, 9.693, 9.738, 9.876, 9.973, 10.04, 10.14, 10.19, 10.16,
  13.44, 12.98, 13.05, 13.24, 13.38, 13.52, 13.66, 13.74, 13.68,
  18.8, 17.97, 18.12, 18.39, 18.66, 18.8, 19.07, 19.18, 19.2,
  23, 21.74, 21.89, 22.28, 22.65, 22.84, 23.22, 23.3, 23.41,
  29.39, 27.41, 27.66, 28.06, 28.54, 28.92, 29.37, 29.43, 29.65,
  34.54, 31.65, 31.93, 32.44, 32.96, 33.39, 33.96, 34.11, 34.29,
  42.08, 38.07, 38.25, 38.94, 39.57, 40.1, 40.71, 40.9, 41.16,
  56.97, 50.25, 49.89, 50.82, 51.75, 52.41, 53.56, 53.48, 53.82,
  80.86, 67.99, 67.2, 68.18, 69.11, 70.48, 71.93, 71.71, 72.11,
  103.3, 83.59, 81.48, 83.04, 84.03, 85.55, 87.36, 86.61, 87.36,
  129.7, 101.6, 97.8, 98.61, 99.48, 101.3, 104.1, 102.4, 104,
  170.4, 125.5, 120, 119.4, 121.3, 123.1, 127.3, 126.5, 126,
  208.7, 147.2, 137.9, 136.3, 138.1, 140.5, 146.6, 145.1, 143.7,
  318.6, 201.8, 188.8, 183.2, 185.4, 185.9, 190.8, 192.5, 189.1), nrow = 9L, dimnames = list(
    c("10", "20", "30", "50", "100", "200", "500", "1000", "2000"),
    c("0.99", "0.95", "0.9", "0.8", "0.7", "0.6", "0.5", "0.4", "0.3", "0.2",
      "0.15", "0.1", "0.075", "0.05", "0.025", "0.01", "0.005", "0.0025",
      "0.001", "0.0005", "0.0001")))

# Internal: the difference in means between two stretches of a series, `b`
# after `a`, when the observations depend on one another. "longrun" is
# Welch's test with the squared standard error, and the degrees of freedom,
# corrected for how much of the sample is repetition: `inflation`, the
# long-run variance over the plain one, estimated from the two stretches'
# own residuals unless given. "selfnorm" divides by the cumulative sums'
# own variability instead, and its interval inverts the test.
#' @noRd
dependent_mean_test <- function(a, b, level, variance, inflation = NULL) {
  na <- length(a)
  nb <- length(b)
  n <- na + nb
  d <- mean(b) - mean(a)
  if (variance == "selfnorm") {
    bridge <- function(x) sum(cumsum(x - mean(x))^2)
    width <- sqrt((bridge(a) + bridge(b)) / n) * n / (na * nb)
    stat <- (d / width)^2
    tau <- na / n
    crit <- stats::uniroot(function(s) {
      selfnorm_tail_at(exp(2 * s), tau) - (1 - level)
    }, c(-5, 8), tol = 1e-8)$root
    return(list(estimate = d, conf_low = d - exp(crit) * width,
                conf_high = d + exp(crit) * width, statistic = stat,
                statistic_z = sqrt(stat), p_value = selfnorm_tail_at(stat, tau),
                method = "Self-normalised difference in means (Shao and Zhang)"))
  }
  if (is.null(inflation)) inflation <- variance_inflation(a, b)
  va <- stats::var(a) / na * inflation
  vb <- stats::var(b) / nb * inflation
  se <- sqrt(va + vb)
  df <- (va + vb)^2 / (va^2 / max(1, na / inflation - 1) +
                         vb^2 / max(1, nb / inflation - 1))
  half <- stats::qt((1 + level) / 2, df) * se
  list(estimate = d, conf_low = d - half, conf_high = d + half,
       statistic = d / se, statistic_z = d / se,
       p_value = 2 * stats::pt(-abs(d / se), df),
       method = "Welch two-sample t, long-run variance")
}

# Internal: how many times larger the long-run variance of the noise is than
# its plain variance, from the residuals around the means of the stretches
# given (each a numeric vector, in the order they were observed).
#' @noRd
variance_inflation <- function(...) {
  parts <- list(...)
  e <- unlist(lapply(parts, function(v) v - mean(v)))
  f <- ar_long_run(e, min(5L, length(e) %/% 12L), length(parts) - 1L)
  if (f$segment > 0) f$longrun / f$segment else 1
}

# Internal: the upper tail at ONE split fixed in advance, a share `tau` of
# the way along. The limit is N^2 / (a U1 + b U2), with N normal, U the
# integral of a squared Brownian bridge on each side, a = tau / (1 - tau)
# and b = 1 / a. Its tail is a one-dimensional integral (Craig's form of the
# normal tail, over the Laplace transform of U), so no table is needed.
#' @noRd
selfnorm_tail_at <- function(stat, tau) {
  if (is.na(stat)) return(NA_real_)
  if (!is.finite(stat)) return(0)
  if (stat <= 0) return(1)
  a <- tau / (1 - tau)
  # log of sqrt(s / sinh(s)), the transform of U at s^2 / 2
  half_log <- function(s) (log(2 * s) - s - log1p(-exp(-2 * s))) / 2
  f <- function(theta) {
    s <- sqrt(stat) / sin(theta)
    exp(half_log(s * sqrt(a)) + half_log(s / sqrt(a)))
  }
  p <- 2 / pi * stats::integrate(f, 0, pi / 2, rel.tol = 1e-8,
                                 stop.on.error = FALSE)$value
  min(1, max(0, p))
}

# Internal: P(sup |Brownian bridge| > x), the Kolmogorov distribution's
# upper tail.
#' @noRd
kolmogorov_tail <- function(x) {
  if (!is.finite(x)) return(0)
  if (x <= 0) return(1)
  j <- seq_len(100)
  p <- 2 * sum((-1)^(j - 1) * exp(-2 * j^2 * x^2))
  min(1, max(0, p))
}

#' @noRd
pettitt_test <- function(v) {
  n <- length(v)
  r <- rank(v)
  u <- 2 * cumsum(r) - seq_len(n) * (n + 1)
  u <- u[-n]
  k <- which.max(abs(u))
  stat <- abs(u[k])
  p <- min(1, 2 * exp(-6 * stat^2 / (n^3 + n^2)))
  list(method = "Pettitt rank test", statistic = stat, p_value = p,
       location = k)
}

#' @noRd
supf_test <- function(v) {
  need_pkg("strucchange")
  # 15% trimming leaves no candidate break below 14 observations, and
  # strucchange then widens its own window with two unclassed warnings.
  if (length(v) < 14L) {
    cpt_abort("The sup-F test trims 15% at each end, so it needs at least ",
              "14 observations; `x` has ", length(v), ". Use `method = ",
              "\"cusum\"` or `\"pettitt\"`.", class = "short_series",
              data = list(n = length(v)))
  }
  d <- data.frame(.y = v)
  fs <- strucchange::Fstats(.y ~ 1, data = d, from = 0.15)
  tst <- strucchange::sctest(fs, type = "supF")
  loc <- fs$breakpoint
  list(method = "sup-F (Andrews, 15% trimming)",
       statistic = unname(tst$statistic), p_value = unname(tst$p.value),
       location = if (length(loc) == 1L && is.finite(loc)) as.integer(loc)
       else NA_integer_)
}

#' What an empty answer could have detected
#'
#' When a detection comes back empty, the useful question is whether a
#' change of the size you care about would have been found. This runs
#' \code{\link{cpt_min_detectable}()} at the fit's own length, method,
#' penalty, engine arguments and constraints, with the noise level estimated
#' from the series, and reports the smallest shift detected with the
#' requested power: changes smaller than that could well be there and
#' missed. A fit made with \code{min_effect} drops small changes whatever
#' the evidence for them, so it is asked the same way.
#'
#' The simulated change is half way along the series, or half way along the
#' widest window of a fit made with \code{within}. Changepoints held
#' \code{fixed} are not simulated. A series with gaps is simulated at its
#' number of observed values.
#'
#' @param fit A \code{ggcpt} object (usually one with no changepoints; it
#'   works for any).
#' @param power Target power. Defaults to \code{0.8}.
#' @param n_sim Simulations per power evaluation. Defaults to \code{50}.
#' @param seed Optional seed, scoped to this call.
#' @param ... Further arguments for \code{\link{cpt_min_detectable}()}.
#' @return A \code{ggcpt_null_power} list with \code{n}, \code{sigma} (the
#'   noise level used), \code{jump} (the smallest detectable change, in the
#'   data's units), \code{jump_sd} (the same in noise standard deviations),
#'   \code{change_in} (the fit's change type, which sets what \code{jump}
#'   measures: a shift in the mean, a rise in the standard deviation, both,
#'   or a trend, as \code{\link{cpt_power}()} defines them), \code{power},
#'   \code{method} and \code{constant} (\code{TRUE} when the series has no
#'   variation, in which case nothing is simulated). With \code{print()} and
#'   \code{tidy()} methods. A formula fit is refused: the simulation has no
#'   covariates to draw.
#' @export
#' @family inference
#' @examples
#' \donttest{
#' set.seed(1)
#' fit <- cpt_detect(rnorm(100), method = "pelt")
#' cpt_null_power(fit, n_sim = 20, seed = 1)
#' }
cpt_null_power <- function(fit, power = 0.8, n_sim = 50, seed = NULL, ...) {
  if (!is_ggcpt(fit)) {
    cpt_abort("`fit` must be a ggcpt object.", class = "bad_argument")
  }
  v <- fit$data$value
  v <- v[!is.na(v)]
  n <- length(v)
  method <- scalar_chr(fit$method)
  out <- list(n = n, sigma = NA_real_, jump = NA_real_, jump_sd = NA_real_,
              power = power, method = method, constant = is_constant(v))
  if (out$constant) {
    return(structure(out, class = "ggcpt_null_power"))
  }
  if (!bootstrap_possible(fit)) {
    cpt_abort("`cpt_null_power()` simulates the detector, and `", method,
              "` is not a method cpt_detect() knows.",
              class = "capability_absent")
  }
  # The simulation has no covariates to draw, so for a formula fit it would
  # measure an intercept-only shift in the response, in the response's raw
  # spread: the power of a model the fit never used.
  if (input_not_kept(fit)) {
    cpt_abort("`cpt_null_power()` simulates series with a shift, and this ",
              "result was found from ", if (isTRUE(fit$from_dist)) {
                "distances"
              } else "networks", ": what a change does to them is not ",
              "something it can draw.", class = "capability_absent",
              data = list(method = method))
  }
  if (!rerun_matches_result(fit)) {
    cpt_abort("`cpt_null_power()` simulates the detector on series without ",
              "covariates, and this result is a regression on some, so the ",
              "answer would describe an intercept-only model. Use ",
              "cpt_power() with a series of your own design instead.",
              class = "capability_absent")
  }
  # Everything the fit was made with, not its penalty alone: a fit with
  # `min_effect = 2` was told that a shift of 0.84 would be detected, which
  # that constraint drops.
  given <- list(...)
  dots <- simulated_rerun(fit, given, "cpt_null_power()")
  if (is.null(given$within) && !is.null(dots$within) &&
      is.null(given$location)) {
    w <- dots$within
    widest <- which.max(w[, 2L] - w[, 1L])
    dots$location <- as.integer((w[widest, 1L] + w[widest, 2L]) %/% 2)
  }
  ci <- dots$change_in %||% "mean"
  dots$change_in <- NULL
  if (!ci %in% c("mean", "var", "meanvar", "slope")) ci <- "mean"
  family <- fit$family %||% "gaussian"
  dots$family <- NULL
  out$family <- family
  out$change_in <- if (family %in% c("poisson", "binomial", "exponential")) {
    "mean"
  } else {
    ci
  }
  if (family %in% c("poisson", "binomial", "exponential")) {
    # A count, binary or waiting-time fit is simulated in its own family,
    # from its own level: in Gaussian units the answer was a "shift of 1.1
    # sd" in a series of counts, for a detector the fit did not use.
    base <- mean(v, na.rm = TRUE)
    rng <- switch(family,
      poisson = c(0.1, 5) * sqrt(max(base, 0.1)),
      binomial = c(0.01, max(0.02, 0.99 - base)),
      exponential = c(0.1, 5) * base)
    args <- utils::modifyList(
      list(n = n, method = method, power = power, n_sim = n_sim,
           change_in = "mean", seed = seed, range = rng, family = family,
           baseline = base), dots)
    md <- do.call(cpt_min_detectable, args)
    out$baseline <- base
    out$jump <- md$jump
  } else {
    sigma <- noise_sd(v)
    args <- utils::modifyList(
      list(n = n, sigma = sigma, method = method, power = power,
           n_sim = n_sim, change_in = ci, seed = seed), dots)
    md <- do.call(cpt_min_detectable, args)
    # cpt_min_detectable() works in units of `sigma`.
    out$sigma <- sigma
    out$jump_sd <- md$jump
    out$jump <- md$jump * sigma
    if (!family %in% "gaussian") {
      md$note <- paste0("The fit's family (", family, ") is not one ",
                        "cpt_power() simulates, so this is the answer for ",
                        "Gaussian noise. ", md$note %||% "")
    }
  }
  out$note <- md$note
  structure(out, class = "ggcpt_null_power")
}

#' @rdname cpt_null_power
#' @param x A \code{ggcpt_null_power} object.
#' @export
print.ggcpt_null_power <- function(x, ...) {
  cat("ggcpt_null_power (method: ", x$method, ", n = ", x$n, ")\n", sep = "")
  if (isTRUE(x$constant)) {
    cat("The series is constant: there is no variation, so there is nothing",
        "to detect and\nno power to compute.\n")
    return(invisible(x))
  }
  if (is.na(x$jump)) {
    cat("No change in the range searched reached power ", x$power, ": ",
        x$note %||% "", "\n", sep = "")
    return(invisible(x))
  }
  if (!is.null(x$baseline)) {
    what <- switch(x$family, poisson = "rate", binomial = "probability",
                   exponential = "mean waiting time")
    cat("At this length, a single change in the ", what, " from ",
        format(signif(x$baseline, 3)), " to ",
        format(signif(x$baseline + x$jump, 3)), " is detected with power ",
        x$power, ".\nA smaller change could be present and missed.\n",
        sep = "")
    return(invisible(x))
  }
  # `jump_sd` is cpt_power()'s `jump`, whose meaning depends on the change
  # type; every one of them used to be printed as a shift in the mean.
  sg <- function(v) format(signif(v, 3))
  what <- switch(x$change_in %||% "mean",
    var = paste0("a rise in the noise standard deviation from ", sg(x$sigma),
                 " to about ", sg(x$sigma * (1 + x$jump_sd)), " (a factor of ",
                 sg(1 + x$jump_sd), ")"),
    meanvar = paste0("a shift in the mean of about ", sg(x$jump), " (",
                     sg(x$jump_sd), " sd) with the standard deviation rising ",
                     "by a factor of ", sg(1 + x$jump_sd / 2)),
    slope = paste0("a trend rising by about ", sg(x$jump), " (",
                   sg(x$jump_sd), " sd) over the series"),
    paste0("a single shift of about ", sg(x$jump), " (", sg(x$jump_sd),
           " sd)"))
  cat("At this length and noise level (sd ", sg(x$sigma), "), ", what,
      " is\ndetected with power ", x$power, ". A smaller change could be ",
      "present and missed.\n", sep = "")
  if (!is.null(x$note) && nzchar(x$note)) cat(x$note, "\n")
  invisible(x)
}

#' @rdname cpt_null_power
#' @export
tidy.ggcpt_null_power <- function(x, ...) {
  tibble::tibble(method = x$method, n = x$n,
                 change_in = x$change_in %||% "mean",
                 family = x$family %||% "gaussian",
                 baseline = x$baseline %||% NA_real_,
                 sigma = x$sigma, jump = x$jump, jump_sd = x$jump_sd,
                 power = x$power, constant = isTRUE(x$constant))
}
