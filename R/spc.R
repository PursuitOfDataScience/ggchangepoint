# ---------------------------------------------------------------------------
# Theme AS (0.7.0): statistical process control. Sequential changepoint
# detection IS process control: a CUSUM is a sequential likelihood-ratio
# test for a change in mean, an EWMA its smoothed relative, and a control
# chart's in-control average run length is the false-alarm budget the
# monitoring literature calls ARL0. These monitors are textbook and short,
# so cpt_monitor() implements them rather than wrapping anything; what has
# to be right is the calibration, and that is computed here.
#
# The CUSUM and EWMA limits are calibrated to a target ARL0 by the
# Markov-chain approximation (Brook and Evans 1972 for the CUSUM; Lucas and
# Saccucci 1990 for the EWMA), solved for the limit with uniroot(). The test
# suite measures the in-control run length these limits give by simulation,
# and checks the chain against the published tables. The likelihood ratio
# chart (0.9.0) has no such chain: its state is the whole running sum. Its
# run lengths were simulated.
# ---------------------------------------------------------------------------

# Internal: one-sided CUSUM average run length, S_t = max(0, S_{t-1} + z_t -
# k) with alarm at S_t >= h, for standard normal z shifted by `delta`.
# States: 0 (the reflecting barrier) and N - 1 cells of [0, h).
#' @noRd
cusum_arl_one <- function(h, k, delta = 0, N = 200L) {
  w <- 2 * h / (2 * N - 1)
  mid <- c(0, w * seq_len(N - 1L))
  # From state i the next value is mid[i] + z - k; it lands in state 0 when
  # it is at most w/2, in state j when it is within w/2 of mid[j].
  P <- matrix(0, N, N)
  for (i in seq_len(N)) {
    base <- mid[i] - k + delta
    P[i, 1] <- stats::pnorm(w / 2 - base)
    if (N > 1L) {
      up <- mid[-1] + w / 2 - base
      lo <- mid[-1] - w / 2 - base
      P[i, -1] <- stats::pnorm(up) - stats::pnorm(lo)
    }
  }
  arl <- solve(diag(N) - P, rep(1, N))
  arl[1]
}

# Internal: two-sided CUSUM ARL from the two one-sided ones (the standard
# combination 1 / ARL = 1 / ARL+ + 1 / ARL-).
#' @noRd
cusum_arl <- function(h, k, delta = 0) {
  up <- cusum_arl_one(h, k, delta)
  down <- cusum_arl_one(h, k, -delta)
  1 / (1 / up + 1 / down)
}

# Internal: the decision interval h whose two-sided in-control ARL is arl0.
#' @noRd
cusum_h_for <- function(arl0, k) {
  solve_limit(function(h) cusum_arl(h, k), arl0, "cusum", paste0(
    "With `k = ", format(k), "` the chart ignores anything within ",
    format(k), " standard deviations of the mean, and even one observation ",
    "beyond comes less often than that. Lower `k`."))
}

# Internal: the limit at which `arl()` is `arl0`. A chart cannot have every
# run length: with the limit at zero it still has some, and near 1e13 the
# chain is singular in double precision. uniroot() used to say either as
# "f() values at end points not of opposite sign".
#' @noRd
solve_limit <- function(arl, arl0, method, too_small) {
  f <- function(h) {
    log(tryCatch(arl(h), error = function(e) NA_real_)) - log(arl0)
  }
  lo <- 1e-3
  if (isTRUE(f(lo) > 0)) {
    cpt_abort("`arl0 = ", format(arl0), "` is out of reach for `method = \"",
              method, "\"`: the shortest in-control run length it can have ",
              "here is about ", format(signif(arl(lo), 2)), ". ", too_small,
              class = "bad_argument")
  }
  hi <- 1
  while (isTRUE(f(hi) < 0) && hi < 256) hi <- hi * 2
  # Past the limit the arithmetic can serve, look between it and the last one
  # that worked.
  tries <- 0L
  good <- hi / 2
  while (is.na(f(hi)) && tries < 20L) {
    mid <- (good + hi) / 2
    if (is.na(f(mid))) hi <- mid else if (f(mid) < 0) good <- mid else hi <- mid
    tries <- tries + 1L
  }
  if (!isTRUE(f(hi) >= 0)) {
    cpt_abort("`arl0 = ", format(arl0), "` is too large to calibrate. Pass ",
              "the control limit itself as `limit`.", class = "bad_argument")
  }
  stats::uniroot(f, c(lo, hi), tol = 1e-6)$root
}

# Internal: two-sided EWMA ARL with asymptotic limits +/- L * sigma_z, for
# z_t = lambda x_t + (1 - lambda) z_{t-1}, z_0 = 0, x standard normal
# shifted by `delta`. 2N + 1 cells across the in-control band.
#' @noRd
ewma_arl <- function(L, lambda, delta = 0, N = 100L) {
  ucl <- L * sqrt(lambda / (2 - lambda))
  M <- 2L * N + 1L
  w <- 2 * ucl / M
  mid <- -ucl + w * (seq_len(M) - 0.5)
  lo <- mid - w / 2
  hi <- mid + w / 2
  P <- matrix(0, M, M)
  for (i in seq_len(M)) {
    centre <- (1 - lambda) * mid[i] + lambda * delta
    P[i, ] <- stats::pnorm((hi - centre) / lambda) -
      stats::pnorm((lo - centre) / lambda)
  }
  arl <- solve(diag(M) - P, rep(1, M))
  arl[N + 1L]
}

# Internal: the limit multiplier L whose in-control ARL is arl0.
#' @noRd
ewma_L_for <- function(arl0, lambda) {
  solve_limit(function(L) ewma_arl(L, lambda), arl0, "ewma", "")
}

# Internal: the likelihood ratio chart, max over s of (S_t - S_s)^2 / (t - s)
# with S the running sum, over every start s before t. For a rise only the
# starts on the lower convex hull of (s, S_s) can be the maximum, now or
# later, because the best start for a shift of size m minimises S_s - m s / 2
# (Romano et al. 2023); for a fall, those on the upper hull. `up` and `down`
# hold them, about log(t) each.
#' @noRd
focus_start <- function() {
  list(t = 0, sum = 0, stat = 0, up = list(at = 0, sum = 0),
       down = list(at = 0, sum = 0))
}

#' @noRd
focus_step <- function(h, z) {
  h$t <- h$t + 1
  h$sum <- h$sum + z
  h$stat <- max(pmax(h$sum - h$up$sum, 0)^2 / (h$t - h$up$at),
                pmax(h$down$sum - h$sum, 0)^2 / (h$t - h$down$at))
  h$up <- hull_add(h$up, h$t, h$sum, 1)
  h$down <- hull_add(h$down, h$t, h$sum, -1)
  h
}

# Internal: add a point to a hull, dropping those it makes useless: a kept
# start no lower than the new one, or above the line past it.
#' @noRd
hull_add <- function(side, at, sum, sign) {
  k <- length(side$at)
  y <- sign * side$sum
  new <- sign * sum
  while (k > 0L && (new <= y[k] ||
                    (k > 1L && (y[k] - y[k - 1L]) * (at - side$at[k]) >=
                       (new - y[k]) * (side$at[k] - side$at[k - 1L])))) {
    k <- k - 1L
  }
  keep <- seq_len(k)
  list(at = c(side$at[keep], at), sum = c(side$sum[keep], sum))
}

# Internal: the in-control run length of that chart at threshold h. For large
# h it is exp(h / 2) / sqrt(h) times a known constant (Siegmund and
# Venkatraman 1995); the correction for smaller h is fitted to 3,000 simulated
# streams of 20,000 observations (data-raw/monitor_calibration.R), which it
# reproduces within 3.1% from h = 5 to 22 (their standard error is 1.8% for
# most of that range).
#' @noRd
focus_arl <- function(h) {
  exp(h / 2 + 1.06846 + 4.70173 / h - 17.48203 / h^2 + 8.1996 / h^3) / sqrt(h)
}

#' @noRd
focus_h_for <- function(arl0) {
  if (arl0 < 20) {
    cpt_abort("`method = \"focus\"` is calibrated for in-control run lengths ",
              "of 20 and more; got `arl0 = ", format(arl0), "`. Pass the ",
              "threshold itself as `limit`.", class = "bad_argument")
  }
  f <- function(h) log(focus_arl(h)) - log(arl0)
  hi <- 32
  while (f(hi) < 0) hi <- hi * 2
  stats::uniroot(f, c(4, hi), tol = 1e-6)$root
}

# Internal: validate a control-chart target ARL. Unlike cpm's, which picks
# from a grid the engine ships, any value of at least 2 can be met.
#' @noRd
check_chart_arl0 <- function(arl0) {
  validate_scalar(arl0, "arl0", min = 2)
  invisible(TRUE)
}
