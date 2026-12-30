#' Generate simulated changepoint data
#'
#' Creates a synthetic time series with known changepoints for testing and
#' benchmarking.
#'
#' @param n Length of the series.
#' @param changepoints Integer vector of changepoint locations (last index of
#'   each segment before the change).
#' @param change_in What changes: \code{"mean"}, \code{"var"}, \code{"meanvar"},
#'   or \code{"slope"}.
#' @param params A list of parameters per segment. For \code{mean} changes, a
#'   vector of segment means. For \code{var} changes, a vector of segment sds.
#'   For \code{meanvar}, a list of lists with \code{mean} and \code{sd} per
#'   segment. For \code{slope}, a list with \code{intercept} and \code{slope}
#'   per segment, and the time origin \strong{resets in every segment}:
#'   segment \eqn{i}'s signal is
#'   \eqn{\mathrm{intercept}_i + \mathrm{slope}_i \cdot (1, \ldots, l_i)}
#'   with the clock restarting at 1, so each intercept is the level its
#'   segment starts from. For a continuous piecewise-linear signal, start
#'   each segment where the previous one ended,
#'   \eqn{\mathrm{intercept}_{i+1} = \mathrm{intercept}_i +
#'   \mathrm{slope}_i \, l_i}: with a change at 100,
#'   \code{list(list(intercept = 0, slope = 1), list(intercept = 100,
#'   slope = -1))} rises to 100 and falls from there without a jump. A
#'   caller reasoning in absolute time, who writes segment 2 as the line
#'   \eqn{200 - t} (\code{intercept = 200}), gets it starting at 199
#'   instead of 99: the slope change plus an unrequested level jump. (Equal
#'   intercepts are continuous only when the earlier segment is flat.) When \code{NULL}, every segment gets the same neutral
#'   parameters, so the series has no actual change. \code{changepoints}
#'   sets the number of segments (\eqn{k} changepoints make \eqn{k + 1}
#'   of them), and a mismatch in either direction warns rather than
#'   passing quietly: too few entries recycles the last one, so the
#'   trailing \code{changepoints} would otherwise be recorded as ground
#'   truth with no change behind them, and too many drops the surplus, so a
#'   caller who miscounted the changepoints would otherwise get an ordinary
#'   series back with a parameter silently unused.
#' @param noise Noise type: \code{"gauss"} (Gaussian), \code{"t"} (Student-t),
#'   \code{"ar1"} (AR(1)), or \code{"rw"} (random walk).
#' @param sd Noise standard deviation, non-negative (for Gaussian and t;
#'   t-noise is rescaled so its standard deviation is exactly \code{sd}).
#'   Defaults to 1.
#' @param df Degrees of freedom for t-noise; must exceed 2 so the variance
#'   exists. Defaults to 3.
#' @param rho AR(1) autocorrelation parameter, strictly between -1 and 1 for
#'   stationarity. Defaults to 0. Used only when \code{noise = "ar1"}.
#' @param seasonality Optional seasonal component added to the signal, as a
#'   list with \code{period} and \code{amplitude} (and optionally
#'   \code{phase}, in radians, and \code{shape}, either \code{"sine"}
#'   (the default) or \code{"sawtooth"}). A seasonal series is where the
#'   difference between a real level shift and a phase artefact starts to
#'   matter, and it is what \code{\link{bfast_wrapper}()} is built for; a
#'   detector that has never been shown one is untested against the case its
#'   users have.
#' @param sd_trend Optional smoothly varying noise scale: a length-2 numeric
#'   giving the multiplier on \code{sd} at the first and last observation,
#'   interpolated log-linearly in between. Distinct from
#'   \code{change_in = "var"}, which is piecewise constant: this is the
#'   \emph{gradual} heteroscedasticity that makes constant-variance
#'   detectors shatter, and the condition HSMUCE, NSP-self-normalised and
#'   \pkg{fastcpd}'s variance families exist to handle.
#' @param family The distribution of the observations: \code{"gaussian"}
#'   (the default, signal plus \code{noise}), \code{"poisson"} (counts
#'   whose rate is the segment's parameter), \code{"binomial"} (0/1
#'   outcomes whose probability is the segment's parameter) or
#'   \code{"exponential"} (waiting times whose mean is the segment's
#'   parameter). The last three generate a change in that one parameter, so
#'   they take \code{change_in = "mean"}, one number per segment in
#'   \code{params} (defaults: rate 5, probability 0.5, mean 1), and no
#'   \code{noise}, \code{sd}, \code{seasonality} or \code{sd_trend}. A
#'   rate change in counts is a different detection problem from a Gaussian
#'   mean shift, which is why the power curves are not interchangeable.
#' @param seed Optional seed for reproducibility. The seed is scoped to this
#'   call: \code{.Random.seed} is saved and restored, so a seeded call
#'   inside a simulation loop does not pin the loop's own stream.
#' @param transition Width, in observations, of a gradual change in level:
#'   the mean moves linearly from one segment's value to the next across
#'   \code{transition} observations centred on each changepoint. Defaults
#'   to \code{0}, an abrupt step. For \code{change_in = "mean"} and
#'   \code{"meanvar"}; it asks how a jump detector places a change that
#'   took time, and \code{\link{cpt_abruptness}()} is the check for one.
#' @return A tibble with columns \code{index}, \code{value}, and \code{seg_id}.
#'   The true changepoints are stored in the \code{true_changepoints} attribute.
#' @export
#'
#' @examples
#' dat <- cpt_simulate(200, changepoints = c(100), change_in = "mean",
#'                     params = c(0, 10), seed = 2022)
#' attr(dat, "true_changepoints")
#'
#' # a seasonal series with a level shift, and one with drifting noise
#' seasonal <- cpt_simulate(240, changepoints = 120, params = c(0, 3),
#'                          seasonality = list(period = 12, amplitude = 2),
#'                          seed = 1)
#' drifting <- cpt_simulate(240, changepoints = 120, params = c(0, 3),
#'                          sd_trend = c(0.5, 3), seed = 1)
#'
#' # a change that takes 30 observations instead of one
#' gradual <- cpt_simulate(240, changepoints = 120, params = c(0, 3),
#'                         transition = 30, seed = 1)
#'
#' # counts whose rate doubles
#' counts <- cpt_simulate(200, changepoints = 100, params = c(4, 8),
#'                        family = "poisson", seed = 1)
#' @family test signals
cpt_simulate <- function(n,
                         changepoints = integer(),
                         change_in = c("mean", "var", "meanvar", "slope"),
                         params = NULL,
                         noise = c("gauss", "t", "ar1", "rw"),
                         sd = 1,
                         df = 3,
                         rho = 0,
                         seasonality = NULL,
                         sd_trend = NULL,
                         seed = NULL,
                         family = c("gaussian", "poisson", "binomial",
                                    "exponential"),
                         transition = 0) {

  # Before the arguments are matched: missing() reports FALSE for an
  # argument the function has since reassigned.
  noise_given <- !missing(noise) || !missing(sd) || !is.null(seasonality) ||
    !is.null(sd_trend)
  change_in <- cpt_match_arg(change_in)
  noise <- cpt_match_arg(noise)
  family <- cpt_match_arg(family)
  validate_scalar(transition, "transition", min = 0)
  if (transition > 0 && family != "gaussian") {
    cpt_abort("`transition` makes a change in a Gaussian level gradual; it ",
              "is not available with `family = \"", family, "\"`.",
              class = "bad_argument")
  }
  if (family != "gaussian") {
    return(simulate_family(n, changepoints, change_in, params, family,
                           noise_given = noise_given, seed = seed))
  }
  # `min = 3`, matching validate_data(): at n < 3 the simulator handed back
  # a tibble every consumer in the package then refuses, which is a
  # confusing place to learn the limit.
  validate_scalar(n, "n", min = 3)
  validate_scalar(sd, "sd", min = 0)
  # rho only enters the AR(1) path, and |rho| >= 1 makes the innovation scale
  # sqrt(1 - rho^2) NaN (or zero), so the whole series comes back NaN with no
  # complaint. Checking it only where it is used avoids rejecting a stray
  # value that the chosen noise model ignores.
  if (noise == "ar1") {
    validate_scalar(rho, "rho", min = -1, max = 1,
                    min_open = TRUE, max_open = TRUE)
  }

  local_seed(seed)

  # Before the sort, which drops a missing value without a word: `NA` came
  # back as a series with no change in it and no warning.
  if (anyNA(changepoints)) {
    cpt_abort("`changepoints` must not contain missing values.",
              class = "bad_argument")
  }
  changepoints <- as_cp_locations(changepoints, "changepoints", sort = TRUE)
  # Out-of-range locations are dropped, and `attr(res, "true_changepoints")`
  # below records the *filtered* set -- so this used to return a series with
  # ground truth the caller never asked for and no indication of it:
  # `cpt_simulate(200, changepoints = c(100, 500))` gave a one-changepoint
  # series whose truth was 100, silently.
  #
  # That is the same corruption the two `params` checks below were added to
  # prevent ("corrupt ground truth for benchmarking", in their own words),
  # and the same silent drop `as_ggcpt()` was changed to report this cycle.
  # cpt_datasets() and cpt_benchmark() read that attribute directly, so a
  # discarded location becomes a scoring error nobody can see.
  keep <- changepoints > 0 & changepoints < n
  if (any(!keep)) {
    cpt_warn("`changepoints`: ", sum(!keep), " of ", length(changepoints),
             " outside 1..", n - 1L, " (",
             paste(utils::head(changepoints[!keep], 5), collapse = ", "),
             if (sum(!keep) > 5) ", ..." else "", ") and dropped. The ground ",
              "truth recorded on the result is the ", "set that survived, so ",
              "a benchmark scored against it would not ", "see the difference.",
             class = "dropped_input")
  }
  changepoints <- changepoints[keep]

  # Build segment boundaries
  seg_ends <- unique(c(changepoints, n))
  seg_starts <- c(1, seg_ends[-length(seg_ends)] + 1)

  n_seg <- length(seg_ends)

  # Resolve the per-segment parameter defaults up front. Doing this inside
  # the segment loop left "meanvar" with no default at all, so
  # cpt_simulate(n, cp, change_in = "meanvar") died with "replacement has
  # length zero" instead of simulating anything.
  if (is.null(params) || length(params) == 0) {
    params <- switch(change_in,
      mean    = rep(0, n_seg),
      var     = rep(1, n_seg),
      meanvar = rep(list(list(mean = 0, sd = 1)), n_seg),
      slope   = rep(list(list(intercept = 0, slope = 0)), n_seg)
    )
  }

  # One number per segment for "mean" (its mean) and "var" (its noise
  # standard deviation). A string reached the arithmetic below as base R's
  # "non-numeric argument to binary operator", and NA or Inf came back as a
  # series of NA or Inf, which every detector then refused.
  if (change_in %in% c("mean", "var")) {
    vals <- if (is.list(params)) unlist(params) else params
    bad <- !is.numeric(vals) || length(vals) != length(params) ||
      any(!is.finite(vals)) || (change_in == "var" && any(vals < 0))
    if (bad) {
      cpt_abort("`params` for `change_in = \"", change_in, "\"` must be ",
                "finite numbers, one ", if (change_in == "mean") {
                  "segment mean"
                } else {
                  "non-negative noise standard deviation"
                }, " per segment; got ",
                paste(trimws(utils::head(format(params), 3)), collapse = ", "),
                if (length(params) > 3) ", ..." else "", ".",
                class = "bad_argument")
    }
  }

  # Too few parameters means the last one is recycled, so the trailing
  # `changepoints` are declared in `true_changepoints` without any actual
  # change behind them -- corrupt ground truth for benchmarking. Warn for
  # every change type (this used to fire only for "mean").
  if (length(params) < n_seg) {
    cpt_warn("`params` has ", length(params), " value(s) for ", n_seg,
             " segments; the last value is reused, so the extra ",
             "segments carry no actual change.", class = "recycled")
  }
  # ...and the other direction was silent. `n` changepoints make `n + 1`
  # segments, which is the arithmetic easiest to get wrong: supplying three
  # segment means against one changepoint uses the first two and drops the
  # third without a word, and the series that comes back is a perfectly
  # ordinary two-segment one. The caller who wrote three parameters meant
  # two changepoints. Same asymmetry the too-few branch above already
  # refused to accept, in the direction nothing was checking.
  if (length(params) > n_seg) {
    cpt_warn("`params` has ", length(params), " value(s) but ",
             length(changepoints), " changepoint(s) make only ", n_seg,
             " segment(s), so the last ", length(params) - n_seg,
             " are unused. `changepoints` sets the number of segments, not ",
             "`params`.", class = "argument_ignored")
  }

  # "slope" is the one change type whose per-segment parameters are not
  # numbers: each segment needs an `intercept` and a `slope`. `mean` and
  # `var` take an atomic vector, so `params = c(0, 1)` is the natural
  # mistake -- and it reached `p$intercept` on an atomic value, which is base
  # R's "$ operator is invalid for atomic vectors": a message naming neither
  # the argument nor the shape it wanted. The "meanvar" branch guards for
  # the same reason; this one did not.
  if (identical(change_in, "slope")) {
    ok <- is.list(params) && length(params) > 0 &&
      all(vapply(params, function(p) {
        is.list(p) && all(c("intercept", "slope") %in% names(p)) &&
          is.numeric(p[["intercept"]]) && is.numeric(p[["slope"]])
      }, logical(1)))
    if (!ok) {
      cpt_abort("`change_in = \"slope\"` needs `params` to be a list with one ",
                "`list(intercept = , slope = )` per segment, e.g. ",
                "`params = list(list(intercept = 0, slope = 0.1), ",
                "list(intercept = 5, slope = -0.2))`. Got ",
                if (is.list(params)) "a list of something else" else
                  paste0("a ", class(params)[1], " vector"), ".",
                class = "bad_argument")
    }
  }

  # Build the per-observation signal (mean) and noise scale (sd). For "var"
  # and "meanvar" the per-segment standard deviation is applied to the noise,
  # so a change in variance is genuinely simulated.
  signal <- numeric(n)
  sd_vec <- rep(sd, n)
  # A smooth multiplier on the scale, log-linear so that c(0.5, 3) means
  # "half at the start, triple at the end" on the multiplicative scale the
  # eye reads a variance change on. Applied before the per-segment scales so
  # the two compose rather than one overwriting the other.
  if (!is.null(sd_trend)) {
    if (!is.numeric(sd_trend) || length(sd_trend) != 2L ||
        any(!is.finite(sd_trend)) || any(sd_trend <= 0)) {
      cpt_abort("`sd_trend` must be two positive finite numbers: the ",
                 "noise-scale ", "multiplier at the first and last ",
                 "observation.", class = "bad_argument")
    }
    mult <- exp(seq(log(sd_trend[1]), log(sd_trend[2]), length.out = n))
  } else {
    mult <- rep(1, n)
  }

  for (i in seq_len(n_seg)) {
    idx <- seg_starts[i]:seg_ends[i]
    j <- min(i, length(params))

    if (change_in == "mean") {
      signal[idx] <- params[[j]]
    } else if (change_in == "var") {
      signal[idx] <- 0
      sd_vec[idx] <- params[[j]]
    } else if (change_in == "meanvar") {
      if (is.list(params)) {
        p <- params[[j]]
        signal[idx] <- p$mean
        if (!is.null(p$sd)) sd_vec[idx] <- p$sd
      } else {
        signal[idx] <- params[[j]]
      }
    } else if (change_in == "slope") {
      p <- params[[j]]
      # The clock restarts at 1 in every segment (documented in @param
      # params): the intercept is the segment's own starting level, not a
      # level at absolute time zero.
      t_vals <- seq_along(idx)
      signal[idx] <- p$intercept + p$slope * t_vals
    }
  }

  # A gradual change: the level moves linearly from one segment's value to
  # the next over `transition` observations centred on the changepoint, so
  # the changepoint stays the middle of the transition and
  # `true_changepoints` keeps its meaning.
  validate_scalar(transition, "transition", min = 0)
  if (transition > 0) {
    if (!change_in %in% c("mean", "meanvar")) {
      cpt_abort("`transition` makes a change in the level gradual, so it ",
                "needs `change_in = \"mean\"` or `\"meanvar\"`.",
                class = "bad_argument")
    }
    seg_len <- seg_ends - seg_starts + 1L
    if (n_seg > 1L && transition > min(seg_len)) {
      cpt_abort("`transition = ", format(transition), "` is longer than the ",
                "shortest segment (", min(seg_len), " observations), so two ",
                "transitions would overlap.", class = "bad_argument")
    }
    # The levels come from the signal as designed, before any ramp was drawn
    # on it, and a ramp touches only the observations it moves. Reading them
    # off the signal being edited took a level from inside the previous ramp:
    # with means 0, 3, 0 and a transition of 30, the series jumped by 1.45
    # where the design moves 0.1 a step.
    level <- signal
    for (k in seq_len(n_seg - 1L)) {
      cpk <- seg_ends[k]
      span <- seq.int(seg_starts[k], seg_ends[k + 1L])
      r <- ramp_design(span, cpk, transition)
      on_ramp <- r > 0 & r < 1
      a <- level[seg_starts[k]]
      b <- level[seg_ends[k + 1L]]
      signal[span[on_ramp]] <- a + (b - a) * r[on_ramp]
    }
  }

  # The seasonal component is part of the SIGNAL, not the noise: it is
  # deterministic and it does not move the changepoints, so `params` and
  # `true_changepoints` keep their meaning.
  if (!is.null(seasonality)) {
    signal <- signal + seasonal_component(seasonality, n)
  }

  sd_vec <- sd_vec * mult

  # Generate noise, honouring the per-observation scale sd_vec
  if (noise == "gauss") {
    errors <- stats::rnorm(n, mean = 0, sd = sd_vec)
  } else if (noise == "t") {
    # validate_scalar() first, for the same reason `rho` above gets it: a
    # bare `if (df <= 2)` answers "missing value where TRUE/FALSE needed"
    # for df = NA and "invalid arguments" for df = "a", neither of which
    # names the argument. The domain message is kept, because "must exceed
    # 2" is worth saying with its reason.
    validate_scalar(df, "df")
    if (df <= 2) {
      cpt_abort("`df` must exceed 2 so the t-noise variance exists.",
                class = "bad_argument")
    }
    # Rescale so the noise standard deviation is exactly sd_vec
    errors <- stats::rt(n, df = df) / sqrt(df / (df - 2)) * sd_vec
  } else if (noise == "ar1") {
    errors <- numeric(n)
    errors[1] <- stats::rnorm(1, mean = 0, sd = sd_vec[1])
    for (i in seq_len(n)[-1]) {
      errors[i] <- rho * errors[i - 1] +
        stats::rnorm(1, mean = 0, sd = sd_vec[i] * sqrt(1 - rho^2))
    }
  } else if (noise == "rw") {
    errors <- cumsum(stats::rnorm(n, mean = 0, sd = sd_vec))
  }

  series <- signal + errors

  # Build segments
  n_segs <- length(seg_starts)
  seg_tbl <- tibble::tibble(
    seg_id = seq_len(n_segs),
    start = seg_starts,
    end = seg_ends,
    param_estimate = vapply(seq_len(n_segs), function(i) {
      mean(series[seg_starts[i]:seg_ends[i]])
    }, numeric(1))
  )

  res <- tibble::tibble(
    index = seq_len(n),
    value = series,
    seg_id = rep(seq_len(n_segs), seg_ends - seg_starts + 1)
  )

  attr(res, "true_changepoints") <- changepoints
  attr(res, "true_segments") <- seg_tbl
  attr(res, "signal") <- signal
  res
}

# Internal: the deterministic seasonal component.
#' @noRd
seasonal_component <- function(seasonality, n) {
  if (!is.list(seasonality)) {
    cpt_abort("`seasonality` must be a list with `period` and `amplitude`.",
              class = "bad_argument")
  }
  period <- seasonality$period
  amplitude <- seasonality$amplitude
  phase <- seasonality$phase %||% 0
  shape <- seasonality$shape %||% "sine"
  validate_scalar(period, "seasonality$period", min = 2)
  validate_scalar(amplitude, "seasonality$amplitude", min = 0)
  validate_scalar(phase, "seasonality$phase")
  shape <- cpt_match_arg(shape, c("sine", "sawtooth"))
  if (period > n) {
    cpt_warn("`seasonality$period` (", period, ") exceeds the series length (",
             n, "), so less than one cycle is simulated.", class = "warning")
  }
  t <- seq_len(n)
  if (shape == "sine") {
    amplitude * sin(2 * pi * (t - 1) / period + phase)
  } else {
    # A sawtooth on [-amplitude, amplitude], phase-shifted in the same units.
    frac <- ((t - 1) / period + phase / (2 * pi)) %% 1
    amplitude * (2 * frac - 1)
  }
}

#' @rdname cpt_simulate
#' @param ... Passed to \code{\link{cpt_simulate}}.
#' @export
rcpt <- function(...) cpt_simulate(...)

# ---- Canonical test signals ----

# Internal: the five test signals of Fryzlewicz (2014, Appendix B), which most
# papers on level changes report on. `starts` are the change-points as printed
# there, the FIRST observation of each new segment; ours are one less. The
# generators below shipped with signals of our own under the same names, so a
# number computed on them could not be set beside a published one.
#' @noRd
published_signals <- function() {
  list(
    blocks = list(
      n = 2048L, sd = 10,
      starts = c(205, 267, 308, 472, 512, 820, 902, 1332, 1557, 1598, 1659),
      levels = c(0, 14.64, -3.66, 7.32, -7.32, 10.98, -4.39, 3.29, 19.03,
                 7.68, 15.37, 0)),
    fms = list(
      n = 497L, sd = 0.3,
      starts = c(139, 226, 243, 300, 309, 333),
      levels = c(-0.18, 0.08, 1.07, -0.53, 0.16, -0.69, -0.16)),
    mix = list(
      n = 560L, sd = 4,
      starts = c(11, 21, 41, 61, 91, 121, 161, 201, 251, 301, 361, 421, 491),
      levels = c(7, -7, 6, -6, 5, -5, 4, -4, 3, -3, 2, -2, 1, -1)),
    teeth = list(
      n = 140L, sd = 0.4,
      starts = seq(11, 131, by = 10),
      levels = rep(c(0, 1), length.out = 14)),
    stairs = list(
      n = 150L, sd = 0.3,
      starts = seq(11, 141, by = 10),
      levels = 1:15)
  )
}

# Internal: draw one of them. The length is part of the published design, so
# asking for another is an error rather than a rescaled signal under a
# published name.
#' @noRd
published_signal <- function(name, n, n_given, seed) {
  s <- published_signals()[[name]]
  if (n_given && !identical(as.numeric(n), as.numeric(s$n))) {
    cpt_abort("The published `", name, "` signal has ", s$n,
              " observations. Leave `n` out, or use `version = \"package\"`, ",
              "which takes any length.", class = "bad_argument")
  }
  local_seed(seed)
  ends <- c(as.integer(s$starts) - 1L, s$n)
  signal <- rep(s$levels, times = diff(c(0L, ends)))
  res <- tibble::tibble(index = seq_len(s$n),
                        value = signal + stats::rnorm(s$n, 0, s$sd))
  attr(res, "true_changepoints") <- ends[-length(ends)]
  attr(res, "signal") <- signal
  res
}

#' Blocks test signal
#'
#' The classic Donoho-Johnstone blocks test signal with known changepoints.
#'
#' @param n Length of the signal. Defaults to 2048.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param version \code{"package"} (the default) for this package's own
#'   signal of any length, or \code{"published"} for the one in Appendix B of
#'   Fryzlewicz (2014), the levels rounded as printed there, whose length is
#'   fixed at 2048 and whose noise has standard deviation 10. Use the published
#'   one to compare with numbers in the literature.
#' @return A tibble with columns \code{index} and \code{value}. The \code{true_changepoints}
#'   attribute contains the known changepoint locations.
#' @export
#' @references Donoho, D. L. and Johnstone, I. M. (1994). Ideal spatial adaptation
#'   by wavelet shrinkage. \emph{Biometrika}, 81(3), 425-455.
#'
#'   Fryzlewicz, P. (2014). Wild binary segmentation for multiple
#'   change-point detection. \emph{Annals of Statistics}, 42(6), 2243-2281.
#'   \doi{10.1214/14-AOS1245}
#' @family test signals
#' @examples
#' x <- signal_blocks(seed = 2026)
#' attr(x, "true_changepoints")
#' # PELT recovers all eleven Donoho-Johnstone jumps
#' cpt_detect(x$value, method = "pelt")$changepoints$cp
signal_blocks <- function(n = 2048, seed = NULL,
                          version = c("package", "published")) {
  version <- cpt_match_arg(version)
  if (version == "published") {
    return(published_signal("blocks", n, !missing(n), seed))
  }
  local_seed(seed)
  if (n < 100) {
    cpt_abort("`n` must be at least 100 for the blocks signal.",
              class = "bad_argument")
  }

  # Standard blocks changepoints (scaled to [0,1]) and signed jump sizes
  cp_scaled <- c(0.1, 0.13, 0.15, 0.23, 0.25, 0.40, 0.44, 0.65, 0.76, 0.78, 0.81)
  jumps <- c(4, -5, 3, -4, 5, -4.2, 2.1, 4.3, -3.1, 2.1, -4.2)

  cp_idx <- as.integer(round(cp_scaled * n))
  keep <- cp_idx > 0 & cp_idx < n & !duplicated(cp_idx)
  cp_idx <- cp_idx[keep]
  jumps <- jumps[keep]

  # The Donoho-Johnstone blocks signal is a sum of shifted step functions,
  # f(t) = sum_j h_j K(t - t_j): each segment's level is the cumulative sum
  # of the jumps, not the raw jump height.
  seg_starts <- c(1L, cp_idx + 1L)
  seg_ends <- c(cp_idx, n)
  segment_levels <- c(0, cumsum(jumps))

  signal <- rep(0, n)
  for (i in seq_along(seg_starts)) {
    signal[seg_starts[i]:seg_ends[i]] <- segment_levels[i]
  }

  # Add noise
  signal <- signal + stats::rnorm(n, 0, 1)

  res <- tibble::tibble(index = seq_len(n), value = signal)
  attr(res, "true_changepoints") <- cp_idx
  res
}

#' FMS test signal
#'
#' A piecewise-constant test signal with short and long segments. The
#' published one is named after Frick, Munk and Sieling, who introduced it
#' with SMUCE; this package's own has the same character at any length.
#'
#' @param n Length of the signal. Defaults to 2000.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param version \code{"package"} (the default) for this package's own
#'   signal of any length, or \code{"published"} for the one in Appendix B of
#'   Fryzlewicz (2014), whose length is
#'   fixed at 497 and whose noise has standard deviation 0.3. Use the published
#'   one to compare with numbers in the literature.
#' @return A tibble with columns \code{index} and \code{value}.
#' @export
#' @references Fryzlewicz, P. (2014). Wild binary segmentation for multiple
#'   change-point detection. \emph{Annals of Statistics}, 42(6), 2243-2281.
#'   \doi{10.1214/14-AOS1245}
#' @family test signals
#' @examples
#' x <- signal_fms(seed = 2026)
#' cp <- cpt_detect(x$value, method = "pelt")$changepoints$cp
#' # the smallest jumps (0.5, against noise sd 0.5) are the ones missed
#' cpt_metrics(cp, attr(x, "true_changepoints"), n = nrow(x))$covering
signal_fms <- function(n = 2000, seed = NULL,
                       version = c("package", "published")) {
  version <- cpt_match_arg(version)
  if (version == "published") {
    return(published_signal("fms", n, !missing(n), seed))
  }
  local_seed(seed)
  if (n < 40) {
    cpt_abort("`n` must be at least 40 for the fms signal.",
              class = "bad_argument")
  }

  seg_means <- c(0, 1, 0, -1, 0, 0.5, -0.5, 0)
  seg_lens <- round(n * c(0.2, 0.1, 0.15, 0.1, 0.1, 0.15, 0.1, 0.1))

  # Adjust last segment to match n
  seg_lens[length(seg_lens)] <- n - sum(seg_lens[-length(seg_lens)])

  signal <- rep(seg_means, times = seg_lens)
  cp_idx <- cumsum(seg_lens)[-length(seg_lens)]
  cp_idx <- unique(cp_idx[cp_idx > 0 & cp_idx < n])

  signal <- signal + stats::rnorm(n, 0, 0.5)

  res <- tibble::tibble(index = seq_len(n), value = signal)
  attr(res, "true_changepoints") <- cp_idx
  res
}

#' Mix test signal
#'
#' This package's own signal mixes constant stretches with linear ramps. The
#' published \code{mix} is different: piecewise constant, with levels that
#' shrink as the segments grow, from two short tall ones to two long faint
#' ones, so every change is about equally hard to see.
#'
#' @param n Length of the signal. Defaults to 2000.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param version \code{"package"} (the default) for this package's own
#'   signal of any length, or \code{"published"} for the one in Appendix B of
#'   Fryzlewicz (2014), whose length is
#'   fixed at 560 and whose noise has standard deviation 4. Use the published
#'   one to compare with numbers in the literature.
#' @return A tibble with columns \code{index} and \code{value}.
#' @export
#' @references Fryzlewicz, P. (2014). Wild binary segmentation for multiple
#'   change-point detection. \emph{Annals of Statistics}, 42(6), 2243-2281.
#'   \doi{10.1214/14-AOS1245}
#' @family test signals
#' @examples
#' x <- signal_mix(seed = 2026)
#' attr(x, "true_changepoints")
#' # the linear ramps are not level shifts, so a mean-change detector puts
#' # changepoints inside them rather than at the segment joins
#' cpt_detect(x$value, method = "pelt")$changepoints$cp
signal_mix <- function(n = 2000, seed = NULL,
                       version = c("package", "published")) {
  version <- cpt_match_arg(version)
  if (version == "published") {
    return(published_signal("mix", n, !missing(n), seed))
  }
  local_seed(seed)
  if (n < 40) {
    cpt_abort("`n` must be at least 40 for the mix signal.",
              class = "bad_argument")
  }

  seg_lens <- round(n * c(0.15, 0.2, 0.1, 0.2, 0.15, 0.2))
  seg_lens[length(seg_lens)] <- n - sum(seg_lens[-length(seg_lens)])

  signal <- c(
    rep(0, seg_lens[1]),
    seq(0, 2, length.out = seg_lens[2]),
    rep(2, seg_lens[3]),
    seq(2, -1, length.out = seg_lens[4]),
    rep(-1, seg_lens[5]),
    seq(-1, 1, length.out = seg_lens[6])
  )

  cp_idx <- cumsum(seg_lens)[-length(seg_lens)]
  cp_idx <- unique(cp_idx[cp_idx > 0 & cp_idx < n])
  signal <- signal + stats::rnorm(n, 0, 0.5)

  res <- tibble::tibble(index = seq_len(n), value = signal)
  attr(res, "true_changepoints") <- cp_idx
  res
}

#' Teeth test signal
#'
#' A piecewise-constant signal that alternates between two levels at regular
#' intervals: every 100 observations here, every 10 in the published
#' \code{teeth10}.
#'
#' @param n Length of the signal. Defaults to 2000.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param version \code{"package"} (the default) for this package's own
#'   signal of any length, or \code{"published"} for the one in Appendix B of
#'   Fryzlewicz (2014) (\code{teeth10}), whose length is
#'   fixed at 140 and whose noise has standard deviation 0.4. Use the published
#'   one to compare with numbers in the literature.
#' @return A tibble with columns \code{index} and \code{value}.
#' @export
#' @references Fryzlewicz, P. (2014). Wild binary segmentation for multiple
#'   change-point detection. \emph{Annals of Statistics}, 42(6), 2243-2281.
#'   \doi{10.1214/14-AOS1245}
#' @family test signals
#' @examples
#' x <- signal_teeth(n = 600, seed = 2026)
#' attr(x, "true_changepoints")   # a change every 100 observations
#' cpt_detect(x$value, method = "pelt")$changepoints$cp
signal_teeth <- function(n = 2000, seed = NULL,
                         version = c("package", "published")) {
  version <- cpt_match_arg(version)
  if (version == "published") {
    return(published_signal("teeth", n, !missing(n), seed))
  }
  local_seed(seed)

  teeth_width <- 100
  n_teeth <- floor(n / teeth_width)
  if (n_teeth < 2) {
    cpt_abort("`n` must be at least 200 for the teeth signal ",
              "(two teeth of width 100).", class = "bad_argument")
  }

  vals <- rep(c(0, 3), length.out = n_teeth)
  signal <- rep(vals, each = teeth_width)
  # Pad any remainder with the LAST tooth's level, so the padding does not
  # introduce an undeclared changepoint at the final tooth boundary.
  signal <- c(signal, rep(vals[n_teeth], n - length(signal)))

  cp_idx <- seq(teeth_width, by = teeth_width, length.out = n_teeth - 1)
  signal <- signal + stats::rnorm(n, 0, 0.5)

  res <- tibble::tibble(index = seq_len(n), value = signal)
  attr(res, "true_changepoints") <- cp_idx
  res
}

#' Stairs test signal
#'
#' A monotonically stepping signal (staircase): ten steps here, fifteen in the
#' published \code{stairs10}.
#'
#' @param n Length of the signal. Defaults to 2000.
#' @param seed Optional seed. The seed is scoped to this call:
#'   \code{.Random.seed} is saved and restored, so a seeded call inside a
#'   simulation loop does not pin the loop's own stream.
#' @param version \code{"package"} (the default) for this package's own
#'   signal of any length, or \code{"published"} for the one in Appendix B of
#'   Fryzlewicz (2014) (\code{stairs10}), whose length is
#'   fixed at 150 and whose noise has standard deviation 0.3. Use the published
#'   one to compare with numbers in the literature.
#' @return A tibble with columns \code{index} and \code{value}.
#' @export
#' @references Fryzlewicz, P. (2014). Wild binary segmentation for multiple
#'   change-point detection. \emph{Annals of Statistics}, 42(6), 2243-2281.
#'   \doi{10.1214/14-AOS1245}
#' @family test signals
#' @examples
#' x <- signal_stairs(n = 500, seed = 2026)
#' attr(x, "true_changepoints")   # ten steps, so nine changes
#' cpt_detect(x$value, method = "pelt")$changepoints$cp
signal_stairs <- function(n = 2000, seed = NULL,
                          version = c("package", "published")) {
  version <- cpt_match_arg(version)
  if (version == "published") {
    return(published_signal("stairs", n, !missing(n), seed))
  }
  local_seed(seed)

  n_steps <- 10
  step_size <- n %/% n_steps
  if (step_size < 1) {
    cpt_abort("`n` must be at least 10 for the stairs signal (10 steps).",
              class = "bad_argument")
  }
  heights <- seq(0, by = 2, length.out = n_steps)

  signal <- rep(heights, each = step_size)
  signal <- c(signal, rep(heights[length(heights)], n - length(signal)))

  cp_idx <- seq(step_size, by = step_size, length.out = n_steps - 1)
  signal <- signal + stats::rnorm(n, 0, 0.5)

  res <- tibble::tibble(index = seq_len(n), value = signal)
  attr(res, "true_changepoints") <- cp_idx
  res
}

# Internal: counts, binary outcomes or waiting times whose one parameter
# changes at `changepoints`.
#' @noRd
simulate_family <- function(n, changepoints, change_in, params, family,
                            noise_given, seed) {
  validate_scalar(n, "n", min = 3)
  if (change_in != "mean") {
    cpt_abort("`family = \"", family, "\"` has one parameter, so its change ",
              "is `change_in = \"mean\"` (a change in the rate, probability ",
              "or mean).", class = "unsupported")
  }
  if (noise_given) {
    cpt_abort("`noise`, `sd`, `seasonality` and `sd_trend` shape Gaussian ",
              "noise; a ", family, " series draws its variation from the ",
              "family itself. Drop them.", class = "bad_argument")
  }
  local_seed(seed)
  # As the Gaussian path refuses it: the sort below drops a missing value,
  # so `NA` came back as a series with no change in it and no warning.
  if (anyNA(changepoints)) {
    cpt_abort("`changepoints` must not contain missing values.",
              class = "bad_argument")
  }
  changepoints <- as_cp_locations(changepoints, "changepoints", sort = TRUE)
  keep <- changepoints > 0 & changepoints < n
  if (any(!keep)) {
    cpt_warn("`changepoints`: ", sum(!keep), " outside 1..", n - 1L,
             " dropped.", class = "dropped_input")
  }
  changepoints <- changepoints[keep]
  ends <- unique(c(changepoints, n))
  starts <- c(1L, ends[-length(ends)] + 1L)
  k <- length(ends)
  default <- switch(family, poisson = 5, binomial = 0.5, exponential = 1)
  params <- if (is.null(params) || !length(params)) rep(default, k) else
    as.numeric(unlist(params))
  if (length(params) < k) {
    cpt_warn("`params` has ", length(params), " value(s) for ", k,
             " segments; the last value is reused, so the extra segments ",
             "carry no actual change.", class = "recycled")
  } else if (length(params) > k) {
    # As the Gaussian path says: `changepoints` sets the segments.
    cpt_warn("`params` has ", length(params), " value(s) but ",
             length(changepoints), " changepoint(s) make only ", k,
             " segment(s), so the last ", length(params) - k, " are unused. ",
             "`changepoints` sets the number of segments, not `params`.",
             class = "argument_ignored")
  }
  bad <- switch(family,
    poisson = params < 0,
    binomial = params < 0 | params > 1,
    exponential = params <= 0)
  if (any(!is.finite(params)) || any(bad)) {
    cpt_abort("`params` for `family = \"", family, "\"` must be ",
              switch(family, poisson = "non-negative rates",
                     binomial = "probabilities in [0, 1]",
                     exponential = "positive means"), ".",
              class = "bad_argument")
  }
  value <- numeric(n)
  seg_id <- integer(n)
  signal <- numeric(n)
  for (i in seq_len(k)) {
    idx <- starts[i]:ends[i]
    p <- params[min(i, length(params))]
    value[idx] <- switch(family,
      poisson = stats::rpois(length(idx), p),
      binomial = stats::rbinom(length(idx), 1, p),
      exponential = stats::rexp(length(idx), rate = 1 / p))
    seg_id[idx] <- i
    signal[idx] <- p
  }
  res <- tibble::tibble(index = seq_len(n), value = value, seg_id = seg_id)
  attr(res, "true_changepoints") <- as.integer(changepoints)
  attr(res, "family") <- family
  # The attributes the Gaussian path sets, under the same names: the
  # segments and the true per-observation parameter.
  attr(res, "signal") <- signal
  attr(res, "true_segments") <- tibble::tibble(
    seg_id = seq_len(k), start = starts, end = ends,
    param_estimate = vapply(seq_len(k), function(i) {
      mean(value[starts[i]:ends[i]])
    }, numeric(1)))
  res
}
