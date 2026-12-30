# ---------------------------------------------------------------------------
# A penalty calibrated to the user's own data.
#
# What a penalty means depends on the noise level, on the length and on how
# strongly neighbouring observations depend on one another, and no formula
# knows all three. Here the penalty is found by simulation: series that look
# like the user's and hold no change, and the smallest penalty at which the
# method stays silent on all but a chosen share of them.
# ---------------------------------------------------------------------------

#' Calibrate a penalty to your own series
#'
#' Finds the penalty at which a method reports a changepoint in at most a
#' chosen share of series like yours that contain none. The usual penalties
#' assume independent noise of unit variance: on noise with a lag-one
#' correlation of 0.7 and no change, \code{pelt} at its default reported a
#' changepoint in most series.
#'
#' The penalty is found by simulation. The noise of \code{x} is taken around
#' its own levels (which are searched for, so a series that does change is
#' not mistaken for a noisy one), \code{B} series without a change are drawn
#' from it, and the penalty is the smallest at which the method, with the
#' arguments you pass, stays silent on all but a share \code{target} of them.
#'
#' How the null series are drawn is \code{null}:
#' \describe{
#'   \item{\code{"auto"}}{\code{"ar"} when an autoregression describes the
#'     noise better than independence does, \code{"permute"} otherwise. The
#'     default.}
#'   \item{\code{"permute"}}{The residuals in random order: independent
#'     observations with the distribution of yours, heavy tails included.}
#'   \item{\code{"ar"}}{An autoregression of up to five lags fitted to the
#'     residuals, driven by its own shuffled innovations. Its dependence is
#'     an estimate, and one that errs low in a short series, so the upper
#'     end of its uncertainty is used.}
#'   \item{\code{"block"}}{Blocks of consecutive residuals in random order,
#'     for dependence no autoregression describes. Blocks cut the dependence
#'     at their ends, so this holds the target less well than \code{"ar"}
#'     where both apply.}
#'   \item{\code{"iid"}}{Independent Gaussian noise with the variance of the
#'     residuals: the textbook assumption, for comparison.}
#' }
#' For a change in spread or in distribution the residuals are first divided
#' by the spread of their own stretch of the series. For \code{cpop}, which
#' fits slopes, they are taken around that method's own fits.
#'
#' With a \code{family} other than Gaussian the null series are draws from
#' the family at the mean of \code{x}, as dispersed as \code{x} is around its
#' own levels: a negative binomial for overdispersed counts, a gamma for
#' waiting times. \code{null = "permute"} shuffles the observations instead.
#'
#' Strong dependence costs power whatever the penalty: a level that wanders
#' and a level that shifts look alike. \code{wcm} and \code{decafs} model the
#' dependence and are the better choice there; the printed result says so.
#'
#' @section How well it holds the target:
#' Share of 400 series without a change in which \code{pelt} found one at a
#' penalty calibrated on that same series with a target of 5\%, at 200 and at
#' 1,000 observations. Independent Gaussian noise: 5.2\% and 2.8\%.
#' Student t noise with three degrees of freedom: 3.2\% and 4.0\%.
#' Autocorrelated noise with a lag-one correlation of 0.4: 2.2\% and 2.5\%.
#' With 0.7: 2.5\% and 2.0\%.
#'
#' @param x A numeric vector or time series, or a \code{ggcpt} fit: then its
#'   series, method and settings are used. For the \code{print()},
#'   \code{tidy()} and \code{glance()} methods, a \code{ggcpt_calibration}
#'   object.
#' @param method A method that takes a penalty: \code{"pelt"} (the default),
#'   \code{"binseg"}, \code{"segneigh"}, \code{"amoc"}, \code{"np"},
#'   \code{"fpop"}, \code{"gfpop"}, \code{"cpop"}, \code{"decafs"},
#'   \code{"fastcpd"} or \code{"kernel"}.
#' @param target Largest acceptable probability of reporting a changepoint
#'   in a series that has none. Defaults to \code{0.05}.
#' @param null How the null series are drawn; see Details.
#' @param change_in What may change, as in \code{\link{cpt_detect}()}.
#' @param B Number of null series. Defaults to \code{199}. The target needs
#'   at least \code{1 / target - 1} of them.
#' @param seed Seed for reproducibility.
#' @param ... Arguments of \code{\link{cpt_detect}()}, and through it of the
#'   method: \code{min_segment}, \code{min_effect}, \code{within},
#'   \code{family}, \code{na_action}. The calibration holds for the call with
#'   those arguments. \code{fixed} changepoints cannot be calibrated.
#' @return An object of class \code{ggcpt_calibration}, for the
#'   \code{penalty} argument of \code{\link{cpt_detect}()}: a list with
#'   \code{penalty}, \code{target}, \code{realised} (the share of \code{B}
#'   fresh null series with a changepoint at that penalty, and its 95\%
#'   interval \code{realised_ci}), \code{default_rate} (the share at the
#'   method's default penalty), \code{null}, \code{noise} (what the null
#'   series were drawn from), \code{curve} (the share at every penalty
#'   tried), \code{method}, \code{change_in}, \code{family}, \code{n} and
#'   \code{args}. \code{tidy()} returns the curve, \code{glance()} one row
#'   of the rest, and \code{autoplot()} draws the share against the penalty.
#' @seealso \code{\link{cpt_penalty}()} for the usual penalties,
#'   \code{\link{cpt_learn_penalty}()} to learn one from labelled series,
#'   \code{\link{cpt_assumptions}()} for whether a fit needs this.
#' @export
#' @family detection
#' @examples
#' set.seed(1)
#' noise <- as.numeric(arima.sim(list(ar = 0.5), 200))
#' cal <- cpt_calibrate(noise, method = "amoc", B = 39, seed = 1)
#' cal
#' cpt_detect(noise, method = "amoc", penalty = cal)
cpt_calibrate <- function(x, method = "pelt", target = 0.05,
                          null = c("auto", "permute", "ar", "block", "iid"),
                          change_in = "mean", B = 199, seed = NULL, ...) {
  null <- cpt_match_arg(null)
  validate_scalar(target, "target", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  validate_scalar(B, "B", min = 1)
  B <- as.integer(B)
  allowed <- B - ceiling((1 - target) * (B + 1))
  if (allowed < 0) {
    cpt_abort("`B = ", B, "` null series cannot show a rate of ",
              format(target), ": use at least ", ceiling(1 / target) - 1,
              ".", class = "bad_argument")
  }
  given <- list(...)
  if ("penalty" %in% names(given)) {
    cpt_abort("`penalty` is what cpt_calibrate() finds, so it takes none.",
              class = "bad_argument")
  }
  local_seed(seed)
  if (is_ggcpt(x)) {
    if (!missing(method) || !missing(change_in)) {
      cpt_abort("A fit brings its own `method` and `change_in`. Pass the ",
                "series instead to calibrate another.", class = "bad_argument")
    }
    fit <- x
  } else {
    check_calibratable(check_detect_request(method, change_in))
    # The series itself goes first, so an argument that does not fit it is
    # refused here and not in a simulated one.
    fit <- suppressWarnings(cpt_detect(x, method = method,
                                       change_in = change_in, ...))
    given <- list()
  }
  method <- check_calibratable(scalar_chr(fit$method))
  dots <- simulated_rerun(fit, given, "cpt_calibrate()")
  if (length(dots$fixed) || length(fit$constraints$fixed)) {
    cpt_abort("A `fixed` changepoint is reported whatever the penalty, so ",
              "there is no rate to calibrate.", class = "unsupported")
  }
  dots$penalty <- NULL
  v <- fit$data$value[!is.na(fit$data$value)]
  n <- length(v)
  if (n < 20L) {
    cpt_abort("`cpt_calibrate()` measures the noise of the series, and ", n,
              " observations are too few for that; it needs 20.",
              class = "short_series", data = list(n = n))
  }
  if (is_constant(v)) {
    cpt_abort("The series is constant, so there is no noise to calibrate ",
              "to.", class = "bad_argument")
  }
  family <- fit$family %||% "gaussian"
  change <- native_change_in(method, dots$change_in)
  model <- if (family %in% "gaussian") {
    calibration_noise(v, change, null, fit, dots)
  } else {
    family_noise(v, family, null)
  }

  run <- function(y, penalty) {
    request <- c(list(y, method = method), dots)
    if (!is.null(penalty)) request$penalty <- penalty
    nrow(suppressMessages(suppressWarnings(
      do.call(cpt_detect, request)))$changepoints) > 0L
  }
  # Everything random is drawn before anything is fitted, so the answer does
  # not depend on where, or in what order, the fits run.
  nulls <- replicate(B, draw_null(model), simplify = FALSE)
  fresh <- replicate(B, draw_null(model), simplify = FALSE)
  search <- search_penalty(nulls, run, allowed,
                           start = 2 * log(n) * stats::var(nulls[[1L]]))
  k <- sum(unlist(calibration_map(fresh, run, search$penalty)))
  # `kernel` draws a permutation distribution of its own for every fit at
  # its default, and that default is calibrated for independence already.
  default <- if (method == "kernel") NA_real_ else {
    mean(unlist(calibration_map(nulls, run, NULL)))
  }
  structure(
    list(penalty = search$penalty, target = target, realised = k / B,
         realised_ci = as.numeric(stats::binom.test(k, B)$conf.int),
         default_rate = default, null = model$null,
         noise = model[setdiff(names(model), c("e", "innovations"))],
         curve = search$curve, method = method, change_in = change,
         family = family, n = n, B = B,
         scale = noise_sd(v), args = calibration_args(dots)),
    class = "ggcpt_calibration")
}

# Internal: the methods cpt_calibrate() can serve, or why it cannot.
#' @noRd
check_calibratable <- function(method) {
  if (can_calibrate(method)) return(method)
  ok <- setdiff(penalty_methods(), "geomcp")
  own <- unname(tuning_args()[method])
  cpt_abort("cpt_calibrate() finds a penalty for one series, and `", method,
            "` ", if (identical(method, "geomcp")) {
              "segments several at once"
            } else if (is.na(own)) {
              "takes none"
            } else {
              paste0("takes none: its own setting is `", own, "`")
            }, ". Methods it serves: ", paste(ok, collapse = ", "), ".",
            class = "unsupported", data = list(method = method))
}

#' @noRd
can_calibrate <- function(method) {
  method %in% setdiff(penalty_methods(), "geomcp")
}

# Internal: the change a method really looks for. `np`, `cpop` and `kernel`
# accept the dispatcher's default, "mean", as their own.
#' @noRd
native_change_in <- function(method, change_in) {
  own <- method_change_in_support()[[method]]
  if (identical(change_in, "mean") && !is.null(own) && !"mean" %in% own) {
    own[1L]
  } else {
    change_in
  }
}

# Internal: the arguments a calibration depends on, for comparing with those
# of the call that uses it.
#' @noRd
calibration_args <- function(dots) {
  dots <- dots[setdiff(names(dots), c("change_in", "family", "seed",
                                      "na_action", "within", "keep_fit"))]
  dots <- dots[!vapply(dots, is.null, logical(1))]
  dots[order(names(dots))]
}

# ---- what the null series are drawn from -----------------------------------

# Internal: the noise of a Gaussian-cost request: residuals `e` around the
# levels, and the autoregression that drives them. `z` is how far up its
# standard error the persistence is taken; see raise_persistence().
#' @noRd
calibration_noise <- function(v, change_in, null, fit, dots, z = 0.5) {
  if (!change_in %in% c("mean", "var", "meanvar", "distribution", "slope")) {
    cpt_abort("cpt_calibrate() has no null series for `change_in = \"",
              change_in, "\"`. It covers \"mean\", \"var\", \"meanvar\", ",
              "\"distribution\" and \"slope\".", class = "unsupported")
  }
  dependent <- null %in% c("auto", "ar", "block")
  # Under "auto" and "block" no dependence at all is one of the choices.
  best <- function(fits) {
    s <- vapply(fits, function(f) {
      if (null == "ar") f$score else min(f$score, f$score0)
    }, numeric(1))
    fits[[which.min(s)]]
  }
  f <- if (change_in == "slope") {
    best(own_fits(v, fit, dots, dependent))
  } else {
    best(level_fits(v, dependent, max_splits = 20L))
  }
  level <- mean(v)
  if (change_in %in% c("var", "meanvar", "distribution")) {
    # The square root of the absolute residual is the scale on which a
    # change in spread is easiest to see: at 200 observations a doubling is
    # found in 98% of series, and one is imagined in at most 2%, t noise
    # with two degrees of freedom included.
    s <- best(level_fits(sqrt(abs(f$e)), dependent, max_splits = 20L))
    rms <- sqrt(stats::ave(f$e^2, s$group))
    whole <- sqrt(mean(f$e^2))
    if (s$splits > 0L && all(rms > 0)) {
      n <- length(v)
      f <- score_residuals(f$e / rms * whole, f$splits,
                           if (dependent) min(5L, n %/% 12L) else 0L)
      f$spreads <- s$splits + 1L
    }
  }
  n <- length(v)
  used <- 1L + f$splits
  out <- list(null = null, e = f$e * sqrt(n / max(1, n - used)),
              level = level, sd = sqrt(sum(f$e^2) / max(1, n - used)),
              levels = f$splits + 1L, rho = f$rho, ar = numeric(0),
              persistence = NA_real_, limit = NA_real_, block = NA_integer_)
  out$spreads <- f$spreads
  if (null == "auto") {
    out$null <- if (length(f$ar) && f$score < f$score0) "ar" else "permute"
  }
  if (out$null == "ar") {
    out <- utils::modifyList(out, raise_persistence(f, z))
  } else if (out$null == "block") {
    # Carlstein's (1986) length for a mean, from the lag-one correlation.
    r <- min(0.95, max(0, f$rho + (1 + 3 * f$rho) * (1 + 3 * f$splits) / n))
    out$block <- as.integer(max(1, min(
      n %/% 4, ceiling((sqrt(6) * r / (1 - r^2))^(2 / 3) * n^(1 / 3)))))
  }
  out
}

# Internal: residuals of a slope method around its own fits, from its default
# penalty to sixteen times that: where the slope changes is what is being
# asked, so the data choose among them as they do among levels.
#' @noRd
own_fits <- function(v, fit, dots, dependent) {
  n <- length(v)
  order_max <- if (dependent) min(5L, n %/% 12L) else 0L
  line <- stats::lm.fit(cbind(1, seq_len(n)), v)$residuals
  out <- list(score_residuals(line, 0L, order_max))
  pen <- suppressWarnings(as.numeric(fit$penalty$value))
  if (length(pen) != 1L || !is.finite(pen) || pen <= 0) {
    pen <- 2 * log(n) * noise_sd(v)^2
  }
  for (p in pen * 2^(0:4)) {
    f <- tryCatch(suppressWarnings(do.call(
      cpt_detect, c(list(v, method = scalar_chr(fit$method), penalty = p),
                    dots))), error = function(e) NULL)
    if (is.null(f) || is.null(f$data$fitted) || !nrow(f$changepoints)) next
    out[[length(out) + 1L]] <- score_residuals(
      v - f$data$fitted, nrow(f$changepoints), order_max)
  }
  out
}

# Internal: an autoregression a little above its estimate. The sum of its
# coefficients decides how far the level wanders, and the estimate errs low;
# a penalty calibrated at the plain estimate reported a changepoint in 19% of
# AR(1) series without one, at a correlation of 0.4 and a target of 5%. So
# the sum is corrected for its bias and raised by `z` standard errors. Over
# seven kinds of noise at 200 and 1,000 observations (400 series each), z = 0
# gave at most 7.0%, z = 0.5 at most 7.5% and at most 2.8% on the dependent
# ones, and z = 1.28 cost a tenth of the power at a correlation of 0.7. The
# sum is raised through the first coefficient, which leaves the short-run
# dynamics as they were (Hansen's grid bootstrap moves it the same way).
#' @noRd
raise_persistence <- function(f, z) {
  p <- length(f$ar)
  n <- length(f$e)
  lagged <- stats::embed(f$e, p + 1L)
  x <- lagged[, -1L, drop = FALSE]
  innovations <- as.numeric(lagged[, 1L] - x %*% f$ar)
  s2 <- sum(innovations^2) / max(1, n - 2 * p - 1 - 3 * f$splits)
  inverse <- tryCatch(solve(crossprod(x)), error = function(e) NULL)
  se <- if (is.null(inverse)) 0 else sqrt(max(0, sum(inverse) * s2))
  total <- sum(f$ar)
  limit <- min(0.99, max(total, f$persistence %||% total) + z * se)
  ar <- f$ar
  if (limit > total) ar[1L] <- ar[1L] + limit - total
  # Raised or not, the coefficients must describe a stationary series.
  repeat {
    edge <- min(Mod(polyroot(c(1, -ar))))
    if (!is.finite(edge) || edge > 1.005) break
    ar <- ar * (0.99 * edge)^seq_len(p)
  }
  e <- innovations - mean(innovations)
  list(ar = ar, persistence = total, limit = sum(ar),
       innovations = e * sqrt(s2 / mean(e^2)))
}

# Internal: the noise of a count, binary or waiting-time series: the family
# at the series' mean, as dispersed as the series is around its own levels.
#' @noRd
family_noise <- function(v, family, null) {
  if (!null %in% c("auto", "permute")) {
    cpt_abort("With `family = \"", family, "\"` the null series are draws ",
              "from the family (`null = \"auto\"`) or the observations ",
              "shuffled (`null = \"permute\"`).", class = "unsupported")
  }
  n <- length(v)
  out <- list(null = if (null == "auto") "family" else "permute",
              family = family, n = n, level = mean(v), sd = stats::sd(v),
              levels = 1L, dispersion = NA_real_)
  if (null == "permute") {
    out$e <- v - mean(v)
    return(out)
  }
  # The levels are searched for on the scale that steadies the variance.
  steady <- switch(family, poisson = 2 * sqrt(v + 3 / 8),
                   exponential = , gamma = v^(1 / 3), v)
  fits <- level_fits(steady, TRUE, max_splits = 20L)
  f <- fits[[which.min(vapply(fits, function(f) min(f$score, f$score0),
                              numeric(1)))]]
  mu <- pmax(stats::ave(v, f$group), .Machine$double.eps)
  spread <- switch(family, poisson = mu, exponential = , gamma = mu^2,
                   pmax(mu * (1 - mu), .Machine$double.eps))
  pearson <- (v - mu) / sqrt(spread)
  out$levels <- f$splits + 1L
  if (family != "binomial") {
    out$dispersion <- sum(pearson^2) / max(1, n - 1 - f$splits)
  }
  rho <- sum(pearson[-1L] * pearson[-n]) / sum(pearson^2)
  out$rho <- rho
  if (looks_dependent(rho, n)) {
    cpt_warn("The observations are autocorrelated around the series' own ",
             "levels (", format(round(rho, 2)), " at lag one), and the null ",
             "series for `family = \"", family, "\"` are independent, so ",
             "the penalty found is too small.", class = "dependence",
             data = list(autocorrelation = rho))
  }
  out
}

# Internal: one series without a change.
#' @noRd
draw_null <- function(model) {
  if (model$null == "family") return(draw_family(model))
  n <- length(model$e)
  y <- switch(model$null,
    permute = sample(model$e),
    iid = stats::rnorm(n, 0, model$sd),
    block = {
      b <- model$block
      starts <- sample.int(n - b + 1L, ceiling(n / b), replace = TRUE)
      model$e[as.vector(outer(seq_len(b) - 1L, starts, "+"))[seq_len(n)]]
    },
    ar = {
      burn <- length(model$ar) +
        ceiling(log(0.01) / log(min(0.99, max(0.5, model$limit))))
      e <- sample(model$innovations, n + burn, replace = TRUE)
      as.numeric(stats::filter(e, model$ar, method = "recursive"))[-seq_len(
        burn)]
    })
  model$level + y
}

#' @noRd
draw_family <- function(model) {
  n <- model$n
  m <- model$level
  phi <- model$dispersion
  switch(model$family,
    poisson = if (phi > 1) {
      stats::rnbinom(n, mu = m, size = m / (phi - 1))
    } else {
      stats::rpois(n, m)
    },
    binomial = stats::rbinom(n, 1L, m),
    # A gamma whose squared coefficient of variation is the dispersion.
    pmax(stats::rgamma(n, shape = 1 / phi, scale = m * phi),
         .Machine$double.xmin))
}

# ---- the search ------------------------------------------------------------

# Internal: lapply(), on the workers of a future plan when there is one.
#' @noRd
calibration_map <- function(series, run, penalty) {
  parallel <- requireNamespace("future", quietly = TRUE) &&
    requireNamespace("future.apply", quietly = TRUE) &&
    !inherits(future::plan(), "sequential")
  if (parallel) {
    future.apply::future_lapply(series, run, penalty, future.seed = TRUE)
  } else {
    lapply(series, run, penalty)
  }
}

# Internal: the smallest penalty at which `run` is TRUE for at most `allowed`
# of the series, to 1%. A larger penalty never finds more, so once a series
# is quiet at one penalty it need not be fitted at a larger one, and the
# search is over the pooled count and not over every series.
#' @noRd
search_penalty <- function(series, run, allowed, start) {
  size <- length(series)
  quiet_from <- rep(Inf, size)
  loud_to <- rep(0, size)
  tried <- list()
  count <- function(p, only = seq_len(size)) {
    todo <- only[loud_to[only] < p & quiet_from[only] > p]
    if (length(todo)) {
      loud <- unlist(calibration_map(series[todo], run, p))
      loud_to[todo[loud]] <<- p
      quiet_from[todo[!loud]] <<- p
    }
    k <- sum(loud_to[only] >= p)
    if (length(only) == size) {
      tried[[length(tried) + 1L]] <<- c(p, k)
    }
    k
  }
  bracket <- function(p, allowed, only) {
    if (!is.finite(p) || p <= 0) p <- 1
    steps <- 0L
    up <- count(p, only) > allowed
    repeat {
      q <- if (up) p * 2 else p / 2
      steps <- steps + 1L
      if ((count(q, only) > allowed) != up) break
      if (steps >= 60L) {
        if (!up) return(c(0, q))
        cpt_abort("No penalty keeps this method quiet on series without a ",
                  "change: at ", format(signif(q, 3)), " it still reports ",
                  "one. The penalty does not seem to reach it.",
                  class = "unsupported")
      }
      p <- q
    }
    sort(c(p, q))
  }
  # One series first: it finds the scale of the penalty, which depends on
  # the method, at one fit per step instead of one per series.
  first <- bracket(start, 0L, 1L)
  range <- bracket(1.5 * first[2L], allowed, seq_len(size))
  lo <- range[1L]
  hi <- range[2L]
  while (lo > 0 && hi / lo > 1.01) {
    mid <- sqrt(lo * hi)
    if (count(mid) > allowed) lo <- mid else hi <- mid
  }
  tried <- do.call(rbind, tried)
  tried <- tried[order(tried[, 1L]), , drop = FALSE]
  list(penalty = hi, curve = tibble::tibble(
    penalty = tried[, 1L], n_loud = as.integer(tried[, 2L]),
    rate = tried[, 2L] / size))
}

# ---- using it --------------------------------------------------------------

# Internal: is this calibration about the call it was given to? Another
# method or change reads the number on another scale, so that is refused; a
# series of another length or noise level, or other settings, is a warning.
#' @noRd
check_calibration <- function(cal, method, change_in, family, x, args) {
  if (NCOL(x) > 1L) {
    cpt_abort("A calibrated penalty is for one series, and `x` has ",
              NCOL(x), " columns.", class = "wrong_dimension")
  }
  differs <- c(
    if (!identical(method, cal$method)) {
      paste0("`method = \"", cal$method, "\"`, not \"", method, "\"")
    },
    if (!identical(native_change_in(method, change_in), cal$change_in)) {
      paste0("`change_in = \"", cal$change_in, "\"`, not \"", change_in, "\"")
    },
    if (!identical(family %||% "gaussian", cal$family)) {
      paste0("`family = \"", cal$family, "\"`, not \"",
             family %||% "gaussian", "\"")
    })
  if (length(differs)) {
    cpt_abort("This penalty was calibrated for ", differs[1L], ". The same ",
              "number means something else there; calibrate it for this ",
              "call.", class = "bad_argument")
  }
  v <- as.numeric(as.matrix(x))
  v <- v[!is.na(v)]
  notes <- character(0)
  ratio <- length(v) / cal$n
  if (ratio > 1.5 || ratio < 2 / 3) {
    notes <- c(notes, paste0("a series of ", cal$n, " observations, and this ",
                             "one has ", length(v)))
  }
  s <- noise_sd(v)
  if (identical(scale_invariant(method), FALSE) && is.finite(s) &&
      isTRUE(cal$scale > 0) && (s > 1.5 * cal$scale || s < cal$scale / 1.5)) {
    notes <- c(notes, paste0("noise with a standard deviation of ",
                             format(signif(cal$scale, 2)), ", and this ",
                             "series' is about ", format(signif(s, 2))))
  }
  args <- calibration_args(args)
  nms <- union(names(args), names(cal$args))
  other <- nms[!vapply(nms, function(nm) {
    isTRUE(all.equal(args[[nm]], cal$args[[nm]], check.attributes = FALSE))
  }, logical(1))]
  if (length(other)) {
    notes <- c(notes, paste0("other settings of ",
                             paste0("`", other, "`", collapse = ", ")))
  }
  if (length(notes)) {
    cpt_warn("This penalty was calibrated for ",
             paste(notes, collapse = "; for "), ". Its false-alarm rate here ",
             "is not the ", format(100 * cal$target), "% it was calibrated ",
             "for.", class = "calibration")
  }
  invisible(cal)
}

# Internal: "AR(1) noise, lag-one correlation 0.41, taken as 0.48".
#' @noRd
describe_null <- function(x) {
  m <- x$noise
  sg <- function(v) format(signif(v, 3))
  p <- length(m$ar)
  out <- switch(x$null,
    permute = "the residuals in random order",
    iid = "independent Gaussian noise",
    block = paste0("blocks of ", m$block, " residuals in random order"),
    family = switch(m$family,
      poisson = if (m$dispersion > 1) {
        "negative binomial counts"
      } else {
        "Poisson counts"
      },
      binomial = "independent trials",
      "gamma waiting times"),
    ar = paste0("AR(", p, ") noise, ", if (p == 1L) {
      "lag-one correlation "
    } else {
      "coefficients summing to "
    }, format(round(m$persistence, 2)), ", taken as ",
    format(round(m$limit, 2))))
  if (x$null == "family") {
    paste0(out, " with mean ", sg(m$level), if (is.finite(m$dispersion)) {
      if (m$family == "poisson") {
        paste0(" and variance ", format(round(max(1, m$dispersion), 2)),
               " times that")
      } else {
        paste0(" and a coefficient of variation of ",
               format(round(sqrt(m$dispersion), 2)))
      }
    })
  } else {
    paste0(out, ", sd ", sg(m$sd), " around ", m$levels, " level",
           if (m$levels != 1L) "s", if (!is.null(m$spreads)) {
             paste0(" and ", m$spreads, " spreads")
           })
  }
}

#' @noRd
format_rate <- function(p) {
  paste0(format(round(100 * p, if (p < 0.1) 1 else 0)), "%")
}

#' @rdname cpt_calibrate
#' @param object A \code{ggcpt_calibration} object.
#' @export
print.ggcpt_calibration <- function(x, ...) {
  cat("ggcpt_calibration (method: ", x$method, ", change in ", x$change_in,
      if (!x$family %in% "gaussian") paste0(", ", x$family), ", n = ", x$n,
      ")\n", sep = "")
  cat_field("Penalty", format(signif(x$penalty, 4)), 14L)
  cat_field("Target", paste0("a changepoint in ", format_rate(x$target),
                             " of series like this one without a change"),
            14L)
  cat_field("Realised", paste0(
    format_rate(x$realised), " of ", x$B, " fresh ones (95% interval ",
    format_rate(x$realised_ci[1L]), " to ", format_rate(x$realised_ci[2L]),
    ")"), 14L)
  if (is.finite(x$default_rate)) {
    cat_field("Default", paste0(format_rate(x$default_rate), " at the ",
                                "method's own penalty"), 14L)
  }
  cat_field("Drawn from", describe_null(x), 14L)
  if (isTRUE(x$noise$limit > 0.6) && !x$method %in% "decafs") {
    cat("Dependence this strong hides changes from any penalty. Methods ",
        "that model it:\n`wcm` and `decafs`.\n", sep = "")
  }
  invisible(x)
}

#' @rdname cpt_calibrate
#' @export
tidy.ggcpt_calibration <- function(x, ...) {
  x$curve
}

#' @rdname cpt_calibrate
#' @export
glance.ggcpt_calibration <- function(x, ...) {
  tibble::tibble(
    method = x$method, change_in = x$change_in, family = x$family, n = x$n,
    penalty = x$penalty, target = x$target, realised = x$realised,
    realised_lower = x$realised_ci[1L], realised_upper = x$realised_ci[2L],
    default_rate = x$default_rate, null = x$null,
    ar_order = length(x$noise$ar),
    persistence = x$noise$persistence %||% NA_real_,
    persistence_limit = x$noise$limit %||% NA_real_, sd = x$noise$sd,
    B = x$B)
}

#' @rdname cpt_calibrate
#' @export
autoplot.ggcpt_calibration <- function(object, ...) {
  d <- object$curve
  d <- d[d$penalty > 0, , drop = FALSE]
  ggplot2::ggplot(d, ggplot2::aes(penalty, rate)) +
    ggplot2::geom_hline(yintercept = object$target, linetype = "dotted",
                        colour = "grey40") +
    ggplot2::geom_vline(xintercept = object$penalty, linetype = "dashed",
                        colour = "#0072B2") +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::geom_point(size = 1.8) +
    ggplot2::annotate("text", x = object$penalty, y = 1, hjust = -0.1,
                      vjust = 1, size = 3.2,
                      label = format(signif(object$penalty, 3))) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_continuous(
      limits = c(0, 1), labels = function(v) paste0(100 * v, "%")) +
    ggplot2::labs(
      x = "Penalty (log scale)", y = "Null series with a changepoint",
      title = paste0("Calibrated penalty (", object$method, ")"),
      subtitle = paste0("Dashed: the penalty found; dotted: the target of ",
                        format_rate(object$target))) +
    theme_ggcpt()
}
