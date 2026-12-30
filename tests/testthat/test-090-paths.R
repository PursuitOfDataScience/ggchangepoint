# The options and refusals 0.9.0 added, each checked against a value worked
# out another way where there is one.

quietly <- function(expr) suppressWarnings(suppressMessages(expr))
two_means <- function(n = 120, shift = 3, seed = 1) {
  set.seed(seed)
  stats::rnorm(n) + rep(c(0, shift), each = n / 2)
}
refused <- function(expr, class, regexp = NULL) {
  expect_error(quietly(expr), regexp, class = paste0("ggchangepoint_", class))
}

# ---- cpt_select() -------------------------------------------------------------

test_that("a ladder is scored by the likelihood of its own model", {
  score <- ggchangepoint:::segmentation_score
  n <- 60L
  # -2 log L, the segments' parameters at their maximum.
  m2ll <- function(y, cp, density) {
    g <- findInterval(seq_len(n) - 1L, cp)
    -2 * sum(unlist(lapply(split(y, g), density)))
  }
  gain <- function(change_in, family, y, density, dots = list()) {
    f <- score(change_in, family, dots)$cost
    expect_equal(f(y, 30L) - f(y, integer(0)),
                 m2ll(y, 30L, density) - m2ll(y, integer(0), density),
                 info = paste(change_in, family))
  }
  set.seed(1)
  half <- rep(c(1, 4), each = 30)
  k <- stats::rpois(n, half)
  b <- stats::rbinom(n, 1, half / 5)
  w <- stats::rexp(n, half)
  y <- stats::rnorm(n, 0, half)
  gain("mean", "poisson", k,
       function(s) stats::dpois(s, mean(s), log = TRUE))
  gain("mean", "binomial", b,
       function(s) stats::dbinom(s, 1, mean(s), log = TRUE))
  gain("mean", "exponential", w,
       function(s) stats::dexp(s, 1 / mean(s), log = TRUE))
  gain("mean", "gamma", w, function(s) {
    stats::dgamma(s, shape = 2, scale = mean(s) / 2, log = TRUE)
  }, list(shape = 2))
  gain("mean", "laplace", y, function(s) {
    dev <- abs(s - stats::median(s))
    -log(2 * mean(dev)) - dev / mean(dev)
  })
  gain("var", NULL, y, function(s) {
    stats::dnorm(s, mean(y), sqrt(mean((s - mean(y))^2)), log = TRUE)
  })
  gain("meanvar", NULL, y, function(s) {
    stats::dnorm(s, mean(s), sqrt(mean((s - mean(s))^2)), log = TRUE)
  })
  # One scale for the whole series: 2 n log(mean absolute deviation).
  dev <- function(s) sum(abs(s - stats::median(s)))
  l1 <- score("mean", "l1")$cost
  expect_equal(l1(y, 30L) - l1(y, integer(0)),
               2 * n * log((dev(y[1:30]) + dev(y[31:60])) / dev(y)))
})

test_that("the exact segmentation is the best of them all", {
  set.seed(2)
  y <- stats::rnorm(14, rep(c(0, 2, 0), c(5, 4, 5)))
  got <- ggchangepoint:::exact_segmentation(y, 3)
  rss <- function(cp) ggchangepoint:::mean_rss(y, cp)
  for (k in 1:3) {
    expect_length(got[[k]], k)
    expect_equal(rss(got[[k]]), min(apply(utils::combn(13, k), 2, rss)))
  }
  expect_length(ggchangepoint:::exact_segmentation(1, 3), 0L)
})

test_that("cpt_select() takes a ladder from each kind of engine", {
  skip_on_cran()
  x <- two_means()
  a <- quietly(cpt_select(x, method = "amoc"))
  expect_equal(a$criterion_table$k, 0:1)
  expect_equal(a$k, 1L)
  m <- quietly(cpt_select(x, "pelt", min_segment = 10))
  expect_equal(m$fit$constraints$min_segment, 10)
  expect_output(print(quietly(cpt_select(x, criterion = "crops_elbow"))),
                "heuristic")
  refused(cpt_select(x, index = 1:5), "bad_argument")
  skip_if_not_installed("binsegRcpp")
  b <- quietly(cpt_select(x, "binsegrcpp", k_max = 4))
  expect_equal(b$criterion_table$k, 0:4)
  expect_equal(b$k, 1L)
})

test_that("cross-validation may answer with a K the ladder does not have", {
  skip_if_not_installed("crossvalidationCP")
  set.seed(1)
  x <- stats::rnorm(150, rep(c(0, 4, 0, 4, 0), each = 30))
  s <- quietly(cpt_select(x, "pelt", criterion = "cv", k_max = 6, seed = 1))
  expect_gte(s$k, 4L)
  expect_equal(nrow(s$fit$changepoints), s$k)
})

# ---- tests at a date --------------------------------------------------------------

test_that("cpt_test_at() allows for autocorrelation", {
  skip_on_cran()
  set.seed(3)
  y <- as.numeric(stats::arima.sim(list(ar = 0.6), 200)) +
    rep(c(0, 0.6), each = 100)
  expect_warning(w <- cpt_test_at(y, 101), class = "ggchangepoint_dependence")
  long <- cpt_test_at(y, 101, variance = "longrun")
  expect_gt(long$p_value, w$p_value)
  expect_equal(long$estimate, w$estimate)
  expect_gt(long$conf_high - long$conf_low, w$conf_high - w$conf_low)
  self <- cpt_test_at(y, 101, variance = "selfnorm")
  expect_gt(self$p_value, w$p_value)
  # The statistic of Shao and Zhang (2010), written out, and an interval
  # whose ends are where the test's p-value is 0.05.
  d <- mean(y[101:200]) - mean(y[1:100])
  bridge <- function(v) sum(cumsum(v - mean(v))^2)
  expect_equal(self$statistic,
               d^2 * 100^4 / (200 * (bridge(y[1:100]) + bridge(y[101:200]))))
  at_end <- y - rep(c(0, self$conf_high), each = 100)
  expect_equal(cpt_test_at(at_end, 101, variance = "selfnorm")$p_value, 0.05,
               tolerance = 1e-6)
  sim <- cpt_test_at(y, 101, variance = "longrun", window = 3, B = 49,
                     seed = 1)
  expect_match(sim$method, "simulated")
  expect_true(sim$p_value >= 1 / 50)
  refused(cpt_test_at(y, 101, variance = "longrun", change_in = "var"),
          "unsupported")
  refused(cpt_test_at(rpois(100, 3), 51, variance = "longrun",
                      family = "poisson"), "unsupported")
  refused(cpt_test_at(y, 101, family = "poisson", change_in = "var"),
          "unsupported")
  refused(cpt_test_at(cbind(y, y), 101), "wrong_dimension")
})

test_that("cpt_test_at() has a test for each kind of change", {
  set.seed(4)
  y <- c(stats::rnorm(60), stats::rnorm(60, 1, 2))
  a <- y[1:60]
  b <- y[61:120]
  mv <- cpt_test_at(y, 61, change_in = "meanvar")
  ll <- function(v) sum(stats::dnorm(v, mean(v), sqrt(mean((v - mean(v))^2)),
                                     log = TRUE))
  expect_equal(mv$statistic, 2 * (ll(a) + ll(b) - ll(y)))
  expect_equal(mv$p_value, stats::pchisq(mv$statistic, 2, lower.tail = FALSE))
  ks <- cpt_test_at(y, 61, change_in = "distribution")
  expect_equal(ks$p_value, stats::ks.test(b, a)$p.value)
  # Too little on one side to compare.
  expect_identical(cpt_test_at(y, 2, change_in = "meanvar")$p_value, NA_real_)
  expect_identical(cpt_test_at(y, 2, change_in = "var")$p_value, NA_real_)
  expect_identical(cpt_test_at(y, 2)$p_value, NA_real_)
})

test_that("a formula is tested over a window", {
  skip_on_cran()
  set.seed(5)
  d <- data.frame(z = stats::rnorm(80))
  d$y <- 1 + d$z * rep(c(1, 3), each = 40) + stats::rnorm(80, sd = 0.5)
  w <- cpt_test_at(y ~ z, data = d, when = 38, window = 4, B = 99, seed = 1)
  expect_equal(w$cp, 40L)
  expect_equal(w$p_value, 1 / 100)
  expect_output(print(w), "fixed in advance")
  d$y[3] <- NA
  refused(cpt_test_at(y ~ z, data = d, when = 38), "non_finite")
})

test_that("effects come in the ratio their family is reported in", {
  set.seed(1)
  half <- rep(c(1, 4), each = 60)
  z <- stats::qnorm(0.975)
  w <- stats::rexp(120, half)
  f <- as_ggcpt(60, w)
  f$family <- "exponential"
  e <- cpt_effect(f)
  expect_equal(e$hazard_ratio, mean(w[1:60]) / mean(w[61:120]))
  expect_equal(log(e$hazard_ratio_upper / e$hazard_ratio), z * sqrt(2 / 60))
  b <- stats::rbinom(120, 1, half / 5)
  g <- as_ggcpt(60, b)
  g$family <- "binomial"
  e <- cpt_effect(g)
  # With half a success and half a failure added to each side.
  yes <- c(sum(b[1:60]), sum(b[61:120])) + 0.5
  no <- 61 - yes
  expect_equal(e$odds_ratio, (yes[2] / no[2]) / (yes[1] / no[1]))
  expect_equal(log(e$odds_ratio / e$odds_ratio_lower),
               z * sqrt(sum(1 / yes, 1 / no)))
})

test_that("every coordinate of a panel has its effects", {
  days <- as.Date("2026-01-01") + 0:119
  X <- cbind(u = two_means(), v = two_means(shift = -2, seed = 2))
  e <- cpt_effect(as_ggcpt(60, X, index = days))
  expect_identical(e$coordinate, c("u", "v"))
  expect_equal(e$delta, unname(colMeans(X[61:120, ]) - colMeans(X[1:60, ])))
  expect_equal(e$cp_index, days[c(60, 60)])
  expect_s3_class(ggplot2::autoplot(e), "ggplot")
  none <- cpt_effect(as_ggcpt(integer(0), X[, "u"]))
  expect_equal(nrow(none), 0L)
  expect_match(ggplot2::autoplot(none)$labels$title, "No changepoints")
})

test_that("the split estimate needs a detector and enough data", {
  x <- two_means()
  refused(cpt_effect(as_ggcpt(60, x), method = "split"), "capability_absent")
  short <- quietly(cpt_detect(c(0, 0.1, -0.1, 5, 5.1, 4.9, 5), "pelt"))
  refused(cpt_effect(short, method = "split"), "short_series")
  k <- stats::rpois(200, rep(c(2, 8), each = 100))
  s <- quietly(cpt_effect(cpt_detect(k, "pelt", family = "poisson",
                                     min_segment = 20), method = "split"))
  expect_true(all(s$selection_adjusted))
  expect_true("rate_ratio" %in% names(s))
  # Measured on the even observations, the one at the split left out.
  even <- setdiff(seq(2, 200, 2), s$cp[1] + 1L)
  expect_equal(s$before[1], mean(k[even[even <= s$cp[1]]]))
})

# ---- monitors ----------------------------------------------------------------------

test_that("the start of the change behind an alarm is dated and checked", {
  skip_on_cran()
  set.seed(1)
  days <- as.Date("2026-01-01") + 0:299
  mon <- cpt_monitor("cusum", baseline = stats::rnorm(100), arl0 = 5000)
  mon <- cpt_update(mon, stats::rnorm(300, rep(c(0, 2), each = 150)),
                    index = days)
  ci <- quietly(cpt_confint(mon, alarm = 1))
  expect_equal(ci$alarm_index, days[ci$alarm])
  expect_equal(ci$cp_index, days[ci$cp])
  expect_true(ci$ci_lower <= 150 && 150 <= ci$ci_upper)
  expect_equal(ci$ci_upper_index, days[ci$ci_upper])
  refused(cpt_confint(mon, alarm = 1000), "bad_argument")
  refused(cpt_confint(mon, nonsense = 1), "bad_argument")
  expect_warning(cpt_confint(mon, method = "bootstrap"),
                 class = "ggchangepoint_argument_ignored")
  calm <- cpt_update(cpt_monitor("cusum", baseline = stats::rnorm(100)),
                     rep(0, 20))
  expect_equal(nrow(cpt_confint(calm)), 0L)
})

test_that("a second alarm is dated from the window re-learned after the first", {
  skip_on_cran()
  set.seed(2)
  x <- stats::rnorm(400, rep(c(0, 3, 6, 6), each = 100))
  mon <- cpt_update(cpt_monitor("cusum", self_start = TRUE, relearn = 20), x)
  skip_if(nrow(alarms(mon)) < 2L)
  runs <- ggchangepoint:::monitor_runs(ggchangepoint:::upgrade_monitor(mon))
  first <- alarms(mon)$time[1]
  expect_equal(runs[[2]]$start, first + 21L)
  expect_equal(runs[[2]]$old, x[first + 1:20])
  ci <- quietly(cpt_confint(mon))
  expect_equal(nrow(ci), nrow(alarms(mon)))
  expect_true(ci$ci_lower[1] <= 100 && 100 <= ci$ci_upper[1])
})

test_that("no start is consistent with a trend", {
  skip_on_cran()
  set.seed(3)
  mon <- cpt_monitor("cusum", baseline = stats::rnorm(50, sd = 0.1))
  mon <- cpt_update(mon, seq(0, 60, length.out = 400) +
                      stats::rnorm(400, sd = 0.1))
  expect_warning(ci <- cpt_confint(mon, alarm = 1, after = 300),
                 class = "ggchangepoint_assumption")
  expect_identical(ci$ci_lower, NA_integer_)
  expect_identical(ci$set_size, 0L)
})

test_that("an ocd monitor's alarm has no start to report", {
  skip_if_not_installed("ocd")
  set.seed(1)
  mon <- quietly(cpt_monitor("ocd", baseline = matrix(stats::rnorm(200), 50),
                             thresh = c(8, 60, 60)))
  refused(cpt_confint(mon), "capability_absent")
})

# ---- cpt_calibrate() ---------------------------------------------------------------

test_that("cpt_calibrate() says which methods and changes it cannot serve", {
  x <- two_means(shift = 0)
  refused(cpt_calibrate(x, "geomcp"), "unsupported", "several at once")
  refused(cpt_calibrate(x, "kcp"), "unsupported", "its own setting")
  refused(cpt_calibrate(x, "ecp"), "unsupported")
  refused(cpt_calibrate(stats::rpois(100, 3), family = "poisson",
                        null = "ar"), "unsupported", "shuffled")
})

test_that("each null series is drawn as it says", {
  skip_on_cran()
  draw <- ggchangepoint:::draw_null
  e <- as.numeric(1:40)
  set.seed(1)
  expect_setequal(draw(list(null = "permute", e = e, level = 0)), e)
  # Stretches of eight in a row, wherever they start.
  b <- draw(list(null = "block", e = e, level = 0, block = 8L))
  expect_length(b, 40L)
  expect_true(all(diff(b)[-(8 * (1:4))] == 1))
  i <- draw(list(null = "iid", e = numeric(5000), level = 3, sd = 2))
  expect_equal(c(mean(i), stats::sd(i)), c(3, 2), tolerance = 0.05)
  a <- draw(list(null = "ar", e = numeric(5000), level = 1, ar = 0.6,
                 limit = 0.6, innovations = stats::rnorm(5000)))
  expect_equal(stats::acf(a, plot = FALSE)$acf[2], 0.6, tolerance = 0.1)
  k <- draw(list(null = "family", family = "poisson", n = 5000, level = 4,
                 dispersion = 2))
  expect_equal(c(mean(k), stats::var(k)), c(4, 8), tolerance = 0.1)
  w <- draw(list(null = "family", family = "exponential", n = 5000,
                 level = 4, dispersion = 1))
  expect_equal(c(mean(w), stats::sd(w)), c(4, 4), tolerance = 0.1)
  p <- draw(list(null = "family", family = "binomial", n = 5000,
                 level = 0.3, dispersion = NA))
  expect_equal(mean(p), 0.3, tolerance = 0.1)
})

test_that("a calibration describes the noise it found", {
  skip_on_cran()
  set.seed(1)
  # A spread that doubles is a change, not noise with heavy tails.
  v <- stats::rnorm(200, 0, rep(c(1, 3), each = 100))
  cv <- quietly(cpt_calibrate(v, "pelt", change_in = "var", B = 39, seed = 1))
  expect_equal(cv$noise$spreads, 2L)
  expect_output(print(cv), "2 spreads")
  f <- cpt_detect(v, "pelt", change_in = "var", penalty = cv)
  expect_equal(f$changepoints$cp, 100, tolerance = 0.1)
  # Another kind of change reads the number on another scale.
  refused(cpt_detect(v, "pelt", penalty = cv), "bad_argument")

  k <- stats::rpois(200, 5)
  ck <- quietly(cpt_calibrate(k, "pelt", family = "poisson", B = 39,
                              seed = 1))
  expect_output(print(ck), "Poisson|negative binomial")
  refused(cpt_detect(k, "pelt", penalty = ck), "bad_argument")
  w <- stats::rexp(200)
  cw <- quietly(cpt_calibrate(w, "pelt", family = "exponential", B = 39,
                              seed = 1))
  expect_output(print(cw), "coefficient of variation")
  slow <- stats::rpois(300, exp(1.5 + as.numeric(
    stats::arima.sim(list(ar = 0.8), 300, sd = 0.4))))
  expect_warning(suppressMessages(cpt_calibrate(
    slow, "pelt", family = "poisson", B = 19, seed = 1)),
    class = "ggchangepoint_dependence")

  y <- as.numeric(stats::arima.sim(list(ar = 0.6), 200))
  bl <- quietly(cpt_calibrate(y, null = "block", B = 39, seed = 1))
  expect_gt(bl$noise$block, 1L)
  one <- quietly(cpt_calibrate(y, null = "ar", B = 39, seed = 1))
  expect_equal(one$null, "ar")
  expect_output(print(one), "lag-one correlation|coefficients summing")
})

test_that("a slope is calibrated around lines", {
  skip_on_cran()
  skip_if_not_installed("cpop")
  set.seed(1)
  y <- c(seq(0, 10, length.out = 60), seq(10, 0, length.out = 60)) +
    stats::rnorm(120)
  cal <- quietly(cpt_calibrate(y, "cpop", B = 19, seed = 1))
  # The bend is not noise: around one line the residuals are four times this.
  expect_lt(cal$noise$sd, 1.5)
  f <- quietly(cpt_detect(y, "cpop", penalty = cal))
  expect_equal(nrow(f$changepoints), 1L)
})

test_that("a calibration is the same on the workers of a plan", {
  skip_on_cran()
  skip_if_not_installed("future.apply")
  x <- two_means(shift = 0)
  one <- quietly(cpt_calibrate(x, B = 39, seed = 1))
  old <- quietly(future::plan(future::multisession, workers = 2))
  on.exit(future::plan(old), add = TRUE)
  expect_equal(quietly(cpt_calibrate(x, B = 39, seed = 1))$penalty,
               one$penalty)
})

# ---- what a re-run needs ------------------------------------------------------------

test_that("a value per observation is not replayed on another series", {
  skip_on_cran()
  skip_if_not_installed("fastcpd")
  set.seed(1)
  z <- cbind(stats::rnorm(120), stats::rnorm(120))
  y <- as.numeric(z %*% c(1, 1)) * rep(c(1, 3), each = 60) +
    stats::rnorm(120, sd = 0.3)
  f <- quietly(cpt_detect(y, "fastcpd", family = "lm", covariates = z))
  expect_identical(attr(f$engine_args, "per_observation"), "covariates")
  refused(cpt_confint(f, method = "bootstrap", B = 5), "capability_absent")
  refused(cpt_influence(f), "capability_absent")
})

test_that("an argument that could not be read back is named", {
  x <- two_means()
  f <- cpt_detect(x, "binseg", Q = 3)
  attr(f$engine_args, "not_recovered") <- "test.stat"
  expect_warning(cpt_stability(f, B = 5, seed = 1),
                 class = "ggchangepoint_argument_ignored")
})

# ---- regressions --------------------------------------------------------------------

broken_model <- function(n = 120, seed = 1) {
  set.seed(seed)
  d <- data.frame(z = stats::rnorm(n))
  d$y <- 1 + d$z * rep(c(1, 4), each = n / 2) + stats::rnorm(n, sd = 0.5)
  d
}

test_that("a formula refuses what a regression has no meaning for", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  d <- broken_model()
  fit <- function(...) cpt_detect(y ~ z, data = d, ...)
  refused(fit(method = "strucchange", change_in = "var"), "unsupported")
  refused(fit(method = "strucchange", min_effect = 1), "unsupported")
  refused(fit(method = c("strucchange", "fastcpd")), "bad_argument")
  refused(cpt_detect(y ~ z, data = transform(d, z = Inf),
                     method = "strucchange"), "non_finite")
  gap <- d
  gap$z[5] <- NA
  refused(cpt_detect(y ~ z, data = gap, method = "strucchange"),
          "non_finite", "omit")
  refused(cpt_detect(y ~ z, data = d[1:3, ], method = "strucchange"),
          "short_series")
  skip_if_not_installed("segmented")
  refused(fit(method = "segmented", fixed = 60), "unsupported", "psi")
  skip_if_not_installed("fastcpd")
  refused(fit(method = "fastcpd", min_segment = 10), "unsupported")
})

test_that("a regression takes gaps, fixed changes and windows", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  d <- broken_model()
  d$z[c(20, 59)] <- NA
  f <- quietly(cpt_detect(y ~ z, data = d, method = "strucchange",
                          na_action = "omit"))
  expect_equal(f$changepoints$cp, 60L, tolerance = 0.05)
  co <- tidy(f, "coefficients")
  later <- stats::lm(y ~ z, d[(f$changepoints$cp + 1):120, ])
  expect_equal(co$estimate[co$segment == 2], unname(stats::coef(later)))
  held <- quietly(cpt_detect(y ~ z, data = d, method = "strucchange",
                             na_action = "omit", fixed = 30))
  expect_true(30L %in% held$changepoints$cp)
  expect_identical(held$changepoints$fixed[held$changepoints$cp == 30], TRUE)
  out <- quietly(cpt_detect(y ~ z, data = d, method = "strucchange",
                            na_action = "omit", within = c(80, 110),
                            keep_fit = FALSE))
  expect_false(any(out$changepoints$cp < 80))
  expect_null(out$fit)
})

test_that("the coefficients of a series fit are its levels and lines", {
  x <- two_means()
  f <- cpt_detect(x, "pelt")
  cp <- f$changepoints$cp
  co <- tidy(f, "coefficients", conf_level = 0.9)
  expect_equal(co$estimate, c(mean(x[1:cp]), mean(x[(cp + 1):120])))
  one <- stats::t.test(x[1:cp], conf.level = 0.9)$conf.int
  expect_equal(c(co$conf_low[1], co$conf_high[1]), as.numeric(one))
  s <- as_ggcpt(60, x, change_in = "slope")
  line <- stats::lm(v ~ t, data.frame(v = x[1:60], t = 1:60))
  co <- tidy(s, "coefficients")
  expect_equal(co$estimate[co$segment == 1], unname(stats::coef(line)))
  X <- cbind(u = x, v = two_means(seed = 2))
  m <- tidy(as_ggcpt(60, X), "coefficients")
  expect_equal(m$estimate, c(mean(X[1:60, 1]), mean(X[61:120, 1]),
                             mean(X[1:60, 2]), mean(X[61:120, 2])))
  expect_identical(m$coordinate, rep(c("u", "v"), each = 2))
})

test_that("a segment model names what it cannot use", {
  skip_on_cran()
  x <- two_means()
  f <- cpt_detect(x, "pelt")
  refused(cpt_segment_models(x), "bad_argument")
  refused(cpt_segment_models(f, engine = "lm"), "bad_argument")
  refused(cpt_segment_models(f, model = "value ~ 1"), "bad_argument")
  refused(cpt_segment_models(f, coordinate = 1), "bad_argument")
  refused(cpt_segment_models(f, data = data.frame(a = 1:3)), "bad_argument")
  refused(cpt_segment_models(f, data = data.frame(value = 1:120)),
          "bad_argument", "Rename")
  w <- as_ggcpt(60, cbind(u = x, v = -x))
  refused(cpt_segment_models(w, coordinate = "w"), "bad_argument")
  expect_equal(tidy(cpt_segment_models(w, coordinate = 2))$estimate,
               c(mean(-x[1:60]), mean(-x[61:120])))
  refused(predict(f, models = 1), "bad_argument")
  set.seed(2)
  z <- stats::rnorm(120)
  m <- cpt_segment_models(f, value ~ z, data = data.frame(z = z))
  first <- seq_len(f$changepoints$cp)
  own <- stats::lm(v ~ z, data.frame(v = x[first], z = z[first]))
  expect_equal(tidy(m)$estimate[1:2], stats::coef(own), ignore_attr = TRUE)
  # A model that cannot be fitted on a segment is a gap, not an error.
  bad <- cpt_segment_models(f, value ~ nothing_called_this)
  expect_equal(nrow(tidy(bad)), 0L)
  expect_true(all(is.na(glance(bad)$AIC)))
  refused(predict(f, models = bad), "engine_error")
})

test_that("a forecast has the interval of its family", {
  set.seed(1)
  w <- stats::rexp(200, rep(c(1, 0.25), each = 100))
  f <- as_ggcpt(100, w)
  f$family <- "exponential"
  p <- predict(f, h = 2)
  m <- mean(w[101:200])
  expect_equal(p$.pred, c(m, m))
  # A new waiting time over the mean of 100 is F(2, 200).
  expect_equal(p$.upper[1], m * stats::qf(0.975, 2, 200))
  expect_equal(p$.lower[1], m * stats::qf(0.025, 2, 200))
  b <- as_ggcpt(100, stats::rbinom(200, 1, rep(c(0.2, 0.7), each = 100)))
  b$family <- "binomial"
  expect_equal(predict(b)$.pred, mean(b$data$value[101:200]))
  expect_false(".lower" %in% names(predict(b)))
})

# ---- the counterfactual ---------------------------------------------------------------

test_that("a change no model reaches has no counterfactual, and says so", {
  x <- two_means()
  f <- cpt_detect(x, "pelt")
  refused(cpt_counterfactual(x), "bad_argument")
  expect_warning(cf <- cpt_counterfactual(f, value ~ nothing_called_this),
                 class = "ggchangepoint_engine_failed")
  expect_equal(nrow(cf), 0L)
  expect_output(print(cf), "no counterfactual")
  k <- stats::rpois(120, rep(c(3, 9), each = 60))
  g <- cpt_detect(k, "pelt", family = "poisson")
  cf <- cpt_counterfactual(g)
  cp <- g$changepoints$cp[1]
  expect_equal(cf$counterfactual[1], mean(k[1:cp]))
  expect_true(all(cf$lower >= 0))
  expect_s3_class(tidy(cf), "tbl_df")
  # A model whose predictions carry no interval.
  lo <- cpt_counterfactual(f, value ~ time, engine = stats::loess)
  expect_true(all(is.na(lo$lower)))
})

# ---- several methods on one series ----------------------------------------------

test_that("fits already made are compared as they are", {
  skip_on_cran()
  x <- two_means()
  a <- cpt_detect(x, "pelt")
  b <- cpt_detect(x, "amoc", penalty = 1e6)
  tab <- ggcpt_compare_table(list(ours = a, theirs = b))
  expect_identical(tab$method, c("ours", "theirs"))
  expect_identical(tab$cp, c(a$changepoints$cp, NA))
  expect_identical(tab$status, c("found", "none"))
  p <- ggcpt_compare(list(ours = a, theirs = b))
  expect_identical(levels(p$data$method), c("ours", "theirs"))
  # Without names each is known by its method, and twice the same by a number.
  expect_identical(ggcpt_compare_table(list(a, a))$method, c("pelt", "pelt 1"))
  refused(ggcpt_compare(x, methods = list("pelt", 3)), "bad_argument",
          "element 2")
  refused(ggcpt_compare(x, methods = character(0)), "bad_argument", "empty")
  refused(ggcpt_compare(x + 1, methods = list("pelt", a)), "bad_argument",
          "another")
})

test_that("a comparison has the dates of a series that has them", {
  x <- stats::ts(two_means(), start = c(2001, 1), frequency = 12)
  tab <- ggcpt_compare_table(x, methods = c("pelt", "amoc"))
  expect_equal(as.numeric(tab$cp_index), as.numeric(stats::time(x))[tab$cp])
})

test_that("several coordinates are compared in one panel each", {
  skip_on_cran()
  skip_if_not_installed("ecp")
  set.seed(2)
  X <- cbind(a = c(stats::rnorm(40), stats::rnorm(40, 4)),
             b = 100 + c(stats::rnorm(40), stats::rnorm(40, 4)))
  fits <- list(e = quietly(cpt_detect(X, "ecp")),
               s = quietly(cpt_detect(X, "ecp", min_segment = 20)))
  p <- ggcpt_compare(fits)
  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$layout$layout), 4L)
  expect_equal(built$data[[2]]$xintercept, rep(40, 4))
  o <- ggplot2::ggplot_build(ggcpt_compare(fits, layout = "overlay"))
  expect_equal(nrow(o$layout$layout), 2L)
  # Each panel's rules span that panel's own values.
  rules <- o$data[[2]]
  for (j in 1:2) {
    r <- rules[rules$PANEL == j, ]
    expect_equal(range(r$ymin, r$ymax),
                 range(X[, j]) + c(-1, 1) * 0.05 * diff(range(X[, j])))
  }
  # A univariate method named beside them did not run, and the plot says so.
  o2 <- quietly(ggcpt_compare(X, c("ecp", "pelt"), layout = "overlay"))
  expect_match(o2$labels$caption, "Did not run: pelt")
  tab <- quietly(ggcpt_compare_table(X, c("ecp", "pelt")))
  expect_identical(tab$status, c("found", "failed"))
})

test_that("fits made on distances are compared on them", {
  skip_on_cran()
  x <- two_means(60)
  D <- stats::dist(x)
  f <- cpt_detect(D, "kernel", seed = 1)
  # The other methods got the matrix of distances as a series of 60
  # coordinates.
  tab <- quietly(ggcpt_compare_table(f, methods = c("kernel", "pelt")))
  expect_equal(tab$method, c("kernel", "kernel 1", "pelt"))
  expect_equal(tab$cp, c(f$changepoints$cp, f$changepoints$cp, NA))
  expect_match(tab$message[3], "distances")
  again <- quietly(ggchangepoint:::fan_fits(f, "kernel", seed = 1))[[2]]
  expect_true(again$from_dist)
  expect_equal(again$fit$distance, f$fit$distance)
  # The distances first, and the fit among the methods.
  tab <- quietly(ggcpt_compare_table(D, methods = list("kernel", mine = f)))
  expect_equal(tab$method, c("kernel", "mine"))
  refused(ggcpt_compare_table(2 * D, methods = list("kernel", mine = f)),
          "bad_argument", "another")
  # Without the distances there is nothing to run another method on, but
  # the fits themselves can be set side by side.
  lean <- cpt_detect(D, "kernel", seed = 1, keep_fit = FALSE)
  refused(ggcpt_compare_table(lean, methods = "kernel"), "capability_absent",
          "not stored")
  expect_equal(ggcpt_compare_table(list(lean, f))$cp, rep(f$changepoints$cp, 2))
})

test_that("a fit is recognised by all of the data it was made on", {
  skip_on_cran()
  skip_if_not_installed("changepoints")
  set.seed(3)
  # A network fit keeps the average edge weight, not the networks.
  X <- matrix(stats::rbinom(40 * 16, 1, rep(c(0.2, 0.8), each = 20)), 40)
  f <- quietly(cpt_detect(X, "network", n_intervals = 10, n_perm = 10,
                          seed = 1))
  g <- f
  g$changepoints <- g$changepoints[0, ]
  tab <- ggcpt_compare_table(X, methods = list(a = f, b = g))
  expect_identical(unique(tab$method), c("a", "b"))
  refused(ggcpt_compare_table(f, methods = "pelt"), "capability_absent",
          "networks")
  # The functional engines report the mean over the coordinates.
  h <- as_ggcpt(20, X)
  h$data$value <- rowMeans(X)
  expect_equal(ggcpt_compare_table(X, methods = list(h))$cp, 20L)
  X[1, 5] <- 1 - X[1, 5]
  refused(ggcpt_compare_table(X, methods = list(h)), "bad_argument",
          "another")
})

test_that("a flat series is compared", {
  p <- quietly(ggcpt_compare(rep(1, 40), methods = "pelt"))
  expect_s3_class(p, "ggplot")
  expect_equal(ggchangepoint:::pad_range(rep(1, 4)), 1)
})

# ---- the result classes when columns are dropped -----------------------------------

test_that("a result keeps its class while it has its columns", {
  skip_on_cran()
  x <- two_means()
  fit <- cpt_detect(x, "pelt")
  cover <- quietly(cpt_confint_coverage("pelt", routes = "conformal", n = 60,
                                        n_sim = 2, seed = 1))
  gone <- cpt_counterfactual(fit)
  abrupt <- quietly(cpt_abruptness(fit))
  for (r in list(cover, gone, abrupt)) {
    cl <- class(r)[1]
    expect_s3_class(r[seq_len(nrow(r)), ], cl)
    expect_false(inherits(r[, 1], cl), info = cl)
    expect_s3_class(r[, 1], "tbl_df")
    expect_true(is.atomic(r[[1]]))
    expect_true(is.atomic(r[, 1, drop = TRUE]), info = cl)
  }
})

# ---- stability ------------------------------------------------------------------------

test_that("cpt_stability() resamples in the blocks it was asked for", {
  skip_on_cran()
  x <- two_means()
  s <- cpt_stability(x, B = 10, bootstrap = "block", block_length = 7,
                     seed = 1)
  expect_identical(s$block_length, 7L)
  expect_output(print(s), "block length 7")
  # A block no longer than a quarter of the series.
  s <- cpt_stability(x, B = 5, bootstrap = "block", block_length = 100,
                     seed = 1)
  expect_identical(s$block_length, 30L)
  # A series the fit reproduces exactly has no residual correlation.
  s <- quietly(cpt_stability(rep(c(0, 5), each = 40), B = 5,
                             bootstrap = "block", seed = 1))
  expect_identical(s$block_length, as.integer(ceiling(80^(1 / 3))))
  expect_equal(s$frequency$freq[40], 1)
  refused(cpt_stability(x, bootstrap = "block", block_length = 0),
          "bad_argument")
})

test_that("a replicate on which the detector stops is left out and reported", {
  skip_on_cran()
  x <- two_means()
  calls <- new.env()
  calls$n <- 0L
  registered <- function(fun) {
    cpt_register_method("flaky", fun, change_in = "mean", overwrite = TRUE)
  }
  withr::defer(cpt_unregister_method("flaky"))
  # The first call is the fit, then every other one stops.
  registered(function(x, ...) {
    calls$n <- calls$n + 1L
    if (calls$n > 1L && calls$n %% 2L == 0L) stop("no convergence")
    changepoint::cpts(changepoint::cpt.mean(x, method = "PELT"))
  })
  expect_warning(s <- cpt_stability(x, "flaky", B = 10, seed = 1),
                 "failed on 5 of 10", class = "ggchangepoint_replicates_failed")
  expect_identical(s$n_failed, 5L)
  expect_equal(max(s$frequency$freq), 1)
  expect_output(print(s), "5 replicate\\(s\\) failed")
  # The search of the reversed series is the call after the replicates.
  calls$n <- 0L
  s <- quietly(cpt_stability(x, "flaky", B = 10, seed = 1))
  expect_identical(s$reversal$survives, NA)
  calls$n <- 0L
  registered(function(x, ...) {
    calls$n <- calls$n + 1L
    if (calls$n > 1L) stop("no convergence")
    60L
  })
  refused(cpt_stability(x, "flaky", B = 4, seed = 1), "engine_error",
          "no convergence")
})

# ---- intervals and tests -------------------------------------------------------------

test_that("an interval route is named, scored and refused as it applies", {
  skip_on_cran()
  x <- two_means()
  fit <- cpt_detect(x, "pelt")
  refused(cpt_confint(1:3), "bad_argument")
  # A score belongs to the conformal route, so naming one asks for it.
  expect_identical(cpt_confint(fit, score = "rank")$source, "conformal")
  expect_warning(cpt_confint(fit, method = "bootstrap", B = 10, seed = 1,
                             score = "rank"),
                 "belongs to", class = "ggchangepoint_argument_ignored")
  mon <- cpt_monitor("cusum", baseline = stats::rnorm(50))
  expect_warning(cpt_confint(mon, B = 10, seed = 1), "`B`, `seed` do not",
                 class = "ggchangepoint_argument_ignored")
  d <- cpt_detect(stats::dist(x), "kernel", seed = 1)
  refused(cpt_confint(d, method = "bootstrap"), "capability_absent",
          "distances")
  # With dates and no changepoint, the columns are those of a table that has
  # rows.
  dates <- as.Date("2026-01-01") + 0:59
  none <- cpt_detect(two_means(60, shift = 0), "pelt", index = dates)
  expect_equal(nrow(none$changepoints), 0L)
  empty <- cpt_confint(none)
  expect_equal(nrow(empty), 0L)
  expect_s3_class(empty$ci_lower_index, "Date")
})

test_that("a bootstrap interval reports the replicates it could not use", {
  skip_on_cran()
  x <- two_means()
  calls <- new.env()
  registered <- function(fun) {
    calls$n <- 0L
    cpt_register_method("flaky", fun, change_in = "mean", overwrite = TRUE)
  }
  withr::defer(cpt_unregister_method("flaky"))
  after_first <- function(then) {
    force(then)
    function(x, ...) {
      calls$n <- calls$n + 1L
      if (calls$n == 1L) return(60L)
      then(calls$n)
    }
  }
  interval <- function(fit) {
    cpt_confint(fit, method = "bootstrap", B = 10, seed = 1)
  }
  registered(after_first(function(i) if (i %% 2 == 0) stop("odd") else 61L))
  fit <- cpt_detect(x, "flaky")
  expect_warning(ci <- interval(fit), "failed on 5 of 10",
                 class = "ggchangepoint_replicates_failed")
  expect_equal(ci$n_replicates, 5L)
  expect_equal(c(ci$ci_lower, ci$ci_upper), c(60L, 61L))
  # Nothing found is not a failure, and is said in those words.
  registered(after_first(function(i) if (i %% 2 == 0) integer(0) else 61L))
  fit <- cpt_detect(x, "flaky")
  expect_warning(ci <- interval(fit), "found no changepoints in 5 of 10",
                 class = "ggchangepoint_replicates_failed")
  registered(after_first(function(i) integer(0)))
  fit <- cpt_detect(x, "flaky")
  expect_warning(ci <- interval(fit), "found no changepoints in 10 of 10")
  expect_equal(c(ci$ci_lower, ci$ci_upper, ci$n_replicates), c(60L, 60L, 0L))
  registered(after_first(function(i) stop("no convergence")))
  fit <- cpt_detect(x, "flaky")
  refused(interval(fit), "engine_error", "no convergence")
  cpt_unregister_method("flaky")
  refused(interval(fit), "capability_absent", "no longer registered")
  registered(function(x, ...) 60L)
})

test_that("a posterior interval stays in its own window", {
  x <- c(two_means(80, 5), two_means(80, -5, seed = 2) + 5)
  prob <- rep(0.001, 160)
  prob[c(40, 120)] <- 0.9
  with_profile <- function(prob) {
    fit <- as_ggcpt(c(40, 80, 120), x)
    fit$method <- "bcp"
    fit$fit <- structure(list(posterior.prob = prob), class = "bcp")
    fit
  }
  fit <- with_profile(prob)
  expect_identical(ggchangepoint:::posterior_prob_profile(fit), prob)
  ci <- quietly(cpt_confint(fit, method = "posterior", level = 0.5))
  expect_equal(ci$ci_lower[c(1, 3)], c(40L, 120L))
  expect_true(all(ci$ci_lower >= c(1, 61, 101)))
  expect_true(all(ci$ci_upper <= c(60, 100, 159)))
  # No mass at all in a window leaves the estimate.
  prob[61:100] <- 0
  ci <- quietly(cpt_confint(with_profile(prob), method = "posterior",
                            level = 0.5))
  expect_equal(c(ci$ci_lower[2], ci$ci_upper[2]), c(80L, 80L))
})

test_that("fixed changepoints and windows follow a changed series", {
  move <- ggchangepoint:::map_rerun_positions
  # Reversed: a change after p is one after n - p.
  d <- move(list(fixed = c(30L, 60L), within = rbind(c(10, 20), c(70, 90))),
            function(p) 100 - p, 100)
  expect_equal(d$fixed, c(40L, 70L))
  expect_equal(d$within, rbind(c(80, 90), c(10, 30)))
  # Cut to the first half: what is left of a window, and nothing of the rest.
  d <- move(list(fixed = c(30L, 60L), within = rbind(c(40, 70), c(70, 90))),
            identity, 50)
  expect_equal(d$fixed, 30L)
  expect_equal(d$within, rbind(c(40, 49)))
  d <- move(list(fixed = 60L, within = cbind(70, 90)),
            function(p) rep(NA_real_, length(p)), 50)
  expect_null(d$fixed)
  expect_null(d$within)
})

test_that("a detection request is checked before anything is run", {
  ask <- ggchangepoint:::check_detect_request
  refused(ask(NA_character_), "bad_argument")
  refused(ask(c("pelt", "amoc")), "bad_argument")
  refused(ask("no such method"), "unknown_method")
  refused(ask("pelt", "colour"), "bad_argument")
  expect_identical(ask("pel"), "pelt")
  planned <- ggchangepoint:::planned_methods()$method
  if (length(planned)) refused(ask(planned[1]), "planned_method")
  cpt_register_method("mine", function(x, ...) 5L, change_in = "mean",
                      overwrite = TRUE)
  withr::defer(cpt_unregister_method("mine"))
  expect_identical(ask("mine"), "mine")
  refused(ask("mine", "var"), "unsupported", "Supported: mean")
})

test_that("cpt_test() allows for autocorrelation around the fit's segments", {
  set.seed(6)
  e <- as.numeric(stats::arima.sim(list(ar = 0.6), 200))
  fit <- as_ggcpt(100, e + rep(c(0, 1), each = 100))
  plain <- quietly(cpt_test(fit))
  long <- quietly(cpt_test(fit, variance = "longrun"))
  self <- quietly(cpt_test(fit, variance = "selfnorm"))
  expect_gt(long$p_value, plain$p_value)
  expect_gt(self$p_value, plain$p_value)
  # The same numbers as for a date given in advance.
  y <- fit$data$value
  expect_equal(long$p_value, cpt_test_at(y, 101, variance = "longrun")$p_value)
  expect_equal(self$p_value,
               cpt_test_at(y, 101, variance = "selfnorm")$p_value)
  seg <- quietly(cpt_test(fit, type = "segment", variance = "longrun"))
  expect_equal(seg$p_value, long$p_value)
  # The larger the change that would not matter, the weaker the evidence.
  r <- vapply(c(0, 0.5, 5), function(r) {
    quietly(cpt_test(fit, variance = "longrun", relevance = r))$p_value
  }, numeric(1))
  expect_equal(r[1], long$p_value / 2, tolerance = 1e-10)
  expect_true(r[2] > r[1] && r[3] > 0.99)
  refused(cpt_test(fit, variance = "selfnorm", relevance = 1), "unsupported")
  refused(cpt_test(y), "bad_argument")
  # A segment of one observation has no spread to compare.
  short <- as_ggcpt(c(1, 100), y)
  one <- quietly(cpt_test(short, relevance = 0.5))
  expect_identical(is.na(one$p_value), c(TRUE, FALSE))
  none <- as_ggcpt(integer(0), y)
  expect_equal(nrow(quietly(cpt_test(none, type = "segment"))), 0L)
  expect_equal(nrow(quietly(cpt_test(none, variance = "longrun"))), 0L)
})

test_that("Chow tests count the rows that were observed", {
  skip_if_not_installed("strucchange")
  y <- two_means(120)
  gone <- c(5, 20, 90)
  y[gone] <- NA
  fit <- quietly(cpt_detect(y, "strucchange", na_action = "omit"))
  got <- quietly(cpt_test(fit))
  cp <- fit$changepoints$cp
  side <- seq_along(y) > cp
  a <- stats::anova(stats::lm(y ~ 1), stats::lm(y ~ side))
  expect_equal(got$statistic, a$F[2])
  expect_equal(got$p_value, a$`Pr(>F)`[2])
  expect_equal(got$cp, cp)
})

test_that("a changepoint in no NSP region has no interval", {
  skip_on_cran()
  skip_if_not_installed("nsp")
  y <- two_means(120)
  fit <- as_ggcpt(c(15, 60), y)
  expect_message(ci <- cpt_confint(fit, method = "nsp", seed = 1, M = 100),
                 "1 of 2 changepoint")
  expect_identical(is.na(ci$ci_lower), c(TRUE, FALSE))
  expect_true(ci$ci_lower[2] <= 60 && ci$ci_upper[2] >= 60)
})

test_that("Davies' test is of the line a segmented fit started from", {
  skip_if_not_installed("segmented")
  set.seed(7)
  t <- 1:120
  y <- 0.1 * pmax(t - 60, 0) + stats::rnorm(120, sd = 0.3)
  fit <- quietly(cpt_detect(y, "segmented", change_in = "slope"))
  p <- quietly(cpt_test(fit))$p_value
  expect_lt(p, 1e-6)
  # A fit saved before the base model was kept with it is fitted again.
  attr(fit$fit, "ggcpt_base") <- NULL
  expect_equal(quietly(cpt_test(fit))$p_value, p)
})

# ---- files -----------------------------------------------------------------------------

test_that("an engine argument of any shape comes back from a file", {
  skip_if_not_installed("jsonlite")
  ea <- list(one = 3, several = c(1.5, 2), named = c(a = 1L, b = 2L),
             square = matrix(1:4 / 7, 2), none = character(0),
             parts = list(min = 2, labels = c(x = "u", y = "v")),
             fun = function(x) x)
  attr(ea, "per_observation") <- "weights"
  attr(ea, "not_recovered") <- "lost"
  text <- jsonlite::toJSON(ggchangepoint:::encode_engine_args(ea),
                           auto_unbox = TRUE, digits = NA, null = "null")
  back <- ggchangepoint:::decode_engine_args(
    jsonlite::fromJSON(text, simplifyVector = FALSE))
  keep <- setdiff(names(ea), "fun")
  expect_equal(back[keep], ea[keep], ignore_attr = FALSE)
  expect_identical(attr(back, "per_observation"), "weights")
  # A function has no form in a file, which is not passed over.
  expect_identical(attr(back, "not_recovered"), c("lost", "fun"))
  expect_null(ggchangepoint:::decode_engine_args(NULL))
  expect_null(ggchangepoint:::encode_value(list(quote(a + b))))
})

test_that("a result of each kind comes back from a file", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  path <- withr::local_tempfile(fileext = ".json")
  round_trip <- function(fit) {
    quietly(cpt_export(fit, path))
    quietly(cpt_import(path))
  }
  same <- function(fit, slots) {
    back <- round_trip(fit)
    for (s in slots) expect_equal(back[[s]], fit[[s]], info = s)
    back
  }
  x <- two_means()
  # Hours since the start, a window, a segment length.
  at <- as.difftime(seq(0, by = 0.5, length.out = 120), units = "hours")
  held <- quietly(cpt_detect(x, "pelt", index = at, min_segment = 10,
                             within = rbind(c(40, 80))))
  back <- same(held, c("index", "index_label", "constraints", "changepoints",
                       "segments"))
  expect_identical(units(back$index), "hours")
  expect_identical(quietly(cpt_verify(back))$verified, TRUE)
  # A family.
  k <- cpt_detect(stats::rpois(100, rep(c(2, 9), each = 50)), "pelt",
                  family = "poisson")
  same(k, c("family", "changepoints", "penalty"))
  # The mean over the coordinates as the series, as `fmean` reports it.
  X <- cbind(a = x, b = -x + 1)
  f <- as_ggcpt(60, X, method = "fmean")
  f$data$value <- rowMeans(X)
  f$changepoints$cp_value <- f$data$value[60]
  f$segments <- ggchangepoint:::build_segments(f$data$value, 60L)
  same(f, c("data", "changepoints", "segments"))
  # A formula with its data, coefficients and groups of columns.
  skip_if_not_installed("strucchange")
  set.seed(8)
  d <- data.frame(z = stats::runif(80, 1, 3))
  d$y <- log(d$z) * rep(c(1, 4), each = 40) + stats::rnorm(80, sd = 0.1)
  r <- quietly(cpt_detect(y ~ log(z), data = d, method = "strucchange"))
  back <- same(r, c("coefficients", "changepoints"))
  expect_identical(back$regression$formula, r$regression$formula,
                   ignore_attr = TRUE)
  expect_equal(back$regression$X, r$regression$X, ignore_attr = TRUE)
  expect_equal(as.data.frame(cpt_effect(back)), as.data.frame(cpt_effect(r)))
})

test_that("what a file records badly is left out", {
  call_of <- ggchangepoint:::import_call
  expect_null(call_of(NULL))
  expect_null(call_of("not a call ("))
  expect_null(call_of("a_name"))
  expect_identical(call_of("cpt_detect(x, Q = 1)"),
                   quote(cpt_detect(x, Q = 1)))
  expect_null(ggchangepoint:::restore_index(NULL))
  tb <- data.frame(a = 1:2, b = c("x", "y"))
  expect_identical(ggchangepoint:::retype_columns(tb, NULL), tb)
  typed <- ggchangepoint:::retype_columns(tb, list(a = "double", b = "list"))
  expect_identical(typeof(typed$a), "double")
  # An index of labels, and one whose numbers are not all there.
  expect_identical(ggchangepoint:::index_text(factor(c("u", "v"))), c("u", "v"))
  expect_null(ggchangepoint:::index_numbers(as.Date(c("2026-01-01", NA)),
                                            c("2026-01-01", NA)))
  expect_null(ggchangepoint:::index_attributes(1:3))
})

# ---- wrappers --------------------------------------------------------------------------

test_that("nsp reports a change in coefficients as one", {
  skip_on_cran()
  skip_if_not_installed("nsp")
  set.seed(9)
  z <- stats::rnorm(150)
  y <- 1 + z * rep(c(0, 4), each = 75) + stats::rnorm(150, sd = 0.5)
  D <- cbind(1, z)
  fit <- quietly(nsp_wrapper(y, variant = "tvreg", covariates = D, M = 100,
                             seed = 1))
  expect_identical(fit$change_in, "regression")
  reg <- fit$regions
  expect_true(any(reg$start <= 75 & reg$end >= 75))
  expect_equal(nrow(reg), nrow(fit$changepoints))
  refused(nsp_wrapper(y, variant = "tvreg"), "bad_argument", "covariates")
  refused(nsp_wrapper(y, variant = "tvreg", covariates = D[1:10, ]),
          "wrong_dimension")
})

test_that("two NSP regions on one midpoint give the narrower one", {
  skip_if_not_installed("nsp")
  iv <- data.frame(starts = c(10, 11, 50), ends = c(20, 19, 70),
                   values = c(5, 6, 7))
  testthat::local_mocked_bindings(
    nsp_poly = function(x, ...) list(intervals = iv), .package = "nsp")
  y <- two_means(100)
  expect_warning(fit <- nsp_wrapper(y, M = 10), "share a midpoint",
                 class = "ggchangepoint_dropped_input")
  expect_equal(fit$changepoints$cp, c(15L, 60L))
  expect_equal(fit$regions$start, c(11L, 50L))
  iv$ends[3] <- 150
  expect_warning(fit <- nsp_wrapper(y, M = 10), "outside 1..99")
  expect_equal(fit$changepoints$cp, 15L)
})

test_that("fastcpd refuses what its families cannot take", {
  skip_if_not_installed("fastcpd")
  y <- two_means(60)
  Y <- cbind(y, rev(y))
  refused(fastcpd_wrapper(Y, family = "ar"), "unsupported")
  refused(fastcpd_wrapper(y, family = "var"), "wrong_dimension")
  refused(fastcpd_wrapper(y, family = "lm"), "bad_argument", "covariates")
  refused(fastcpd_wrapper(y, family = "mean", covariates = cbind(y)),
          "bad_argument", "not by \"mean\"")
  refused(fastcpd_wrapper(y, family = "lm", covariates = cbind(1:5)),
          "bad_argument", "one row per observation")
  refused(fastcpd_wrapper(y, family = "ar", order = NA), "bad_argument")
  refused(fastcpd_wrapper(y - 10, family = "exponential"), "bad_type")
  set.seed(10)
  w <- quietly(fastcpd_wrapper(stats::rexp(200, rep(c(1, 6), each = 100)),
                               family = "exponential"))
  expect_equal(w$family, "exponential")
  expect_lte(min(abs(w$changepoints$cp - 100)), 10)
  # Estimates that do not fit the segments are not passed off as theirs.
  expect_null(ggchangepoint:::fastcpd_thetas(NULL, "a", 5L, 10L))
})

# ---- plot() ------------------------------------------------------------------------------

test_that("plot() draws what autoplot() returns, for each new result", {
  skip_on_cran()
  x <- two_means()
  fit <- cpt_detect(x, "pelt")
  series <- lapply(1:4, function(i) two_means(60, seed = i))
  results <- list(
    coverage = quietly(cpt_confint_coverage("pelt", routes = "conformal",
                                            n = 60, n_sim = 2, seed = 1)),
    panel = quietly(cpt_panel(series, n_shift = 19, seed = 1)),
    regimes = quietly(cpt_regimes(fit)),
    calibration = quietly(cpt_calibrate(fit, B = 19, seed = 1)),
    count = quietly(cpt_count_bound(x))
  )
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  withr::defer(grDevices::dev.off())
  for (r in results) {
    expect_true(is.function(utils::getS3method("plot", class(r)[1])))
    p <- quietly(plot(r))
    expect_s3_class(p, "ggplot")
  }
})

# ---- a series with no change -----------------------------------------------------------------

test_that("cpt_test_null() reports the place in the series' own index", {
  x <- two_means(60)
  dates <- as.Date("2026-01-01") + 0:59
  r <- cpt_test_null(x, index = dates)
  expect_identical(r$location_index, dates[r$location])
  # A fit with gaps: the observed values, and the place among all of them.
  y <- x
  y[c(3, 10)] <- NA
  fit <- quietly(cpt_detect(y, "pelt", na_action = "omit", index = dates))
  g <- cpt_test_null(fit)
  expect_equal(g$n, 58L)
  expect_equal(g$statistic, cpt_test_null(y[-c(3, 10)])$statistic)
  expect_identical(g$location_index, dates[g$location])
  refused(cpt_test_null(x, "pettitt", variance = "longrun"), "bad_argument")
  refused(cpt_test_null(cbind(x, x)), "wrong_dimension")
  refused(cpt_test_null(as_ggcpt(30, cbind(a = x, b = x))), "wrong_dimension")
  expect_warning(cpt_test_null(as.numeric(
    stats::arima.sim(list(ar = 0.8), 200)), variance = "segment"),
    "longrun", class = "ggchangepoint_dependence")
})

test_that("tail probabilities hold at their ends", {
  skip_on_cran()
  tail_n <- ggchangepoint:::selfnorm_tail
  tab <- ggchangepoint:::selfnorm_table
  expect_identical(tail_n(NA_real_, 100), NA_real_)
  expect_identical(tail_n(Inf, 100), 0)
  # At a tabulated quantile the tabulated probability, and past the last one
  # smaller, but not nothing.
  expect_equal(tail_n(tab["100", "0.05"], 100), 0.05, tolerance = 1e-6)
  far <- tail_n(4 * tab["100", "0.0001"], 100)
  expect_true(far > 0 && far < 1e-4)
  at <- ggchangepoint:::selfnorm_tail_at
  expect_identical(at(NA_real_, 0.5), NA_real_)
  expect_identical(at(Inf, 0.5), 0)
  expect_identical(at(0, 0.5), 1)
  # The exact law at a split in the middle, against draws from it.
  set.seed(11)
  bridge2 <- function(m) {
    w <- apply(matrix(stats::rnorm(m * 400) / 20, 400), 2, cumsum)
    colMeans((w - outer((1:400) / 400, w[400, ]))^2)
  }
  draw <- stats::rnorm(4000)^2 / (bridge2(4000) + bridge2(4000))
  for (q in c(3, 10)) {
    expect_equal(at(q, 0.5), mean(draw > q),
                 tolerance = 4 * sqrt(at(q, 0.5) / 4000) / at(q, 0.5))
  }
  k <- ggchangepoint:::kolmogorov_tail
  expect_identical(k(Inf), 0)
  expect_identical(k(0), 1)
  expect_equal(k(1.3581), 0.05, tolerance = 1e-3)
})

test_that("cpt_null_power() answers for the fit it was given", {
  skip_on_cran()
  refused(cpt_null_power(1:10), "bad_argument")
  x <- two_means(60, shift = 0)
  refused(cpt_null_power(as_ggcpt(integer(0), x)), "capability_absent")
  d <- cpt_detect(stats::dist(x), "kernel", seed = 1)
  refused(cpt_null_power(d), "capability_absent", "distances")
  # In the window the fit was confined to.
  held <- quietly(cpt_detect(x, "pelt", within = rbind(c(5, 8), c(30, 50))))
  seen <- new.env()
  testthat::local_mocked_bindings(cpt_min_detectable = function(...) {
    seen$args <- list(...)
    list(jump = seen$jump, note = "a note")
  })
  seen$jump <- 1.5
  p <- cpt_null_power(held, n_sim = 5, seed = 1)
  expect_equal(seen$args$location, 40L)
  expect_equal(p$jump, 1.5 * p$sigma)
  expect_output(print(p), "about .*\\(1.5 sd\\)")
  # A family that cpt_power() does not draw.
  lap <- cpt_detect(x, "pelt")
  lap$family <- "laplace"
  p <- cpt_null_power(lap, n_sim = 5, seed = 1)
  expect_match(p$note, "Gaussian noise")
  # Nothing in the range searched.
  seen$jump <- NA_real_
  expect_output(print(cpt_null_power(held, n_sim = 5)), "No change in the range")
  # The label of a change cpt_power() has no size for.
  z <- cpt_detect(x, "np")
  p <- cpt_null_power(z, n_sim = 5)
  expect_identical(p$change_in, "mean")
})

# ---- benchmarks -----------------------------------------------------------------

test_that("a data set may come in any shape a series does", {
  skip_on_cran()
  norm <- ggchangepoint:::normalise_dataset
  x <- two_means()
  X <- cbind(a = x, b = -x)
  # A bare matrix is one multivariate series, and one column is one series.
  expect_equal(norm(X)$series, X, ignore_attr = TRUE)
  expect_equal(norm(X[, 1, drop = FALSE])$series, x)
  # So is a data frame, without the position a simulated one carries.
  d <- data.frame(index = 1:120, a = x, b = -x)
  expect_equal(ncol(norm(d)$series), 2L)
  attr(d, "true_changepoints") <- 60L
  expect_equal(norm(d)$annotations, list(60L))
  sim <- cpt_simulate(120, changepoints = 60, seed = 1)
  expect_equal(norm(sim)$series, sim$value)
  expect_equal(norm(sim)$annotations, list(60L))
  # A time series is handed to the methods as it is.
  tt <- stats::ts(x, start = 1900)
  for (form in list(tt, list(series = tt, truth = 60))) {
    got <- norm(form)
    expect_equal(got$series, x)
    expect_s3_class(got$source, "ts")
  }
  refused(norm("a"), "bad_type")
  b <- cpt_benchmark(list(s = list(series = tt, truth = 60), m = X, d = d),
                     methods = c("pelt", "ecp"), metrics = "f1", seed = 1)
  expect_equal(b$n, rep(120, 6))
  expect_equal(is.na(b$error), c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE))
  expect_equal(b$f1[c(1, 4, 6)], c(1, 1, 1))
  expect_output(print(b), "2 cell\\(s\\) errored")
})

test_that("a benchmark says why it has no ranking", {
  x <- two_means()
  b <- cpt_benchmark(list(a = list(series = x, truth = 60)),
                     methods = c("pelt", "amoc"))
  refused(autoplot(b, metric = "speed"), "bad_argument", "covering, f1")
  refused(autoplot(b, metric = c("covering", "f1")), "bad_argument")
  expect_null(ggchangepoint:::benchmark_ranks(b, character(0)))
  refused(ggchangepoint:::nemenyi_cd(3, 0), "bad_argument", "got 0")
  bare <- quietly(cpt_benchmark(list(a = x), methods = c("pelt", "amoc")))
  refused(autoplot(bare, "ranks"), "bad_argument", "no ground truth")
  b$covering <- b$f1 <- NA_real_
  b$error[1] <- "no"
  refused(autoplot(b, "ranks"), "bad_argument", "1 of 2 runs failed")
  b$error[2] <- "no"
  refused(autoplot(b, "ranks"), "engine_error", "Every method failed")
})

test_that("the Turing data are read from the copy on disk", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  cache <- tempfile("cache")
  dir.create(file.path(cache, "tcpd"), recursive = TRUE)
  on.exit(unlink(cache, recursive = TRUE))
  put <- function(text, name) {
    writeLines(text, file.path(cache, "tcpd", paste0(name, ".json")))
  }
  put('{"one": {"6": [4], "7": [], "8": [3, 6]}, "two": {"1": [2]},
       "gone": {"1": [2]}}', "annotations")
  put('{"name": "one", "longname": "The first",
        "time": {"raw": ["a", "b", "c", "d", "e", "f", "g", "h"]},
        "series": [{"label": "V1", "raw": [1, 2, null, 1, 9, 8, 9, 7]}]}',
      "one")
  put('{"name": "two", "series": [{"raw": [1, null, 3, 4]},
                                  {"raw": [5, 6, 7, null]}]}', "two")
  load <- function(...) cpt_load_tcpd(..., cache_dir = cache, quiet = TRUE)
  # Nothing here may reach the network.
  testthat::local_mocked_bindings(tcpd_download = function(url, dst) FALSE)
  all <- load()
  expect_equal(all$name, c("one", "two", "gone"))
  expect_equal(all$n_annotators, c(3, 1, 1), ignore_attr = TRUE)
  expect_equal(all$cached, c(TRUE, TRUE, FALSE))
  one <- load("one")$one
  expect_equal(one$series, c(1, 2, NA, 1, 9, 8, 9, 7))
  expect_equal(one$annotations,
               list("6" = 4L, "7" = integer(0), "8" = c(3L, 6L)))
  expect_equal(one$longname, "The first")
  expect_equal(one$index, letters[1:8])
  # A gap in one coordinate keeps its place in it.
  expect_equal(load("two")$two$series, cbind(c(1, NA, 3, 4), c(5, 6, 7, NA)))
  expect_equal(load("two")$two$longname, "two")
  refused(load("three"), "bad_argument", "three")
  expect_warning(none <- load("gone"), "could not be downloaded",
                 class = "ggchangepoint_engine_failed")
  expect_length(none, 0L)
  expect_equal(names(cpt_datasets("tcpd", names = "one", cache_dir = cache,
                                  quiet = TRUE)), "one")
  refused(cpt_load_tcpd(cache_dir = file.path(cache, "empty"), quiet = TRUE),
          "engine_error", "annotations")
  # One row for each annotator, the one who saw no change included.
  a <- cpt_annotations(load(c("one", "two")))
  expect_equal(a$annotator, c("6", "7", "8", "8", "1"))
  expect_equal(a$cp, c(4L, NA, 3L, 6L, 2L))
  expect_equal(cpt_annotations(one)$dataset, rep("dataset", 4))
  expect_equal(nrow(cpt_annotations(list(a = 1:5))), 0L)
  # The gap is this series' own trouble.
  b <- quietly(cpt_benchmark(load("one"), methods = "pelt"))
  expect_match(b$error, "1 of 8 values are not")
  b <- quietly(cpt_benchmark(load("one"), methods = "pelt",
                             na_action = "omit"))
  expect_equal(b$n_annotators, 3L)
  expect_true(is.na(b$error))
})
