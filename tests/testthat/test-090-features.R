# The features of 0.9.0: penalties calibrated to the data, a bound on the
# number of changes, monitors that start without a baseline, changes in
# anything with a distance, two engines for dependent and for many series,
# and scores for conformal intervals.

quietly <- function(expr) suppressWarnings(suppressMessages(expr))
ar1 <- function(n, rho) as.numeric(stats::arima.sim(list(ar = rho), n))
shift <- function(n = 60, by = 3) c(stats::rnorm(n), stats::rnorm(n, by))

# ---- cpt_calibrate() -----------------------------------------------------------

test_that("a calibrated penalty is larger where the noise asks for it", {
  skip_on_cran()
  set.seed(1)
  e <- stats::rnorm(150)
  iid <- cpt_calibrate(e, "amoc", B = 99, seed = 1)
  dep <- cpt_calibrate(ar1(150, 0.6), "amoc", B = 99, seed = 1)
  expect_identical(iid$null, "permute")
  expect_identical(dep$null, "ar")
  expect_gt(dep$penalty / stats::var(dep$noise$sd * e), iid$penalty)
  # The rate falls with the penalty, and the one chosen meets the target.
  for (cal in list(iid, dep)) {
    expect_true(all(diff(cal$curve$rate) <= 0))
    # 5% with 99 series is 4 of them: the usual (B + 1) rule.
    expect_equal(cal$curve$n_loud[cal$curve$penalty == cal$penalty], 4L,
                 tolerance = 0.3)
    expect_lt(cal$realised, 0.13)
  }
  # Without dependence the usual penalty is about right, with it not.
  expect_lt(iid$default_rate, 0.12)
  expect_gt(dep$default_rate, 0.2)
})

test_that("a calibrated penalty goes where a penalty goes", {
  skip_on_cran()
  set.seed(2)
  x <- shift(75)
  cal <- cpt_calibrate(x, "amoc", B = 39, seed = 1)
  f <- cpt_detect(x, "amoc", penalty = cal)
  expect_equal(f$penalty$type, "calibrated")
  expect_equal(f$penalty$value, cal$penalty)
  expect_equal(nrow(f$changepoints), 1L)
  expect_output(print(f), "5% false alarms")
  expect_match(cpt_assumptions(f)$detail[3], "calibrated penalty")
  # A saved call replays it.
  expect_true(cpt_verify(f)$verified)
  # The number means something else to another method or series.
  expect_error(cpt_detect(x, "pelt", penalty = cal),
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_detect(x, "amoc", penalty = cal, change_in = "var"),
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_detect(cbind(x, x), "geomcp", penalty = cal),
               class = "ggchangepoint_input_error")
  expect_warning(cpt_detect(x[1:60], "amoc", penalty = cal),
                 class = "ggchangepoint_calibration")
  expect_warning(cpt_detect(10 * x, "amoc", penalty = cal),
                 class = "ggchangepoint_calibration")
  expect_warning(cpt_detect(x, "amoc", penalty = cal, min_segment = 20),
                 class = "ggchangepoint_calibration")
})

test_that("cpt_calibrate() refuses what it cannot answer", {
  skip_on_cran()
  set.seed(3)
  x <- stats::rnorm(60)
  expect_error(cpt_calibrate(x, "wbs"), "threshold",
               class = "ggchangepoint_unsupported")
  expect_error(cpt_calibrate(x, "amoc", B = 5), "at least 19",
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_calibrate(x, "amoc", penalty = 3),
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_calibrate(x, "amoc", fixed = 30),
               class = "ggchangepoint_unsupported")
  expect_error(cpt_calibrate(x[1:12], "amoc"),
               class = "ggchangepoint_short_series")
  expect_error(cpt_calibrate(rep(1, 60), "amoc"),
               class = "ggchangepoint_bad_argument")
  f <- cpt_detect(x, "amoc")
  expect_error(cpt_calibrate(f, method = "pelt"),
               class = "ggchangepoint_bad_argument")
})

test_that("a fit is calibrated with the settings it was made with", {
  skip_on_cran()
  set.seed(4)
  x <- shift(60, 2)
  f <- cpt_detect(x, "pelt", min_segment = 12)
  cal <- cpt_calibrate(f, B = 19, target = 0.1, seed = 2)
  expect_equal(cal$args, list(min_segment = 12))
  expect_identical(cal$method, "pelt")
  expect_no_warning(cpt_detect(x, "pelt", penalty = cal, min_segment = 12))
  # A change in the level is not taken for noise.
  expect_equal(cal$noise$levels, 2L)
  expect_lt(cal$noise$sd, 1.25)
})

test_that("a calibration of counts allows for more than Poisson variation", {
  skip_on_cran()
  set.seed(5)
  over <- cpt_calibrate(stats::rnbinom(120, mu = 8, size = 3), "amoc",
                        change_in = "mean", family = NULL, B = 39, seed = 1)
  expect_identical(over$family, "gaussian")
  a <- cpt_calibrate(stats::rpois(120, 8), "pelt", family = "poisson",
                     B = 39, seed = 1)
  b <- cpt_calibrate(stats::rnbinom(120, mu = 8, size = 3), "pelt",
                     family = "poisson", B = 39, seed = 1)
  expect_gt(b$penalty, 1.5 * a$penalty)
  expect_gt(b$default_rate, a$default_rate)
  expect_output(print(b), "negative binomial")
})

test_that("a calibration is reproducible and leaves the random stream alone", {
  skip_on_cran()
  set.seed(6)
  x <- stats::rnorm(80)
  one <- cpt_calibrate(x, "amoc", B = 19, target = 0.1, seed = 9)
  set.seed(7)
  before <- stats::runif(1)
  set.seed(7)
  two <- cpt_calibrate(x, "amoc", B = 19, target = 0.1, seed = 9)
  expect_identical(stats::runif(1), before)
  expect_identical(one, two)
  expect_output(print(one), "Drawn from")
  expect_identical(names(tidy(one)), c("penalty", "n_loud", "rate"))
  g <- glance(one)
  expect_equal(nrow(g), 1L)
  expect_equal(g$penalty, one$penalty)
  expect_s3_class(ggplot2::autoplot(one), "ggplot")
})

# ---- cpt_count_bound() ---------------------------------------------------------

test_that("the number of certain changes is a lower bound", {
  skip_on_cran()
  set.seed(1)
  expect_equal(cpt_count_bound(stats::rnorm(100))$bound, 0L)
  x <- stats::rnorm(160, rep(c(0, 4, 0, 4), each = 40))
  b <- cpt_count_bound(x)
  expect_equal(b$bound, 3L)
  # It looks at ranks only.
  expect_identical(cpt_count_bound(exp(x))$p_values, b$p_values)
  expect_identical(b$p_values$n_changes, 0:3)
  expect_identical(b$p_values$ruled_out, c(TRUE, TRUE, TRUE, FALSE))
  # Asking for more confidence never gives more changes.
  k <- vapply(c(0.5, 0.95, 0.999), function(l) {
    cpt_count_bound(x, level = l)$bound
  }, integer(1))
  expect_true(all(diff(k) <= 0))
  # A spread is seen by the score that looks for it.
  v <- c(stats::rnorm(80), stats::rnorm(80, 0, 6))
  expect_equal(cpt_count_bound(v, score = "both")$bound, 1L)
})

test_that("the count bound is set beside a fit, and says when it is too high", {
  skip_on_cran()
  set.seed(2)
  x <- c(stats::rnorm(50), stats::rnorm(50, 4))
  f <- as_ggcpt(c(20, 50, 80), x)
  b <- cpt_count_bound(f)
  expect_equal(c(b$bound, b$n_reported), c(1L, 3L))
  expect_output(print(b), "2 more than is certain")
  expect_warning(cpt_count_bound(ar1(150, 0.8)),
                 class = "ggchangepoint_dependence")
  # Ties are broken at random, so a seed settles the answer.
  y <- stats::rpois(80, rep(c(1, 3), each = 40))
  expect_identical(cpt_count_bound(y, seed = 1), cpt_count_bound(y, seed = 1))
  expect_equal(glance(b)$bound, 1L)
  expect_identical(tidy(b), b$p_values)
  expect_s3_class(ggplot2::autoplot(b), "ggplot")
  expect_error(cpt_count_bound(cbind(x, x)),
               class = "ggchangepoint_wrong_dimension")
})

# ---- monitors that start without a baseline ------------------------------------

test_that("a self-starting chart has no baseline and no units", {
  skip_on_cran()
  set.seed(8)
  x <- c(stats::rnorm(80), stats::rnorm(60, 2))
  for (m in c("cusum", "ewma", "edetector", "focus")) {
    whole <- cpt_update(cpt_monitor(m, self_start = TRUE), x)
    parts <- cpt_monitor(m, self_start = TRUE)
    for (v in split(10 * x + 5, rep(1:14, each = 10))) {
      parts <- cpt_update(parts, v)
    }
    expect_equal(alarms(parts)$time, alarms(whole)$time, info = m)
    expect_true(any(alarms(whole)$time > 80), info = m)
  }
})

test_that("focus finds a change of a size nobody named", {
  skip_on_cran()
  set.seed(9)
  b <- stats::rnorm(200)
  small <- cpt_update(cpt_monitor("focus", baseline = b),
                      stats::rnorm(200, 0.6))
  large <- cpt_update(cpt_monitor("focus", baseline = b),
                      stats::rnorm(20, 5))
  expect_gt(nrow(alarms(small)), 0L)
  expect_lte(alarms(large)$time[1], 3L)
  expect_error(cpt_monitor("focus", baseline = b, arl0 = 5),
               class = "ggchangepoint_input_error")
})

test_that("cpt_confint() of a monitor says when the change began", {
  skip_on_cran()
  set.seed(10)
  m <- cpt_monitor("cusum", baseline = stats::rnorm(100))
  m <- cpt_update(m, c(stats::rnorm(50), stats::rnorm(60, 2)))
  expect_gt(nrow(alarms(m)), 0L)
  ci <- cpt_confint(m)
  last <- ci[which.max(ci$ci_lower <= 50 & ci$ci_upper >= 50), ]
  expect_true(last$ci_lower <= 50 && last$ci_upper >= 50)
  expect_true(all(ci$ci_lower <= ci$cp & ci$cp <= ci$ci_upper, na.rm = TRUE))
  # A higher level keeps at least as much.
  wide <- cpt_confint(m, level = 0.99)
  expect_true(all(wide$set_size >= ci$set_size))
})

# ---- changes in anything with a distance ---------------------------------------

test_that("the kernel search is exact", {
  skip_on_cran()
  set.seed(11)
  segment <- ggchangepoint:::kernel_segment
  cost <- ggchangepoint:::kernel_cost
  for (i in 1:10) {
    n <- 9
    D <- as.matrix(stats::dist(matrix(stats::rnorm(n * 2), n)))
    pen <- stats::runif(1, 0.2, 2)
    # Every set of changepoints with segments of at least two.
    best <- Inf
    for (code in 0:(2^(n - 1) - 1)) {
      cp <- which(bitwAnd(code, 2^(0:(n - 2))) > 0)
      b <- c(0, cp, n)
      if (any(diff(b) < 2)) next
      v <- sum(vapply(seq_along(b[-1]), function(j) cost(D, b[j], b[j + 1]),
                      numeric(1))) + pen * length(cp)
      best <- min(best, v)
    }
    s <- segment(D, pen, 2)
    b <- c(0, s$cp, n)
    got <- sum(vapply(seq_along(b[-1]), function(j) cost(D, b[j], b[j + 1]),
                      numeric(1))) + pen * length(s$cp)
    expect_equal(got, best)
    expect_equal(s$cost, got - pen * s$changes)
  }
})

test_that("cpt_detect() finds a change in objects that have only a distance", {
  skip_on_cran()
  set.seed(2026)
  letters4 <- function(p) {
    table(factor(sample(letters[1:4], 30, TRUE, p), letters[1:4]))
  }
  counts <- rbind(t(replicate(30, letters4(c(1, 1, 1, 1)))),
                  t(replicate(30, letters4(c(6, 2, 1, 1)))))
  d <- stats::dist(counts, "manhattan")
  f <- cpt_detect(d, "kernel", seed = 1)
  expect_equal(f$changepoints$cp, 30L, tolerance = 0.05)
  expect_lte(f$fit$p_value, 0.02)
  expect_output(print(f), "distances")
  expect_true(cpt_verify(f)$verified)
  expect_s3_class(ggplot2::autoplot(f, type = "distance"), "ggplot")
  # The order of the objects is all that matters, not their units.
  g <- cpt_detect(1000 * d, "kernel", seed = 1)
  expect_identical(g$changepoints$cp, f$changepoints$cp)
  expect_equal(g$penalty$value, 1000 * f$penalty$value)
  # Other methods need the observations, and so do the tools that resample.
  expect_error(cpt_detect(d, "pelt"), "kernel",
               class = "ggchangepoint_unsupported")
  expect_error(cpt_stability(f, B = 5),
               class = "ggchangepoint_capability_absent")
  ci <- cpt_confint(f, method = "conformal", seed = 1)
  expect_true(ci$ci_lower <= 30 && ci$ci_upper >= 30)
})

test_that("kernel sees what a mean does not, and refuses what it cannot hold", {
  skip_on_cran()
  set.seed(12)
  x <- c(stats::rnorm(60), sample(c(-2, 2), 60, TRUE) + stats::rnorm(60, 0, 0.1))
  f <- cpt_detect(x, "kernel", seed = 1)
  expect_equal(f$changepoints$cp, 60L, tolerance = 0.05)
  expect_identical(f$change_in, "distribution")
  # Several coordinates in different units.
  X <- cbind(stats::rnorm(80), 1000 * shift(40), stats::rnorm(80, 0, 0.01))
  expect_equal(cpt_detect(X, "kernel", seed = 1)$changepoints$cp, 40L,
               tolerance = 0.05)
  expect_error(kernel_wrapper(stats::rnorm(5001)), "5,000",
               class = "ggchangepoint_unsupported")
  expect_error(kernel_wrapper(x, B = 10), "at least 19",
               class = "ggchangepoint_bad_argument")
  expect_error(kernel_wrapper(structure(c(1, -1, 2), Size = 3L,
                                        class = "dist")),
               class = "ggchangepoint_non_finite")
  same <- kernel_wrapper(rep(1, 30))
  expect_equal(nrow(same$changepoints), 0L)
})

# ---- engines ---------------------------------------------------------------------

test_that("wcm tells a change from a wandering level", {
  skip_on_cran()
  skip_if_not_installed("breakfast")
  set.seed(2026)
  e <- ar1(400, 0.7)
  expect_equal(nrow(cpt_detect(e, "wcm")$changepoints), 0L)
  expect_gt(nrow(cpt_detect(e, "pelt")$changepoints), 0L)
  f <- cpt_detect(e + rep(c(0, 4), each = 200), "wcm")
  expect_equal(f$changepoints$cp, 200L, tolerance = 0.02)
  expect_named(f$fit, c("path", "model"))
  expect_error(cpt_detect(e[1:40], "wcm"),
               class = "ggchangepoint_short_series")
  expect_equal(nrow(wcm_wrapper(rep(2, 100))$changepoints), 0L)
  # min_segment is the engine's own argument here.
  g <- cpt_detect(e + rep(c(0, 4), each = 200), "wcm", min_segment = 60)
  expect_true(all(g$segments$n >= 60))
})

test_that("sbs finds a change shared by a few of many series", {
  skip_on_cran()
  skip_if_not_installed("hdbinseg")
  set.seed(2026)
  X <- matrix(stats::rnorm(120 * 8), 120)
  X[61:120, 1:3] <- X[61:120, 1:3] + 2
  f <- cpt_detect(X, "sbs", B = 100, seed = 1)
  expect_equal(f$changepoints$cp, 60L, tolerance = 0.05)
  expect_true(all(c("statistic", "depth") %in% names(f$changepoints)))
  expect_true(cpt_verify(f)$verified)
  expect_error(sbs_wrapper(X[, 1]), class = "ggchangepoint_wrong_dimension")
  expect_error(sbs_wrapper(X, nonsense = 1),
               class = "ggchangepoint_bad_argument")
  expect_equal(nrow(quietly(sbs_wrapper(matrix(1, 60, 3)))$changepoints), 0L)
})

test_that("gfpop takes the family of the data and a level that decays", {
  skip_on_cran()
  skip_if_not_installed("gfpop")
  set.seed(13)
  half <- rep(1:2, each = 100)
  data <- list(poisson = stats::rpois(200, c(3, 9)[half]),
               exponential = stats::rexp(200, c(1, 5)[half]))
  for (fam in names(data)) {
    f <- cpt_detect(data[[fam]], "gfpop", family = fam)
    expect_equal(f$changepoints$cp, 100L, tolerance = 0.05, info = fam)
    expect_identical(f$family, fam)
  }
  v <- cpt_detect(stats::rnorm(200, 0, c(1, 4)[half]), "gfpop",
                  change_in = "var")
  expect_identical(v$change_in, "var")
  expect_equal(v$changepoints$cp, 100L, tolerance = 0.05)
  # A trace that jumps and decays has one jump, not a staircase.
  level <- rep(10 * 0.95^(0:99), 2)
  y <- level + stats::rnorm(200, 0, 0.5)
  d <- gfpop_wrapper(y, decay = 0.95)
  expect_equal(d$changepoints$cp, 100L)
  expect_gt(stats::cor(d$data$fitted, level), 0.99)
  expect_gt(nrow(gfpop_wrapper(y)$changepoints), 3L)
  expect_error(gfpop_wrapper(y, family = "variance", decay = 0.9),
               class = "ggchangepoint_unsupported")
  expect_error(gfpop_wrapper(-abs(y), family = "poisson"),
               class = "ggchangepoint_input_error")
})

# ---- scores of a conformal interval -------------------------------------------

test_that("a rank score shortens the conformal set under heavy tails", {
  skip_on_cran()
  size <- vapply(1:12, function(s) {
    set.seed(s)
    f <- as_ggcpt(60, stats::rt(120, 2) + rep(c(0, 3), each = 60))
    c(mean = cpt_confint(f, method = "conformal", seed = 1)$set_size,
      rank = cpt_confint(f, method = "conformal", score = "rank",
                         seed = 1)$set_size)
  }, numeric(2))
  expect_lt(stats::median(size["rank", ]), stats::median(size["mean", ]))
  # The caller's own score: one value per split of the window.
  set.seed(1)
  f <- as_ggcpt(60, shift())
  own <- function(x) {
    k <- seq_len(length(x) - 1)
    m <- cumsum(x)[k] / k - (sum(x) - cumsum(x)[k]) / (length(x) - k)
    abs(m) * sqrt(k * (length(x) - k) / length(x))
  }
  ci <- cpt_confint(f, method = "conformal", score = own, seed = 1)
  expect_true(ci$ci_lower <= 60 && ci$ci_upper >= 60)
  expect_lt(ci$set_size, 15)
  expect_error(cpt_confint(f, method = "conformal", score = "median"),
               class = "ggchangepoint_bad_argument")
})

# ---- comparing answers already in hand ------------------------------------------

test_that("finished fits can be compared with each other and with methods", {
  skip_on_cran()
  set.seed(14)
  x <- shift()
  a <- cpt_detect(x, "pelt")
  b <- cpt_detect(x, "pelt", penalty = 1e6)
  t <- ggcpt_compare_table(x, methods = list(loose = a, tight = b, "amoc"))
  expect_identical(t$method, c("loose", "tight", "amoc"))
  expect_identical(t$status, c("found", "none", "found"))
  k <- cpt_consensus(list(one = a, two = cpt_detect(x, "binseg")))
  expect_equal(k$changepoints$cp, 60L)
  expect_identical(k$changepoints$methods, "one, two")
  other <- cpt_detect(rev(x), "pelt")
  expect_error(cpt_consensus(list(a, other)), "fitted to another",
               class = "ggchangepoint_bad_argument")
})

# ---- panels, screens and signals -------------------------------------------------

test_that("a shared change is an event, and its p-value says how unusual", {
  skip_on_cran()
  set.seed(15)
  X <- matrix(stats::rnorm(150 * 12), 150)
  X[76:150, 1:9] <- X[76:150, 1:9] + 3
  p <- quietly(cpt_panel(X, pooling = "none", n_shift = 199, seed = 1,
                         index = as.Date("2020-01-01") + 0:149))
  hit <- p$common[p$common$n_support >= 6, ]
  expect_equal(nrow(hit), 1L)
  expect_lte(hit$p_value, 0.01)
  expect_equal(hit$cp, 75L, tolerance = 0.03)
  expect_s3_class(hit$cp_index, "Date")
})

test_that("a screen with the self-normalised test survives autocorrelation", {
  skip_on_cran()
  set.seed(16)
  L <- replicate(40, ar1(200, 0.6), simplify = FALSE)
  names(L) <- paste0("s", 1:40)
  rate <- function(...) mean(quietly(cpt_screen(L, control = "none",
                                                ...))$p_value < 0.05)
  expect_gt(rate(test = "pettitt"), 0.3)
  expect_lt(rate(test = "cusum"), 0.2)
})

test_that("the published test signals are the published ones", {
  size <- c(signal_blocks = 2048, signal_fms = 497, signal_mix = 560,
            signal_teeth = 140, signal_stairs = 150)
  changes <- c(11, 6, 13, 13, 14)
  for (i in seq_along(size)) {
    make <- get(names(size)[i])
    d <- make(version = "published", seed = 1)
    expect_equal(nrow(d), size[[i]], info = names(size)[i])
    expect_length(attr(d, "true_changepoints"), changes[i])
  }
  # Donoho and Johnstone's blocks, with noise of standard deviation 10.
  b <- signal_blocks(version = "published", seed = 1)
  r <- b$value - stats::ave(b$value, findInterval(
    seq_len(2048), attr(b, "true_changepoints") + 1))
  expect_equal(stats::sd(r), 10, tolerance = 0.1)
})

# ---- every tool, every method ----------------------------------------------------

test_that("every tool that re-runs a fit replays how it was made", {
  skip_on_cran()
  seen <- list()
  cpt_register_method("probe", function(x, width = 1, side = "a", ...) {
    seen[[length(seen) + 1L]] <<- list(width = width, side = side)
    which.max(abs(cumsum(x - mean(x)))[-length(x)])
  }, change_in = "mean", overwrite = TRUE)
  on.exit(cpt_unregister_method("probe"), add = TRUE)
  set.seed(17)
  x <- shift()
  w <- 7
  f <- cpt_detect(x, "probe", width = w, side = "b")
  tools <- list(
    influence = function() cpt_influence(f, subset = c(3, 60)),
    leverage = function() cpt_leverage(f, subset = c(3, 60)),
    verify = function() cpt_verify(f),
    stability = function() cpt_stability(f, B = 2, seed = 1),
    bootstrap = function() cpt_confint(f, method = "bootstrap", B = 2,
                                       seed = 1),
    sensitivity = function() cpt_sensitivity(f, over = list(side = c("b",
                                                                     "c"))),
    robustness = function() cpt_robustness(f, settings = list(
      other = list(side = "c"))),
    null_power = function() cpt_null_power(f, n_sim = 4, seed = 1))
  for (nm in names(tools)) {
    seen <- list()
    quietly(try(tools[[nm]](), silent = TRUE))
    expect_gt(length(seen), 0L)
    expect_true(all(vapply(seen, function(s) s$width == 7, NA)), info = nm)
    # What the tool itself varies is the only thing that differs.
    varied <- nm %in% c("sensitivity", "robustness")
    expect_true(varied || all(vapply(seen, function(s) s$side == "b", NA)),
                info = nm)
  }
})

test_that("every method's own settings survive a re-run and an export", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  # One argument per method that is not its default.
  own <- list(
    pelt = list(minseglen = 9), binseg = list(Q = 3), segneigh = list(Q = 4),
    amoc = list(minseglen = 20), np = list(nquantiles = 6),
    ecp = list(min_size = 12), fpop = list(penalty = 30),
    wbs = list(n_intervals = 300), wbs2 = list(),
    not = list(contrast = "pcwsConstMeanVar"), mosum = list(G = 25),
    idetect = list(contrast = "slope"), tguh = list(),
    smuce = list(alpha = 0.2), hsmuce = list(alpha = 0.2),
    cpop = list(penalty = 30), bcp = list(mcmc = 100),
    bocpd = list(hazard = 50), beast = list(prob_threshold = 0.4),
    cpm = list(startup = 25), decafs = list(penalty = 30),
    sn = list(confidence = 0.95), segmented = list(npsi = 2),
    envcpt = list(minseglen = 9), fastcpd = list(penalty = 30),
    bfast = list(h = 0.2), pettitt = list(alpha = 0.01),
    buishand = list(alpha = 0.01), snht = list(alpha = 0.01),
    binsegrcpp = list(max_segments = 4), capa = list(max_lag = 1),
    gfpop = list(robust_k = 3), wcm = list(max_order = 4),
    kernel = list(B = 39), npmojo = list(G = 30),
    inspect = list(threshold = 3), geomcp = list(penalty = 30),
    esac = list(threshold_d = 2), hdcov = list(n_perm = 5),
    var = list(delta = 20), sbs = list(B = 50))
  reg <- ggchangepoint:::builtin_registry()
  expect_length(setdiff(names(own), reg$method), 0L)
  set.seed(18)
  n <- 160
  x <- shift(80, 4)
  X <- cbind(a = x, b = stats::rnorm(n), c = shift(80))
  x[30] <- NA
  days <- as.Date("2020-01-01") + seq_len(n) - 1
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  sorted <- function(s) if (is.list(s) && !is.data.frame(s) &&
                              !is.null(names(s))) s[order(names(s))] else s
  for (m in names(own)) {
    row <- match(m, reg$method)
    if (!engine_usable(reg$engine[row])) next
    one <- reg$univariate[row]
    args <- c(list(if (one) x else X, m, index = days), own[[m]],
              if (!identical(m, "geomcp")) list(seed = 1),
              if (one) list(na_action = "omit"))
    f <- quietly(do.call(cpt_detect, args))
    v <- quietly(cpt_verify(f))
    expect_true(v$verified, info = m)
    # And what the caller asked for in the package's own words.
    if (one && m %in% names(ggchangepoint:::min_segment_args())) {
      held <- quietly(cpt_detect(x, m, min_segment = 13, within = c(40, 120),
                                 na_action = "omit", index = days, seed = 1))
      w <- quietly(cpt_verify(held))
      expect_true(w$verified, info = m)
      expect_equal(w$refit$constraints$min_segment, 13, info = m)
      expect_true(all(held$changepoints$cp %in% 40:120), info = m)
    }
    expect_identical(v$refit$engine_args, f$engine_args, info = m)
    expect_identical(v$refit$penalty, f$penalty, info = m)
    quietly(cpt_export(f, path))
    g <- cpt_import(path)
    for (s in setdiff(union(names(f), names(g)),
                      c("fit", "call", "runtime", "versions"))) {
      expect_equal(sorted(g[[s]]), sorted(f[[s]]), info = paste(m, s))
    }
  }
})
