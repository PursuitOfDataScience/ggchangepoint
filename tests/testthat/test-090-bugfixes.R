# One test per defect fixed in 0.9.0, each of which failed on 0.8.0. The
# labels (S1, M12, ...) are the ones in the release plan; NEWS says what each
# one looked like to a user.

quietly <- function(expr) suppressWarnings(suppressMessages(expr))
refused <- function(expr, class, text) {
  expect_error(quietly(expr), text, fixed = TRUE,
               class = paste0("ggchangepoint_", class))
}
fs <- function(k, sd = 1) {
  c(seq(0, 10, length.out = k), seq(10, 0, length.out = k)) +
    stats::rnorm(2 * k, 0, sd)
}

# ---- a wrong answer, silently -------------------------------------------------

test_that("S1: a segmented fit is tested with Davies, not with Welch", {
  skip_on_cran()
  skip_if_not_installed("segmented")
  set.seed(1)
  y <- fs(60)
  t1 <- cpt_test(cpt_detect(y, "segmented", change_in = "slope"))
  expect_match(t1$method, "Davies")
  expect_lt(t1$p_value, 1e-10)
  d <- data.frame(y = y, x = seq_along(y))
  t2 <- cpt_test(segmented_wrapper(y ~ x, data = d, seg_z = "x"))
  expect_lt(t2$p_value, 1e-10)
  # The statistic is the test's, not the place where it peaks.
  expect_false(isTRUE(all.equal(t1$statistic, 60, tolerance = 0.05)))
})

test_that("S2: the ocd monitor standardises once", {
  skip_on_cran()
  skip_if_not_installed("ocd")
  for (m in list(c(100, 10), c(50, 3), c(5, 1))) {
    set.seed(7)
    b <- matrix(stats::rnorm(400, m[1], m[2]), 100)
    mon <- quietly(cpt_monitor("ocd", baseline = b,
                               thresh = c(11.6, 179.5, 54.9)))
    mon <- cpt_update(mon, matrix(stats::rnorm(80, m[1], m[2]), 20))
    expect_equal(nrow(alarms(mon)), 0L)
    mon <- cpt_update(mon, matrix(stats::rnorm(400, m[1] + 3 * m[2], m[2]),
                                  100))
    expect_gt(nrow(alarms(mon)), 0L)
  }
})

test_that("S3: advice for correlated data scores false alarms at its length", {
  skip_on_cran()
  for (n in c(300, 1000, 5000)) {
    r <- cpt_recommend(noise = "autocorrelated", n = n)
    expect_true(all(utils::head(r$false_positives, 3) <= 1), info = n)
    expect_false(any(c("pelt", "fpop", "binseg") %in% r$method[1:5]))
  }
})

test_that("S4: the recommended call answers the question asked", {
  skip_on_cran()
  set.seed(3)
  half <- rep(1:2, each = 100)
  up <- c(1:100, 100:1)
  data <- list(
    "mean gaussian" = stats::rnorm(200, c(0, 3)[half]),
    "mean poisson" = stats::rpois(200, c(3, 12)[half]),
    "mean binomial" = stats::rbinom(200, 1, c(0.1, 0.8)[half]),
    "mean exponential" = stats::rexp(200, c(1, 6)[half]),
    "var gaussian" = stats::rnorm(200, 0, c(1, 4)[half]),
    "meanvar gaussian" = stats::rnorm(200, c(0, 3)[half], c(1, 3)[half]),
    "slope gaussian" = up / 10 + stats::rnorm(200),
    "slope poisson" = stats::rpois(200, exp(up / 35)),
    "distribution gaussian" = stats::rnorm(200, c(0, 3)[half]))
  for (q in names(data)) {
    p <- strsplit(q, " ")[[1]]
    r <- cpt_recommend(change_in = p[1], family = p[2], installed_only = TRUE)
    x <- data[[q]]
    f <- quietly(eval(parse(text = r$call[1])))
    expect_identical(f$change_in, p[1], info = q)
    expect_identical(f$family, p[2], info = q)
  }
  # A benchmark of shifts in the mean says nothing about a variance.
  expect_true(all(is.na(cpt_recommend(change_in = "var")$hits)))
})

test_that("S5: cpt_test_null() keeps its level off Gaussian data", {
  skip_on_cran()
  share <- function(draw, ...) {
    mean(vapply(1:200, function(s) {
      set.seed(s)
      quietly(cpt_test_null(draw(), ...))$p_value < 0.05
    }, logical(1)))
  }
  ar <- function() as.numeric(stats::arima.sim(list(ar = 0.6), 200))
  # 0.8.0: 49% and 94%.
  expect_lt(share(function() stats::rt(200, 2)), 0.12)
  expect_lt(share(ar), 0.14)
  expect_lt(share(ar, variance = "selfnorm"), 0.14)
})

test_that("S6: a strucchange break is tested against its neighbours", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(3)
  y <- stats::rnorm(240, rep(c(0, 4, 0, 4), each = 60))
  f <- cpt_detect(y, "strucchange")
  t <- quietly(cpt_test(f))
  expect_equal(nrow(t), 3L)
  expect_true(all(abs(abs(t$estimate) - 4) < 0.6))
  expect_true(all(t$p_value < 1e-10))
  y[c(10, 100, 200)] <- NA
  g <- quietly(cpt_test(cpt_detect(y, "strucchange", na_action = "omit")))
  expect_true(all(is.finite(g$p_value)))
  # The relevance test next to a gap, and per segment.
  p <- cpt_detect(y, "pelt", na_action = "omit")
  expect_true(all(is.finite(quietly(cpt_test(p, relevance = 0.5))$p_value)))
  s <- quietly(cpt_test(p, type = "segment", relevance = 0.5))
  expect_true(all(is.finite(s$p_value)))
})

test_that("S7: a tool that re-runs a fit replays its engine arguments", {
  skip_on_cran()
  set.seed(1)
  y <- c(stats::rnorm(70), stats::rnorm(65, 6), stats::rnorm(70))
  f <- cpt_detect(y, "pelt", minseglen = 100)
  expect_equal(nrow(f$changepoints), 0L)
  i <- cpt_influence(f, subset = c(10, 80, 150))
  expect_identical(i$influence$n_cp, rep(0L, 3))
  expect_true(cpt_verify(f)$verified)
})

test_that("S8: geomcp uses the penalty it is given", {
  skip_on_cran()
  skip_if_not_installed("changepoint.geo")
  set.seed(1)
  X <- cbind(c(stats::rnorm(60), stats::rnorm(60, 3)), stats::rnorm(120))
  few <- cpt_detect(X, "geomcp", penalty = 1e6)
  many <- quietly(cpt_detect(X, "geomcp", penalty = 1))
  expect_equal(nrow(few$changepoints), 0L)
  expect_gt(nrow(many$changepoints), 1L)
  expect_equal(few$penalty$value, 1e6)
  expect_equal(nrow(geomcp_wrapper(X, penalty = 1e6)$changepoints), 0L)
})

test_that("S9: bfast refuses a missing value instead of finding nothing", {
  skip_on_cran()
  skip_if_not_installed("bfast")
  set.seed(2)
  s <- stats::ts(c(stats::rnorm(60, 1), stats::rnorm(60, 5)) +
                   rep(sin(seq(0, 2 * pi, length.out = 12)), 10),
                 frequency = 12, start = c(2000, 1))
  s[7] <- NA
  expect_error(bfast_wrapper(s), "na_action", class =
                 "ggchangepoint_non_finite")
  f <- cpt_detect(s, "bfast", na_action = "omit")
  expect_true(any(abs(f$changepoints$cp - 60) <= 2))
})

test_that("S10: regimes are counted over all standardised coordinates", {
  skip_on_cran()
  for (d in c(5, 20)) {
    k <- vapply(1:5, function(s) {
      set.seed(s)
      X <- matrix(stats::rnorm(240 * d), 240) + rep(c(0, 2, 0, 2), each = 60)
      cpt_regimes(as_ggcpt(c(60, 120, 180), X))$k
    }, 1L)
    expect_true(all(k == 2L), info = d)
  }
  set.seed(1)
  X <- cbind(stats::rnorm(240, rep(c(0, 5, 0, 5), each = 60)),
             stats::rnorm(240, 0, 1000))
  expect_equal(cpt_regimes(as_ggcpt(c(60, 120, 180), X))$k, 2L)
})

test_that("S11: an offset is subtracted, or refused", {
  skip_on_cran()
  set.seed(2)
  z <- rep(c(0, 5), each = 100)
  d <- data.frame(y = stats::rnorm(200) + z, z = z, x = stats::rnorm(200),
                  k = stats::rpois(200, 3))
  expect_equal(nrow(cpt_detect(y ~ 1 + offset(z), data = d)$changepoints), 0L)
  if (requireNamespace("strucchange", quietly = TRUE)) {
    f <- quietly(cpt_detect(y ~ x + offset(z), data = d,
                            method = "strucchange"))
    expect_equal(nrow(f$changepoints), 0L)
  }
  skip_if_not_installed("fastcpd")
  expect_error(cpt_detect(k ~ 1 + offset(log(z + 1)), data = d,
                          method = "fastcpd", family = "poisson"),
               class = "ggchangepoint_unsupported")
})

test_that("S12: strucchange_wrapper() refuses covariates with gaps", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(4)
  d <- data.frame(x = stats::rnorm(100))
  d$y <- ifelse(1:100 <= 50, d$x, 4 - d$x) + stats::rnorm(100, 0, 0.3)
  d$x[c(3, 5, 9, 11, 20)] <- NA
  expect_error(strucchange_wrapper(y ~ x, data = d), "na_action",
               class = "ggchangepoint_non_finite")
  f <- cpt_detect(y ~ x, data = d, method = "strucchange", na_action = "omit")
  expect_equal(f$changepoints$cp, 50L)
})

test_that("S13: a covariate called value or time keeps its values", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(5)
  d <- data.frame(value = stats::rnorm(200), time = stats::runif(200))
  d$y <- ifelse(1:200 <= 100, 1 + 2 * d$value, 5 - d$value) +
    stats::rnorm(200, 0, 0.2)
  d$w <- ifelse(1:200 <= 100, 1 + 2 * d$time, 9 - d$time) +
    stats::rnorm(200, 0, 0.2)
  s <- tidy(cpt_segment_models(cpt_detect(y ~ value, data = d,
                                          method = "strucchange")))
  expect_equal(unname(s$estimate[s$term == "value"]), c(2, -1),
               tolerance = 0.05)
  s <- tidy(cpt_segment_models(cpt_detect(w ~ time, data = d,
                                          method = "strucchange")))
  expect_equal(unname(s$estimate[s$term == "time"]), c(2, -1),
               tolerance = 0.15)
})

test_that("S14: a single-change functional test that accepts reports none", {
  skip_on_cran()
  skip_if_not_installed("fChange")
  set.seed(3)
  X <- matrix(stats::rnorm(600), 60)
  f <- quietly(fmean_wrapper(X, type = "single", M = 50))
  expect_equal(nrow(f$changepoints), 0L)
  expect_true(is.finite(f$diagnostics$single_test$p_value))
  X[31:60, ] <- X[31:60, ] + 3
  expect_equal(nrow(quietly(fmean_wrapper(X, type = "single",
                                          M = 50))$changepoints), 1L)
})

test_that("S15: a date taken from the fit is not a date fixed in advance", {
  set.seed(1)
  f <- cpt_detect(c(stats::rnorm(60), stats::rnorm(60, 2)), "pelt")
  at <- f$changepoints$cp[1] + 1L
  expect_warning(r <- cpt_test_at(f, when = at),
                 class = "ggchangepoint_selected_when")
  expect_false(r$selection_adjusted)
  expect_true(cpt_test_at(f$data$value, 61)$selection_adjusted)
})

test_that("S16: an event on the first day of the new regime is supported", {
  skip_on_cran()
  skip_if_not_installed("stepR")
  set.seed(2)
  days <- as.Date("2020-01-01") + 0:199
  f <- cpt_detect(c(stats::rnorm(100), stats::rnorm(100, 8)), "smuce",
                  index = days)
  # The interval is the single position 100, the last old observation.
  expect_equal(c(f$changepoints$ci_lower, f$changepoints$ci_upper), c(100, 100))
  a <- cpt_attribute_event(f, days[c(101, 103, 90)])
  expect_identical(a$inside, c(TRUE, FALSE, FALSE))
})

test_that("S17: a selection ladder is the method's own", {
  skip_on_cran()
  set.seed(11)
  y <- stats::rnorm(120) + rep(stats::rnorm(4, 0, 2), each = 30)
  s <- quietly(cpt_select(y, method = "segneigh", k_max = 5))
  cost <- function(cp) {
    b <- c(0L, cp, length(y))
    sum(vapply(seq_len(length(b) - 1L), function(i) {
      v <- y[(b[i] + 1L):b[i + 1L]]
      sum((v - mean(v))^2)
    }, 0))
  }
  tab <- s$criterion_table
  # Exhaustive search for two changepoints.
  best2 <- min(utils::combn(119, 2, function(cp) cost(cp)))
  expect_equal(cost(tab$cpts[[match(2L, tab$k)]]), best2, tolerance = 1e-8)
  # A rung of a penalised method is a segmentation it returns.
  p <- quietly(cpt_select(y, method = "pelt"))
  again <- cpt_detect(y, "pelt", penalty = p$fit$penalty$value)
  expect_identical(again$changepoints$cp, p$fit$changepoints$cp)
  # The family of a fit is kept.
  k <- stats::rpois(200, rep(c(3, 9), each = 100))
  g <- quietly(cpt_select(cpt_detect(k, "pelt", family = "poisson")))
  expect_identical(g$fit$family, "poisson")
  # Ties under "stability" go to the largest count that is fully stable.
  z <- stats::rnorm(240) + rep(c(0, 5, 0, 5), each = 60)
  st <- quietly(cpt_select(z, criterion = "stability", k_max = 6, B = 20,
                           seed = 1))
  expect_equal(st$k, 3L)
})

test_that("S18: cpt_robustness() compares a fit with itself", {
  skip_on_cran()
  set.seed(1)
  v <- c(stats::rnorm(100), stats::rnorm(100, 0, 4))
  f <- cpt_detect(v, "pelt", change_in = "var")
  r <- cpt_robustness(f)
  expect_match(r$settings$setting[1], "the fit")
  expect_identical(r$settings$n_cp[1], 1L)
  expect_lt(max(r$settings$n_cp), 5)
})

test_that("S19: a transition starts from the design, not from a ramp", {
  s <- cpt_simulate(300, c(100, 200), params = c(0, 3, 0), transition = 30,
                    seed = 1)
  expect_equal(max(abs(diff(attr(s, "signal")))), 3 / 30, tolerance = 1e-8)
})

test_that("S20: the annotated score is the published one", {
  # The three cases computed with the benchmark's own metrics.py.
  f1 <- function(pred, truth) cpt_metrics_annotated(pred, truth, n = 100)$f1
  expect_equal(f1(10, list(integer(0), 10, 50)), 10 / 11, tolerance = 1e-3)
  expect_equal(f1(integer(0), list(integer(0), 10, 50)), 0.8,
               tolerance = 1e-3)
  expect_equal(f1(c(10, 20), list(c(10, 20), c(11, 20), 10, 5)), 1)
})

test_that("S21: events are matched to the changepoint they belong to", {
  set.seed(3)
  x <- c(stats::rnorm(100), stats::rnorm(100, 5))
  days <- as.Date("2020-01-01") + 0:199
  f <- cpt_detect(x, "pelt", index = days)
  ev <- data.frame(when = c(as.Date("2015-06-01"), days[c(97, 101)]),
                   what = c("old", "near", "exact"))
  a <- cpt_annotate_events(f, ev)
  expect_identical(a$matched$event, "exact")
  expect_true("old" %in% a$outside$event)
  # A Date on a clock of hours is converted, on no clock it is refused.
  clock <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * (0:199)
  h <- cpt_detect(x, "pelt", index = clock)
  b <- cpt_annotate_events(h, data.frame(when = as.Date("2020-01-05"),
                                         what = "day"))
  expect_equal(nrow(b$matched), 1L)
  expect_error(cpt_annotate_events(cpt_detect(x, "pelt"),
                                   data.frame(d = days[1], w = "day"),
                                   location = "d"),
               class = "ggchangepoint_bad_argument")
})

test_that("S23: no bibliography entry names a paper that does not exist", {
  bib <- system.file("REFERENCES.bib", package = "ggchangepoint")
  skip_if(!nzchar(bib))
  txt <- paste(readLines(bib, warn = FALSE), collapse = "\n")
  expect_false(grepl("Narrowest-Over-Threshold},\n  author = {Fryzlewicz",
                     txt, fixed = TRUE))
  expect_match(txt, "10.1007/s42952-020-00060-x", fixed = TRUE)
  expect_match(txt, "10.51387/23-NEJSDS51", fixed = TRUE)
  expect_false(grepl("23-NEJSDS49", txt, fixed = TRUE))
})

test_that("S24: a monitor re-learns from enough data, or says what it costs", {
  skip_on_cran()
  set.seed(1)
  mon <- cpt_monitor("cusum", baseline = stats::rnorm(30))
  expect_equal(mon$relearn, 50L, ignore_attr = TRUE)
  expect_equal(cpt_monitor("cusum", self_start = TRUE)$relearn, 5L,
               ignore_attr = TRUE)
  expect_output(print(mon), "early false alarms", fixed = TRUE)
})

# ---- constraints, missing values, time ------------------------------------------

test_that("M1: `fixed` keeps the fitted signal, regions and windows", {
  skip_on_cran()
  set.seed(1)
  y <- c(stats::rnorm(80), stats::rnorm(80, 3), stats::rnorm(80))
  if (requireNamespace("stepR", quietly = TRUE)) {
    f <- cpt_detect(y, "smuce", fixed = 80)
    expect_true("fitted" %in% names(f$data))
    expect_false(anyNA(f$data$fitted))
  }
  if (requireNamespace("nsp", quietly = TRUE)) {
    f <- cpt_detect(y, "nsp", fixed = 80, seed = 1)
    expect_gt(nrow(f$regions), 0L)
    expect_true(all(f$regions$start >= 1 & f$regions$end <= 240))
  }
  if (requireNamespace("anomaly", quietly = TRUE)) {
    set.seed(2)
    z <- c(stats::rnorm(150), stats::rnorm(15, 9), stats::rnorm(75))
    f <- cpt_detect(z, "capa", fixed = 100)
    expect_true(any(abs(f$regions$start - 151) <= 1))
  }
})

test_that("M2: the fitted signal and regions follow the constraints", {
  skip_on_cran()
  skip_if_not_installed("stepR")
  set.seed(2)
  y <- c(stats::rnorm(80), stats::rnorm(80, 1.2), stats::rnorm(80, 6))
  steps <- function(f) which(abs(diff(f$data$fitted)) > 1e-8)
  expect_equal(nrow(cpt_detect(y, "smuce")$changepoints), 2L)
  f <- cpt_detect(y, "smuce", min_effect = 2)
  expect_equal(f$changepoints$cp, steps(f))
  w <- cpt_detect(y, "smuce", within = c(120, 200))
  expect_equal(w$changepoints$cp, steps(w))
  skip_if_not_installed("nsp")
  r <- cpt_detect(y, "nsp", within = c(120, 200), seed = 1)$regions
  expect_true(all(r$end >= 120 & r$start <= 200))
})

test_that("M3: a changepoint next to a gap stays inside `within`", {
  set.seed(3)
  y <- c(stats::rnorm(95), stats::rnorm(105, 5))
  y[90:110] <- NA
  f <- cpt_detect(y, "pelt", na_action = "omit", within = c(100, 150))
  expect_true(all(f$changepoints$cp >= 100 & f$changepoints$cp <= 150))
})

test_that("M4: two keys that paste to the same text are two series", {
  skip_if_not_installed("dplyr")
  set.seed(4)
  d <- data.frame(a = rep(c("a/b", "a"), each = 60),
                  b = rep(c("c", "b/c"), each = 60),
                  v = c(stats::rnorm(60), stats::rnorm(30),
                        stats::rnorm(30, 8)))
  f <- cpt_detect(dplyr::group_by(d, a, b), y = v)
  expect_equal(nrow(f), 2L)
  expect_setequal(vapply(f$result, function(r) nrow(r$data), 1L), 60L)
  expect_setequal(vapply(f$result, function(r) nrow(r$changepoints), 1L),
                  0:1)
})

test_that("M5: an unkeyed tsibble with `y` keeps its own time", {
  skip_on_cran()
  skip_if_not_installed("tsibble")
  set.seed(5)
  ts1 <- tsibble::tsibble(day = as.Date("2020-01-01") + 0:99,
                          val = c(stats::rnorm(50), stats::rnorm(50, 5)),
                          index = day)
  f <- cpt_detect(ts1, y = val)
  expect_s3_class(f$index, "Date")
  expect_equal(f$index[f$changepoints$cp], as.Date("2020-02-19"))
})

test_that("M6: a minimum segment for bfast loses nothing to rounding", {
  skip_on_cran()
  h <- function(m, n) {
    ggchangepoint:::min_segment_translate("bfast", m, n)$h
  }
  lost <- 0L
  for (n in seq(60, 500, by = 11)) for (m in 2:floor(n / 2)) {
    lost <- lost + (floor(n * h(m, n)) != m)
  }
  expect_equal(lost, 0L)
})

test_that("M7: constancy is a property of every coordinate", {
  set.seed(6)
  X <- cbind(5, stats::rnorm(60))
  expect_output(print(as_ggcpt(integer(0), X)), "stable or a change was too")
})

test_that("M8: calendar steps and fast clocks are regular", {
  x <- c(rep(0, 20), rep(5, 20)) + sin(1:40)
  d <- as.Date("2015-01-01")
  for (by in c("month", "quarter", "year")) {
    expect_no_warning(as_cpt_series(x, index = seq(d, by = by,
                                                   length.out = 40)))
  }
  clock <- as.POSIXct("2026-01-01", tz = "UTC") + 0.1 * (0:39)
  expect_no_warning(as_cpt_series(x, index = clock))
  gap <- seq(d, by = "month", length.out = 41)[-5]
  expect_warning(as_cpt_series(x, index = gap),
                 class = "ggchangepoint_irregular_index")
})

test_that("M9: ecp's agglomerative algorithm refuses a minimum segment", {
  skip_if_not_installed("ecp")
  set.seed(7)
  expect_error(cpt_detect(stats::rnorm(60), "ecp", algorithm = "agglo",
                          min_segment = 15),
               class = "ggchangepoint_unsupported")
})

test_that("M10: idetect finds and labels changes in slope", {
  skip_on_cran()
  skip_if_not_installed("IDetect")
  set.seed(2)
  y <- fs(100, 0.3)
  f <- cpt_detect(y, "idetect", change_in = "slope")
  expect_identical(f$change_in, "slope")
  expect_true(any(abs(f$changepoints$cp - 100) <= 3))
})

test_that("M11: sn takes a one-column data frame", {
  skip_on_cran()
  skip_if_not_installed("SNSeg")
  set.seed(8)
  x <- c(stats::rnorm(60), stats::rnorm(60, 4))
  expect_identical(cpt_detect(data.frame(v = x), "sn")$changepoints$cp,
                   cpt_detect(x, "sn")$changepoints$cp)
})

test_that("M12: capa honours the minimum segment it prints", {
  skip_on_cran()
  skip_if_not_installed("anomaly")
  short <- vapply(1:15, function(s) {
    set.seed(s)
    f <- quietly(cpt_detect(c(stats::rnorm(100), stats::rnorm(100, 3)),
                            "capa", min_segment = 20))
    min(diff(c(0L, f$changepoints$cp, 200L)))
  }, 1L)
  expect_true(all(short >= 20L))
})

test_that("M13: regimes of a dated multivariate fit", {
  set.seed(9)
  X <- matrix(stats::rnorm(480), 240) + rep(c(0, 4, 0, 4), each = 60)
  f <- as_ggcpt(c(60, 120, 180), X, index = as.Date("2020-01-01") + 0:239)
  expect_equal(cpt_regimes(f)$k, 2L)
})

test_that("M14: per-observation arguments are cut with the series", {
  skip_on_cran()
  skip_if_not_installed("changepoints")
  set.seed(10)
  n <- 80
  X <- matrix(stats::rnorm(n * 4), n)
  y <- c(3 * X[1:40, 1], -3 * X[41:80, 1]) + stats::rnorm(n, 0, 0.2)
  X[c(5, 50), 2] <- NA
  f <- quietly(cpt_detect(X, "hdreg", response = y, na_action = "omit"))
  expect_s3_class(f, "ggcpt")
  expect_equal(nrow(f$data), n)
})

test_that("M15: a plot of a fit with gaps draws without a warning", {
  skip_on_cran()
  set.seed(11)
  y <- c(stats::rnorm(50), stats::rnorm(50, 5))
  y[c(10:14, 70)] <- NA
  f <- cpt_detect(y, "pelt", na_action = "omit")
  file <- withr::local_tempfile(fileext = ".pdf")
  expect_no_warning(ggplot2::ggsave(file, ggplot2::autoplot(f), width = 5,
                                    height = 4))
})

test_that("M16 and M17: no upstream chatter reaches the user", {
  skip_on_cran()
  set.seed(12)
  x <- c(stats::rnorm(50), stats::rnorm(50, 5))
  expect_no_warning(cpt_detect(x, "segneigh"))
  for (m in c("segmented", "decafs")) {
    if (!cpt_methods()$installed[cpt_methods()$method == m]) next
    for (n in 4:9) {
      set.seed(n)
      out <- tryCatch(
        withCallingHandlers(cpt_detect(stats::rnorm(n), m), warning =
                              function(w) {
          expect_s3_class(w, "ggchangepoint_warning")
          invokeRestart("muffleWarning")
        }), error = function(e) e)
      if (inherits(out, "error")) expect_s3_class(out, "ggchangepoint_error")
    }
  }
})

test_that("decafs survives a noise estimate a rounding error below zero", {
  skip_on_cran()
  skip_if_not_installed("DeCAFS")
  # The optimiser stops at -1e-19 for the variance of the drift, its square
  # root is NaN, and 0.8.0 returned a changepoint after every observation.
  set.seed(2121)
  x <- as.numeric(stats::arima.sim(list(ar = 0.7), 1000)) * sqrt(1 - 0.49)
  expect_no_warning(f <- cpt_detect(x, "decafs"))
  expect_equal(nrow(f$changepoints), 0L)
})

# ---- wrappers and regression -----------------------------------------------------

test_that("M18: strucchange's hint counts observations once", {
  skip_if_not_installed("strucchange")
  set.seed(13)
  e <- tryCatch(strucchange_wrapper(stats::rnorm(20), h = 15),
                error = function(e) conditionMessage(e))
  expect_false(grepl("300", e))
  expect_match(e, "15")
})

test_that("M19: segmented's coefficients are unrounded and complete", {
  skip_on_cran()
  skip_if_not_installed("segmented")
  set.seed(1)
  f <- cpt_detect(fs(60), "segmented", change_in = "slope")
  a <- tidy(f, "coefficients")
  b <- tidy(f, "coefficients", conf_level = 0.9)
  expect_false(anyNA(a$std_error))
  expect_equal(a$std_error, b$std_error)
  expect_false(isTRUE(all.equal(a$estimate, signif(a$estimate, 4),
                                tolerance = 1e-12)))
})

test_that("M20: segment models of several coordinates ask which", {
  skip_on_cran()
  skip_if_not_installed("ecp")
  set.seed(14)
  X <- cbind(a = c(stats::rnorm(40), stats::rnorm(40, 4)),
             b = stats::rnorm(80))
  f <- cpt_detect(X, "ecp")
  expect_error(cpt_segment_models(f), "coordinate",
               class = "ggchangepoint_error")
  expect_error(predict(f), "coordinate", class = "ggchangepoint_error")
  s <- tidy(cpt_segment_models(f, coordinate = "a"))
  expect_equal(diff(s$estimate[s$term == "(Intercept)"]), 4,
               tolerance = 0.2)
})

test_that("M21: binsegrcpp returns the number of segments asked for", {
  skip_if_not_installed("binsegRcpp")
  set.seed(15)
  f <- quietly(binsegrcpp_wrapper(stats::rnorm(400), n_segments = 100))
  expect_equal(nrow(f$changepoints), 99L)
})

test_that("M22: a seed reaches the Monte Carlo p-values", {
  skip_on_cran()
  skip_if_not_installed("trend")
  set.seed(16)
  x <- c(stats::rnorm(25), stats::rnorm(25, 1))
  p <- function(s) trend_wrapper(x, "snht", seed = s)$changepoints$p_value
  expect_identical(p(4), p(4))
})

test_that("M23: strucchange with no covariate looks for changes in the mean", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(3)
  d <- data.frame(y = c(stats::rnorm(60), stats::rnorm(60, 3)))
  f <- strucchange_wrapper(y ~ 1, data = d)
  expect_identical(f$change_in, "mean")
  expect_equal(f$changepoints$cp, 60L, tolerance = 0.05)
})

test_that("M24: segmented takes a transformed term and an offset", {
  skip_on_cran()
  skip_if_not_installed("segmented")
  set.seed(17)
  d <- data.frame(y = fs(60, 0.5), x = 1:120, z = stats::runif(120, 1, 3))
  d$w <- d$y + log(d$z)
  f <- cpt_detect(w ~ x + log(z), data = d, method = "segmented",
                  seg_z = "x")
  expect_true(any(abs(f$changepoints$cp - 60) <= 3))
  g <- cpt_detect(w ~ x + offset(log(z)), data = d, method = "segmented",
                  seg_z = "x")
  expect_true(any(abs(g$changepoints$cp - 60) <= 3))
})

test_that("M25: a formula fit carries what other fits carry", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(18)
  d <- data.frame(x = stats::rnorm(120))
  d$y <- ifelse(1:120 <= 60, d$x, 3 - d$x) + stats::rnorm(120, 0, 0.3)
  f <- cpt_detect(y ~ x, data = d, method = "strucchange", min_segment = 20)
  expect_true(is.finite(f$runtime))
  expect_equal(f$constraints$min_segment, 20)
  expect_true(is.finite(f$diagnostics$residual_dependence$p_value))
})

test_that("M26: count and binary fits are predicted by their own model", {
  skip_on_cran()
  set.seed(4)
  f <- cpt_detect(stats::rpois(200, rep(c(6, 1), each = 100)), "pelt",
                  family = "poisson")
  p <- predict(f, h = 2)
  expect_true(all(p$.lower >= 0))
  expect_equal(p$.lower, round(p$.lower))
  m <- cpt_segment_models(f)
  expect_s3_class(m$model[[1]], "glm")
})

test_that("M28: an ignored penalty is reported once, with the alternative", {
  skip_on_cran()
  skip_if_not_installed("wbs")
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  expect_warning(cpt_detect(x, "wbs", penalty = 5, seed = 1),
                 class = "ggchangepoint_penalty_ignored")
  expect_no_warning(cpt_detect(x, "wbs", seed = 1))
})

test_that("M29: fastcpd refuses penalties it would replace", {
  skip_on_cran()
  skip_if_not_installed("fastcpd")
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  for (p in c("AIC", "None", "Hannan-Quinn")) {
    expect_error(cpt_detect(x, "fastcpd", penalty = p),
                 class = "ggchangepoint_error")
  }
})

test_that("M30: as_ggcpt() keeps its own columns", {
  expect_error(as_ggcpt(50, stats::rnorm(100), extra = list(cp = 3)),
               class = "ggchangepoint_input_error")
})

test_that("M31: a chart reaches any run length, or says it cannot", {
  skip_on_cran()
  set.seed(1)
  b <- stats::rnorm(100)
  for (m in list(
    function() cpt_monitor("cusum", baseline = b, k = 2.5),
    function() cpt_monitor("ewma", baseline = b, arl0 = 2),
    function() cpt_monitor("ewma", baseline = b, arl0 = 1e9))) {
    out <- tryCatch(m(), error = function(e) e)
    expect_true(inherits(out, c("ggcpt_monitor", "ggchangepoint_error")))
  }
  expect_error(cpt_monitor("ewma", baseline = b, arl0 = 1),
               class = "ggchangepoint_bad_argument")
})

test_that("M32: a replay of ten observations runs", {
  set.seed(1)
  x <- stats::rnorm(19)
  for (n in c(10, 14, 19)) {
    expect_s3_class(quietly(cpt_replay(x[seq_len(n)])), "ggcpt_monitor")
  }
  expect_error(cpt_replay(x[1:9]), class = "ggchangepoint_input_error")
})

test_that("M33: an alarm at the last old observation is a false alarm", {
  d <- cpt_delay(tibble::tibble(time = 100), 100)
  expect_equal(d$n_detected, 0L)
  expect_equal(d$n_false_alarms, 1L)
  expect_true(is.na(glance(d)$mean_delay))
  expect_equal(cpt_delay(tibble::tibble(time = 101), 100)$per_change$delay, 1)
})

test_that("M34: a counterfactual with a gap after the change has a summary", {
  set.seed(1)
  z <- c(stats::rnorm(60), stats::rnorm(60, 3))
  z[80] <- NA
  g <- glance(cpt_counterfactual(cpt_detect(z, "pelt", na_action = "omit")))
  expect_true(all(is.finite(unlist(g))))
  expect_equal(g$mean_effect, 3, tolerance = 0.2)
  expect_equal(g$n, 59L)
})

test_that("M35: one gappy series does not stop a screen", {
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  s <- cpt_screen(list(a = x, b = c(1, NA, 2), c = replace(x, 5, NA)))
  expect_true(all(s$flagged[s$series != "b"]))
  bad <- s[s$series == "b", ]
  expect_true(is.na(bad$p_value) && !is.na(bad$message) && !bad$flagged)
  expect_true(all(is.na(s$message[s$series != "b"])))
})

test_that("M36: a formula is tested with what applies to it", {
  set.seed(1)
  d <- data.frame(z = stats::rnorm(120))
  d$y <- rep(c(0, 2), each = 60) + d$z + stats::rnorm(120, 0, 0.5)
  a <- cpt_test_at(y ~ z, data = d, when = 61, span = 20)
  expect_equal(c(a$n_before, a$n_after), c(20L, 20L))
  days <- as.Date("2020-01-01") + 0:119
  b <- cpt_test_at(y ~ z, data = d, when = days[61], index = days)
  expect_equal(b$cp, 60L)
  expect_identical(b$cp_index, days[60])
  expect_error(cpt_test_at(y ~ z, data = d, when = 61, change_in = "var"),
               class = "ggchangepoint_unsupported")
})

test_that("M37: a searched window says which of its numbers are adjusted", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  w <- cpt_test_at(x, when = 61, window = 5, seed = 1)
  expect_true(w$selection_adjusted)
  expect_false(w$interval_adjusted)
})

test_that("M38: close labels do not overlap, and the truth scores no error", {
  lab <- as_cpt_labels(c(50, 54), n = 100)
  o <- order(lab$start)
  expect_true(all(lab$start[o][-1] > lab$end[o][-nrow(lab)]))
  expect_equal(sum(cpt_label_error(c(50, 54), lab)$status != "correct"), 0L)
})

test_that("M39: a label error curve warns once", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3)) / 5
  n <- 0
  withCallingHandlers(
    cpt_label_error_curve(x, as_cpt_labels(60, n = 120), method = "pelt"),
    ggchangepoint_scale_sensitive = function(w) {
      n <<- n + 1
      invokeRestart("muffleWarning")
    })
  expect_equal(n, 1)
})

test_that("M40: a number of regimes that was given is not called chosen", {
  set.seed(1)
  f <- as_ggcpt(c(60, 120, 180), stats::rnorm(240, rep(c(0, 4, 0, 4),
                                                       each = 60)))
  expect_output(print(cpt_regimes(f, k = 3)), "k = 3 as asked for")
  expect_output(print(cpt_regimes(f)), "BIC")
})

test_that("M41: a lost changepoint is not a movement", {
  si <- ggchangepoint:::summarise_influence
  r <- si(list(100L, c(60L, 100L)), matrix(0, 2, 200), c(40L, 100L),
          rep(0, 200), index = 1:2)$influence
  expect_equal(r$delta_n_cp, c(-1L, 0L))
  # Losing 40 leaves 100 where it was; the second fit moved 40 by twenty.
  expect_equal(r$max_shift, c(0, 20))
})

test_that("M42: unrelated changepoints are not chained into one event", {
  skip_on_cran()
  set.seed(1)
  X <- vapply(1:40, function(j) {
    cp <- sample(30:170, 1)
    stats::rnorm(200, rep(c(0, 4), c(cp, 200 - cp)))
  }, numeric(200))
  p <- quietly(cpt_panel(X, pooling = "none", n_shift = 99, seed = 1))
  expect_gt(nrow(p$common), 5L)
  wide <- tapply(p$series$cp, p$series$common_id, function(v) diff(range(v)))
  expect_true(all(wide <= p$tolerance))
  expect_true(all(p$common$p_value > 0.05))
})

test_that("the same month in two series is one time", {
  a <- stats::ts(seq_len(240), start = c(2000, 1), frequency = 12)
  b <- stats::ts(seq_len(175), start = c(2005, 6), frequency = 12)
  idx <- lapply(list(a = a, b = b), function(s) as_cpt_series(s)$index)
  # The two disagree in the last digits, which is what this is about.
  expect_gt(length(unique(unlist(idx))), 240L)
  g <- ggchangepoint:::panel_grid(ggchangepoint:::same_stamps(idx))
  expect_length(g$stamps, 240L)
  expect_identical(g$at$b, 66:240)
  # Pooling refused them as two sets of dates.
  set.seed(1)
  x <- stats::ts(stats::rnorm(240, rep(c(0, 2), each = 120)),
                 start = c(2000, 1), frequency = 12)
  late <- list(a = stats::window(x, 2005.4),
               b = stats::ts(stats::rnorm(175), start = c(2005, 6),
                             frequency = 12))
  expect_s3_class(quietly(cpt_panel(late, pooling = "common")), "ggcpt_panel")
})

test_that("M43: a setting that failed did not find zero changepoints", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  expect_warning(
    s <- cpt_sensitivity(cpt_detect(x, "pelt"),
                         over = list(minseglen = c(10, 100))),
    class = "ggchangepoint_replicates_failed")
  expect_identical(s$grid$n_cp, c(1L, NA))
  expect_output(print(s), "Settings that failed: 1")
  # A setting that ran and found nothing keeps its row in the plot.
  s0 <- cpt_sensitivity(cpt_detect(x, "pelt"),
                        over = list(penalty = c(10, 1e6)))
  y <- ggplot2::layer_scales(ggplot2::autoplot(s0))$y$get_limits()
  expect_length(y, 2L)
  # The same holds for a noise model that could not be run.
  expect_warning(r <- cpt_robustness(cpt_detect(x, "pelt"), nosuch = 1),
                 class = "ggchangepoint_replicates_failed")
  expect_identical(r$settings$n_cp, c(1L, NA))
  expect_output(print(r), "Settings that failed: 1")
})

test_that("M44: the statistic of amoc is the test's, gaps and all", {
  set.seed(1)
  y <- c(stats::rnorm(100), stats::rnorm(100, 3))
  y[20] <- NA
  s <- cpt_statistic(cpt_detect(y, "amoc", na_action = "omit"))
  expect_equal(s$index[which.max(s$statistic)], 100L)
  expect_gt(sum(!is.na(s$statistic)), 190L)
  v <- c(stats::rnorm(100), stats::rnorm(100, 0, 4))
  f <- cpt_detect(v, "amoc", change_in = "var")
  s <- cpt_statistic(f)
  expect_equal(s$index[which.max(s$statistic)], f$changepoints$cp)
  expect_match(s$label[1], "variance")
})

test_that("M45: a solution path survives gaps", {
  skip_on_cran()
  skip_if_not_installed("breakfast")
  set.seed(1)
  y <- c(stats::rnorm(60), stats::rnorm(60, 3))
  y[20] <- NA
  for (m in c("tguh", "wbs2")) {
    p <- quietly(cpt_solution_path(cpt_detect(y, m, na_action = "omit")))
    expect_equal(p$cp[1], 60L, info = m)
  }
})

test_that("M46: a consensus records what its members were held to", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  f <- cpt_consensus(x, methods = c("pelt", "binseg"), min_segment = 30)
  expect_equal(f$constraints$min_segment, 30)
  w <- cpt_consensus(x, methods = c("pelt", "binseg", "amoc"),
                     min_votes = 1)
  g <- ggplot2::ggplot_build(ggplot2::autoplot(w))
  expect_s3_class(g, "ggplot_built")
})

test_that("M47: a benchmark uses every coordinate and survives a gap", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 4))
  b <- cpt_benchmark(
    list(gap = replace(x, 9, NA),
         two = list(series = cbind(a = stats::rnorm(120), b = x), truth = 60)),
    methods = c("pelt", "ecp"))
  at <- function(d, m) b[b$dataset == d & b$method == m, ]
  expect_match(at("gap", "pelt")$error, "finite")
  # The change is in the second column.
  expect_equal(at("two", "ecp")$n_cp, 1L)
  expect_equal(at("two", "ecp")$f1, 1)
  expect_match(at("two", "pelt")$error, "univariate")
})

test_that("M48: the measured false-alarm rate is a number, and the fit's own", {
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  row <- function(f) {
    a <- cpt_assumptions(f)
    a$detail[a$component == "expected_false_positives"]
  }
  expect_match(row(cpt_detect(x, "pelt")), "^[0-9.]+ per series")
  expect_match(row(cpt_detect(x, "pelt", penalty = 30)), "does not use")
})

test_that("M49: spread is measured inside the segments, about their line", {
  set.seed(1)
  y <- c(1:60, 60:1) / 5 + stats::rnorm(120, 0, 0.5)
  g <- cpt_gof(as_ggcpt(60, y, change_in = "slope"))
  expect_equal(g$sd, c(0.5, 0.5), tolerance = 0.3)
})

test_that("M50: the power of a fit counts the changes it would drop", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  a <- cpt_null_power(cpt_detect(x, "pelt", min_effect = 2))
  b <- cpt_null_power(cpt_detect(x, "pelt"))
  expect_gt(a$jump, 1.5 * b$jump)
  expect_gt(a$jump, 2 * a$sigma)
})

test_that("M51: a minimum detectable change per series length", {
  skip_on_cran()
  m <- tidy(cpt_min_detectable(n = c(50, 200), n_sim = 40, seed = 1))
  expect_equal(m$n, c(50L, 200L))
  expect_gt(m$jump[1], m$jump[2])
})

test_that("M52: a missing location is refused, not simulated as no change", {
  expect_error(cpt_simulate(60, changepoints = NA, family = "poisson"),
               class = "ggchangepoint_bad_argument")
})

test_that("M53: matching pairs the nearest, one to one", {
  m <- cpt_metrics(c(96, 100), 100, n = 200, margin = 5)
  expect_equal(m$mae_matched, 0)
  expect_equal(m$precision, 0.5)
  # The most pairs come first, then the least total distance.
  k <- cpt_metrics(c(100, 104), c(103, 107), n = 200, margin = 5)
  expect_equal(c(k$recall, k$mae_matched), c(1, 3))
})

test_that("M54: tables carry the time stamp the fit has", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  days <- as.Date("2020-01-01") + 0:119
  f <- cpt_detect(x, "pelt", index = days)
  tabs <- list(
    robustness = cpt_robustness(f),
    sensitivity = cpt_sensitivity(f, over = list(penalty = c(8, 12))),
    abruptness = cpt_abruptness(f),
    events = cpt_annotate_events(f, data.frame(d = days[62], what = "a")))
  for (nm in names(tabs)) {
    t <- quietly(tidy(tabs[[nm]]))
    expect_s3_class(t$cp_index, "Date")
    expect_true(all(t$cp_index == days[60]), info = nm)
  }
  X <- matrix(stats::rnorm(240), 120, dimnames = list(NULL, c("a", "b")))
  p <- tidy(quietly(cpt_panel(X, pooling = "none", index = days)))
  expect_equal(nrow(p), 0L)
  expect_s3_class(p$cp_index, "Date")
})

test_that("M55: a dated fit is diagnosed on its dates", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  days <- as.Date("2020-01-01") + 0:119
  f <- cpt_detect(x, "pelt", index = days)
  plots <- list(
    influence = ggplot2::autoplot(cpt_influence(f, subset = 55:65)),
    sensitivity = ggplot2::autoplot(
      cpt_sensitivity(f, over = list(penalty = c(8, 12)))),
    robustness = ggplot2::autoplot(cpt_robustness(f)),
    abruptness = ggplot2::autoplot(cpt_abruptness(f)),
    diagnostics = ggplot2::autoplot(f, type = "diagnostics"))
  for (nm in names(plots)) {
    b <- ggplot2::ggplot_build(plots[[nm]])
    lab <- b$layout$panel_params[[1]]$x$get_labels()
    expect_true(any(grepl("[A-Z][a-z]{2}|2020", lab)), info = nm)
  }
})

test_that("M56: points and regions are drawn on several coordinates", {
  set.seed(1)
  X <- cbind(a = c(stats::rnorm(60), stats::rnorm(60, 3)),
             b = stats::rnorm(120))
  geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")
  p <- ggplot2::autoplot(as_ggcpt(60, X), show_points = TRUE)
  expect_true("GeomPoint" %in% geoms(p))
  f <- as_ggcpt(60, X)
  f$regions <- tibble::tibble(start = 55L, end = 65L, type = "significance")
  expect_true("GeomRect" %in% geoms(ggplot2::autoplot(f)))
})

test_that("M57: stat_changepoint() passes its detector's arguments on", {
  set.seed(1)
  d <- data.frame(t = 1:120, v = c(stats::rnorm(60), stats::rnorm(60, 3)))
  n <- function(...) {
    expect_no_warning(p <- ggplot2::ggplot(d, ggplot2::aes(t, v)) +
                        stat_changepoint(...))
    nrow(ggplot2::layer_data(p))
  }
  expect_equal(n(), 1L)
  expect_equal(n(penalty = 1e6), 0L)
})

test_that("M58 and M59: bars and tiles are as wide as the spacing", {
  skip_on_cran()
  skip_if_not_installed("bcp")
  set.seed(1)
  x <- stats::ts(c(stats::rnorm(60), stats::rnorm(60, 3)),
                 start = c(2010, 1), frequency = 12)
  f <- quietly(cpt_detect(x, "bcp"))
  p <- ggcpt_posterior(f)
  w <- unlist(lapply(seq_along(p$layers), function(i) {
    d <- ggplot2::layer_data(p, i)
    if (all(c("xmin", "xmax") %in% names(d))) d$xmax - d$xmin
  }))
  expect_gt(length(w), 0L)
  expect_true(all(w <= 1 / 12 + 1e-8))
  months <- seq(as.Date("2010-01-01"), by = "month", length.out = 60)
  X <- matrix(stats::rnorm(60 * 30), 60)
  g <- as_ggcpt(30, X, index = months)
  expect_no_warning(ggplot2::ggplot_build(ggplot2::autoplot(g)))
})

test_that("M60: anomalous windows are not called significance regions", {
  skip_on_cran()
  skip_if_not_installed("anomaly")
  set.seed(1)
  z <- c(stats::rnorm(100), stats::rnorm(10, 8), stats::rnorm(90))
  f <- cpt_detect(z, "capa")
  alt <- ggplot2::get_alt_text(ggplot2::autoplot(f))
  expect_match(alt, "anomalous window")
  expect_no_match(alt, "significan")
  expect_no_match(paste(cpt_report(f), collapse = " "), "ignificance region")
})

test_that("M61: a comparison goes on past a method that cannot run", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  local_mocked_bindings(need_pkg = function(pkg) {
    ggchangepoint:::cpt_abort("Package '", pkg, "' is required.",
                              class = "engine_missing")
  })
  t <- ggcpt_compare_table(x, methods = c("pelt", "wbs", "fabisearch"))
  expect_identical(t$status[t$method == "pelt"], "found")
  expect_true(all(t$status[t$method != "pelt"] == "failed"))
  expect_true(all(nzchar(t$message[t$method != "pelt"])))
  p <- ggcpt_compare(x, methods = c("pelt", "wbs"))
  expect_s3_class(p, "ggplot")
  # Gaps left out of the fit keep the rules in the picture.
  y <- replace(x, 7, NA)
  q <- ggcpt_compare(y, methods = c("pelt", "binseg"), na_action = "omit")
  rules <- Filter(function(l) inherits(l$geom, c("GeomLinerange", "GeomVline",
                                                 "GeomSegment")), q$layers)
  expect_gt(nrow(rules[[1]]$data), 0L)
  # Each ts in a list keeps its own time.
  s <- lapply(c(a = 2000, b = 2010), function(from) {
    stats::ts(x, start = c(from, 1), frequency = 12)
  })
  b <- tidy(cpt_batch(s, method = "pelt"))
  expect_equal(b$cp_index, c(2000, 2010) + 59 / 12)
})

test_that("M62: an export reads back exactly", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 123456.789))
  at <- as.POSIXct("2026-01-01", tz = "UTC") + 0.25 * (0:119)
  back <- function(index) {
    f <- quietly(cpt_detect(x, "pelt", index = index))
    p <- tempfile(fileext = ".json")
    on.exit(unlink(p))
    cpt_export(f, p)
    list(f = f, g = cpt_import(p))
  }
  r <- back(at)
  expect_identical(r$g$data$value, r$f$data$value)
  expect_equal(as.numeric(r$g$index), as.numeric(r$f$index), tolerance = 0)
  skip_if_not_installed("zoo")
  m <- back(zoo::as.yearmon(2000 + (0:119) / 12))
  expect_s3_class(m$g$index, "yearmon")
  expect_equal(as.numeric(m$g$changepoints$cp_index),
               as.numeric(m$f$changepoints$cp_index))
})

test_that("a formula read from a file runs nothing", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("strucchange")
  set.seed(1)
  # A function of the user's own, which a file cannot bring back.
  before <- function(v) c(0, v[-length(v)])
  d <- data.frame(z = stats::rnorm(80))
  d$y <- rep(c(0, 3), each = 40) + 2 * before(d$z) + stats::rnorm(80, sd = 0.5)
  f <- quietly(cpt_detect(y ~ before(z), data = d, method = "strucchange"))
  p <- tempfile(fileext = ".json")
  on.exit(unlink(p))
  cpt_export(f, p)
  expect_message(g <- cpt_import(p), "not read back")
  expect_null(g$regression$formula)
  expect_equal(g$regression$X, f$regression$X, ignore_attr = TRUE)
  expect_equal(as.data.frame(cpt_effect(g)), as.data.frame(cpt_effect(f)))
  expect_setequal(tidy(cpt_segment_models(g))$term,
                  c("(Intercept)", "`before(z)`"))

  keeps <- function(formula) {
    !is.null(quietly(ggchangepoint:::decode_regression(
      list(formula = formula, variables = list(z = 1:3))))$formula)
  }
  expect_true(keeps("y ~ log(z) + I(z^2) + sin(2 * pi * z)"))
  # `kn` was in the session that made the fit, not in the file.
  expect_false(keeps("y ~ ns(z, knots = kn)"))
  # Naming the function once more, as a variable, used to let it through.
  expect_false(keeps("y ~ system('true') + system"))
  expect_false(keeps("y ~ (function() system('true'))()"))
  expect_false(keeps("y ~ base::system('true')"))
})

test_that("a formula is fitted again on the variables it names", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(1)
  n <- 120
  d <- data.frame(y = 0, z = stats::runif(n, 1, 10), w = stats::rnorm(n))
  d$y <- d$z * rep(c(1, 2), each = n / 2) + 0.5 * d$w +
    stats::rnorm(n, sd = 0.2)
  terms_of <- function(fit) {
    m <- tidy(cpt_segment_models(fit))
    m$term[m$segment == 1]
  }
  estimates <- function(fit) unname(tidy(cpt_segment_models(fit))$estimate)
  # The dot stands for the columns of the data. The segment models had the
  # response itself and the row number in them as well.
  f <- quietly(cpt_detect(y ~ ., data = d, method = "strucchange"))
  g <- quietly(cpt_detect(y ~ z + w, data = d, method = "strucchange"))
  expect_equal(f$changepoints$cp, g$changepoints$cp)
  expect_equal(tidy(cpt_segment_models(f)), tidy(cpt_segment_models(g)))
  expect_equal(terms_of(quietly(cpt_detect(y ~ . - w, data = d,
                                           method = "strucchange"))),
               c("(Intercept)", "z"))
  # A result saved with the dot in it.
  f$regression$formula <- y ~ .
  expect_equal(estimates(f), estimates(g))

  # A constant that has as many values as it needs, not one per row.
  kn <- c(-1, 0, 1)
  z <- d$z
  w <- d$w
  y <- d$y
  s <- quietly(cpt_detect(y ~ z + splines::ns(w, knots = kn),
                          method = "strucchange"))
  expect_length(terms_of(s), 6L)
  # A matrix is one variable.
  M <- cbind(a = d$z, b = d$w)
  m <- quietly(cpt_detect(y ~ M, method = "strucchange"))
  expect_equal(estimates(m), estimates(g))
  skip_if_not_installed("jsonlite")
  p <- tempfile(fileext = ".json")
  on.exit(unlink(p))
  cpt_export(m, p)
  expect_equal(estimates(cpt_import(p)), estimates(g))

  skip_if_not_installed("segmented")
  u <- data.frame(y = 0, z = sort(stats::runif(n, 0, 10)),
                  w = stats::rnorm(n))
  u$y <- 2 * pmax(u$z - 5, 0) + 0.5 * u$w + stats::rnorm(n, sd = 0.2)
  one <- function(formula) {
    quietly(cpt_detect(formula, data = u, method = "segmented", seg_z = "z",
                       seed = 1))
  }
  a <- one(y ~ .)
  b <- one(y ~ z + w)
  expect_equal(a$changepoints$cp, b$changepoints$cp)
  expect_equal(terms_of(a), c("(Intercept)", "z", "w"))
  expect_equal(nrow(one(y ~ z + splines::ns(w, knots = kn))$changepoints), 1L)
})

test_that("a wrapper's regression is described by its coefficients", {
  skip_on_cran()
  skip_if_not_installed("strucchange")
  set.seed(1)
  d <- data.frame(z = stats::runif(120, 1, 10))
  d$y <- 1 + d$z * rep(c(1, 2), each = 60) + stats::rnorm(120, sd = 0.2)
  # Its effects, coefficients and forecasts were those of the response's
  # mean: "+99.8%", for a slope that went from 1 to 2.
  w <- strucchange_wrapper(y ~ z, data = d)
  f <- cpt_detect(y ~ z, data = d, method = "strucchange")
  expect_equal(cpt_effect(w)$term, c("(Intercept)", "z"))
  expect_equal(cpt_effect(w)$delta[2], 1, tolerance = 0.05)
  for (s in c("coefficients", "regression", "data", "changepoints")) {
    expect_equal(w[[s]], f[[s]], info = s, ignore_formula_env = TRUE)
  }
  new <- data.frame(z = 5)
  expect_equal(predict(w, newdata = new), predict(f, newdata = new))
  expect_equal(strucchange_wrapper(y ~ 1, data = d)$change_in, "mean")

  X <- cbind(one = 1, z = d$z)
  described <- function(fit) {
    expect_equal(fit$change_in, "regression")
    e <- cpt_effect(fit)
    # The middle of an NSP region is not always at the change.
    expect_equal(e$delta[e$term == "z"], 1, tolerance = 0.2)
    expect_true(all(is.finite(e$delta_lower)))
    expect_equal(tidy(cpt_segment_models(fit))$term, rep(c("one", "z"), 2))
    if (requireNamespace("jsonlite", quietly = TRUE)) {
      p <- tempfile(fileext = ".json")
      on.exit(unlink(p))
      cpt_export(fit, p)
      expect_no_message(g <- cpt_import(p))
      expect_equal(as.data.frame(cpt_effect(g)), as.data.frame(e))
    }
  }
  if (requireNamespace("nsp", quietly = TRUE)) {
    described(quietly(nsp_wrapper(d$y, variant = "tvreg", covariates = X,
                                  M = 50, seed = 1)))
  }
  if (requireNamespace("fastcpd", quietly = TRUE)) {
    described(quietly(fastcpd_wrapper(d$y, family = "lm", covariates = X)))
  }
  # Where the covariates are not kept, that is said.
  bare <- as_ggcpt(60, d$y, change_in = "regression")
  expect_warning(cpt_effect(bare), "covariates",
                 class = "ggchangepoint_assumption")
  expect_warning(cpt_segment_models(bare), "give `model` and `data`",
                 class = "ggchangepoint_assumption")
  expect_no_warning(m <- cpt_segment_models(bare, y ~ z, data = d))
  expect_equal(tidy(m)$estimate[4], 2, tolerance = 0.05, ignore_attr = TRUE)
})

test_that("a regression is run again on the covariates it carries", {
  skip_on_cran()
  set.seed(1)
  n <- 120
  d <- data.frame(z = stats::runif(n, 1, 10), w = stats::rnorm(n))
  d$y <- 1 + d$z * rep(c(1, 2), each = 60) + stats::rnorm(n, sd = 0.3)
  g <- d
  g$y[c(20, 80)] <- NA
  # A gap in a covariate, where the response has a value.
  g$z[33] <- NA
  X <- cbind(one = 1, z = d$z)
  # The refusal was that "the covariates are not stored on it", which they
  # have been since 0.8.0.
  holds <- function(fit) {
    expect_true(quietly(cpt_verify(fit))$verified)
    moved <- fit
    moved$changepoints$cp[1] <- moved$changepoints$cp[1] - 7L
    expect_false(quietly(cpt_verify(moved))$verified)
    if (requireNamespace("jsonlite", quietly = TRUE)) {
      p <- tempfile(fileext = ".json")
      on.exit(unlink(p))
      cpt_export(fit, p)
      # The breakpoints of `segmented` are on `z`, which is not evenly
      # spaced: advice for a detector, not for a file being read.
      expect_no_warning(back <- cpt_import(p))
      expect_identical(back$na_map, fit$na_map)
      expect_true(quietly(cpt_verify(back))$verified)
    }
  }
  if (requireNamespace("strucchange", quietly = TRUE)) {
    share <- 0.2
    sc <- cpt_detect(y ~ z + offset(w), data = d, method = "strucchange",
                     h = share)
    holds(sc)
    holds(cpt_detect(y ~ z, data = g, method = "strucchange",
                     na_action = "omit", fixed = 30))
    holds(strucchange_wrapper(y ~ z, data = d))
    sc$regression <- NULL
    refused(cpt_verify(sc), "capability_absent", "not stored on it")
    # A tool that changes the series does not change its covariates.
    refused(cpt_influence(holds_z <- strucchange_wrapper(y ~ z, data = d)),
            "capability_absent", "without its covariates")
    refused(cpt_confint(holds_z, method = "bootstrap"), "capability_absent",
            "regression on covariates")
  }
  if (requireNamespace("fastcpd", quietly = TRUE)) {
    holds(quietly(cpt_detect(y ~ z, data = d, method = "fastcpd",
                             penalty = 20)))
    holds(quietly(fastcpd_wrapper(d$y, family = "lm", covariates = X)))
    holds(quietly(cpt_detect(g$y, method = "fastcpd", family = "lm",
                             covariates = X, na_action = "omit")))
  }
  if (requireNamespace("segmented", quietly = TRUE)) {
    d$y <- 2 * pmax(d$z - 5, 0) + stats::rnorm(n, sd = 0.3)
    holds(quietly(cpt_detect(y ~ z, data = d, method = "segmented",
                             seg_z = "z", seed = 1)))
  }
  if (requireNamespace("nsp", quietly = TRUE)) {
    holds(quietly(nsp_wrapper(1 + X[, 2] * rep(c(1, 2), each = 60) +
                                stats::rnorm(n, sd = 0.3), variant = "tvreg",
                              covariates = X, M = 50, seed = 1)))
  }
})

test_that("the states of a model survive a file", {
  skip_if_not_installed("jsonlite")
  set.seed(1)
  # Two states with one mean, which only the model can tell apart.
  fit <- cpt_from_states(rep(c("a", "b", "a"), each = 40),
                         x = stats::rnorm(120, 0, rep(c(1, 3, 1), each = 40)))
  p <- tempfile(fileext = ".json")
  on.exit(unlink(p))
  cpt_export(fit, p)
  back <- cpt_import(p)
  expect_equal(as.data.frame(back$segments), as.data.frame(fit$segments))
  r <- cpt_regimes(back)
  expect_equal(r$source, "model")
  expect_equal(r$k, 2L)
})

test_that("a forecast names the variable it was not given", {
  skip_on_cran()
  set.seed(1)
  slope <- as_ggcpt(40, cumsum(rep(c(0, 1), each = 40)) + stats::rnorm(80),
                    change_in = "slope")
  expect_equal(nrow(predict(slope, newdata = data.frame(time = 81:82))), 2L)
  # `time` was looked for further afield, and is a function there.
  refused(predict(slope, newdata = data.frame(z = 1)), "bad_argument",
          "no column `time`, which the model for segment 2 uses (`time` is")
  skip_if_not_installed("strucchange")
  d <- data.frame(z = stats::runif(120, 1, 10))
  d$y <- 1 + d$z * rep(c(1, 2), each = 60) + stats::rnorm(120, sd = 0.3)
  fit <- cpt_detect(y ~ z, data = d, method = "strucchange")
  z <- d$z
  refused(predict(fit, newdata = data.frame(w = 1)), "bad_argument",
          "no column `z`, which the model for segment 2 uses.")
  # Knots are part of the formula, not something to forecast.
  kn <- c(3, 6)
  fit <- cpt_detect(y ~ splines::ns(z, knots = kn), data = d,
                    method = "strucchange")
  refused(predict(fit, h = 2), "bad_argument", "segment 2 uses `z`, so")
  expect_equal(predict(fit, newdata = data.frame(z = 5))$.pred, 11,
               tolerance = 0.05)
})

test_that("M63: an unseeded random method is not reported as changed", {
  skip_on_cran()
  skip_if_not_installed("wbs")
  set.seed(1)
  x <- stats::rnorm(200) + rep(c(0, 0.6), each = 100)
  f <- cpt_detect(x, "wbs")
  f$changepoints <- f$changepoints[0, ]
  f$changepoints[1, "cp"] <- 7L
  v <- cpt_verify(f)
  expect_true(is.na(v$verified))
  expect_output(print(v), "random")
})

test_that("M64: the help pages name calls and bundles that exist", {
  skip_if_no_sources()
  rd <- readLines(file.path(pkg_source_root(), "man", "cpt_install_engines.Rd"))
  named <- unique(unlist(regmatches(rd, gregexpr(
    "(?<=cpt_install_engines\\(\")[a-z]+", rd, perl = TRUE))))
  expect_gt(length(named), 0L)
  expect_length(setdiff(named, c(names(ggchangepoint:::engine_bundles()),
                                 "all")), 0L)
})

test_that("M65: network cites the offline method it runs", {
  expect_match(cpt_cite("network")$reference, "Wang, D., Yu, Y. and Rinaldo")
  expect_match(cpt_cite("network")$reference, "2021")
})

test_that("M66: an empty long panel keeps its key columns", {
  set.seed(1)
  d <- data.frame(id = rep(1:2, each = 50), t = rep(1:50, 2),
                  v = stats::rnorm(100))
  p <- tidy(quietly(cpt_panel(d, y = v, index = t, group = id)))
  expect_equal(nrow(p), 0L)
  expect_true("id" %in% names(p))
})

test_that("a slope method is not advised for a change in the mean", {
  skip_on_cran()
  r <- cpt_recommend(noise = "autocorrelated", n = 5000)
  expect_false(any(c("segmented", "cpop") %in% r$method))
  expect_true(all(c("np", "kernel", "ecp") %in% cpt_recommend()$method))
  expect_false("hdcov" %in% cpt_recommend(dimension = "multivariate")$method)
  expect_true("cpop" %in% cpt_recommend(change_in = "slope")$method)
})

test_that("inspect says which length it cannot take", {
  skip_if_not_installed("InspectChangepoint")
  expect_error(inspect_wrapper(matrix(0, 92682, 2)), "at most 92,681",
               class = "ggchangepoint_unsupported")
})

test_that("a penalty name the engine does not have is an argument error", {
  set.seed(1)
  x <- c(stats::rnorm(50), stats::rnorm(50, 5))
  expect_error(cpt_detect(x, "pelt", penalty = "typo"), "nearest of the",
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_wrapper(x, change_in = "mean", penalty = "mbic"), "MBIC",
               class = "ggchangepoint_bad_argument")
  # A benchmark stops at it instead of recording it as the engine's failure.
  expect_error(cpt_benchmark(list(a = list(series = x, truth = 50L)),
                             methods = "pelt", penalty = "typo"), "penalty",
               class = "ggchangepoint_bad_argument")
  for (p in c("BIC", "SIC", "Hannan-Quinn", "BIC0", "Hannan-Quinn0")) {
    expect_true(50 %in% quietly(cpt_detect(x, "pelt",
                                           penalty = p))$changepoints$cp)
  }
})

test_that("CROPS is many results, not a fit without changepoints", {
  set.seed(1)
  x <- c(stats::rnorm(50), stats::rnorm(50, 5))
  expect_error(cpt_detect(x, "pelt", penalty = "CROPS",
                          pen.value = c(4, 100)), "cpt_crops",
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_wrapper(x, change_in = "mean", penalty = "CROPS",
                           pen.value = c(4, 100)), "cpt_crops",
               class = "ggchangepoint_bad_argument")
  expect_gt(nrow(cpt_crops(x, pen_min = 1, pen_max = 100)$solutions), 1L)
})

test_that("one changepoint of the reversed series vouches for one", {
  skip_on_cran()
  # Reads two steps close together from one side and one from the other.
  withr::defer(cpt_unregister_method("one_sided"))
  cpt_register_method("one_sided", fn = function(x, ...) {
    up <- which(diff(x) > 3)
    if (x[1] < x[length(x)]) c(40L, up) else which(diff(x) < -3)
  }, change_in = "mean")
  x <- c(rep(0, 43), rep(5, 77)) + rep(c(0, .1), 60)
  st <- quietly(cpt_stability(x, "one_sided", B = 2, seed = 1))
  expect_equal(st$reversal$cp, c(40, 43))
  expect_equal(st$reversal$survives, c(FALSE, TRUE))
})

test_that("a penalty grid does not report its own low end", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(60), stats::rnorm(60, 3))
  n <- 0
  withCallingHandlers(
    cpt_label_error_curve(x, as_cpt_labels(60, n = 120), method = "pelt"),
    ggchangepoint_implausible_count = function(w) n <<- n + 1)
  expect_equal(n, 0)
})

test_that("the registry records what each engine did with missing values", {
  skip_if_no_sources()
  f <- file.path(pkg_source_root(), "data-raw", "na_handling.csv")
  skip_if_not(file.exists(f))
  seen <- utils::read.csv(f)
  reg <- cpt_methods()
  reg <- reg[reg$status == "available", ]
  # The two the probe cannot run: one needs JAGS, the other minutes per fit.
  expect_setequal(setdiff(reg$method, seen$method), c("fabisearch", "mcp"))
  both <- intersect(seen$method, reg$method)
  expect_equal(reg$na_handling[match(both, reg$method)],
               seen$na_handling[match(both, seen$method)])
})

# ---- a tool given a series, and the same tool given its fit ------------------

test_that("counts, outcomes and waiting times are resampled as observed", {
  set.seed(1)
  counts <- stats::rpois(120, rep(c(3, 12), each = 60))
  fit <- cpt_detect(counts, "pelt", family = "poisson")
  st <- cpt_stability(fit, B = 5, seed = 1)
  expect_equal(st$n_failed, 0L)
  expect_equal(st$frequency$freq[60], 1)
  expect_equal(cpt_stability(counts, "pelt", family = "poisson", B = 5,
                             seed = 1)$frequency, st$frequency)
  # The block length is still the residuals' own, not the level shift's.
  expect_equal(cpt_stability(fit, B = 1, seed = 1,
                             bootstrap = "block")$block_length, 6L)
  ci <- cpt_confint(fit, method = "bootstrap", B = 10, seed = 1)
  expect_equal(ci$n_replicates, 10L)
  expect_true(ci$ci_lower <= 60 && ci$ci_upper >= 60)
  sel <- quietly(cpt_select(fit, criterion = "stability", B = 5, k_max = 3,
                            seed = 1))
  expect_equal(sel$k, 1L)
  waits <- stats::rexp(120, rep(c(1, 5), each = 60))
  wait_fit <- cpt_detect(waits, "pelt", family = "exponential")
  expect_equal(cpt_stability(wait_fit, B = 5, seed = 1)$n_failed, 0L)

  skip_on_cran()
  skip_if_not(engine_usable("fastcpd"))
  outcomes <- stats::rbinom(200, 1, rep(c(.2, .8), each = 100))
  out_fit <- quietly(cpt_detect(outcomes, "fastcpd", family = "binomial"))
  expect_equal(quietly(cpt_stability(out_fit, B = 3, seed = 1))$n_failed, 0L)
})

test_that("a line through counts has no replicate that is a count", {
  skip_on_cran()
  skip_if_not(engine_usable("segmented"))
  set.seed(1)
  counts <- stats::rpois(120, exp(c(seq(0, 2.5, length.out = 60),
                                    seq(2.5, 0, length.out = 60))))
  fit <- quietly(cpt_detect(counts, "segmented", change_in = "slope",
                            family = "poisson"))
  for (made in list(quote(cpt_stability(fit, B = 2)),
                    quote(cpt_stability(counts, "segmented", B = 2,
                                        change_in = "slope",
                                        family = "poisson")),
                    quote(cpt_confint(fit, method = "bootstrap", B = 2)),
                    quote(cpt_select(fit, criterion = "stability", B = 2)))) {
    refused(eval(made), "capability_absent", "the sums are not counts")
  }
})

test_that("an outlier in counts is a count", {
  set.seed(1)
  counts <- stats::rpois(80, rep(c(3, 12), each = 40))
  fit <- cpt_detect(counts, "pelt", family = "poisson")
  inf <- cpt_influence(fit, type = "outlier", subset = c(5, 38:42))
  expect_false(anyNA(inf$influence$n_cp))
  value <- ggchangepoint:::outlier_value
  expect_equal(value(7.2, 3, "poisson"), 8)
  expect_equal(value(2.4, c(.2, .8), "binomial"), c(1, 0))
  expect_equal(value(7.2, 3, "exponential"), 7.2)
  expect_equal(value(7.2, 3, NULL), 7.2)
})

test_that("the noise model a series is given is the reference", {
  skip_on_cran()
  set.seed(1)
  counts <- stats::rpois(120, rep(c(3, 12), each = 60))
  steps <- c(stats::rnorm(40), stats::rnorm(40, 4), stats::rnorm(40, 1, 3))
  for (made in list(list(counts, family = "poisson"),
                    list(steps, change_in = "meanvar"))) {
    x <- made[[1]]
    given <- do.call(cpt_robustness, c(list(x, "pelt"), made[-1]))
    of_fit <- cpt_robustness(quietly(do.call(cpt_detect, c(list(x, "pelt"),
                                                           made[-1]))))
    expect_equal(given$changepoints, of_fit$changepoints)
    expect_equal(given$settings$n_cp, of_fit$settings$n_cp)
    expect_equal(paste0("the fit (", given$settings$setting[1], ")"),
                 of_fit$settings$setting[1])
    expect_equal(given$settings$setting[-1], of_fit$settings$setting[-1])
  }
  # The alternatives to a Poisson fit are Gaussian, not Poisson again.
  expect_match(cpt_robustness(counts, "pelt",
                              family = "poisson")$settings$setting[-1],
               "Gaussian")
  refused(cpt_robustness(steps, "wbs", family = "poisson"), "unsupported",
          "`wbs`")
})

test_that("the tools that take `na_action` act on it", {
  skip_on_cran()
  set.seed(1)
  x <- c(stats::rnorm(40), stats::rnorm(40, 4), stats::rnorm(40, 1))
  gappy <- replace(x, c(9, 70), NA)
  fit <- cpt_detect(gappy, "pelt", na_action = "omit")
  sel <- cpt_select(gappy, na_action = "omit", k_max = 9)
  expect_equal(sel$fit$changepoints$cp, c(40, 80))
  expect_equal(sel$criterion_table,
               cpt_select(fit, k_max = 9)$criterion_table)
  path <- cpt_crops(gappy, na_action = "omit")
  expect_equal(path$solutions, cpt_crops(fit)$solutions)
  expect_equal(path$data$value, gappy)
  for (tool in list(cpt_select, cpt_crops)) {
    refused(tool(gappy), "non_finite", "na_action")
    refused(tool(gappy, na_action = "engine"), "bad_argument",
            "It should be one of \"error\" or \"omit\".")
    refused(tool(x, na_action = "drop"), "bad_argument",
            "Unknown `na_action = \"drop\"`")
  }
})

test_that("a setting is swept or held, not both", {
  x <- rep(c(0, 5), each = 30) + rep(c(0, .1), 30)
  grid <- list(penalty = c(5, 40))
  refused(cpt_sensitivity(x, penalty = 10, over = grid), "bad_argument",
          "`penalty` is swept by `over`")
  fit <- quietly(cpt_detect(x, "pelt", penalty = 10))
  refused(cpt_sensitivity(fit, penalty = 20, over = grid), "bad_argument",
          "`penalty` is swept by `over`")
  # What the fit was made with gives way to the grid.
  expect_equal(quietly(cpt_sensitivity(fit, over = grid))$grid$n_cp, c(1, 1))
})

test_that("a method that puts a change late does not tie with one that hits", {
  skip_on_cran()
  rec <- cpt_recommend(family = "binomial")
  expect_equal(rec$method[1], "smuce")
  expect_true(is.na(rec$caveat[1]))
  late <- rec[rec$method %in% c("cpm", "fastcpd"), ]
  expect_match(late$caveat, "observations late")
  expect_true(all(late$score < rec$score[1]))
  said <- paste(utils::capture.output(
    print(cpt_recommend(family = "exponential"))), collapse = " ")
  expect_match(said, "no benchmark covers series with exponential noise")
  expect_match(said, "fits an exponential cost")
})

test_that("a method that misses most changes is not recommended for its quiet", {
  # `fastcpd` finds 1 change in 10 in autocorrelated noise and raises next to
  # no false alarm; with its bonus for speed it came fifth.
  rec <- cpt_recommend(noise = "autocorrelated", n = 5000)
  measured <- rec[!is.na(rec$hits), ]
  blind <- measured$hits < measured$of / 4
  expect_true(any(blind))
  expect_gt(min(which(blind)), 5)
  expect_true(all(measured$score[blind] < measured$score[1] - 2))
})
