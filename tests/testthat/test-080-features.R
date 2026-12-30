# 0.8.0: panels and regimes. The pooled panel search and its support tests,
# recurring regimes from a segmentation, state sequences from a hidden
# Markov model, and the two engines wired in this release (gfpop's
# graph-constrained search and changepointGA's genetic search). Where a
# feature makes a statistical promise, the test measures the promise (false
# positive rate, power, the level of a test) rather than asserting that the
# function returns.

panel_fixture <- function(seed = 2026, p = 30, n = 120) {
  set.seed(seed)
  X <- sapply(seq_len(p), function(i) {
    stats::rnorm(n) + 0.6 * (seq_len(n) > 60) +
      2 * (i <= 5) * (seq_len(n) > 90)
  })
  colnames(X) <- paste0("store", seq_len(p))
  X
}

# ---- the pooled search -----------------------------------------------------------

test_that("the pooled PELT finds the optimum of the unpruned recursion", {
  skip_on_cran()
  # Optimal partitioning without pruning, written out directly.
  op <- function(Z, beta, m) {
    n <- nrow(Z)
    cost <- function(s, t) {
      W <- Z[(s + 1):t, , drop = FALSE]
      sum(sweep(W, 2, colMeans(W))^2)
    }
    F <- rep(Inf, n + 1)
    F[1] <- -beta
    for (t in m:n) {
      cand <- c(0, if (t - m >= m) m:(t - m))
      F[t + 1] <- min(vapply(cand, function(s) {
        F[s + 1] + cost(s, t) + beta
      }, numeric(1)))
    }
    F[n + 1]
  }
  objective <- function(Z, cps, beta) {
    b <- c(0, cps, nrow(Z))
    sum(vapply(seq_len(length(b) - 1), function(k) {
      W <- Z[(b[k] + 1):b[k + 1], , drop = FALSE]
      sum(sweep(W, 2, colMeans(W))^2)
    }, numeric(1))) + beta * length(cps)
  }
  set.seed(11)
  for (r in 1:25) {
    n <- sample(15:40, 1)
    p <- sample(1:4, 1)
    m <- sample(1:4, 1)
    X <- matrix(stats::rnorm(n * p), n, p)
    X[(n %/% 2):n, ] <- X[(n %/% 2):n, ] + stats::rnorm(p, 0, 1.5)
    Z <- ggchangepoint:::panel_scores(X)
    beta <- stats::runif(1, 0.5, 12)
    cps <- ggchangepoint:::pooled_pelt(Z, beta, m)
    expect_true(all(diff(c(0, cps, n)) >= m))
    expect_equal(objective(Z, cps, beta), op(Z, beta, m), tolerance = 1e-8,
                 info = paste("case", r))
  }
})

test_that("normal scores have unit sample variance, and a constant series none", {
  set.seed(3)
  X <- cbind(a = stats::rexp(25), b = stats::rpois(25, 2), c = rep(4, 25))
  Z <- ggchangepoint:::panel_scores(X)
  expect_equal(colMeans(Z), c(a = 0, b = 0, c = 0))
  expect_equal(unname(apply(Z[, 1:2], 2, stats::var)), c(1, 1))
  expect_identical(attr(Z, "live"), c(TRUE, TRUE, FALSE))
  expect_true(all(Z[, "c"] == 0))
  # the penalty is close to the MBIC for one series
  expect_equal(ggchangepoint:::panel_penalty(1, 200), 3 * log(200),
               tolerance = 0.03)
})

test_that("cpt_panel() finds the shared change and who carries the second", {
  skip_on_cran()
  X <- panel_fixture()
  pan <- cpt_panel(X)
  expect_s3_class(pan, "ggcpt_panel")
  expect_equal(pan$common$cp, c(60L, 90L))
  expect_identical(pan$common$source, c("pooled", "pooled"))
  # the second common change is carried by stores 1 to 5 and nobody else
  expect_setequal(pan$common$support[[2]], paste0("store", 1:5))
  expect_gt(pan$common$n_support[1], 15L)
  expect_equal(pan$common$share, pan$common$n_support / 30)
  # every supported series has the common changepoint in its own row
  sup <- pan$support[pan$support$supported, ]
  st <- pan$series[pan$series$type == "common", ]
  expect_setequal(paste(st$series, st$cp), paste(sup$series, sup$cp))
  expect_identical(st$common_id, match(st$cp, pan$common$cp))
  expect_true(all(pan$support$p_adjusted >= pan$support$p_value - 1e-12))
  expect_true(all(pan$support$shift_sd[pan$support$cp == 90 &
                                         pan$support$supported] > 1))
  # fits are kept per series, and the partial fits hold the common ones
  expect_named(pan$fits, colnames(X))
  expect_true(all(c(60L, 90L) %in% pan$fits$store1$changepoints$cp))
  expect_null(pan$fits$store1$fit)
  # methods
  g <- glance(pan)
  expect_equal(nrow(g), 1L)
  expect_equal(g$n_common, 2L)
  expect_equal(g$n_supported, sum(pan$support$supported))
  expect_named(tidy(pan), c("series", "cp", "type", "common_id"))
  expect_output(print(pan), "pooling = \"partial\"")
  expect_output(print(pan), "5 of 30")
  for (type in c("raster", "support", "series")) {
    p <- ggplot2::autoplot(pan, type = type)
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }
  # pooling = "common" keeps only the shared segmentation
  pc <- cpt_panel(X, pooling = "common")
  expect_null(pc$fits)
  expect_true(all(pc$series$type == "common"))
  expect_identical(pc$common$cp, pan$common$cp)
})

test_that("pooling = \"none\" aligns what the series find on their own", {
  skip_on_cran()
  X <- panel_fixture()
  pn <- cpt_panel(X, pooling = "none")
  expect_null(pn$support)
  expect_true(all(pn$common$source == "aligned"))
  expect_true(all(is.na(pn$common$statistic)))
  # the shared shift of 0.6 sd is invisible to most series alone, and the
  # pooled search sees it in many more
  pan <- cpt_panel(X)
  expect_lt(pn$common$n_support[1], pan$common$n_support[1])
  # an aligned event lists distinct series and sits within the tolerance
  for (k in seq_len(nrow(pn$common))) {
    rows <- pn$series[pn$series$common_id %in% k, ]
    expect_equal(length(unique(rows$series)), pn$common$n_support[k])
    expect_true(all(abs(rows$cp - pn$common$cp[k]) <= 5 * nrow(rows)))
  }
  expect_error(ggplot2::autoplot(pn, type = "support"),
               class = "ggchangepoint_capability_absent")
  expect_no_error(ggplot2::ggplot_build(ggplot2::autoplot(pn)))
  # series of different lengths are fine without pooling, and refused with
  set.seed(4)
  ragged <- list(a = c(stats::rnorm(50), stats::rnorm(50, 3)),
                 b = c(stats::rnorm(40), stats::rnorm(40, 3)))
  expect_true(is.na(cpt_panel(ragged, pooling = "none")$n))
  expect_error(cpt_panel(ragged), class = "ggchangepoint_bad_argument")
})

test_that("a long frame, its keys and a shared date index all carry through", {
  skip_on_cran()
  X <- panel_fixture(p = 6)
  dates <- seq(as.Date("2024-01-01"), by = "week", length.out = 120)
  long <- data.frame(store = rep(colnames(X), each = 120),
                     region = rep(c("north", "south"), each = 360),
                     week = rep(dates, 6), sales = as.vector(X))
  long <- long[sample(nrow(long)), ]
  pl <- cpt_panel(long, y = sales, index = week, group = c(region, store))
  pw <- cpt_panel(X, index = dates)
  expect_equal(pl$common$cp, pw$common$cp)
  expect_s3_class(pl$common$cp_index, "Date")
  expect_identical(pl$common$cp_index, dates[pl$common$cp])
  expect_true(all(c("region", "store", "series") %in% names(pl$keys)))
  td <- tidy(pl)
  expect_true(all(c("region", "store") %in% names(td)))
  expect_s3_class(td$cp_index, "Date")
  expect_s3_class(pl$data$index, "Date")
  expect_no_error(ggplot2::ggplot_build(ggplot2::autoplot(pl)))
})

test_that("cpt_panel() refuses what it cannot pool, by name", {
  X <- panel_fixture(p = 4)
  bad <- X
  bad[5, 2] <- NA
  expect_error(cpt_panel(bad), class = "ggchangepoint_non_finite")
  expect_error(cpt_panel(bad), "store2")
  expect_error(cpt_panel(X, change_in = "var"),
               class = "ggchangepoint_unsupported")
  expect_error(cpt_panel(X, fixed = 30), class = "ggchangepoint_bad_argument")
  expect_error(cpt_panel(X, pooling = "commn"),
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_panel(X, alpha = 2), class = "ggchangepoint_bad_argument")
  expect_error(cpt_panel(X, index = 1:3), class = "ggchangepoint_bad_argument")
  expect_error(cpt_panel(X, y = 1), class = "ggchangepoint_bad_argument")
  # a constant member takes no part and supports nothing
  X[, 3] <- 7
  pan <- cpt_panel(X, pooling = "common")
  expect_true(all(!pan$support$supported[pan$support$series == "store3"]))
  expect_true(all(is.na(pan$support$p_value[pan$support$series == "store3"])))
})

test_that("the pooled search keeps its false positive rate on noise panels", {
  skip_on_cran()
  # 150 panels of 40 pure-noise series of length 60; the calibration table
  # holds the full grid. Normal scores make this hold for any noise
  # distribution, so half the panels are Poisson counts.
  hits <- vapply(1:150, function(r) {
    set.seed(500 + r)
    X <- if (r %% 2) {
      matrix(stats::rnorm(60 * 40), 60, 40)
    } else {
      matrix(stats::rpois(60 * 40, 2), 60, 40)
    }
    nrow(cpt_panel(X, pooling = "common")$common) > 0
  }, logical(1))
  expect_lt(mean(hits), 0.08)
})

test_that("pooling finds a shift no single series can show", {
  skip_on_cran()
  res <- vapply(1:40, function(r) {
    set.seed(900 + r)
    X <- matrix(stats::rnorm(200 * 20), 200, 20)
    X[101:200, ] <- X[101:200, ] + 0.4
    pan <- cpt_panel(X, pooling = "none")
    pc <- cpt_panel(X, pooling = "common")
    c(pooled = any(abs(pc$common$cp - 100) <= 5),
      alone = mean(vapply(pan$fits, function(f) {
        any(abs(f$changepoints$cp - 100) <= 5)
      }, logical(1))))
  }, numeric(2))
  expect_gt(mean(res["pooled", ]), 0.85)
  expect_lt(mean(res["alone", ]), 0.2)
})

test_that("a series is tested at a location it did not help choose", {
  skip_on_cran()
  # Three series, one shifted: the two unchanged ones are the test's null,
  # and the shifted one must still be found although the other two, which
  # locate its split, carry no signal.
  out <- lapply(1:300, function(r) {
    set.seed(3000 + r)
    X <- matrix(stats::rnorm(200 * 3), 200, 3,
                dimnames = list(NULL, c("moved", "still1", "still2")))
    X[101:200, 1] <- X[101:200, 1] + 1
    s <- cpt_panel(X, pooling = "common", control = "none")$support
    list(null = s$p_value[s$series != "moved"] <= 0.05,
         hit = s$p_value[s$series == "moved" & abs(s$cp - 100) <= 10] <= 0.05)
  })
  null <- unlist(lapply(out, `[[`, "null"))
  hit <- unlist(lapply(out, `[[`, "hit"))
  expect_lt(abs(mean(null) - 0.05), 0.025)
  expect_gt(mean(hit), 0.95)
})

# ---- regimes -----------------------------------------------------------------

test_that("cpt_regimes() finds the level the series keeps returning to", {
  skip_on_cran()
  set.seed(2026)
  x <- c(stats::rnorm(80), stats::rnorm(60, 3), stats::rnorm(80),
         stats::rnorm(60, 3), stats::rnorm(80))
  fit <- cpt_detect(x, method = "pelt")
  reg <- cpt_regimes(fit)
  expect_s3_class(reg, "ggcpt_regimes")
  expect_equal(reg$k, 2L)
  expect_identical(reg$segments$regime, c("1", "2", "1", "2", "1"))
  expect_true(all(reg$segments$regime_change))
  expect_equal(unname(reg$transitions), matrix(c(0L, 2L, 2L, 0L), 2))
  expect_equal(sum(reg$regimes$n_obs), length(x))
  expect_equal(reg$criterion$k[reg$criterion$selected], 2L)
  expect_true(reg$regimes$mean[2] > 2.5 && abs(reg$regimes$mean[1]) < 0.5)
  # k = 1 is the series' own mean, and asking for k fixes it
  one <- cpt_regimes(fit, k = 1)
  expect_equal(one$k, 1L)
  expect_equal(one$regimes$mean, mean(x))
  expect_error(cpt_regimes(fit, k = 9), class = "ggchangepoint_bad_argument")
  # methods
  a <- augment(reg)
  expect_equal(nrow(a), length(x))
  expect_identical(a$.regime[c(1, 100, 200)], c("1", "2", "1"))
  expect_named(tidy(reg), c("seg_id", "start", "end", "n", "regime",
                            "regime_change", "mean", "sd"))
  g <- glance(reg)
  expect_equal(g$k, 2L)
  expect_equal(g$n_recurring, 2L)
  expect_output(print(reg), "2 regimes over 5 segments")
  for (type in c("series", "criterion")) {
    expect_no_error(ggplot2::ggplot_build(ggplot2::autoplot(reg, type = type)))
  }
})

test_that("the exact grouping beats or ties the greedy one, and both run", {
  set.seed(5)
  st <- lapply(1:7, function(j) {
    v <- stats::rnorm(30, mean = sample(c(0, 1.2, 2.5), 1))
    list(n = 30, mean = mean(v), ss = sum((v - mean(v))^2))
  })
  dp <- ggchangepoint:::regime_groupings(st, "mean", 7)
  # the greedy branch, reached through a 2-D parameter with a zero column
  st2 <- lapply(st, function(s) list(n = s$n, mean = c(s$mean, 0),
                                     ss = c(s$ss, 0)))
  gr <- ggchangepoint:::regime_groupings(st2, "mean", 7)
  # A change in the mean is scored by N log(RSS / N) over all n * d values;
  # the residual sums of squares are what the two routes share.
  rss <- function(g, d) 210 * d * exp(g$cost / (210 * d))
  for (k in 1:7) expect_lte(rss(dp[[k]], 1), rss(gr[[k]], 2) + 1e-8)
  expect_equal(rss(dp[[1]], 1), rss(gr[[1]], 2))
  expect_equal(rss(dp[[7]], 1), rss(gr[[7]], 2))
})

test_that("cpt_regimes() groups by variance, by both, and across coordinates", {
  skip_on_cran()
  set.seed(9)
  y <- c(stats::rnorm(150), stats::rnorm(150, sd = 3), stats::rnorm(150),
         stats::rnorm(150, sd = 3))
  fv <- as_ggcpt(c(150, 300, 450), y, change_in = "var")
  rv <- cpt_regimes(fv)
  expect_equal(rv$k, 2L)
  expect_identical(rv$segments$regime, c("1", "2", "1", "2"))
  expect_equal(cpt_regimes(fv, on = "meanvar")$k, 2L)
  X <- cbind(a = c(stats::rnorm(100), stats::rnorm(100, 3), stats::rnorm(100)),
             b = c(stats::rnorm(100), stats::rnorm(100, -3), stats::rnorm(100)))
  rm <- cpt_regimes(as_ggcpt(c(100, 200), X))
  expect_identical(rm$segments$regime, c("1", "2", "1"))
  expect_false("mean" %in% names(rm$regimes))
  expect_no_error(ggplot2::ggplot_build(ggplot2::autoplot(rm)))
  # a change type with no regime parameter is refused unless `on` says what
  sl <- as_ggcpt(100, seq_len(200) / 10 + stats::rnorm(200), change_in = "slope")
  expect_error(cpt_regimes(sl), class = "ggchangepoint_unsupported")
  expect_s3_class(cpt_regimes(sl, on = "mean"), "ggcpt_regimes")
  expect_error(cpt_regimes(1:10), class = "ggchangepoint_bad_argument")
})

test_that("two-regime alternation is recovered at the rate documented", {
  skip_on_cran()
  ks <- vapply(1:60, function(r) {
    set.seed(600 + r)
    x <- stats::rnorm(500) + 1.5 * rep(c(0, 1, 0, 1, 0), each = 100)
    cpt_regimes(cpt_detect(x, method = "pelt"))$k
  }, integer(1))
  expect_gt(mean(ks == 2L), 0.85)
})

test_that("cpt_from_states() puts changepoints at the transitions", {
  set.seed(2026)
  states <- rep(c("calm", "storm", "calm", "storm"), times = c(60, 40, 50, 50))
  x <- stats::rnorm(200, mean = ifelse(states == "storm", 3, 0))
  fit <- cpt_from_states(states, x)
  expect_s3_class(fit, "ggcpt")
  expect_equal(fit$changepoints$cp, c(60L, 100L, 150L))
  expect_identical(fit$segments$regime, c("calm", "storm", "calm", "storm"))
  expect_identical(fit$method, "hmm")
  reg <- cpt_regimes(fit)
  expect_identical(reg$source, "model")
  expect_null(reg$criterion)
  expect_equal(reg$k, 2L)
  expect_error(ggplot2::autoplot(reg, type = "criterion"),
               class = "ggchangepoint_capability_absent")
  # it is a result like any other
  expect_equal(cpt_metrics(fit, c(60, 100, 150))$f1, 1)
  # a single state is a series with no changepoint
  expect_equal(nrow(cpt_from_states(rep(1, 50), stats::rnorm(50))$changepoints),
               0L)
  expect_error(cpt_from_states(states[-1], x), class = "ggchangepoint_bad_argument")
  expect_error(cpt_from_states(replace(states, 5, NA), x),
               class = "ggchangepoint_non_finite")
  expect_error(cpt_from_states(states), class = "ggchangepoint_bad_argument")
  expect_error(cpt_from_states(list(1, 2), x[1:2]),
               class = "ggchangepoint_bad_type")
})

test_that("cpt_from_states() reads a depmixS4 model's path and posterior", {
  skip_on_cran()
  skip_if_not_installed("depmixS4")
  set.seed(3)
  st <- rep(c(1, 2, 1, 2, 1), times = c(60, 40, 50, 30, 70))
  y <- stats::rnorm(length(st), mean = c(0, 3)[st])
  mod <- depmixS4::depmix(y ~ 1, data = data.frame(y = y), nstates = 2,
                          family = stats::gaussian())
  # depmixS4 reports convergence with cat(), whatever `verbose` says
  utils::capture.output(hmm <- depmixS4::fit(mod, verbose = FALSE))
  fit <- cpt_from_states(hmm)
  path <- depmixS4::posterior(hmm, type = "viterbi")$state
  expect_equal(fit$changepoints$cp, which(diff(path) != 0))
  expect_equal(fit$data$value, y)
  expect_true(all(fit$segments$regime_prob > 0.5 &
                    fit$segments$regime_prob <= 1))
  expect_s4_class(fit$fit, "depmix.fitted")
  expect_equal(cpt_regimes(fit)$k, 2L)
})

# ---- gfpop and ga ------------------------------------------------------------

test_that("gfpop's graphs constrain the answer, and the biweight ignores outliers", {
  skip_on_cran()
  skip_if_not_installed("gfpop")
  set.seed(2026)
  x <- c(stats::rnorm(100), stats::rnorm(100, 3), stats::rnorm(100, 1))
  x[c(50, 250)] <- c(12, -10)
  plain <- cpt_detect(x, method = "gfpop")
  robust <- cpt_detect(x, method = "gfpop", robust_k = 3)
  expect_true(all(c(49L, 50L) %in% plain$changepoints$cp))
  expect_false(any(c(49L, 50L, 249L, 250L) %in% robust$changepoints$cp))
  expect_equal(robust$changepoints$cp, c(100L, 200L))
  # the standardisation makes the answer the same in any units
  expect_identical(cpt_detect(x * 1000, method = "gfpop",
                              robust_k = 3)$changepoints$cp,
                   robust$changepoints$cp)
  # the fitted signal is the engine's constrained level
  expect_equal(length(robust$data$fitted), length(x))
  # isotonic: every fitted change is upward
  iso <- cpt_detect(x, method = "gfpop", graph = "isotonic", robust_k = 3)
  expect_true(all(diff(unique(iso$data$fitted)) > 0))
  # updown: fitted changes alternate in sign
  ud <- gfpop_wrapper(c(stats::rnorm(60), stats::rnorm(60, 3),
                        stats::rnorm(60), stats::rnorm(60, 3)),
                      graph = "updown")
  steps <- sign(diff(unique(ud$data$fitted)))
  expect_true(all(steps[-1] != steps[-length(steps)]))
  # relevant: no fitted change smaller than the gap
  rel <- gfpop_wrapper(x, graph = "relevant", gap = 1.5, robust_k = 3)
  expect_true(all(abs(diff(unique(rel$data$fitted))) >= 1.5 - 1e-8))
  expect_error(gfpop_wrapper(x, graph = "relevant"),
               class = "ggchangepoint_bad_argument")
  expect_error(gfpop_wrapper(x, gap = 1), class = "ggchangepoint_bad_argument")
  expect_error(gfpop_wrapper(x, type = "variance"),
               class = "ggchangepoint_bad_argument")
  expect_error(cpt_detect(x, method = "gfpop", graph = "upwards"),
               class = "ggchangepoint_bad_argument")
  # the dispatcher and the wrapper agree on the default penalty
  expect_equal(gfpop_wrapper(x)$changepoints$cp, plain$changepoints$cp)
})

test_that("ga segments under AR(1) errors, reproducibly and without side effects", {
  skip_on_cran()
  skip_if_not_installed("changepointGA")
  set.seed(2026)
  e <- as.numeric(stats::arima.sim(list(ar = 0.5), n = 200))
  x <- e + c(rep(0, 100), rep(2, 100))
  set.seed(42)
  before <- stats::runif(1)
  set.seed(42)
  fit <- cpt_detect(x, method = "ga", seed = 1)
  expect_identical(stats::runif(1), before)
  expect_s3_class(fit, "ggcpt")
  expect_lte(min(abs(fit$changepoints$cp - 100)), 3)
  expect_identical(cpt_detect(x, method = "ga", seed = 1)$changepoints,
                   fit$changepoints)
  expect_true(is.finite(fit$fitness))
  arma <- cpt_detect(x, method = "ga", errors = "arma", seed = 1)
  expect_true(arma$ar_order %in% 0:2 && arma$ma_order %in% 0:2)
  # the engine's arguments the wrapper owns are refused by name
  expect_error(ga_wrapper(x, seed = 1, minDist = 5),
               class = "ggchangepoint_bad_argument")
  expect_error(ga_wrapper(x, seed = 1, option = "both"), "errors")
  # min_segment reaches the engine's minimum distance
  wide <- cpt_detect(x, method = "ga", seed = 1, min_segment = 30)
  expect_true(all(diff(c(0, wide$changepoints$cp, 200)) >= 30))
})

test_that("ga's false alarms under AR(1) noise stay rare", {
  skip_on_cran()
  skip_if_not_installed("changepointGA")
  k <- vapply(1:12, function(r) {
    set.seed(700 + r)
    x <- as.numeric(stats::arima.sim(list(ar = 0.5), n = 200))
    nrow(cpt_detect(x, method = "ga", seed = r)$changepoints)
  }, integer(1))
  expect_lte(sum(k > 0), 2)
})
