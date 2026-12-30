# The calibration suite (roadmap §95): what the package promises, against
# what it delivers. Each cell is one guarantee the documentation states, a
# simulation that checks it, and the realised value with its Monte Carlo
# standard error. The e-detector's run-length bound was wrong by a factor
# of two in 0.4.0 while every call succeeded, and it was found only because
# someone measured it; this is that measurement, for every guarantee that
# has one, regenerated each release.
#
# Run from the package root with a pinned R:
#   module load R/4.4.1
#   MEASURE_CORES=16 Rscript data-raw/calibration.R
# then `Rscript data-raw/build_measured_data.R`, which turns
# data-raw/measurements/calibration.csv into the cpt_calibration data set.
# CALIBRATION_REPS (default 2000) sets the replicates per cell; cells whose
# replicates are long computations use fewer. CALIBRATION_ONLY, a pattern,
# runs only the cells whose guarantee matches it and leaves the other rows of
# the CSV alone (every cell has its own seeds, so the rows are the same as in
# a full run).
suppressMessages(library(parallel))
cores <- as.integer(Sys.getenv("MEASURE_CORES", "1"))
reps <- as.integer(Sys.getenv("CALIBRATION_REPS", "2000"))
root <- normalizePath(".")
out_dir <- file.path(root, "data-raw", "measurements")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
options(rgl.useNULL = TRUE, warn = -1)
suppressMessages(pkgload::load_all(root, quiet = TRUE))
quiet <- function(expr) suppressWarnings(suppressMessages(expr))

# ---- location intervals ------------------------------------------------------
# One mean change of 1.5 noise standard deviations after observation 100 of
# 200. Coverage is conditional on detection: a replicate counts when some
# changepoint lands within 20 of the truth, and the interval of the nearest
# one is scored. `interval(x)` returns the changepoints with ci_lower and
# ci_upper.
coverage_cell <- function(interval, noise = stats::rnorm, shift = 1.5) {
  function(r) {
    x <- noise(200) + rep(c(0, shift), each = 100)
    ci <- tryCatch(quiet(interval(x, r)), error = function(e) NULL)
    if (is.null(ci) || !nrow(ci)) return(NA)
    j <- which.min(abs(ci$cp - 100))
    if (abs(ci$cp[j] - 100) > 20 || is.na(ci$ci_lower[j])) return(NA)
    ci$ci_lower[j] <= 100 && 100 <= ci$ci_upper[j]
  }
}

# ---- tests under their null hypothesis -----------------------------------------
# The share of replicates rejecting at 5% on data with no change.
size_cell <- function(p_value) {
  function(r) {
    p <- tryCatch(quiet(p_value(r)), error = function(e) NA_real_)
    if (!is.finite(p)) return(NA)
    p < 0.05
  }
}

# ---- monitors on in-control streams --------------------------------------------
# The run length to the first alarm, censored at the stream's length (eight
# times the nominal value for cpm, twenty for the e-detector, so the
# censoring barely moves the mean).
run_length_cell <- function(make, stream) {
  function(r) {
    mon <- quiet(make())
    mon <- quiet(cpt_update(mon, stats::rnorm(stream)))
    a <- alarms(mon)$time
    if (length(a)) a[1] else stream
  }
}

cells <- list(
  list(guarantee = "cpt_confint() location interval",
       call = "cpt_detect(x, method = \"strucchange\")",
       setting = "native 95% interval, one change of 1.5 sd, n = 200",
       nominal = 0.95, kind = "coverage",
       fun = coverage_cell(function(x, r) {
         cpt_detect(x, method = "strucchange")$changepoints
       })),
  list(guarantee = "cpt_confint() location interval",
       call = "cpt_detect(x, method = \"smuce\", alpha = 0.05)",
       setting = "stepR jump interval at 1 - alpha, one change of 1.5 sd, n = 200",
       nominal = 0.95, kind = "coverage",
       fun = coverage_cell(function(x, r) {
         cpt_detect(x, method = "smuce", alpha = 0.05)$changepoints
       })),
  list(guarantee = "cpt_confint() location interval",
       call = "cpt_confint(cpt_detect(x), method = \"bootstrap\")",
       setting = "residual bootstrap, B = 199, one change of 1.5 sd, n = 200",
       nominal = 0.95, kind = "coverage", reps = ceiling(reps / 2),
       fun = coverage_cell(function(x, r) {
         cpt_confint(cpt_detect(x, method = "pelt"), method = "bootstrap",
                     B = 199, seed = r)
       })),
  list(guarantee = "cpt_test_at() size",
       call = "cpt_test_at(x, when = 51)",
       setting = "Welch t, Gaussian noise, n = 100",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_at(stats::rnorm(100), when = 51)$p_value
       })),
  list(guarantee = "cpt_test_at() size",
       call = "cpt_test_at(x, when = 51, family = \"poisson\")",
       setting = "exact test of two rates, Poisson(4) counts, n = 100",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_at(stats::rpois(100, 4), when = 51,
                     family = "poisson")$p_value
       })),
  list(guarantee = "cpt_test_at() size",
       call = "cpt_test_at(x, when = 51, family = \"binomial\")",
       setting = "Fisher's exact test, Bernoulli(0.3), n = 100",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_at(stats::rbinom(100, 1, 0.3), when = 51,
                     family = "binomial")$p_value
       })),
  list(guarantee = "cpt_test_at() size",
       call = "cpt_test_at(x, when = 51, family = \"exponential\")",
       setting = "exact F test of two rates, exponential waits, n = 100",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_at(stats::rexp(100), when = 51,
                     family = "exponential")$p_value
       })),
  list(guarantee = "cpt_test_at() size",
       call = "cpt_test_at(x, when = 51, family = \"l1\")",
       setting = "Wilcoxon rank-sum, t(3) noise, n = 100",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_at(stats::rt(100, 3), when = 51, family = "l1")$p_value
       })),
  list(guarantee = "cpt_test_at() size",
       call = "cpt_test_at(x, when = 51, window = 5)",
       setting = "largest statistic over +/-5, permutation, B = 199, n = 100",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_at(stats::rnorm(100), when = 51, window = 5, B = 199,
                     seed = r)$p_value
       })),
  list(guarantee = "cpt_test_null() size",
       call = "cpt_test_null(x)",
       setting = paste("CUSUM on the long-run standard deviation, Gaussian",
                       "noise, n = 200"),
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) cpt_test_null(stats::rnorm(200))$p_value)),
  list(guarantee = "cpt_test_null() size",
       call = "cpt_test_null(x, method = \"pettitt\")",
       setting = "Pettitt's approximation, Gaussian noise, n = 200",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_null(stats::rnorm(200), method = "pettitt")$p_value
       })),
  list(guarantee = "cpt_test_null() size",
       call = "cpt_test_null(x, method = \"supF\")",
       setting = "sup-F, 15% trimming, Gaussian noise, n = 200",
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         cpt_test_null(stats::rnorm(200), method = "supF")$p_value
       })),
  list(guarantee = "cpt_test() at a location the data chose",
       call = "cpt_test(cpt_detect(x, method = \"amoc\", penalty = \"None\"))",
       setting = paste("Welch t at the one changepoint amoc always returns,",
                       "Gaussian noise, n = 200 (selection_adjusted = FALSE)"),
       nominal = 0.05, kind = "size",
       fun = size_cell(function(r) {
         f <- cpt_detect(stats::rnorm(200), method = "amoc", penalty = "None")
         if (!nrow(f$changepoints)) return(NA_real_)
         cpt_test(f)$p_value[1]
       })),
  list(guarantee = "cpt_monitor() average run length",
       call = "cpt_monitor(\"cpm\", arl0 = 500)",
       setting = "Mann-Whitney statistic, in-control N(0, 1), stream of 4,000",
       nominal = 500, kind = "run_length", reps = ceiling(reps / 5),
       fun = run_length_cell(function() cpt_monitor("cpm", arl0 = 500),
                             4000)),
  list(guarantee = "cpt_monitor() average run length (lower bound)",
       call = "cpt_monitor(\"edetector\", baseline = b, alpha = 0.01)",
       setting = paste("in-control N(0, 1) after a baseline of 100, stream",
                       "of 2,000; the guarantee is at least 1 / alpha"),
       nominal = 100, kind = "run_length", reps = ceiling(reps / 5),
       fun = run_length_cell(function() {
         cpt_monitor("edetector", baseline = stats::rnorm(100), alpha = 0.01)
       }, 2000)),

  # ---- 0.7.0 --------------------------------------------------------------
  # Appended, so every earlier cell keeps its seeds and its value.
  list(guarantee = "cpt_confint() location set",
       call = "cpt_confint(cpt_detect(x), method = \"conformal\")",
       setting = "CONCH, B = 199, one change of 1.5 sd, n = 200",
       nominal = 0.95, kind = "coverage", reps = ceiling(reps / 2),
       fun = coverage_cell(function(x, r) {
         cpt_confint(cpt_detect(x, method = "pelt"), method = "conformal",
                     B = 199, seed = r)
       })),
  list(guarantee = "cpt_attribute() family-wise error",
       call = "cpt_attribute(fit, alpha = 0.05)",
       setting = paste("ARM, Westfall-Young, B = 199; 8 t(3) coordinates, 2",
                       "shifted by 1, location from an aggregate CUSUM,",
                       "n = 120"),
       nominal = 0.05, kind = "size", reps = ceiling(reps / 2),
       fun = function(r) {
         n <- 120
         X <- matrix(stats::rt(n * 8, df = 3), n, 8)
         X[61:n, 1:2] <- X[61:n, 1:2] + 1
         cs <- apply(scale(X), 2, cumsum)
         t <- 10:110
         at <- t[which.max(rowSums(cs[t, ]^2) / (t * (n - t) / n))]
         a <- quiet(cpt_attribute(as_ggcpt(at, X), alpha = 0.05, B = 199))
         any(a$changed[-(1:2)])
       }),
  list(guarantee = "cpt_monitor() average run length",
       call = "cpt_monitor(\"cusum\", arl0 = 500)",
       setting = paste("k = 0.5, limit from the Markov chain, in-control",
                       "N(0, 1) after a baseline of 2,000, stream of 4,000"),
       nominal = 500, kind = "run_length", reps = ceiling(reps / 5),
       fun = run_length_cell(function() {
         cpt_monitor("cusum", baseline = stats::rnorm(2000), arl0 = 500)
       }, 4000)),
  list(guarantee = "cpt_monitor() average run length",
       call = "cpt_monitor(\"ewma\", arl0 = 500)",
       setting = paste("lambda = 0.2, limit from the Markov chain,",
                       "in-control N(0, 1) after a baseline of 2,000, stream",
                       "of 4,000"),
       nominal = 500, kind = "run_length", reps = ceiling(reps / 5),
       fun = run_length_cell(function() {
         cpt_monitor("ewma", baseline = stats::rnorm(2000), arl0 = 500)
       }, 4000)),
  list(guarantee = "cpt_screen() false discovery rate",
       call = "cpt_screen(panel)",
       setting = paste("Pettitt p-values, Benjamini-Hochberg; 100 series of",
                       "120, ten with a shift of 1 sd"),
       nominal = 0.05, kind = "false_discovery_rate", reps = ceiling(reps / 5),
       fun = function(r) {
         pn <- lapply(1:100, function(i) {
           if (i <= 10) c(stats::rnorm(60), stats::rnorm(60, 1)) else
             stats::rnorm(120)
         })
         names(pn) <- paste0("s", 1:100)
         s <- quiet(cpt_screen(pn))
         fl <- as.integer(sub("s", "", s$series[s$flagged]))
         if (!length(fl)) 0 else mean(fl > 10)
       }),
  list(guarantee = "cpt_abruptness() size",
       call = "cpt_abruptness(cpt_detect(x))",
       setting = paste("step rejected for a ramp, level 0.95; one abrupt",
                       "change of 2 sd, n = 300"),
       nominal = 0.05, kind = "size",
       fun = function(r) {
         f <- cpt_detect(c(stats::rnorm(150), stats::rnorm(150, 2)),
                         method = "pelt")
         if (!nrow(f$changepoints)) return(NA)
         a <- cpt_abruptness(f)
         j <- which.min(abs(a$cp - 150))
         if (abs(a$cp[j] - 150) > 20) return(NA)
         a$verdict[j] == "gradual"
       }),

  # ---- 0.8.0 --------------------------------------------------------------
  list(guarantee = "cpt_panel() support test size",
       call = "cpt_panel(X, pooling = \"common\", control = \"none\")",
       setting = paste("Wilcoxon at a location the other series chose; three",
                       "series of 200, one shifted by 1 sd; an unchanged",
                       "series at the common changepoint"),
       nominal = 0.05, kind = "size",
       fun = function(r) {
         X <- matrix(stats::rnorm(600), 200, 3,
                     dimnames = list(NULL, c("moved", "still1", "still2")))
         X[101:200, 1] <- X[101:200, 1] + 1
         s <- quiet(cpt_panel(X, pooling = "common", control = "none"))$support
         s <- s[s$series == "still1", , drop = FALSE]
         if (!nrow(s)) return(NA)
         s$p_value[which.min(abs(s$cp - 100))] <= 0.05
       }),
  list(guarantee = "cpt_panel() support false discovery rate",
       call = "cpt_panel(X, pooling = \"common\")",
       setting = paste("Benjamini-Hochberg across the series; 40 series of",
                       "200, 20 shifted by 0.5 sd"),
       nominal = 0.05, kind = "false_discovery_rate", reps = ceiling(reps / 5),
       fun = function(r) {
         X <- matrix(stats::rnorm(200 * 40), 200, 40,
                     dimnames = list(NULL, paste0("s", 1:40)))
         X[101:200, 1:20] <- X[101:200, 1:20] + 0.5
         s <- quiet(cpt_panel(X, pooling = "common"))$support
         s <- s[abs(s$cp - 100) <= 10, , drop = FALSE]
         if (!nrow(s)) return(NA)
         fl <- as.integer(sub("s", "", s$series[s$supported]))
         if (!length(fl)) 0 else mean(fl > 20)
       })
)

# ---- 0.9.0 --------------------------------------------------------------------
# A penalty calibrated on a series without a change, and the same series
# detected with it: the share in which a changepoint is reported.
noise_of <- function(ar = NULL, df = NULL) {
  shock <- if (is.null(df)) stats::rnorm else function(k) stats::rt(k, df)
  if (is.null(ar)) return(shock)
  function(k) as.numeric(stats::arima.sim(list(ar = ar), k, rand.gen =
                                            function(m, ...) shock(m)))
}
calibrated_cell <- function(noise, n, text) {
  list(guarantee = "cpt_calibrate() false-alarm rate",
       call = "cpt_detect(x, penalty = cpt_calibrate(x))",
       setting = paste0("pelt, target 0.05, B = 199, ", text, ", n = ",
                        format(n, big.mark = ",")),
       nominal = 0.05, kind = "size", reps = ceiling(reps / 5), chunk = 5L,
       fun = function(r) {
         x <- noise(n)
         p <- quiet(cpt_calibrate(x, seed = r))
         nrow(quiet(cpt_detect(x, penalty = p))$changepoints) > 0
       })
}
cells <- c(cells, unlist(lapply(c(200, 1000), function(n) list(
  calibrated_cell(noise_of(), n, "independent N(0, 1)"),
  calibrated_cell(noise_of(df = 3), n, "independent t(3)"),
  calibrated_cell(noise_of(ar = 0.4), n, "AR(1) noise at 0.4"),
  calibrated_cell(noise_of(ar = 0.7), n, "AR(1) noise at 0.7")
)), recursive = FALSE))

# A lower bound on the number of changes: how often it is above the truth.
count_cell <- function(draw, truth, text) {
  list(guarantee = "cpt_count_bound() exceeds the truth",
       call = "cpt_count_bound(x)",
       setting = paste0("95% bound, ", text, ", n = 200"),
       nominal = 0.05, kind = "size",
       fun = function(r) quiet(cpt_count_bound(draw(), seed = r))$bound > truth)
}
cells <- c(cells, list(
  count_cell(function() stats::rnorm(200), 0, "no change, N(0, 1)"),
  count_cell(function() stats::rt(200, 2), 0, "no change, t(2)"),
  count_cell(function() stats::rcauchy(200), 0, "no change, Cauchy"),
  count_cell(function() stats::rpois(200, 2), 0,
             "no change, Poisson(2) with ties"),
  count_cell(function() stats::rnorm(200) + rep(c(0, 2, 0, 2), each = 50), 3,
             "three changes of 2 sd, N(0, 1)")
))

# The chance that a stream in control has raised an alarm early. An average
# run length says nothing about it: a chart can average 500 because it is
# often silent for thousands and often wrong at once. The most a chart that
# deserves its average may do is n / b by observation n (Ramdas 2026).
early_cell <- function(make, by, call, text) {
  list(guarantee = "cpt_monitor() false alarm by observation n",
       call = call,
       setting = paste0(text, ", in-control N(0, 1), n = ", by),
       nominal = by / 500, kind = "early_alarm",
       fun = function(r) {
         mon <- quiet(cpt_update(quiet(make()), stats::rnorm(by)))
         nrow(alarms(mon)) > 0
       })
}
self_starting <- list(
  list(method = "cusum", args = list(arl0 = 500), text = "arl0 = 500"),
  list(method = "ewma", args = list(arl0 = 500), text = "arl0 = 500"),
  list(method = "focus", args = list(arl0 = 500), text = "arl0 = 500"),
  list(method = "edetector", args = list(alpha = 1 / 500),
       text = "alpha = 1 / 500"))
cells <- c(cells, unlist(lapply(self_starting, function(m) {
  lapply(c(50, 200, 250), function(by) {
    early_cell(function() {
      do.call(cpt_monitor, c(list(m$method, self_start = TRUE), m$args))
    }, by, sprintf("cpt_monitor(\"%s\", %s, self_start = TRUE)", m$method,
                   m$text), "no baseline")
  })
}), recursive = FALSE), lapply(c(20, 100), function(size) {
  early_cell(function() {
    cpt_monitor("cusum", baseline = stats::rnorm(size), arl0 = 500)
  }, 50, "cpt_monitor(\"cusum\", baseline = b, arl0 = 500)",
  paste("a baseline of", size))
}))

# When did the change behind an alarm start? Coverage of the set, over the
# streams whose first alarm came after the change.
start_cell <- function(noise, text) {
  list(guarantee = "cpt_confint() start of the change behind an alarm",
       call = "cpt_confint(<cpt_monitor>)",
       setting = paste0("CUSUM with a baseline of 100, a ",
                        "shift of 1 sd after 150, ", text),
       nominal = 0.95, kind = "coverage", reps = ceiling(reps / 2),
       fun = function(r) {
         mon <- quiet(cpt_monitor("cusum", baseline = noise(100),
                                  arl0 = 500))
         mon <- quiet(cpt_update(mon, noise(350) +
                                   rep(c(0, 1), c(150, 200))))
         a <- alarms(mon)$time
         if (!length(a) || a[1] <= 150) return(NA)
         ci <- quiet(cpt_confint(mon, alarm = 1))
         isTRUE(ci$ci_lower <= 150 && 150 <= ci$ci_upper)
       })
}
cells <- c(cells, list(
  start_cell(stats::rnorm, "N(0, 1)"),
  start_cell(function(n) stats::rt(n, 3) / sqrt(3), "t(3) at unit variance"),
  start_cell(function(n) stats::rexp(n) - 1, "exponential, skewed")
))

# The scales of cpt_test_null() and cpt_test_at() off independent Gaussian
# noise, which is where the scale of 0.8.0 failed.
null_cell <- function(noise, call, text, fun, nominal = 0.05, n_rep = reps) {
  list(guarantee = sub("[(].*", "() size", call), call = call,
       setting = text, nominal = nominal, kind = "size", reps = n_rep,
       fun = size_cell(function(r) fun(noise(), r)$p_value))
}
ar3 <- noise_of(ar = 0.3)
ar6 <- noise_of(ar = 0.6)
cells <- c(cells, list(
  null_cell(function() stats::rt(200, 3), "cpt_test_null(x)",
            "CUSUM on the long-run standard deviation, t(3) noise, n = 200",
            function(x, r) cpt_test_null(x)),
  null_cell(function() ar3(200), "cpt_test_null(x)",
            paste("CUSUM on the long-run standard deviation, AR(1) noise at",
                  "0.3, n = 200"),
            function(x, r) cpt_test_null(x)),
  null_cell(function() ar6(200), "cpt_test_null(x)",
            paste("CUSUM on the long-run standard deviation, AR(1) noise at",
                  "0.6, n = 200"),
            function(x, r) cpt_test_null(x)),
  null_cell(function() ar6(200), "cpt_test_null(x, variance = \"selfnorm\")",
            "self-normalised CUSUM, AR(1) noise at 0.6, n = 200",
            function(x, r) cpt_test_null(x, variance = "selfnorm")),
  null_cell(function() ar6(200), "cpt_test_null(x, variance = \"segment\")",
            paste("CUSUM on the independent-noise standard deviation, AR(1)",
                  "noise at 0.6, n = 200, where it does not apply"),
            function(x, r) cpt_test_null(x, variance = "segment")),
  null_cell(function() ar6(100),
            "cpt_test_at(x, when = 51, variance = \"longrun\")",
            "long-run standard error, AR(1) noise at 0.6, n = 100",
            function(x, r) cpt_test_at(x, when = 51, variance = "longrun"))
))

# A kernel cost calibrated by permutation is exact whatever the data are.
kernel_cell <- function(draw, text, input = "x") {
  list(guarantee = "cpt_detect() false-alarm rate, kernel",
       call = sprintf("cpt_detect(%s, method = \"kernel\")", input),
       setting = paste0("99 permutations, level 0.05, ", text, ", n = 100"),
       nominal = 0.05, kind = "size",
       fun = function(r) {
         nrow(quiet(cpt_detect(draw(), method = "kernel",
                               seed = r))$changepoints) > 0
       })
}
letters_of <- function(n) {
  t(stats::rmultinom(n, 40, rep(c(3, 2, 1), length.out = 26)))
}
cells <- c(cells, list(
  kernel_cell(function() stats::rt(100, 2), "t(2) noise"),
  kernel_cell(function() matrix(stats::rnorm(1000), 100),
              "ten coordinates of N(0, 1)", "X"),
  kernel_cell(function() stats::dist(letters_of(100)),
              "distances between letter counts in strings of 40", "d"),

  # Forty series, each with one change at a place of its own.
  list(guarantee = "cpt_panel() event by coincidence",
       call = "cpt_panel(X, pooling = \"none\")",
       setting = paste("199 random shifts; 40 series of 200, each with a",
                       "change of 3 sd at a random place of its own"),
       nominal = 0.05, kind = "size", chunk = 5L,
       fun = function(r) {
         at <- sample(20:180, 40, replace = TRUE)
         X <- vapply(at, function(a) {
           stats::rnorm(200) + rep(c(0, 3), c(a, 200 - a))
         }, numeric(200))
         colnames(X) <- paste0("s", 1:40)
         ev <- quiet(cpt_panel(X, pooling = "none", n_shift = 199,
                               seed = r))$common
         stopifnot("p_value" %in% names(ev))
         any(ev$p_value <= 0.05)
       }),

  # The screen where the series are correlated in time.
  list(guarantee = "cpt_screen() false discovery rate",
       call = "cpt_screen(panel, test = \"cusum\")",
       setting = paste("CUSUM on the long-run standard deviation,",
                       "Benjamini-Hochberg; 100 series of 500 with AR(1)",
                       "noise at 0.4, ten with a shift of 1 sd"),
       nominal = 0.05, kind = "false_discovery_rate", reps = ceiling(reps / 5),
       chunk = 5L,
       fun = function(r) {
         ar4 <- noise_of(ar = 0.4)
         pn <- lapply(1:100, function(i) {
           ar4(500) * sqrt(1 - 0.4^2) +
             if (i <= 10) rep(c(0, 1), each = 250) else 0
         })
         names(pn) <- paste0("s", 1:100)
         s <- quiet(cpt_screen(pn, test = "cusum"))
         fl <- as.integer(sub("s", "", s$series[s$flagged]))
         if (!length(fl)) 0 else mean(fl > 10)
       }),

  # A conformal set by rank, where the Gaussian score is long.
  list(guarantee = "cpt_confint() location set",
       call = paste0("cpt_confint(fit, method = \"conformal\", ",
                     "score = \"rank\")"),
       setting = paste("CONCH on a rank score, B = 199, located by Pettitt's",
                       "test, t(2) noise, one change of 2, n = 200"),
       nominal = 0.95, kind = "coverage", reps = ceiling(reps / 2),
       fun = coverage_cell(function(x, r) {
         at <- cpt_test_null(x, method = "pettitt")$location
         cpt_confint(as_ggcpt(at, x), method = "conformal", score = "rank",
                     B = 199, seed = r)
       }, noise = function(n) stats::rt(n, 2), shift = 2))
))

# Each cell draws from its own stream (seed 10000 * cell + replicate), so
# the rows are independent measurements, and the replicates are spread over
# the workers in chunks: six cells take minutes per hundred replicates and
# the rest seconds.
t_start <- Sys.time()
only <- Sys.getenv("CALIBRATION_ONLY", ".")
chosen <- grep(only, vapply(cells, `[[`, "", "guarantee"))
tasks <- do.call(rbind, lapply(chosen, function(i) {
  n_rep <- cells[[i]]$reps %||% reps
  chunk <- cells[[i]]$chunk %||% 50L
  starts <- seq(1L, n_rep, by = chunk)
  data.frame(cell = i, from = starts, to = pmin(starts + chunk - 1L, n_rep))
}))
values <- mclapply(seq_len(nrow(tasks)), function(k) {
  cl <- cells[[tasks$cell[k]]]
  vapply(tasks$from[k]:tasks$to[k], function(r) {
    set.seed(10000L * tasks$cell[k] + r)
    as.numeric(cl$fun(r))
  }, numeric(1))
}, mc.cores = cores, mc.preschedule = FALSE)
rows <- lapply(chosen, function(i) {
  cl <- cells[[i]]
  v <- unlist(values[tasks$cell == i])
  ok <- v[is.finite(v)]
  realised <- if (length(ok)) mean(ok) else NA_real_
  # Coverage, size and early alarms are proportions; a run length and a false
  # discovery proportion are averages of something else.
  mcse <- if (length(ok) < 2) NA_real_ else if (cl$kind %in% c(
    "coverage", "size", "early_alarm")) {
    sqrt(realised * (1 - realised) / length(ok))
  } else {
    stats::sd(ok) / sqrt(length(ok))
  }
  data.frame(guarantee = cl$guarantee, call = cl$call, setting = cl$setting,
             kind = cl$kind, nominal = cl$nominal, realised = realised,
             mcse = mcse, reps = length(ok), attempted = length(v))
})
tab <- do.call(rbind, rows)
if (length(chosen) < length(cells)) {
  old <- utils::read.csv(file.path(out_dir, "calibration.csv"))
  key <- function(d) paste(d$guarantee, d$call, d$setting)
  tab <- rbind(old[!key(old) %in% key(tab), names(tab)], tab)
  want <- vapply(cells, function(cl) paste(cl$guarantee, cl$call, cl$setting),
                 "")
  tab <- tab[order(match(key(tab), want)), ]
}
utils::write.csv(tab, file.path(out_dir, "calibration.csv"), row.names = FALSE)
message("wrote ", nrow(tab), " calibration cells in ",
        format(round(difftime(Sys.time(), t_start, units = "mins"), 1)))
