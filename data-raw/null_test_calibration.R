# ---------------------------------------------------------------------------
# How often cpt_test_null() and cpt_test_at() reject at 5%, with and without
# a change: the numbers on their help pages.
#
# Run from the package root with a pinned R:
#   module load R/4.4.1
#   MEASURE_CORES=16 Rscript data-raw/null_test_calibration.R
# Prints the tables and writes data-raw/measurements/null_test.csv. NULL_REPS
# (default 2000) sets the series per cell; the standard error of a rate near
# 5% is then half a percentage point.
# ---------------------------------------------------------------------------
suppressMessages(library(parallel))
cores <- as.integer(Sys.getenv("MEASURE_CORES", "1"))
reps <- as.integer(Sys.getenv("NULL_REPS", "2000"))
root <- normalizePath(".")
suppressMessages(pkgload::load_all(root, quiet = TRUE))

step <- function(n, levels) {
  rep(levels, each = ceiling(n / length(levels)))[seq_len(n)]
}
ar <- function(n, phi) {
  s <- as.numeric(stats::arima.sim(list(ar = phi), n))
  s * switch(as.character(length(phi)), `1` = sqrt(1 - phi^2), 1)
}
noise <- list(
  normal = function(n) stats::rnorm(n),
  t3 = function(n) stats::rt(n, 3),
  t2 = function(n) stats::rt(n, 2),
  sd_doubles = function(n) stats::rnorm(n) * step(n, c(1, 2)),
  ar_0.3 = function(n) ar(n, 0.3),
  ar_0.6 = function(n) ar(n, 0.6),
  ar_0.8 = function(n) ar(n, 0.8),
  ar2 = function(n) ar(n, c(0.3, 0.4))
)
change <- list(
  one_shift_half_sd = function(n) stats::rnorm(n) + step(n, c(0, 0.5)),
  up_and_back_1sd = function(n) stats::rnorm(n) + step(n, c(0, 1, 0)),
  up_and_back_3sd = function(n) stats::rnorm(n) + step(n, c(0, 3, 0)),
  up_down_up_down_2sd = function(n) stats::rnorm(n) + step(n, c(0, 2, 0, 2)),
  five_alternating_3sd = function(n) {
    stats::rnorm(n) + step(n, c(0, 3, 0, 3, 0, 3))
  },
  up_and_back_2sd_ar_0.3 = function(n) ar(n, 0.3) + step(n, c(0, 2, 0)),
  one_shift_1sd_ar_0.6 = function(n) ar(n, 0.6) + step(n, c(0, 1))
)
# The 0.8.0 test, for comparison: scaled by the MAD of first differences.
p_080 <- function(x) {
  s <- cumsum(x - mean(x))[-length(x)]
  kolmogorov_tail(max(abs(s)) / (noise_sd(x) * sqrt(length(x))))
}
null_tests <- list(
  `0.8.0` = p_080,
  longrun = function(x) cpt_test_null(x, variance = "longrun")$p_value,
  segment = function(x) cpt_test_null(x, variance = "segment")$p_value,
  selfnorm = function(x) cpt_test_null(x, variance = "selfnorm")$p_value,
  pettitt = function(x) cpt_test_null(x, "pettitt")$p_value,
  supF = function(x) {
    if (length(x) < 14) NA_real_ else cpt_test_null(x, "supF")$p_value
  }
)
at_tests <- list(
  segment = function(x) cpt_test_at(x, length(x) %/% 2 + 1)$p_value,
  longrun = function(x) {
    cpt_test_at(x, length(x) %/% 2 + 1, variance = "longrun")$p_value
  },
  selfnorm = function(x) {
    cpt_test_at(x, length(x) %/% 2 + 1, variance = "selfnorm")$p_value
  }
)
RNGkind("L'Ecuyer-CMRG")
set.seed(20261229)
rejects <- function(make, n, tests) {
  p <- mclapply(seq_len(reps), function(i) {
    x <- make(n)
    vapply(tests, function(f) suppressWarnings(f(x)), numeric(1))
  }, mc.cores = cores)
  100 * colMeans(do.call(rbind, p) < 0.05)
}
run <- function(what, designs, lengths_n, tests) {
  do.call(rbind, lapply(lengths_n, function(n) {
    do.call(rbind, lapply(names(designs), function(d) {
      r <- rejects(designs[[d]], n, tests)
      data.frame(what = what, design = d, n = n, test = names(r),
                 rejected = as.numeric(r), reps = reps)
    }))
  }))
}
tab <- rbind(
  run("no change, cpt_test_null()", noise, c(30, 60, 120, 200, 600),
      null_tests),
  run("a change, cpt_test_null()", change, c(60, 120, 200, 600), null_tests),
  run("no change, cpt_test_at()", noise, c(30, 100, 300), at_tests),
  run("a change, cpt_test_at()", change[c("one_shift_half_sd",
                                          "one_shift_1sd_ar_0.6")],
      c(100, 300), at_tests)
)
utils::write.csv(tab, file.path(root, "data-raw", "measurements",
                                "null_test.csv"), row.names = FALSE)
for (w in unique(tab$what)) {
  for (n in unique(tab$n[tab$what == w])) {
    d <- tab[tab$what == w & tab$n == n, ]
    m <- tapply(d$rejected, list(factor(d$design, unique(d$design)),
                                 factor(d$test, unique(d$test))), sum)
    cat("\n", w, ", n = ", n, " (% rejected at 5%)\n", sep = "")
    print(round(m, 1))
  }
}
