# In-control run lengths of the likelihood ratio chart, cpt_monitor("focus")
# (0.9.0). Unlike a CUSUM or an EWMA it has no Markov chain to solve, so the
# run length at each threshold is simulated: how long until the statistic of
# a stream of independent N(0, 1) values first reaches it.
#
# Theory gives the shape. For a large threshold h the mean run length is
#   C exp(h / 2) / sqrt(h),  C = sqrt(2 pi) / I,  I = integral of x nu(x)^2,
# with nu(x) = 2 x^-2 exp(-2 sum_n pnorm(-x sqrt(n) / 2) / n) (Siegmund and
# Venkatraman 1995, Annals of Statistics 23, 255-271). What the simulation
# adds is the correction for the thresholds used in practice, fitted as a
# polynomial in 1 / h. The coefficients printed at the end are the ones in
# focus_arl(), R/spc.R.
#
# Run from the package root with a pinned R:
#   module load R/4.4.1
#   MEASURE_CORES=6 Rscript data-raw/monitor_calibration.R
suppressMessages(library(parallel))
cores <- as.integer(Sys.getenv("MEASURE_CORES", "1"))
streams <- as.integer(Sys.getenv("MONITOR_STREAMS", "3000"))
len <- 20000L
h <- seq(4, 22, by = 0.5)
suppressMessages(pkgload::load_all(".", quiet = TRUE))

first_over <- function(i) {
  set.seed(700000L + i)
  z <- stats::rnorm(len)
  s <- focus_start()
  out <- rep(NA_real_, length(h))
  k <- 1L
  for (j in seq_len(len)) {
    s <- focus_step(s, z[j])
    while (k <= length(h) && s$stat >= h[k]) {
      out[k] <- j
      k <- k + 1L
    }
    if (k > length(h)) break
  }
  out
}
runs <- do.call(rbind, mclapply(seq_len(streams), first_over,
                                mc.cores = cores))
# Censored at the stream's length: time at risk over the alarms seen.
seen <- colSums(!is.na(runs))
arl <- colSums(ifelse(is.na(runs), len, runs)) / seen
early <- vapply(seq_along(h), function(k) {
  mean(!is.na(runs[, k]) & runs[, k] <= arl[k] / 10)
}, numeric(1))

nu <- function(x) {
  n <- 1:4000
  vapply(x, function(v) {
    2 / v^2 * exp(-2 * sum(stats::pnorm(-v * sqrt(n) / 2) / n))
  }, numeric(1))
}
# nu is 1 at zero, so the piece below 0.01 is 0.01^2 / 2.
integral <- stats::integrate(function(x) x * nu(x)^2, 0.01, Inf,
                             rel.tol = 1e-5)$value + 0.01^2 / 2
constant <- log(sqrt(2 * pi) / integral)
excess <- log(arl) - h / 2 + log(h) / 2 - constant
fit <- stats::lm(excess ~ 0 + I(1 / h) + I(1 / h^2) + I(1 / h^3),
                 weights = seen)
out <- data.frame(threshold = h, arl = round(arl, 1),
                  se = round(arl / sqrt(seen), 1), alarms = seen,
                  fitted = round(exp(stats::fitted(fit) + constant + h / 2) /
                                   sqrt(h), 1),
                  p_first_tenth = round(early, 3))
print(out)
cat("constant ", format(constant, digits = 6), "\ncoefficients ",
    paste(format(stats::coef(fit), digits = 6), collapse = ", "),
    "\nlargest relative error for h >= 5: ",
    format(max(abs(out$fitted / out$arl - 1)[h >= 5]), digits = 2), "\n",
    sep = "")
utils::write.csv(out, "data-raw/measurements/focus_arl.csv",
                 row.names = FALSE)
