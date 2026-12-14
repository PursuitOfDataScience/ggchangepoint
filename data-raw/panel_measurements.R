# The measurements behind the numbers ?cpt_panel and ?cpt_regimes quote
# (0.8.0). Nothing here becomes a data set; it is the record of how each
# documented number was produced, so it can be reproduced and refreshed.
# Two of them, the support test's size and false discovery rate, are also
# cells of data-raw/calibration.R and ship in cpt_calibration.
#
# Run from the package root with a pinned R:
#   module load R/4.4.1
#   MEASURE_CORES=8 Rscript data-raw/panel_measurements.R
# It prints its tables; about 25 minutes on 8 cores.
suppressMessages(library(parallel))
cores <- as.integer(Sys.getenv("MEASURE_CORES", "1"))
suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(warn = -1)
par_map <- function(n, f) mclapply(seq_len(n), f, mc.cores = cores)

# ---- the pooled search under no change -----------------------------------------
# Share of panels reporting any common changepoint, 300 panels per cell.
# Normal scores make the noise distribution irrelevant, which the three
# columns check.
fp_grid <- expand.grid(p = c(1, 5, 20, 100, 400, 1000),
                       n = c(30, 50, 100, 500))
fp <- do.call(rbind, lapply(seq_len(nrow(fp_grid)), function(g) {
  p <- fp_grid$p[g]
  n <- fp_grid$n[g]
  out <- do.call(rbind, par_map(300, function(r) {
    set.seed(10000 * g + r)
    sim <- list(gauss = matrix(stats::rnorm(n * p), n, p),
                t3 = matrix(stats::rt(n * p, 3), n, p) * 5 + 100,
                pois3 = matrix(stats::rpois(n * p, 3), n, p))
    vapply(sim, function(X) {
      nrow(cpt_panel(X, pooling = "common")$common) > 0
    }, logical(1))
  }))
  data.frame(p = p, n = n, gauss = mean(out[, 1]), t3 = mean(out[, 2]),
             pois3 = mean(out[, 3]))
}))
cat("\nPooled search, share of no-change panels with a common changepoint\n")
print(fp, digits = 3, row.names = FALSE)

# ---- power for a small common shift --------------------------------------------
pw_grid <- expand.grid(p = c(5, 20, 100), delta = c(0.25, 0.5))
pw <- do.call(rbind, lapply(seq_len(nrow(pw_grid)), function(g) {
  p <- pw_grid$p[g]
  d <- pw_grid$delta[g]
  out <- do.call(rbind, par_map(200, function(r) {
    set.seed(5000 * g + r)
    X <- matrix(stats::rnorm(200 * p), 200, p)
    X[101:200, ] <- X[101:200, ] + d
    pooled <- cpt_panel(X, pooling = "common")$common$cp
    alone <- cpt_panel(X, pooling = "none")$fits
    c(pooled = any(abs(pooled - 100) <= 5),
      alone = mean(vapply(alone, function(f) {
        any(abs(f$changepoints$cp - 100) <= 5)
      }, logical(1))))
  }))
  data.frame(p = p, delta = d, pooled = mean(out[, 1]), alone = mean(out[, 2]))
}))
cat("\nA common shift after 100 of 200, found within 5: pooled vs alone\n")
print(pw, digits = 3, row.names = FALSE)

# ---- the support test -------------------------------------------------------
# One unchanged series' rejection at 0.05 (unadjusted), with the location
# from the other series (tolerance 5) and at the pooled location itself
# (tolerance 0), and the shifted series' rejection.
sup_cell <- function(p, k, delta, tol, reps = 1000) {
  out <- do.call(rbind, par_map(reps, function(r) {
    set.seed(8000 + r)
    X <- matrix(stats::rnorm(200 * p), 200, p,
                dimnames = list(NULL, paste0("s", 1:p)))
    X[101:200, seq_len(k)] <- X[101:200, seq_len(k)] + delta
    pan <- cpt_panel(X, pooling = "common", control = "none",
                     tolerance = tol)
    if (!nrow(pan$common)) return(c(null = NA, power = NA))
    s <- pan$support
    moved <- s$series %in% paste0("s", seq_len(k))
    c(null = mean(s$p_value[!moved] <= 0.05),
      power = mean(s$p_value[moved & abs(s$cp - 100) <= 10] <= 0.05))
  }))
  data.frame(p = p, shifted = k, delta = delta, tolerance = tol,
             null = mean(out[, 1], na.rm = TRUE),
             power = mean(out[, 2], na.rm = TRUE),
             panels = sum(!is.na(out[, 1])))
}
sup <- rbind(sup_cell(3, 1, 1, 5), sup_cell(3, 1, 1, 0),
             sup_cell(2, 1, 1.5, 5), sup_cell(2, 1, 1.5, 0),
             sup_cell(5, 1, 0.8, 5), sup_cell(5, 1, 0.8, 0))
cat("\nSupport test: unchanged series rejected at 0.05, and power\n")
print(sup, digits = 3, row.names = FALSE)

fdr <- do.call(rbind, par_map(300, function(r) {
  set.seed(9100 + r)
  X <- matrix(stats::rnorm(200 * 40), 200, 40,
              dimnames = list(NULL, paste0("s", 1:40)))
  X[101:200, 1:20] <- X[101:200, 1:20] + 0.5
  s <- cpt_panel(X, pooling = "common")$support
  s <- s[abs(s$cp - 100) <= 10, , drop = FALSE]
  if (!nrow(s)) return(c(fdp = NA, power = NA))
  moved <- s$series %in% paste0("s", 1:20)
  c(fdp = if (sum(s$supported)) mean(!moved[s$supported]) else 0,
    power = sum(s$supported & moved) / 20)
}))
cat("\nSupport calls, 40 series, 20 shifted by 0.5: FDR and power\n")
print(colMeans(fdr, na.rm = TRUE), digits = 3)

# ---- regimes ------------------------------------------------------------------
reg <- do.call(rbind, lapply(c(1, 1.5, 2), function(d) {
  out <- do.call(rbind, par_map(400, function(r) {
    set.seed(600 + r)
    x <- stats::rnorm(500) + d * rep(c(0, 1, 0, 1, 0), each = 100)
    fit <- cpt_detect(x, method = "pelt")
    c(k = cpt_regimes(fit)$k, five = nrow(fit$segments) == 5)
  }))
  data.frame(delta = d, k2 = mean(out[, "k"] == 2),
             k2_given_five = mean(out[out[, "five"] == 1, "k"] == 2),
             five = mean(out[, "five"]), mean_k = mean(out[, "k"]))
}))
cat("\nRegimes: two levels alternating over five segments of 100\n")
print(reg, digits = 3, row.names = FALSE)
