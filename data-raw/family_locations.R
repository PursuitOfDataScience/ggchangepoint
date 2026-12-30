# Where each engine puts a change in counts, waiting times and 0/1 outcomes,
# next to the exact maximum-likelihood split: 1,000 series of 200
# observations per family with one change after the hundredth. An error is
# positive when the change is put too late. Run from the package root with a
# pinned R and the package installed, e.g.
#   module load R/4.4.1 && MEASURE_CORES=4 Rscript data-raw/family_locations.R
# About two minutes on 4 cores. Read by ?fastcpd_wrapper and ?cpm_wrapper,
# and by cpt_recommend() as a caveat.
suppressMessages(library(ggchangepoint))
cores <- as.integer(Sys.getenv("MEASURE_CORES", "4"))
params <- list(poisson = c(3, 6), exponential = c(1, 1 / 3),
               binomial = c(0.2, 0.7))
draw <- list(poisson = stats::rpois, exponential = stats::rexp,
             binomial = function(n, p) stats::rbinom(n, 1, p))
# The log-likelihood of `m` observations summing to `k`, at its maximum.
fitted_log_lik <- list(
  poisson = function(k, m) ifelse(k > 0, k * log(k / m), 0),
  exponential = function(k, m) -m * log(k / m),
  binomial = function(k, m) {
    p <- k / m
    ifelse(p <= 0 | p >= 1, 0, k * log(p) + (m - k) * log(1 - p))
  })
exact_split <- function(x, family) {
  n <- length(x)
  s <- seq_len(n - 1L)
  left <- cumsum(x)[s]
  ll <- fitted_log_lik[[family]]
  which.max(ll(left, s) + ll(sum(x) - left, n - s))
}
runs <- as.data.frame(cpt_families())
runs <- runs[runs$change_in == "mean" & runs$family %in% names(params),
             c("method", "family")]
runs$lambda <- NA_real_
runs <- rbind(runs, data.frame(method = "cpm", family = "binomial",
                               lambda = 0.3))
one <- function(seed) {
  set.seed(seed)
  do.call(rbind, lapply(names(params), function(family) {
    x <- draw[[family]](200, rep(params[[family]], each = 100))
    todo <- runs[runs$family == family, ]
    found <- vapply(seq_len(nrow(todo)), function(i) {
      args <- list(x, todo$method[i], family = family)
      if (!is.na(todo$lambda[i])) args$lambda <- todo$lambda[i]
      cp <- suppressWarnings(do.call(cpt_detect, args))$changepoints$cp
      if (length(cp)) cp[which.min(abs(cp - 100))] else NA_integer_
    }, integer(1))
    data.frame(family = family,
               method = c("exact optimum", todo$method),
               lambda = c(NA, todo$lambda),
               error = c(exact_split(x, family), found) - 100)
  }))
}
res <- do.call(rbind, parallel::mclapply(1:1000, one, mc.cores = cores))
key <- interaction(res$family, res$method, res$lambda %in% 0.3, drop = TRUE)
tab <- do.call(rbind, lapply(split(res, key), function(d) {
  e <- d$error[!is.na(d$error)]
  data.frame(family = d$family[1], method = d$method[1], lambda = d$lambda[1],
             n_series = nrow(d), n_found = length(e),
             mean_error = round(mean(e), 2), median_error = stats::median(e),
             mean_abs_error = round(mean(abs(e)), 2))
}))
tab <- tab[order(tab$family, tab$mean_abs_error, tab$method), ]
print(tab, row.names = FALSE)
utils::write.csv(tab, "data-raw/measurements/family_locations.csv",
                 row.names = FALSE, na = "")
