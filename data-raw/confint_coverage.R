# The coverage table of ?cpt_confint: how often each route's interval holds
# the true location, and how wide it is. 1,024 series per row. Run from the
# package root with a pinned R and the package installed, e.g.
#   module load R/4.4.1 && MEASURE_CORES=32 Rscript data-raw/confint_coverage.R
# About seven minutes on 32 cores for the shifts of a level and as many for
# the counts, waiting times and outcomes; either word ("shifts", "families")
# as an argument runs one of the two.
suppressMessages(library(ggchangepoint))
RNGkind("L'Ecuyer-CMRG")
cores <- as.integer(Sys.getenv("MEASURE_CORES", "4"))
parts <- commandArgs(TRUE)
if (!length(parts)) parts <- c("shifts", "families")

if ("shifts" %in% parts) {
cells <- list(
  list(method = "pelt", routes = c("conformal", "bootstrap", "nsp"),
       jump = 3),
  list(method = "pelt", routes = c("conformal", "bootstrap"), jump = 1),
  list(method = "pelt", routes = c("conformal", "bootstrap"), jump = 2,
       noise = "t", df = 3),
  list(method = "pelt", routes = c("conformal", "bootstrap"), jump = 2,
       noise = "ar1", rho = 0.3),
  list(method = "strucchange", routes = "native", jump = 3),
  list(method = "smuce", routes = "native", jump = 3),
  list(method = "bcp", routes = "posterior", jump = 3))
jobs <- expand.grid(chunk = 1:32, cell = seq_along(cells))
res <- parallel::mclapply(seq_len(nrow(jobs)), function(i) {
  args <- c(cells[[jobs$cell[i]]],
            list(n_sim = 32, B = 199,
                 seed = 1000 * jobs$cell[i] + jobs$chunk[i]))
  out <- as.data.frame(do.call(cpt_confint_coverage, args))
  out$cell <- jobs$cell[i]
  out
}, mc.cores = cores, mc.preschedule = FALSE)
d <- do.call(rbind, res)
d$hits <- d$coverage * d$n_detected
d$width <- d$mean_width * d$n_detected
tab <- stats::aggregate(cbind(n_detected, n_failed, hits, width) ~
                          cell + method + route, d, sum)
tab$coverage <- round(tab$hits / tab$n_detected, 3)
tab$se <- round(sqrt(tab$coverage * (1 - tab$coverage) / tab$n_detected), 4)
tab$width <- round(tab$width / tab$n_detected, 1)
print(tab[order(tab$cell), c("cell", "method", "route", "n_detected",
                             "n_failed", "coverage", "se", "width")],
      row.names = FALSE)
}

# The rows for counts, waiting times and 0/1 outcomes. cpt_confint_coverage()
# shifts a level by a number of noise standard deviations, which such a
# series does not have, so the same count is made here by hand.
if ("families" %in% parts) {
family_cells <- list(
  poisson = list(method = "pelt", params = c(3, 6)),
  exponential = list(method = "pelt", params = c(1, 1 / 3)),
  binomial = list(method = "fastcpd", params = c(0.2, 0.7)))
draw <- list(poisson = stats::rpois, exponential = stats::rexp,
             binomial = function(n, p) stats::rbinom(n, 1, p))
one <- function(family) {
  cell <- family_cells[[family]]
  x <- draw[[family]](200, rep(cell$params, each = 100))
  fit <- suppressWarnings(cpt_detect(x, cell$method, family = family))
  cp <- fit$changepoints$cp
  if (!length(cp)) return(NULL)
  i <- which.min(abs(cp - 100))
  do.call(rbind, lapply(c("conformal", "bootstrap"), function(route) {
    ci <- suppressWarnings(cpt_confint(fit, method = route, B = 199))
    data.frame(family = family, route = route,
               hit = ci$ci_lower[i] <= 100 && ci$ci_upper[i] >= 100,
               width = ci$ci_upper[i] - ci$ci_lower[i])
  }))
}
jobs <- expand.grid(chunk = 1:32, family = names(family_cells),
                    stringsAsFactors = FALSE)
res <- parallel::mclapply(seq_len(nrow(jobs)), function(i) {
  set.seed(9000 + i)
  do.call(rbind, lapply(1:32, function(k) one(jobs$family[i])))
}, mc.cores = cores, mc.preschedule = FALSE)
d <- do.call(rbind, res)
tab <- stats::aggregate(cbind(hit, width) ~ family + route, d, mean)
tab$n_detected <- as.integer(table(d$family, d$route)[
  cbind(tab$family, tab$route)])
tab$se <- round(sqrt(tab$hit * (1 - tab$hit) / tab$n_detected), 4)
tab$hit <- round(tab$hit, 3)
tab$width <- round(tab$width, 1)
print(tab[order(tab$family), ], row.names = FALSE)
}
