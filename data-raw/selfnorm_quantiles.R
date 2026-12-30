# ---------------------------------------------------------------------------
# Null distribution of the self-normalised CUSUM statistic of Shao and Zhang
# (2010), behind cpt_test_null(variance = "selfnorm").
#
#   G = max_k  n S_k^2 / ( sum_{t <= k} (S_t - t/k S_k)^2
#                        + sum_{t > k}  (R_t - ...)^2 )
#
# with S the cumulative sums of the centred series and R those from the other
# end. The limit is free of the noise variance and of the dependence, so one
# table serves every series; the length still matters below a few hundred
# observations, so it is tabulated at eight. Prints the matrix that
# R/null.R embeds as `selfnorm_table`.
#
#   Rscript data-raw/selfnorm_quantiles.R [cores] [replicates]
# ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
cores <- if (length(args) >= 1) as.integer(args[1]) else 4L
total <- if (length(args) >= 2) as.numeric(args[2]) else 4e5

# One statistic per column of X, in O(n) (the definition above is O(n^2);
# checked against it below).
selfnorm_columns <- function(X) {
  n <- nrow(X)
  t <- seq_len(n)
  tied_down <- function(X) {
    S <- apply(X, 2, cumsum)
    slope <- S / t
    apply(S^2, 2, cumsum) - 2 * slope * apply(S * t, 2, cumsum) +
      slope^2 * cumsum(t^2)
  }
  X <- sweep(X, 2, colMeans(X))
  k <- seq_len(n - 1)
  S <- apply(X, 2, cumsum)[k, , drop = FALSE]
  V <- tied_down(X)[k, , drop = FALSE] +
    tied_down(X[n:1, , drop = FALSE])[n - k, , drop = FALSE]
  apply(n * S^2 / V, 2, max)
}

by_definition <- function(x) {
  n <- length(x)
  x <- x - mean(x)
  max(vapply(seq_len(n - 1), function(k) {
    side <- function(y) {
      s <- cumsum(y)
      sum((s - seq_along(y) / length(y) * sum(y))^2)
    }
    n * sum(x[1:k])^2 / (side(x[1:k]) + side(rev(x[(k + 1):n])))
  }, numeric(1)))
}

RNGkind("L'Ecuyer-CMRG")
set.seed(20261229)
for (n in c(8, 25, 60)) {
  x <- rnorm(n)
  stopifnot(isTRUE(all.equal(by_definition(x),
                             unname(selfnorm_columns(cbind(x))))))
}

upper <- c(.99, .95, .9, .8, .7, .6, .5, .4, .3, .2, .15, .1, .075, .05,
           .025, .01, .005, .0025, .001, .0005, .0001)
lengths_n <- c(10, 20, 30, 50, 100, 200, 500, 1000, 2000)
tab <- t(vapply(lengths_n, function(n) {
  per <- max(50, floor(4e5 / n))
  stat <- unlist(parallel::mclapply(seq_len(ceiling(total / per)), function(i) {
    selfnorm_columns(matrix(rnorm(n * per), n))
  }, mc.cores = cores))
  stats::quantile(stat, 1 - upper, names = FALSE)
}, numeric(length(upper))))
dimnames(tab) <- list(n = lengths_n, upper = upper)
dput(signif(tab, 4))
