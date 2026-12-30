# Kernel wrapper: changes in anything that has a distance

Segments a sequence of objects from the distances between them: texts,
networks, images, curves, mixed records. Pass
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
a [`dist`](https://rdrr.io/r/stats/dist.html) object, with any distance
you can defend. Given a numeric vector or matrix it works on Euclidean
distances, and is then a nonparametric method for changes of any kind in
the distribution.

## Usage

``` r
kernel_wrapper(
  x,
  kernel = c("energy", "gaussian"),
  power = 1,
  bandwidth = NULL,
  penalty = NULL,
  alpha = 0.05,
  B = 99,
  min_seg_len = 5,
  standardise = TRUE,
  seed = NULL
)
```

## Arguments

- x:

  A `dist` object with one entry per pair of time points, in time order;
  or a numeric vector, or a matrix or data frame with one row per time
  point.

- kernel:

  `"energy"` (default) uses the distances themselves, raised to `power`:
  the cost of the energy statistic behind
  [`ecp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ecp_wrapper.md).
  `"gaussian"` uses \\2 - 2 \exp(-d^2 / (2 h^2))\\, which stops counting
  how far apart two objects are once they are far apart, so outliers
  weigh less.

- power:

  Exponent on the distances for `"energy"`, above 0 and at most 2.
  Defaults to `1`. With `2` and Euclidean distances only changes in the
  mean count.

- bandwidth:

  The \\h\\ of `"gaussian"`. Defaults to `NULL`, the median distance.

- penalty:

  Penalty per changepoint, in units of the distance. Defaults to `NULL`:
  calibrated by permutation (see the section).

- alpha:

  Level of the calibrated penalty: how often a sequence without a change
  may be given one. Defaults to `0.05`.

- B:

  Permutations. Defaults to `99`.

- min_seg_len:

  Shortest segment. Defaults to `5`.

- standardise:

  For a numeric `x`, divide each coordinate by its noise standard
  deviation (estimated from first differences) before computing
  distances, so that no coordinate dominates because of its units?
  Defaults to `TRUE`.

- seed:

  Optional seed for the permutations, scoped to the call.

## Value

A `ggcpt` object. The changepoints carry `strength`, how much of the
cost each one saves. `$fit$p_value` is the permutation p-value of
“nothing changes”. For a `dist` input, `$data$value` is the first
principal coordinate of the distances, so that the series can be drawn,
and the distances are kept in `$fit$distance` for
`autoplot(type = "distance")`.

## The penalty

If nothing changes, the objects could have come in any order. The
smallest penalty at which the search reports no change is therefore
computed for `B` random orders, and the penalty used is the value that
`alpha` of them exceed. A sequence of exchangeable objects is then given
a change with probability at most `alpha`, for any distance and any
distribution. The fit's `p_value` says where the observed order falls
among the random ones. Autocorrelated objects are not exchangeable, and
will be given too many changes: 37% of series of 200 without a change
got one at a lag-one correlation of 0.3, and all of them at 0.7.

## What it finds

Two changes, after 50 and 100 of 150 objects, 200 sequences each, share
with exactly those two reported within 3 positions: strings of 40
letters whose letter frequencies change (distance between the counts)
100%, networks of 20 nodes with communities that appear and vanish 90%,
ten-dimensional normal vectors shifted by 0.6 standard deviations in
every coordinate 84%. A change in spread alone is harder: a standard
deviation that doubles half way through 200 numbers was located within
10 positions in 42% of series, in 74% with `kernel = "gaussian"`, and in
91% by `"pelt"` with `change_in = "var"`.

Memory and time grow with the square of the length: about 4 seconds for
500 objects, 20 for 1,000 and 90 for 2,000 with the default 99
permutations, and under a second with a `penalty` of your own. More than
5,000 are refused.

## References

Arlot S, Celisse A, Harchaoui Z (2019). “A kernel multiple change-point
algorithm via model selection.” *Journal of Machine Learning Research*,
**20**(162), 1–56.

Garreau D, Arlot S (2018). “Consistent change-point detection with
kernels.” *Electronic Journal of Statistics*, **12**(2), 4440–4486.
[doi:10.1214/18-EJS1513](https://doi.org/10.1214/18-EJS1513) .

## See also

Other changepoint engines:
[`bcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bcp_wrapper.md),
[`beast_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/beast_wrapper.md),
[`bfast_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bfast_wrapper.md),
[`binsegrcpp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/binsegrcpp_wrapper.md),
[`bocpd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bocpd_wrapper.md),
[`capa_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/capa_wrapper.md),
[`cpm_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpm_wrapper.md),
[`cpop_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpop_wrapper.md),
[`cpt_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_wrapper.md),
[`decafs_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/decafs_wrapper.md),
[`ecp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ecp_wrapper.md),
[`envcpt_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/envcpt_wrapper.md),
[`esac_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/esac_wrapper.md),
[`fabisearch_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fabisearch_wrapper.md),
[`fastcpd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fastcpd_wrapper.md),
[`fcov_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fcov_wrapper.md),
[`fmean_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fmean_wrapper.md),
[`fpop_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fpop_wrapper.md),
[`ga_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ga_wrapper.md),
[`geomcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geomcp_wrapper.md),
[`gfpop_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/gfpop_wrapper.md),
[`hdcov_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/hdcov_wrapper.md),
[`hdreg_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/hdreg_wrapper.md),
[`idetect_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/idetect_wrapper.md),
[`inspect_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/inspect_wrapper.md),
[`kcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kcp_wrapper.md),
[`kwc_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kwc_wrapper.md),
[`mcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/mcp_wrapper.md),
[`mosum_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/mosum_wrapper.md),
[`network_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/network_wrapper.md),
[`not_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/not_wrapper.md),
[`npmojo_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/npmojo_wrapper.md),
[`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md),
[`ocd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ocd_wrapper.md),
[`pilliat_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/pilliat_wrapper.md),
[`sbs_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/sbs_wrapper.md),
[`segmented_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/segmented_wrapper.md),
[`smuce_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/smuce_wrapper.md),
[`sn_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/sn_wrapper.md),
[`strucchange_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/strucchange_wrapper.md),
[`taylor_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/taylor_wrapper.md),
[`tguh_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/tguh_wrapper.md),
[`trend_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/trend_wrapper.md),
[`var_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/var_wrapper.md),
[`wbs2_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wbs2_wrapper.md),
[`wbs_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wbs_wrapper.md),
[`wbsts_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wbsts_wrapper.md),
[`wcm_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wcm_wrapper.md)

## Examples

``` r
set.seed(2026)
# Words whose letters change: no mean, but a distance between the counts.
word <- function(p) sample(letters[1:4], 30, replace = TRUE, prob = p)
words <- c(replicate(30, word(c(1, 1, 1, 1)), simplify = FALSE),
           replicate(30, word(c(6, 2, 1, 1)), simplify = FALSE))
counts <- t(sapply(words, function(w) table(factor(w, letters[1:4]))))
fit <- cpt_detect(dist(counts, "manhattan"), method = "kernel", seed = 1)
fit$changepoints
#> # A tibble: 1 × 3
#>      cp cp_value strength
#>   <int>    <dbl>    <dbl>
#> 1    31    -4.63     220.
ggplot2::autoplot(fit, type = "distance")
```
