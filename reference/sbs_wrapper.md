# SBS wrapper: binary segmentation of many series at once

Wraps
[`hdbinseg::sbs.alg()`](https://rdrr.io/pkg/hdbinseg/man/sbs.alg.html)
(Cho and Fryzlewicz, 2015) and
[`hdbinseg::dcbs.alg()`](https://rdrr.io/pkg/hdbinseg/man/dcbs.alg.html)
(Cho, 2016): binary segmentation of a set of series whose changepoints
are shared, in the mean or in the covariance. Both combine the CUSUM
statistics of all series at each location, and differ in how they keep
the series that do not change from drowning the ones that do.

## Usage

``` r
sbs_wrapper(
  x,
  aggregate = c("sbs", "dcbs"),
  change_in = c("mean", "covariance"),
  alpha = 0.01,
  B = 1000,
  trim = NULL,
  seed = NULL,
  ...
)
```

## Arguments

- x:

  A numeric matrix or data frame, rows as time points and columns as
  coordinates; at least two columns that vary.

- aggregate:

  How the series are combined. `"sbs"` (default, *sparsified* binary
  segmentation) adds up the CUSUMs that exceed a threshold for their
  series. `"dcbs"` (the *double CUSUM*) orders the CUSUMs at each
  location and compares the largest with the rest, so no series needs a
  threshold of its own; it takes about ten times as long.

- change_in:

  `"mean"` (default), or `"covariance"` for the variances, covariances
  and short-lag autocovariances, which is a panel of \\p(p + 1)/2\\
  wavelet series.

- alpha:

  Level of the bootstrap thresholds. Defaults to `0.01`, the engine's
  own. For `"sbs"` it is shared between the series.

- B:

  Bootstrap samples. Defaults to `1000`.

- trim:

  Observations left out at either end when a stretch is searched for a
  change, so every segment is longer than `trim`. Defaults to `NULL`,
  the engine's `round(log(n)^1.5)` (10 for 100 observations). `"sbs"`
  leaves out twice as many at the ends of the series.

- seed:

  Optional seed for the bootstrap, scoped to the call.

- ...:

  Passed to the engine: `thr`, `height`, `tau`, `temporal`, `scales`,
  `diag`, and `phi` for `"dcbs"`. Its `do.parallel` is set to 0 here:
  the engine's default starts four R processes for every fit.

## Value

A `ggcpt` object. The changepoints carry `statistic`, the combined CUSUM
at the change, and `depth`, the level of the search that found it.

## Measured

Twenty series of 200 observations at `B = 500`, 200 repeats each. A
shift of one standard deviation half way was the only change reported,
within 5 positions, in 96% of repeats when 2 of the 20 series carried it
and in all of them when 10 did. Without a change none was reported in
independent noise and one in 1.5% of repeats at a lag-one correlation of
0.5; there the shift was found in 46% and 93%. `"dcbs"` did the same
within two points. A correlation that rises from 0 to 0.7 between 3 of 5
series of 300 observations was located within 15 positions in 84%.

## Requires a recent R

hdbinseg 1.0.3 installs on R 4.5 or later.

## References

Cho H, Fryzlewicz P (2015). “Multiple-change-point detection for high
dimensional time series via sparsified binary segmentation.” *Journal of
the Royal Statistical Society: Series B*, **77**(2), 475–507.
[doi:10.1111/rssb.12079](https://doi.org/10.1111/rssb.12079) .

Cho H (2016). “Change-point detection in panel data via double CUSUM
statistic.” *Electronic Journal of Statistics*, **10**(2), 2000–2038.
[doi:10.1214/16-EJS1155](https://doi.org/10.1214/16-EJS1155) .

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
[`kernel_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kernel_wrapper.md),
[`kwc_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kwc_wrapper.md),
[`mcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/mcp_wrapper.md),
[`mosum_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/mosum_wrapper.md),
[`network_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/network_wrapper.md),
[`not_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/not_wrapper.md),
[`npmojo_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/npmojo_wrapper.md),
[`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md),
[`ocd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ocd_wrapper.md),
[`pilliat_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/pilliat_wrapper.md),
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
X <- matrix(rnorm(120 * 10), nrow = 120)
X[61:120, 1:3] <- X[61:120, 1:3] + 2
sbs_wrapper(X, B = 200, seed = 1)$changepoints
#> # A tibble: 1 × 4
#>      cp cp_value statistic depth
#>   <int>    <dbl>     <dbl> <int>
#> 1    60   -0.999      29.4     1
```
