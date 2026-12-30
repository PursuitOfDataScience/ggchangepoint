# WCM wrapper: mean changes in autocorrelated noise

Wraps
[`breakfast::sol.wcm()`](https://rdrr.io/pkg/breakfast/man/sol.wcm.html)
and
[`breakfast::model.gsa()`](https://rdrr.io/pkg/breakfast/man/model.gsa.html):
wild contrast maximisation followed by the gappy Schwarz algorithm (Cho
and Fryzlewicz 2024). The first lists candidate changepoints in order of
strength and keeps the few nested sets that end at a large gap in that
order. The second goes through the sets from the largest down and keeps
the first in which every changepoint beats an autoregression without it,
by Schwarz's criterion. The noise is never modelled as independent, so a
run of values above the mean is not taken for a change.

## Usage

``` r
wcm_wrapper(x, min_dist = NULL, max_order = 10, pen = NULL, ...)
```

## Arguments

- x:

  A numeric vector.

- min_dist:

  Shortest segment, in observations. Defaults to `NULL`, the engine's
  rule: 20, or \\10 + \log(n)^{1.1}\\ if that is more (from about 3,500
  observations). A shorter one lets short segments through and also more
  false changepoints: in independent noise of length 100, 5% of series
  reported a change with the default and 25% with `min_dist = 10` (40
  series each).

- max_order:

  Largest autoregressive order considered. Defaults to `10`.

- pen:

  Penalty per parameter in Schwarz's criterion. Defaults to `NULL`, the
  engine's \\\log(n)^{1.01}\\.

- ...:

  Passed to
  [`breakfast::sol.wcm()`](https://rdrr.io/pkg/breakfast/man/sol.wcm.html)
  (`M`, `Q`, `max.iter`).

## Value

A `ggcpt` object. `$fit` is a list with the engine's candidates (`path`)
and the chosen model (`model`).

## Measured

Share of 40 series of 500 observations given exactly the right number of
changes, for series with none and with one of two standard deviations,
as the lag-1 correlation of the noise grows: 0.98 and 0.98 for
independent noise, 0.98 and 1.00 at 0.5, 0.95 and 0.92 at 0.8. For
`"pelt"` they are 1 and 1, 0.78 and 0.72, 0.07 and 0.10. Shorter series
are harder: with 200 observations and a correlation of 0.6 it was right
in 0.74 of series with no change and 0.78 of those with a clear one,
where `"decafs"` gave 0.99 and 0.86. It is fast: 0.7 seconds for 10,000
observations. The search draws no random numbers.

## References

Cho H, Fryzlewicz P (2024). “Multiple change point detection under
serial dependence: Wild contrast maximisation and gappy Schwarz
algorithm.” *Journal of Time Series Analysis*, **45**(3), 479–494.
[doi:10.1111/jtsa.12722](https://doi.org/10.1111/jtsa.12722) .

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
[`wbsts_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wbsts_wrapper.md)

## Examples

``` r
set.seed(2026)
noise <- as.numeric(arima.sim(list(ar = 0.7), n = 400))
wcm_wrapper(noise)$changepoints                          # no change
#> # A tibble: 0 × 2
#> # ℹ 2 variables: cp <int>, cp_value <dbl>
wcm_wrapper(noise + rep(c(0, 4), each = 200))$changepoints
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   200     1.67
# against a method that takes the noise for independent
nrow(cpt_detect(noise, method = "pelt")$changepoints)
#> [1] 6
```
