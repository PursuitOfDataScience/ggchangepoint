# Sequential change point model wrapper (CPM)

Wraps
[`cpm::processStream()`](https://rdrr.io/pkg/cpm/man/processStream.html)
(Ross, 2015) for distribution-free sequential changepoint detection via
repeated two-sample tests (Mann-Whitney for location, Mood for scale,
Lepage, Kolmogorov-Smirnov and Cramer-von-Mises for general changes, and
parametric Student/Bartlett/GLR variants). Although the engine is
designed for streams, it is run here over the full series in one pass,
mimicking online monitoring with average run length `arl0`.

## Usage

``` r
cpm_wrapper(x, cpm_type = "Mann-Whitney", arl0 = NULL, startup = 20, ...)
```

## Arguments

- x:

  A numeric vector.

- cpm_type:

  Test statistic, passed to
  [`cpm::processStream()`](https://rdrr.io/pkg/cpm/man/processStream.html)
  as `cpmType`. Distribution-free: `"Mann-Whitney"` (location, the
  default), `"Mood"` (scale), `"Lepage"`, `"Kolmogorov-Smirnov"`,
  `"Cramer-von-Mises"`. Parametric: `"Student"`, `"Bartlett"`, `"GLR"`
  (Gaussian), `"Exponential"` (positive data), `"FET"` (Fisher's exact
  test, for 0/1 Bernoulli data, with a smoothing `lambda` passed through
  `...`: `0.1`, cpm's default, or `0.3`). The smoothing puts a change
  late: over 1,000 series whose probability went from 0.2 to 0.7, by 4.9
  observations on average with `0.1` and 1.6 with `0.3`, where `"smuce"`
  was out by 0.1.

- arl0:

  Target in-control average run length (how many observations, on
  average, before a false alarm). cpm ships thresholds only for a fixed
  grid (100, 200, 300, 370, 400, 500, 600, 700, 800, 900, 1000, 2000,
  3000, 4000, 5000, 6000, 7000, 8000, 9000, 10000, 20000, 30000, 40000
  and 50000), and any other value is refused, because the engine answers
  it by printing an error and reporting no changepoints. The grid is the
  same for every `cpm_type`, and 50000 is the ceiling: a long series
  cannot be given an `arl0` proportional to its length indefinitely.

  When `NULL` (the default) it **scales with the series**: the smallest
  grid value of at least \\5n\\, capped at 50000. A sequential test run
  over a whole series raises about \\n / \mathrm{arl0}\\ false alarms,
  so the streaming default of 500 meant 36 changepoints on 10,000
  observations with 4 real ones, and 350 on 100,000; \\5n\\ turned the
  36 into exactly the 4. The expected count is recorded as
  `$diagnostics$expected_false_positives`. Pass `arl0 = 500` for the
  0.5.0 behaviour, and use
  [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
  for genuine streaming, whose default is unchanged.

- startup:

  Number of observations after each restart before monitoring begins.
  Defaults to `20`.

- ...:

  Additional arguments passed to
  [`cpm::processStream()`](https://rdrr.io/pkg/cpm/man/processStream.html).

## Value

A `ggcpt` object. The `changepoints` tibble carries a `detection_time`
column: the index at which the sequential test flagged each change
(always later than the estimated location).

## References

Ross GJ (2015). “Parametric and nonparametric sequential change
detection in R: The cpm package.” *Journal of Statistical Software*,
**66**(3), 1–20.
[doi:10.18637/jss.v066.i03](https://doi.org/10.18637/jss.v066.i03) .

## See also

Other changepoint engines:
[`bcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bcp_wrapper.md),
[`beast_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/beast_wrapper.md),
[`bfast_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bfast_wrapper.md),
[`binsegrcpp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/binsegrcpp_wrapper.md),
[`bocpd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bocpd_wrapper.md),
[`capa_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/capa_wrapper.md),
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
[`wbsts_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wbsts_wrapper.md),
[`wcm_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wcm_wrapper.md)

## Examples

``` r
res <- cpm_wrapper(c(rnorm(100), rnorm(100, 3)))
res$changepoints
#> # A tibble: 1 × 3
#>      cp cp_value detection_time
#>   <int>    <dbl>          <int>
#> 1    99    -1.70            104
```
