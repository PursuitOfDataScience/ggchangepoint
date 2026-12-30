# NSP wrapper: Narrowest Significance Pursuit

Wraps the nsp package (Fryzlewicz 2024). NSP inverts the usual framing
of post-selection inference: rather than estimating changepoint
locations and then asking whether they are real, it returns a set of
*intervals*, each of which contains at least one changepoint, with the
guarantee holding *globally* across all intervals simultaneously at
level `alpha`. The guarantee is exact and finite-sample, and the
self-normalised and autoregressive variants keep it under heavy tails,
heteroscedasticity and serial dependence.

## Usage

``` r
nsp_wrapper(
  x,
  alpha = 0.1,
  variant = c("poly", "selfnorm", "ar", "tvreg"),
  change_in = c("mean", "slope"),
  deg = NULL,
  M = 1000,
  covariates = NULL,
  ord = 1,
  seed = NULL,
  ...
)
```

## Arguments

- x:

  A numeric vector.

- alpha:

  Global significance level: with probability at least \\1 - \alpha\\,
  *every* returned interval contains a changepoint. Defaults to `0.1`.

- variant:

  Which NSP procedure to run:

  `"poly"`

  :   (default)
      [`nsp::nsp_poly()`](https://rdrr.io/pkg/nsp/man/nsp_poly.html):
      piecewise polynomial signal, Gaussian noise of constant variance.

  `"selfnorm"`

  :   [`nsp::nsp_poly_selfnorm()`](https://rdrr.io/pkg/nsp/man/nsp_poly_selfnorm.html):
      self-normalised, for heavy tails and heteroscedasticity. Slower.

  `"ar"`

  :   [`nsp::nsp_poly_ar()`](https://rdrr.io/pkg/nsp/man/nsp_poly_ar.html):
      autoregressive noise of order `ord`.

  `"tvreg"`

  :   [`nsp::nsp_tvreg()`](https://rdrr.io/pkg/nsp/man/nsp_tvreg.html):
      a general linear model whose coefficients change; requires
      `covariates`.

- change_in:

  `"mean"` (a piecewise-constant signal, `deg = 0`) or `"slope"`
  (piecewise linear, `deg = 1`). Ignored when `deg` is given explicitly,
  and when `variant = "tvreg"` (which takes its model from
  `covariates`).

- deg:

  Degree of the piecewise polynomial. Derived from `change_in` when
  `NULL`.

- M:

  Number of intervals drawn. Defaults to `1000`; the engine's own
  default.

- covariates:

  A design matrix for `variant = "tvreg"`, with one row per observation.

- ord:

  AR order for `variant = "ar"`. Defaults to `1`.

- seed:

  Optional seed. NSP draws random intervals, so a run is reproducible
  only with one. The seed is scoped to this call: `.Random.seed` is
  saved and restored, so a seeded call inside a simulation loop does not
  pin the loop's own stream.

- ...:

  Additional arguments passed to the underlying nsp function.

## Value

A `ggcpt` object with a populated `regions` slot.

## What `cp` means here, and what it does not

NSP produces no point estimates. This wrapper still fills the `cp`
column (with the *midpoint* of each interval) because every downstream
consumer in the package
([`augment()`](https://generics.r-lib.org/reference/augment.html),
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md),
[`cpt_consensus()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_consensus.md),
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html))
is built on that column, and a result with an empty `cp` would silently
score as "found nothing". The midpoint is **not** an estimate of the
changepoint location and must not be reported as one: the interval is
the inferential object. The result therefore

- carries the intervals in a `regions` slot, read with
  [`cpt_regions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regions.md);

- marks itself, so [`print()`](https://rdrr.io/r/base/print.html) says
  the `cp` column is a midpoint and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  shades the bands by default;

- adds a `cp_source` column reading `"region_midpoint"` to the
  changepoints tibble.

## References

Fryzlewicz P (2024). “Narrowest significance pursuit: inference for
multiple change-points in linear models.” *Journal of the American
Statistical Association*, **119**(546), 1633–1646.
[doi:10.1080/01621459.2023.2211733](https://doi.org/10.1080/01621459.2023.2211733)
.

## See also

[`cpt_regions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regions.md),
[`geom_cpt_region()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_region.md),
[`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md).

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
x <- c(rnorm(100), rnorm(100, 4))
fit <- nsp_wrapper(x, M = 100, seed = 1)
cpt_regions(fit)
#> # A tibble: 1 × 4
#>   start   end length value
#>   <int> <int>  <int> <dbl>
#> 1    96   105     10  4.54
ggplot2::autoplot(fit)
```
