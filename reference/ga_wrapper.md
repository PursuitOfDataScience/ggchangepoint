# Genetic-algorithm wrapper: mean changes under autocorrelated errors

Wraps
[`changepointGA::cptga()`](https://rdrr.io/pkg/changepointGA/man/cptga.html)
and `cptgaisl()`: a genetic algorithm searches over changepoint
configurations for the one that minimises the BIC of a regression on the
segment means whose errors follow an AR(1) process (or an ARMA process
whose orders are chosen with the configuration). That objective does not
decompose over segments, because the error process runs across the
changes, so the exact dynamic programmes behind `"pelt"` and `"fpop"`
cannot optimise it; a stochastic search can. The point is the model: a
series whose noise is autocorrelated is segmented with a model that says
so.

## Usage

``` r
ga_wrapper(
  x,
  errors = c("ar1", "arma"),
  islands = 1,
  min_dist = 2,
  max_order = 2,
  seed = NULL,
  ...
)
```

## Arguments

- x:

  A numeric vector.

- errors:

  The error process: `"ar1"` (default; the engine's `arima_bic`) or
  `"arma"` (`arima_bic_order_pq`: AR and MA orders from 0 to
  `max_order`, chosen by the same search).

- islands:

  Number of island populations. Defaults to 1, a single population
  (`cptga()`); more runs the island model (`cptgaisl()`), which searches
  more widely at a few times the cost.

- min_dist:

  Shortest segment, in observations. Defaults to 2.

- max_order:

  For `errors = "arma"`, the largest AR and MA order considered.
  Defaults to 2.

- seed:

  Optional seed. The search is random, so without one two runs can
  differ. The seed is scoped to the call: the caller's random number
  stream is restored afterwards (the engine's own `seed` argument would
  reset it).

- ...:

  Passed to the engine: `popSize`, `maxgen`, `maxconv`, `pcrossover`,
  `pmutation`, `pchangepoint`, `mmax`, ...

## Value

A `ggcpt` object; `$ar_order` and `$ma_order` hold the error orders the
search chose for `errors = "arma"`.

## What the search costs and what it buys

The engine stops after `maxconv` generations without improvement (5,000
for a single population, 100 migrations for islands), so it is slow
beside the dynamic programmes: in `cpt_runtimes`, 8.4 seconds for 1,000
observations with four changes, and beyond the two-minute limit at
10,000. What the model buys shows in the noise benchmark
(`cpt_noise_benchmark`: changes of two noise standard deviations after
100 and 200 of 300 observations, 10 series per regime): under AR(1)
noise at 0.7 it reported 0.3 false changepoints per series, where the
median of the other 37 engines measured was 3.1 and 29 of them reported
at least one, while finding 1.2 of the two changes; under independent,
heavy-tailed and heteroskedastic noise it found both, with no false
ones. Engine warnings and printed errors about the ARMA fits (a
candidate's likelihood not converging, a non-stationary candidate) are a
normal part of the search and are not passed on.

## References

Li M, Lu Q (2026). “changepointGA: An R package for fast changepoint
detection via genetic algorithms.” *The R Journal*, **18**(4).
<https://journal.r-project.org/articles/RJ-2026-058/>.

Lu Q, Lund R, Lee TCM (2010). “An MDL approach to the climate
segmentation problem.” *The Annals of Applied Statistics*, **4**(1),
299–319. [doi:10.1214/09-AOAS289](https://doi.org/10.1214/09-AOAS289) .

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
set.seed(2026)
e <- as.numeric(arima.sim(list(ar = 0.5), n = 200))
x <- e + c(rep(0, 100), rep(1.5, 100))
ga_wrapper(x, seed = 1)$changepoints
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   103   0.0105
```
