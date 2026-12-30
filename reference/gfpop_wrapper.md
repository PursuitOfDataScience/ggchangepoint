# gfpop wrapper: optimal partitioning under a graph of allowed changes

Wraps [`gfpop::gfpop()`](https://rdrr.io/pkg/gfpop/man/gfpop.html)
(Runge et al. 2023): an exact penalised search for changes in mean, in
which a graph says which changes are allowed. That is how a segmentation
is told that the level only rises (`graph = "isotonic"`), that rises and
falls alternate, as in a series of peaks (`"updown"`), or that a change
smaller than `gap` is no change at all (`"relevant"`); and with a finite
`robust_k` the cost is the biweight loss, so a single outlier cannot buy
itself a segment. `family` changes what is searched for: the rate of
counts or of waiting times, or the variance; and with `decay` below one
a segment falls towards zero instead of staying level, which is the
shape of a calcium trace or of a drug washing out.

## Usage

``` r
gfpop_wrapper(
  x,
  graph = c("std", "isotonic", "updown", "relevant"),
  penalty = NULL,
  gap = 0,
  robust_k = Inf,
  standardise = TRUE,
  family = c("gaussian", "poisson", "exponential", "variance"),
  decay = 1,
  ...
)
```

## Arguments

- x:

  A numeric vector.

- graph:

  The constraint: `"std"` (default, none: ordinary optimal
  partitioning), `"isotonic"` (every change is upward), `"updown"`
  (upward and downward changes alternate) or `"relevant"` (every change
  is at least `gap` in size).

- penalty:

  Penalty per changepoint, on the scale of the standardised series (see
  `standardise`). Defaults to the MBIC value
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  resolves for a series of this length, so the wrapper and the
  dispatcher agree.

- gap:

  Smallest allowed change, in the series' own units. Used by
  `"relevant"` (required to be positive there), and by `"isotonic"` and
  `"updown"` as the smallest rise or fall. Defaults to 0.

- robust_k:

  Threshold of the biweight loss in noise standard deviations: a
  residual larger than this costs no more than one of this size, so an
  outlier does not pull a segment's level towards it. Defaults to `Inf`,
  the plain Gaussian cost; 3 is a common choice.

- standardise:

  Divide the series by its noise standard deviation (estimated from
  first differences, which a change barely moves) before the search.
  Defaults to `TRUE`, which makes the penalty, the gap and the biweight
  threshold mean the same thing on any scale; with `FALSE` the penalty
  is on the series' own squared units, as the engine takes it.

- family:

  The cost: `"gaussian"` (default) for a change in mean, `"poisson"` for
  counts, `"exponential"` for waiting times, or `"variance"` for a
  change in spread around a constant mean
  (`cpt_detect(change_in = "var")`). The penalty is on the same scale
  for all of them, twice the log-likelihood. For counts more variable
  than Poisson,
  [`cpt_calibrate`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)`(x, "gfpop", family = "poisson")`
  finds the penalty that allows for it.

- decay:

  Factor by which a segment's level shrinks from one observation to the
  next, for example `0.95`. Defaults to `1`: a constant level. Below
  one, a change is a jump off the decaying curve, so
  `graph = "isotonic"` finds the upward jumps only. For `"gaussian"` and
  `"poisson"`; zero must mean nothing, since that is where a segment
  decays to.

- ...:

  Passed to [`gfpop::gfpop()`](https://rdrr.io/pkg/gfpop/man/gfpop.html)
  (`weights`).

## Value

A `ggcpt` object whose `data` carries the fitted (constrained) levels as
`fitted`.

## What the constraints do to an answer

A constraint changes the question, so it can change the answer in ways
that look strange until the constraint is remembered. Under
`"isotonic"`, a fall cannot be a change, so a series that rises and then
falls back is fitted with the rise and a level between the two (the
fitted signal, `autoplot(fit, show_fit = TRUE)`, shows it). Under
`"relevant"`, a real change smaller than `gap` cannot be fitted
directly, and the search may pass through a short intermediate segment
to make two allowed jumps instead of one forbidden one. The fitted
levels are the engine's constrained (and, with `robust_k`, robust)
estimates, which is why this method populates the fitted signal.

## The robust loss, measured

In the noise benchmark (`cpt_noise_benchmark`: changes of two noise
standard deviations after 100 and 200 of 300 observations, 10 series per
regime), the Gaussian cost reported 2.9 false changepoints per series
under \\t_3\\ noise and 7.3 under heteroskedastic noise; with
`robust_k = 3`, 0.1 and 0.2, still finding both changes under \\t_3\\
noise. Under AR(1) noise at 0.7, 11.5 against 1.7: the loss helps there
too, but it is not a model of the dependence (see
[`ga_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ga_wrapper.md)
for one).

## References

Runge V, Hocking TD, Romano G, Afghah F, Fearnhead P, Rigaill G (2023).
“gfpop: An R Package for Univariate Graph-Constrained Change-Point
Detection.” *Journal of Statistical Software*, **106**(6), 1–39.
[doi:10.18637/jss.v106.i06](https://doi.org/10.18637/jss.v106.i06) .

Jewell SW, Hocking TD, Fearnhead P, Witten DM (2020). “Fast nonconvex
deconvolution of calcium imaging data.” *Biostatistics*, **21**(4),
709–726.
[doi:10.1093/biostatistics/kxy083](https://doi.org/10.1093/biostatistics/kxy083)
.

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
x <- c(rnorm(100), rnorm(100, 3), rnorm(100, 1))
x[c(50, 250)] <- c(12, -10)
# two outliers buy themselves segments under the Gaussian cost...
gfpop_wrapper(x)$changepoints$cp
#> [1]  49  50 100 197 249 250
# ...and not under the biweight loss
gfpop_wrapper(x, robust_k = 3)$changepoints$cp
#> [1] 100 200
# a level that can only rise
fit <- gfpop_wrapper(cumsum(rnorm(300, 0.02)), graph = "isotonic")
ggplot2::autoplot(fit, show_fit = TRUE)

# doses that wash out by 5% per observation
level <- c(8 * 0.95^(0:59), 12 * 0.95^(0:89))
doses <- gfpop_wrapper(level + rnorm(150, 0, 0.5), decay = 0.95)
ggplot2::autoplot(doses, show_fit = TRUE)
```
