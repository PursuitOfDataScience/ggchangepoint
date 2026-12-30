# Confidence intervals for changepoint locations

Answers "where could this changepoint be?" for any result, and says
which of five routes it used. `show_ci = TRUE` in
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
works only for the handful of engines that ship intervals of their own;
this generic covers the rest, and (because the five routes mean
genuinely different things) reports the provenance in a `source` column
rather than presenting them as interchangeable.

## Usage

``` r
cpt_confint(
  object,
  level = 0.95,
  method = c("auto", "native", "nsp", "bootstrap", "posterior", "conformal"),
  B = 200,
  seed = NULL,
  score = "auto",
  ...
)
```

## Arguments

- object:

  A `ggcpt` object, or a
  [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
  that has raised alarms (see the section on alarms).

- level:

  Confidence/credible level. Defaults to `0.95`. Honoured by the routes
  that compute an interval (`"conformal"`, `"bootstrap"`, `"posterior"`
  and `"nsp"`) and **ignored by** `"native"`, which reports the interval
  the engine already computed. The `level` column says at which level
  that was: `1 - alpha` for SMUCE and HSMUCE, so 0.5 at their default,
  and 0.95 for the others unless the fit was asked for another
  (`conf_level`). `method = "auto"` takes the native interval whenever
  there is one, and warns when you asked for a level it does not have.
  To choose the level yourself, name a computing route.

- method:

  Which route to use:

  `"auto"`

  :   (default) native if the engine supplied intervals, else posterior
      if it supplied one, else conformal where the change is one between
      exchangeable segments (a change in mean, variance, both, or
      distribution), else bootstrap.

  `"native"`

  :   the engine's own `ci_lower`/`ci_upper` (SMUCE/HSMUCE simultaneous
      confidence sets, strucchange break-date intervals, segmented
      breakpoint intervals, mcp posterior intervals, bfast break
      confidence intervals, and `taylor`'s bootstrap confidence limits).
      The engines that supply them are the ones
      [`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
      marks in its `ci` column; `nsp` is marked there too but is
      reported under its own provenance below, because its regions are
      not intervals around an estimate.

  `"nsp"`

  :   Narrowest Significance Pursuit regions computed on the same series
      and matched to the changepoints. These are *not* intervals around
      an estimate (see
      [`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md)),
      but they are the strongest guarantee available, so the mapping is
      reported as `source = "nsp_region"` and a changepoint in no region
      gets `NA`.

  `"bootstrap"`

  :   within-segment residual resampling (the
      [`cpt_stability()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_stability.md)
      scheme; counts, waiting times and 0/1 outcomes are resampled as
      observed), re-running the detector and taking quantiles of the
      re-detected location. Model-agnostic and available for every
      engine; it measures the sampling variability of the *procedure*,
      conditional on the fitted segmentation, and it is not exact.

  `"conformal"`

  :   a distribution-free confidence set (CONCH, Hore and Ramdas 2026).
      Each changepoint is examined in its window between the
      neighbouring changepoints; every candidate split of the window is
      tested by permuting the observations within each side of it, and
      the candidates that survive at `1 - level` form a set that
      contains the true location with probability at least `level`,
      whatever the distribution of the data, provided the observations
      within each segment are exchangeable (independent and identically
      distributed is the usual case) and the window holds one change. It
      needs no re-run of the detector, so it serves results built with
      [`as_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_ggcpt.md)
      and registered methods too. The set need not be contiguous:
      `ci_lower` and `ci_upper` are its hull and `set_size` counts its
      members, and the p-value of every candidate is attached as the
      `"profile"` attribute. The score matches what changed: a mean
      shift, a variance change, both, or a rank statistic for a change
      in distribution; summed over coordinates for a multivariate
      result. `score` replaces it. `B` sets the number of permutations
      per candidate.

  `"posterior"`

  :   a credible interval from the engine's posterior
      changepoint-probability profile (`bcp`, `beast`): the narrowest
      *contiguous* set of positions around the estimate holding `level`
      of the posterior changepoint mass in that changepoint's window,
      where the window is bounded by the neighbouring changepoints so
      two of them cannot claim the same mass twice.

      Expect these to be wide, and read the width as a statement about
      the profile rather than about the location. Both supplying engines
      put roughly two-thirds of the window's mass at the estimate itself
      and spread the remaining third as a thin floor across every other
      position, so reaching a high `level` means swallowing that floor.
      Measured on a 200-point series with one clean change:
      `level = 0.5` gives a width of 0 (the mode alone holds more than
      half), `0.8` gives 72 (bcp) and 91 (beast), and `0.95` gives 166
      and 187, which is 83% and 94% of the series. The requested level
      *is* delivered in each case; what a wide interval says is that the
      posterior did not localise the change, not that the location is
      uncertain by that much. `cpt_confint()` warns when an interval
      covers more than half its window, for exactly that reason.

- B:

  Bootstrap replicates for `method = "bootstrap"`, and permutations per
  candidate split for `method = "conformal"`. Defaults to `200`.

- seed:

  Optional seed (bootstrap and NSP are both random). The seed is scoped
  to this call: `.Random.seed` is saved and restored, so a seeded call
  inside a simulation loop does not pin the loop's own stream.

- score:

  What the conformal set measures a change by. Any choice covers; a good
  one is shorter. `"auto"` (default) takes what the result says changed.
  `"rank"` compares ranks (Peng, Wu, Yan, Shen and Zhang, 2026), which
  outliers and transformations of the data do not move: on t noise with
  two degrees of freedom and a change of two units its sets held 9
  positions on average against 55 for `"mean"`, and on Gaussian noise
  both held 3. `"mean"`, `"var"` and `"meanvar"` are the Gaussian ones.
  Or a function of your own: given the observations of a window in order
  (a vector, or a matrix with one row each), it returns one number per
  split, the evidence for a change after the first, second, ... and last
  but one of them.

- ...:

  Passed to
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  on the bootstrap replicates, or to
  [`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md).
  For a monitor, `after` (how many observations after each alarm to use,
  default `50`) and `alarm` (which rows of
  [`alarms`](https://pursuitofdatascience.github.io/ggchangepoint/reference/alarms.md)`(object)`,
  default all).

## Value

A tibble with one row per changepoint: `cp`, `ci_lower`, `ci_upper`,
`level`, `source`, plus `cp_index`/`ci_lower_index`/`ci_upper_index` on
the original scale when the result carries a time index, and
`n_replicates` for `method = "bootstrap"` (how many replicates actually
contributed a draw for that changepoint), and `set_size` for
`method = "conformal"` (how many locations the confidence set holds; an
empty set has `NA` bounds and warns, because no single change between
exchangeable segments fits that window). `method = "nsp"` returns `NA`
bounds for a changepoint that falls in no region, which is a finding
rather than a failure.

For a monitor, one row per alarm on the monitor's own clock: `alarm`,
`cp` (the best estimate of the last observation before the change, with
the data after the alarm included), `ci_lower`, `ci_upper`, `level`,
`source` (`"sequential"`), `set_size` and `n_after` (how many
observations after the alarm were used). A `0` means a change as old as
the monitoring.

## How well these cover

Measured with
[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md)
at a level of 0.95, on 1,024 series of 200 observations with one change
after the hundredth, located by `pelt` unless another method is named.
In brackets the mean width, in observations.

- A shift of three noise standard deviations: conformal 0.954 (0.5),
  bootstrap 0.977 (2.3), NSP 0.999 (15.6), strucchange's own interval
  0.994 (3.7), SMUCE's 0.996 (3.2, although its level is 0.5), and the
  posterior of bcp 1.000 (157), for the reason given above.

- A shift of one: conformal 0.951 (16.9), bootstrap 0.947 (26.6).

- A shift of two in \\t_3\\ noise: conformal 0.945 (3.0), bootstrap
  0.951 (4.9).

- A shift of two in noise with an autocorrelation of 0.3: conformal
  0.924 (3.1), bootstrap 0.895 (5.8).

- Counts with a mean of 3, then 6: conformal 0.959 (7.2), bootstrap
  0.959 (11.9).

- Waiting times with a mean of 1, then 3: conformal 0.969 (36.9),
  bootstrap 0.922 (21.8).

- 0/1 outcomes with a probability of 0.2, then 0.7, located by
  `fastcpd`: conformal 0.974 (14.6), bootstrap 0.810 (27.9).

With independent observations the conformal set keeps its level
throughout, and what separates the routes is the width. The bootstrap
keeps it, or comes close, where the method is centred on the change: a
method that puts it late, as `fastcpd` does for outcomes, puts it later
again in every replicate. Both routes that resample single observations
fall short under autocorrelation, which
[`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md)
checks for.

## When did the change behind an alarm start?

For a monitor, each alarm gets a confidence set for the start of its
change. An interval computed as if the alarm had been a fixed end of the
sample does not cover, because the alarm chose when to stop looking. The
set of Saha and Ramdas (2026) used here does, whatever the distribution
of the data, when the observations before the change are exchangeable
and so are those after it. A start is kept unless one of two tests
rejects it: that the observations after it are exchangeable, and that
those before it are (the baseline included). Each test bets on the ranks
of the observations as they are met going away from the start, and never
accumulates 1 / a times its stake with a probability of more than a, at
any time (Ville's inequality). `alpha` is split between the two and
reduced by the chance that a false alarm would have come first, about
\\(1 - 1/b)^t\\ for a run length of \\b\\ after \\t\\ observations.
Nothing is random. Tied values share their mid-rank.

At the alarm itself the data after the change are few and the set is
wide. It narrows as they arrive, so the `after` observations that
followed the alarm are used too, up to the next alarm's change. Measured
on a shift of one standard deviation after 150 observations, with a
CUSUM: median widths of 89, 30 and 25 at 25, 50 and 100 observations
after the alarm for normal data, 28, 21 and 20 for \\t_3\\ data; for two
standard deviations 12, 10 and 9. It contained the true start in 98% or
more of the series in every case, at a level of 95%.

## References

Hore R, Ramdas A (2026). “Conformal changepoint localization.”
*Biometrika*, asag074.
[doi:10.1093/biomet/asag074](https://doi.org/10.1093/biomet/asag074) .

Peng C, Wu M, Yan Q, Shen Z, Zhang J (2026). “ARC: Augmented-Rank
Conformalization for changepoint localization: finite-sample validity
and distribution-robust efficiency.” *arXiv preprint arXiv:2608.08424*.
[doi:10.48550/arXiv.2608.08424](https://doi.org/10.48550/arXiv.2608.08424)
.

Saha A, Ramdas A (2026). “Distribution-free changepoint localization
after sequential change detection.” *arXiv preprint arXiv:2606.01256*.
[doi:10.48550/arXiv.2606.01256](https://doi.org/10.48550/arXiv.2606.01256)
.

## See also

[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md),
which measures how often each route covers;
[`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md),
[`cpt_stability()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_stability.md),
[`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md).

## Examples

``` r
set.seed(2026)
x <- c(rnorm(80), rnorm(80, 4))
fit <- cpt_detect(x, method = "pelt")
cpt_confint(fit, method = "conformal", B = 50, seed = 1)
#> # A tibble: 1 × 6
#>      cp ci_lower ci_upper level source    set_size
#>   <int>    <int>    <int> <dbl> <chr>        <int>
#> 1    80       80       80  0.95 conformal        1
cpt_confint(fit, method = "conformal", score = "rank", B = 50, seed = 1)
#> # A tibble: 1 × 6
#>      cp ci_lower ci_upper level source    set_size
#>   <int>    <int>    <int> <dbl> <chr>        <int>
#> 1    80       80       80  0.95 conformal        1
# a score of your own: the difference of the medians on the two sides
medians <- function(x) {
  vapply(seq_len(length(x) - 1), function(k) {
    abs(median(x[1:k]) - median(x[(k + 1):length(x)])) *
      sqrt(k * (length(x) - k))
  }, numeric(1))
}
short <- cpt_detect(x[66:95], method = "pelt")
cpt_confint(short, method = "conformal", score = medians, B = 20, seed = 1)
#> # A tibble: 1 × 6
#>      cp ci_lower ci_upper level source    set_size
#>   <int>    <int>    <int> <dbl> <chr>        <int>
#> 1    15       11       22  0.95 conformal       11
cpt_confint(fit, method = "bootstrap", B = 25, seed = 1)
#> # A tibble: 1 × 6
#>      cp ci_lower ci_upper level source    n_replicates
#>   <int>    <int>    <int> <dbl> <chr>            <int>
#> 1    80       80       80  0.95 bootstrap           25

# when did the change behind an alarm start?
mon <- cpt_monitor("cusum", baseline = rnorm(100))
mon <- cpt_update(mon, c(rnorm(80), rnorm(80, 2)))
cpt_confint(mon)
#> Warning: No start of the change behind the alarm(s) at 58 is consistent with one change between two exchangeable stretches at level 0.95, so the set is empty and the bounds are NA. That is evidence of a second change nearby, a trend, or dependent noise, not a precise start.
#> # A tibble: 2 × 8
#>   alarm    cp ci_lower ci_upper level source     set_size n_after
#>   <int> <int>    <int>    <int> <dbl> <chr>         <int>   <int>
#> 1    58    NA       NA       NA  0.95 sequential        0      50
#> 2   157   108      108      116  0.95 sequential        8       3
```
