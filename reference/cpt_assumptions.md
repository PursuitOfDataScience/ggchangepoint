# Check the assumptions behind a segmentation

A short report on whether the result's assumptions look violated for
this series, what that does to the answer, and what would model it. It
reports and does not act: every automatic correction measured trades
true changepoints for false ones, and which side of that trade matters
is the analyst's decision.

## Usage

``` r
cpt_assumptions(fit, lag = NULL)

# S3 method for class 'ggcpt_assumptions'
print(x, ...)

# S3 method for class 'ggcpt_assumptions'
tidy(x, ...)
```

## Arguments

- fit:

  A `ggcpt` object.

- lag:

  Lag for the Ljung-Box test. Defaults to `10`, or `n / 5` for a short
  series.

- x:

  A `ggcpt_assumptions` object.

- ...:

  Ignored.

## Value

A `ggcpt_assumptions` tibble with one row per check: `component`,
`value`, `flag` (`TRUE` when the check raises a concern), `detail` and
`advice`. The components:

- `residual_dependence`:

  Ljung-Box p-value on the within-segment residuals (and their lag-1
  autocorrelation in `detail`). Flagged below 0.05. Autocorrelated noise
  is the commonest reason for spurious changepoints.

- `scale_sensitivity`:

  the noise standard deviation, flagged when the engine's answer depends
  on the data's units (measured) and the noise is far from unit scale.

- `expected_false_positives`:

  how many changepoints the method is expected to report on this much
  pure noise: `n / arl0` for `cpm`, the target of a
  [`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)
  penalty, and the rate measured in
  [`cpt_null_sizes`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_sizes.md)
  otherwise: on autocorrelated noise if the residuals are
  autocorrelated, on independent noise if not. The table holds each
  method at its default penalty, so for a fit with a penalty or an
  engine argument of your own the answer is `NA`. Flagged above one.

- `count_plausibility`:

  reported changepoints per hundred observations, flagged above one:
  more than `n / 100` is more often misconfiguration than a finding.

- `data_type`:

  what the series looks like (continuous, counts, binary, proportions),
  flagged when a Gaussian cost is fitted to non-Gaussian data.

## See also

[`cpt_report()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_report.md),
which prints this;
[`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md)
for the answer under other noise models.

Other inference:
[`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md),
[`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md),
[`cpt_attribute_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute_event.md),
[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md),
[`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md),
[`cpt_effect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_effect.md),
[`cpt_gof()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gof.md),
[`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md),
[`cpt_null_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_power.md),
[`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md),
[`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md),
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md),
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)

## Examples

``` r
set.seed(1)
ar <- as.numeric(arima.sim(list(ar = 0.7), 300))
cpt_assumptions(cpt_detect(ar, method = "pelt"))
#> ggcpt_assumptions (method: pelt)
#>  ! residual_dependence       Ljung-Box at lag 10; lag-1 autocorrelation 0.54
#>       The residuals are autocorrelated, the commonest cause of spurious
#>       changepoints. cpt_calibrate() finds a penalty that allows for it.
#>       cpt_detect(x, method = "kcp") (0.20 false per series, 1.75 of 2 real
#>       changes found); cpt_detect(x, method = "wcm") (0.55 false per series,
#>       1.70 of 2 real changes found); cpt_detect(x, method = "sn") (0.98
#>       false per series, 1.57 of 2 real changes found)
#>    scale_sensitivity         noise sd 0.717; this engine's cost assumes unit noise
#>  ! expected_false_positives  2 per series of autocorrelated noise (lag-1 correlation 0.7) at n = 300, at the method's default penalty
#>       This method reports changepoints on pure noise of this length.
#>       cpt_calibrate() finds a penalty that does not; cpt_recommend(fit = )
#>       names methods that need no such correction.
#>  ! count_plausibility        4 changepoints in 300 observations (1.33 per hundred)
#>       More than one changepoint per hundred observations is more often a
#>       penalty on the wrong scale or dependent noise than a finding; check
#>       the two rows above.
#>    data_type                 looks continuous; family gaussian
```
