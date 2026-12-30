# What the package promises, against what it delivers

The calibration suite: every guarantee the documentation states that a
simulation can check, with the realised value and its Monte Carlo
standard error. Location intervals and sets are scored for coverage
(conditional on a changepoint landing within 20 positions of the truth,
or, for the start of a change behind an alarm, on the alarm coming after
it), tests and calibrated detectors for how often they report a change
on data without one
([`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md)'s
support test on a series that did not change), monitors for their
in-control run length and for how often they have raised a false alarm
early, and the panel screen and
[`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md)'s
support calls for their false discovery rate.

## Usage

``` r
cpt_calibration
```

## Format

A tibble with one row per guarantee and setting:

- guarantee:

  what is promised, and by which function.

- call:

  the call that was measured.

- setting:

  the data and the options it was measured on.

- kind:

  `"coverage"`, `"size"` (the share of series without a change in which
  one is reported; for
  [`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md),
  the family-wise error over the coordinates that did not change; for
  [`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md),
  the share in which the bound is above the truth), `"run_length"`,
  `"early_alarm"` (the share of streams in control with an alarm by
  observation \\n\\) or `"false_discovery_rate"`.

- nominal:

  the promised value: a confidence level, a test's level, an average run
  length \\b\\ (for the e-detector, a lower bound) or, for an early
  alarm, the most allowed, \\n / b\\.

- realised:

  the measured value.

- mcse:

  its Monte Carlo standard error.

- reps:

  replicates that counted (for coverage, those that detected the
  change).

## Source

`data-raw/calibration.R`.

## Details

Guarantees that claim to survive heavy tails or autocorrelation are
measured there too. Three rows are there to show what goes wrong, not
right:
[`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md)
at a location the data chose (`selection_adjusted = FALSE`),
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)
with `variance = "segment"` on autocorrelated noise, and a CUSUM chart
with a baseline of 20.

## See also

The calibration article on the package website,
<https://pursuitofdatascience.github.io/ggchangepoint/articles/calibration.html>.

Other measurement tables:
[`cpt_data_types`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_data_types.md),
[`cpt_invariances`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_invariances.md),
[`cpt_noise_benchmark`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_noise_benchmark.md),
[`cpt_null_sizes`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_sizes.md),
[`cpt_runtimes`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_runtimes.md)

## Examples

``` r
cpt_calibration[, c("call", "nominal", "realised", "mcse")]
#> # A tibble: 65 × 4
#>    call                                                  nominal realised   mcse
#>    <chr>                                                   <dbl>    <dbl>  <dbl>
#>  1 "cpt_detect(x, method = \"strucchange\")"                0.95   0.953  0.0047
#>  2 "cpt_detect(x, method = \"smuce\", alpha = 0.05)"        0.95   1      0.0005
#>  3 "cpt_confint(cpt_detect(x), method = \"bootstrap\")"     0.95   0.968  0.0056
#>  4 "cpt_test_at(x, when = 51)"                              0.05   0.0395 0.0044
#>  5 "cpt_test_at(x, when = 51, family = \"poisson\")"        0.05   0.038  0.0043
#>  6 "cpt_test_at(x, when = 51, family = \"binomial\")"       0.05   0.0295 0.0038
#>  7 "cpt_test_at(x, when = 51, family = \"exponential\")"    0.05   0.059  0.0053
#>  8 "cpt_test_at(x, when = 51, family = \"l1\")"             0.05   0.0485 0.0048
#>  9 "cpt_test_at(x, when = 51, window = 5)"                  0.05   0.048  0.0048
#> 10 "cpt_test_null(x)"                                       0.05   0.0355 0.0041
#> # ℹ 55 more rows
```
