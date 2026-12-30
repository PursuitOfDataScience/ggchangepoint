# How many changes are certain

A lower confidence bound on the number of changes in a series: the
smallest number compatible with the data, whatever their distribution.
It uses no model, no penalty and no noise estimate, so it is the number
to set beside a detector's answer when someone asks how many of its
changepoints would survive scrutiny.

## Usage

``` r
cpt_count_bound(x, level = 0.95, score = c("location", "both"), seed = NULL)

# S3 method for class 'ggcpt_count_bound'
print(x, ...)

# S3 method for class 'ggcpt_count_bound'
tidy(x, ...)

# S3 method for class 'ggcpt_count_bound'
glance(x, ...)

# S3 method for class 'ggcpt_count_bound'
autoplot(object, ...)
```

## Arguments

- x:

  A numeric vector or time series, or a `ggcpt` fit: then its number of
  changepoints is set beside the bound.

- level:

  Confidence level. Defaults to `0.95`: the bound exceeds the true
  number of changes in at most 5% of series.

- score:

  What counts as a change: `"location"` (the default), a stretch whose
  values are higher or lower than before, or `"both"`, location or
  spread, at some cost in power for location.

- seed:

  Seed for breaking ties between equal observations, which is done at
  random. Without ties the answer does not depend on it.

- ...:

  Ignored.

- object:

  A `ggcpt_count_bound` object.

## Value

A `ggcpt_count_bound` object: a list with `bound`, `level`, `p_values`
(a tibble with the p-value of "there are exactly this many changes",
`n_changes`, `p_value` and `ruled_out`, up to the bound), `score`, `n`,
and `method` and `n_reported` from the fit, if one was given.
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns
`p_values`,
[`glance()`](https://generics.r-lib.org/reference/glance.html) one row,
and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the p-values against the number of changes.

## Details

The only assumption is that observations between two changes are
exchangeable: their order carries no information. Independent
observations with one distribution are, whatever that distribution,
heavy tails and counts included. Autocorrelated observations are not,
and the bound is then too high; a warning of class
`ggchangepoint_dependence` says when the series looks like that.

The bound says how many changes there are, not where. It is a lower
bound: changes too small, or too close to one another, to be certain
about are not counted, so a detector that reports more is not thereby
wrong.

Changes are looked for on a grid of about 100 steps, and the few
observations between two grid points where a change could lie are left
out, so the guarantee does not depend on the grid.

## How often it is wrong

In 2,000 series of 200 observations without a change, the 95% bound was
above zero in 4.0% of them for Gaussian noise, 4.2% for Student t noise
with two degrees of freedom, 4.0% for Cauchy noise and 4.6% for Poisson
counts with many ties
([`cpt_calibration`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibration.md)).
With three changes of two standard deviations in Gaussian noise it was
above three in 0.6% and equal to three in 96%.

## References

Hore R, Ramdas A (2026). “Distribution-free inference on the number of
changepoints.” *arXiv preprint arXiv:2609.08234*.
[doi:10.48550/arXiv.2609.08234](https://doi.org/10.48550/arXiv.2609.08234)
.

## See also

[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)
for a test of no change at all,
[`cpt_stability()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_stability.md)
for which of a fit's changepoints come back on resampled data.

Other inference:
[`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md),
[`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md),
[`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md),
[`cpt_attribute_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute_event.md),
[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md),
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
x <- c(rnorm(40), rnorm(40, 3), rnorm(40))
cpt_count_bound(x)
#> ggcpt_count_bound (n = 120)
#> At least 2 changes in level (95% confidence).
cpt_count_bound(cpt_detect(x, method = "pelt"))
#> ggcpt_count_bound (n = 120)
#> At least 2 changes in level (95% confidence).
#> `pelt` reports 2: none beyond what is certain.
```
