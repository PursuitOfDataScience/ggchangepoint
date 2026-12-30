# What an empty answer could have detected

When a detection comes back empty, the useful question is whether a
change of the size you care about would have been found. This runs
[`cpt_min_detectable()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_min_detectable.md)
at the fit's own length, method, penalty, engine arguments and
constraints, with the noise level estimated from the series, and reports
the smallest shift detected with the requested power: changes smaller
than that could well be there and missed. A fit made with `min_effect`
drops small changes whatever the evidence for them, so it is asked the
same way.

## Usage

``` r
cpt_null_power(fit, power = 0.8, n_sim = 50, seed = NULL, ...)

# S3 method for class 'ggcpt_null_power'
print(x, ...)

# S3 method for class 'ggcpt_null_power'
tidy(x, ...)
```

## Arguments

- fit:

  A `ggcpt` object (usually one with no changepoints; it works for any).

- power:

  Target power. Defaults to `0.8`.

- n_sim:

  Simulations per power evaluation. Defaults to `50`.

- seed:

  Optional seed, scoped to this call.

- ...:

  Further arguments for
  [`cpt_min_detectable()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_min_detectable.md).

- x:

  A `ggcpt_null_power` object.

## Value

A `ggcpt_null_power` list with `n`, `sigma` (the noise level used),
`jump` (the smallest detectable change, in the data's units), `jump_sd`
(the same in noise standard deviations), `change_in` (the fit's change
type, which sets what `jump` measures: a shift in the mean, a rise in
the standard deviation, both, or a trend, as
[`cpt_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_power.md)
defines them), `power`, `method` and `constant` (`TRUE` when the series
has no variation, in which case nothing is simulated). With
[`print()`](https://rdrr.io/r/base/print.html) and
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) methods. A
formula fit is refused: the simulation has no covariates to draw.

## Details

The simulated change is half way along the series, or half way along the
widest window of a fit made with `within`. Changepoints held `fixed` are
not simulated. A series with gaps is simulated at its number of observed
values.

## See also

Other inference:
[`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md),
[`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md),
[`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md),
[`cpt_attribute_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute_event.md),
[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md),
[`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md),
[`cpt_effect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_effect.md),
[`cpt_gof()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gof.md),
[`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md),
[`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md),
[`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md),
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md),
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)

## Examples

``` r
# \donttest{
set.seed(1)
fit <- cpt_detect(rnorm(100), method = "pelt")
cpt_null_power(fit, n_sim = 20, seed = 1)
#> ggcpt_null_power (method: pelt, n = 100)
#> At this length and noise level (sd 0.961), a single shift of about 1.09 (1.13 sd) is
#> detected with power 0.8. A smaller change could be present and missed.
# }
```
