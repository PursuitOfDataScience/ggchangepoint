# Test for a change at a date fixed in advance

The question behind most applied changepoint work: the policy took
effect on 1 March, the plant was retooled in week 14, the drug was
approved in Q2. *Did anything change then?* Because the date was chosen
before looking at the data, this is an ordinary two-sample comparison at
a fixed split and needs no adjustment for selection: the p-value means
what it says.

## Usage

``` r
cpt_test_at(
  x,
  when,
  window = 0,
  change_in = c("mean", "var", "meanvar", "distribution"),
  family = c("gaussian", "poisson", "binomial", "exponential", "l1"),
  span = NULL,
  index = NULL,
  data = NULL,
  level = 0.95,
  B = 999,
  seed = NULL,
  variance = c("segment", "longrun", "selfnorm")
)

# S3 method for class 'ggcpt_test_at'
print(x, ...)

# S3 method for class 'ggcpt_test_at'
tidy(x, ...)
```

## Arguments

- x:

  A numeric series (a vector, `ts`, `zoo` and so on), a `ggcpt` fit (its
  series and index are used), or a formula with `data` for a break in a
  regression (a Chow test of every coefficient; an
  [`offset()`](https://rdrr.io/r/stats/offset.html) is taken off the
  response first).

- when:

  When the change took effect: the **first observation of the new
  regime**, as a position or a value of the series' index (a date; for a
  numeric index such as a `ts`'s years, a number outside `1..n` is read
  as an index value). A detected changepoint `cp` (the last observation
  of the old regime) corresponds to `when = cp + 1`. That is the
  mapping, not a recipe: a date the data chose is not fixed in advance,
  and testing it this way rejects on about half of all series with no
  change in them. When `x` is a fit and `when` is one of its own
  changepoints the call warns (class `ggchangepoint_selected_when`) and
  reports `selection_adjusted = FALSE`. If the date really was fixed
  beforehand and the method found the same one, pass the series instead
  of the fit; for the fit's own changepoints see
  [`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md).

- window:

  Allow the change anywhere within `window` observations either side of
  `when`. The statistic is then the largest over the window and its
  p-value comes from a permutation distribution of that maximum, which
  pays for the search. Defaults to `0`: the date is exact.

- change_in:

  What to test: `"mean"` (the default), `"var"`, `"meanvar"` or
  `"distribution"`. Does not apply to a formula, whose test is of the
  regression coefficients.

- family:

  For `change_in = "mean"`: `"gaussian"` (a Welch t-test, the default),
  `"poisson"` (an exact test of two rates), `"binomial"` (Fisher's exact
  test of two proportions), `"exponential"` (an exact F test of two
  rates) or `"l1"` (a Wilcoxon rank-sum test, robust to outliers).

- span:

  Optional number of observations each side of the split to compare.
  Defaults to all of them; a span keeps a change elsewhere in a long
  series out of the comparison.

- index:

  Optional time index when `x` is a bare series. With a formula, a
  column of `data` (its name, bare or quoted) or a vector with one value
  per row.

- data:

  A data frame, for formula input.

- level:

  Confidence level for the interval on the change.

- B:

  Permutations (or simulated series) for `window > 0`. Defaults to
  `999`.

- seed:

  Optional seed for them, scoped to this call.

- variance:

  How the noise around the two means is measured, for a change in the
  mean of Gaussian data. `"segment"` (the default) is Welch's t-test,
  for independent observations. `"longrun"` allows for autocorrelation:
  the standard error and the degrees of freedom are corrected by the
  ratio of the long-run variance to the plain one, from an
  autoregression fitted to the residuals. `"selfnorm"` estimates
  neither: the difference is divided by the variability of the
  cumulative sums on each side (Shao and Zhang, 2010). See
  [`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md),
  which has the same choice.

- ...:

  Ignored.

## Value

A `ggcpt_test_at` tibble with one row: `when`, `cp` (the last
observation before it, in the package's convention) and `cp_index`,
`window`, `estimate` (the change: a difference in means, a ratio of
rates or variances), `conf_low`, `conf_high`, `statistic`, `p_value`,
`n_before`, `n_after`, `method`, `selection_adjusted` (whether the
p-value is honest about how the location was chosen: `TRUE` unless
`when` is the fit's own changepoint, because the location was not chosen
from the data and a window's search is paid for by the permutation) and
`interval_adjusted` (the same for the interval: `FALSE` with
`window > 0`, where the estimate and its interval are the ordinary
two-sample ones at the split that looked best, so they overstate the
change).

## Autocorrelated observations

Daily or monthly measurements usually resemble their neighbours, and a
test for independent ones then rejects far too often: the default did on
33% of series with no change at a nominal 5%, for noise with a lag-one
correlation of 0.6 and 100 observations. The call warns (class
`ggchangepoint_dependence`) when the residuals around the two means look
like that. `variance = "longrun"` rejected on 6% of the same series and
`"selfnorm"` on 7%. With `window > 0` their p-value compares the largest
statistic over the window with its distribution in simulated independent
series, since permuting the observations would destroy the dependence
the test is there to respect.

## References

Shao X, Zhang X (2010). “Testing for change points in time series.”
*Journal of the American Statistical Association*, **105**(491),
1228–1240.
[doi:10.1198/jasa.2010.tm10103](https://doi.org/10.1198/jasa.2010.tm10103)
.

## See also

[`cpt_attribute_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute_event.md)
for the mirror question (was a detected change the event you know
about?),
[`cpt_effect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_effect.md).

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
[`cpt_null_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_power.md),
[`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md),
[`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md),
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)

## Examples

``` r
set.seed(1)
dates <- as.Date("2026-01-01") + 0:119
x <- c(rnorm(60), rnorm(60, 0.8))
cpt_test_at(x, when = as.Date("2026-03-02"), index = dates)
#> ggcpt_test_at (change in mean; the location was fixed in advance, so no selection adjustment is needed)
#> 
#> # A tibble: 1 × 14
#>   when          cp cp_index   window estimate conf_low conf_high statistic
#>   <date>     <int> <date>      <int>    <dbl>    <dbl>     <dbl>     <dbl>
#> 1 2026-03-02    60 2026-03-01      0    0.804    0.484      1.12      4.98
#> # ℹ 6 more variables: p_value <dbl>, n_before <int>, n_after <int>,
#> #   method <chr>, selection_adjusted <lgl>, interval_adjusted <lgl>
# the policy took effect sometime in that fortnight
cpt_test_at(x, when = 61, window = 7, seed = 1)
#> ggcpt_test_at (change in mean; the location was fixed in advance, so no selection adjustment is needed)
#> The p-value pays for the search over the window; the estimate and its interval do not.
#> 
#> # A tibble: 1 × 13
#>    when    cp window estimate conf_low conf_high statistic p_value n_before
#>   <dbl> <int>  <int>    <dbl>    <dbl>     <dbl>     <dbl>   <dbl>    <int>
#> 1    61    60      7    0.804    0.484      1.12      4.98   0.001       60
#> # ℹ 4 more variables: n_after <int>, method <chr>, selection_adjusted <lgl>,
#> #   interval_adjusted <lgl>
# neighbouring days resemble each other
cpt_test_at(x + stats::arima.sim(list(ar = 0.6), 120), when = 61,
            variance = "longrun")
#> ggcpt_test_at (change in mean; the location was fixed in advance, so no selection adjustment is needed)
#> 
#> # A tibble: 1 × 14
#>    when    cp cp_index window estimate conf_low conf_high statistic p_value
#>   <dbl> <int>    <dbl>  <int>    <dbl>    <dbl>     <dbl>     <dbl>   <dbl>
#> 1    61    60       60      0    0.878  -0.0340      1.79      1.93  0.0588
#> # ℹ 5 more variables: n_before <int>, n_after <int>, method <chr>,
#> #   selection_adjusted <lgl>, interval_adjusted <lgl>
```
