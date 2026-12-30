# Test for a change anywhere in a series

A test of the global null hypothesis "the series has no changepoint",
the question an empty detection raises. Nothing is located first, so
nothing is selected, and the p-value means what it says.

## Usage

``` r
cpt_test_null(
  x,
  method = c("cusum", "pettitt", "supF"),
  index = NULL,
  variance = c("longrun", "segment", "selfnorm")
)
```

## Arguments

- x:

  A numeric series, or a `ggcpt` fit (its series is used).

- method:

  Which test:

  `"cusum"`

  :   (the default) the CUSUM test for a change in mean: the largest
      standardised cumulative-sum deviation, referred to the Kolmogorov
      distribution of the supremum of a Brownian bridge. `variance` says
      how the noise is measured.

  `"pettitt"`

  :   Pettitt's rank test, distribution-free, for a shift in location
      (approximate p-value).

  `"supF"`

  :   Andrews' sup-F structural change test for a change in mean, with
      15% trimming, through strucchange.

- index:

  Optional time index for a bare series.

- variance:

  The noise scale of the CUSUM test:

  `"longrun"`

  :   (the default) the long-run variance, which is what the CUSUM of
      autocorrelated noise varies by. It is estimated from an
      autoregression of up to order five, fitted to the residuals around
      the series' own levels.

  `"segment"`

  :   the variance around those levels, for independent observations.

  `"selfnorm"`

  :   no estimate at all: the statistic is divided by the variability of
      the cumulative sums on either side of the split (Shao and Zhang,
      2010), from which the noise scale and its dependence cancel.

## Value

A tibble with one row: `method`, `statistic`, `p_value`, `location`
(where the statistic peaks: the most likely changepoint, reported for
orientation only), `n`, `selection_adjusted` (`TRUE`), `variance` (`NA`
for the tests that take none) and `autocorrelation` (at lag one, around
the series' own levels), plus `location_index` when there is a time
index.

## How well it holds its level

How often each test rejected at a nominal 5% in 2,000 series without a
change:

- Independent observations, normal or with the heavy tails of a \\t\\
  distribution on two or three degrees of freedom: between 2% and 6% for
  every test, at every length from 30 to 600. A standard deviation that
  doubles half way raises that to at most 8%, and to 10% for `"supF"`.

- Autocorrelated observations, 200 of them with a lag-one correlation of
  0.6: 6% for `variance = "longrun"` and 7% for `"selfnorm"`, against
  68% for `"segment"`, 58% for `"pettitt"` and 65% for `"supF"`. Those
  three warn (class `ggchangepoint_dependence`) when the series looks
  dependent.

- Short series leave little to measure the dependence by: with 60 such
  observations `"longrun"` rejected 16% and `"selfnorm"` 13%. Below
  about 100 correlated observations ask for a smaller p-value than
  usual.

`"selfnorm"` sees only a change that lasts. A shift of three standard
deviations over the middle third of the series was never found by it, at
any length, where the other tests found it nearly always: the return
raises the variability it divides by.

## References

Shao X, Zhang X (2010). “Testing for change points in time series.”
*Journal of the American Statistical Association*, **105**(491),
1228–1240.
[doi:10.1198/jasa.2010.tm10103](https://doi.org/10.1198/jasa.2010.tm10103)
.

Andrews DWK (1993). “Tests for parameter instability and structural
change with unknown change point.” *Econometrica*, **61**(4), 821–856.
[doi:10.2307/2951764](https://doi.org/10.2307/2951764) .

## See also

[`cpt_null_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_power.md)
for what an empty answer could have detected,
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md)
for a pre-specified date.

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
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md)

## Examples

``` r
set.seed(1)
cpt_test_null(rnorm(200))
#> # A tibble: 1 × 8
#>   method            statistic p_value location     n selection_adjusted variance
#>   <chr>                 <dbl>   <dbl>    <int> <int> <lgl>              <chr>   
#> 1 CUSUM (Kolmogoro…     0.839   0.483       96   200 TRUE               longrun 
#> # ℹ 1 more variable: autocorrelation <dbl>
shifted <- c(rnorm(100), rnorm(100, 0.6))
cpt_test_null(shifted, method = "pettitt")
#> # A tibble: 1 × 8
#>   method            statistic p_value location     n selection_adjusted variance
#>   <chr>                 <dbl>   <dbl>    <int> <int> <lgl>              <chr>   
#> 1 Pettitt rank test      3578 1.42e-4       94   200 TRUE               NA      
#> # ℹ 1 more variable: autocorrelation <dbl>
cpt_test_null(shifted, method = "supF")
#> # A tibble: 1 × 8
#>   method            statistic p_value location     n selection_adjusted variance
#>   <chr>                 <dbl>   <dbl>    <int> <int> <lgl>              <chr>   
#> 1 sup-F (Andrews, …      20.6 1.68e-4       94   200 TRUE               NA      
#> # ℹ 1 more variable: autocorrelation <dbl>
```
