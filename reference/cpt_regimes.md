# Recurring regimes: which segments are the same state, returned to

A segmentation treats every segment as new. `cpt_regimes()` asks which
of them are the same regime: it groups the segments of a fit by their
parameters (the level, the variance, or both), choosing the number of
regimes by an information criterion, so "these four segments are one
state the series keeps returning to" becomes something the result says.
For a fit made with
[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md),
the regimes are the model's states and nothing is estimated.

## Usage

``` r
cpt_regimes(
  x,
  k = NULL,
  k_max = 10,
  criterion = c("bic", "aic"),
  on = NULL,
  ...
)

# S3 method for class 'ggcpt_regimes'
print(x, ...)

# S3 method for class 'ggcpt_regimes'
tidy(x, ...)

# S3 method for class 'ggcpt_regimes'
glance(x, ...)

# S3 method for class 'ggcpt_regimes'
augment(x, ...)

# S3 method for class 'ggcpt_regimes'
autoplot(object, type = c("series", "criterion"), ...)
```

## Arguments

- x:

  A `ggcpt` result. For the
  [`print()`](https://rdrr.io/r/base/print.html),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`glance()`](https://generics.r-lib.org/reference/glance.html),
  [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  methods, a `ggcpt_regimes` object.

- k:

  Number of regimes. Defaults to `NULL`: chosen by `criterion` over 1 to
  `k_max`.

- k_max:

  Largest number of regimes considered when `k` is `NULL`. Defaults to
  10 (and never more than the number of segments).

- criterion:

  `"bic"` (default) or `"aic"`: the Gaussian likelihood of the series
  with every segment of a regime sharing its parameters, penalised per
  regime.

- on:

  What makes two segments the same regime: `"mean"` (their level, one
  per coordinate for a multivariate fit), `"var"` (their variance about
  their own means) or `"meanvar"` (both). Defaults to `NULL`, which
  reads it off the fit's `change_in` and refuses a change type with no
  regime parameter (a slope, a distribution, a network).

- ...:

  Unused.

- object:

  A `ggcpt_regimes` object, for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

- type:

  For
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html):
  `"series"` (default; the series coloured by regime, with each regime's
  level) or `"criterion"` (the information criterion against the number
  of regimes).

## Value

A `ggcpt_regimes` object, a list with `segments` (the fit's segments
with `regime`, `regime_change`, whether the regime differs from the
previous segment's, and the parameters used), `regimes` (one row per
regime: `regime`, `n_segments`, `n_obs`, `share` of the observations,
`mean` and `sd`), `criterion` (one row per number of regimes considered:
`k`, `cost`, `criterion` and `selected`; `NULL` for regimes taken from a
model), `transitions` (counts of regime-to-regime moves between
consecutive segments), `k`, `on`, `source` (`"estimated"` or `"model"`)
and the `fit`. [`print()`](https://rdrr.io/r/base/print.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) (the
segments),
[`glance()`](https://generics.r-lib.org/reference/glance.html),
[`augment()`](https://generics.r-lib.org/reference/augment.html) (each
observation's regime and regime mean) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
work on it.

## How the regimes are found

The segmentation is held fixed and only the grouping is chosen. For
`on = "mean"` the cost of a grouping is the residual sum of squares of
the series about its regime means, which is the segments' own residual
sum of squares plus, for each regime, the length-weighted spread of its
segments' means; for `"var"` it is \\\sum_r N_r \log \hat\sigma^2_r\\,
each regime pooling its segments' sums of squares about their own means;
`"meanvar"` pools both. For a univariate fit with `"mean"` or `"var"`
the best grouping for every number of regimes is found exactly (by
dynamic programming over the segments sorted by the parameter, where the
optimal groups are contiguous); otherwise by agglomerative merging, each
step joining the two regimes whose union costs least. For `"mean"` the
criterion is \\n d \log(\mathrm{RSS}/(n d)) + \kappa k d\\ with \\d\\
coordinates, each first divided by its own noise standard deviation (the
pooled one within segments), and \\\kappa = \log n\\ (BIC) or 2 (AIC);
for the others it is the cost above plus \\\kappa\\ times the number of
parameters. Up to 0.8.0 a multivariate fit was scored without the \\d\\
in the first term and without the scaling, which chose too few regimes.

Measured on 2,000 series of 500 observations alternating between two
levels over five segments of 100, segmented by `"pelt"`: two regimes
were chosen in 90% of series for levels one noise standard deviation
apart (94% of those where the five segments were found), and in 94% at
1.5 and at 2. Most of the others chose three.

## When the segments are not the right object

A regime that recurs with a structure (states that switch with fixed
probabilities, soft assignment of observations, a known number of
states) is what a hidden Markov model describes, and it estimates the
switching and the segmentation together. Fit one with depmixS4,
HiddenMarkov or momentuHMM and bring its decoded states in with
[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md).
`cpt_regimes()` is for the other direction: a segmentation you already
trust, and the question of which of its segments are the same.

## See also

[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md);
[`cpt_segment_models()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_segment_models.md)
for a model of your own in every segment.

Other panels and regimes:
[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md),
[`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md)

## Examples

``` r
set.seed(2026)
# a series that keeps returning to its low level
x <- c(rnorm(80), rnorm(60, 3), rnorm(80), rnorm(60, 3), rnorm(80))
fit <- cpt_detect(x, method = "pelt")
reg <- cpt_regimes(fit)
reg
#> ggcpt_regimes (2 regimes over 5 segments)
#>   Source:             estimated from the segments' mean, their number chosen by BIC
#>   Recurring:          regime 1, 2
#> 
#> # A tibble: 2 × 6
#>   regime n_segments n_obs share   mean    sd
#>   <chr>       <int> <dbl> <dbl>  <dbl> <dbl>
#> 1 1               3   239 0.664 0.0103 0.932
#> 2 2               2   121 0.336 3.05   1.00 
ggplot2::autoplot(reg)
```
