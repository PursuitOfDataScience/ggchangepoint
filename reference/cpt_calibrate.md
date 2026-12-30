# Calibrate a penalty to your own series

Finds the penalty at which a method reports a changepoint in at most a
chosen share of series like yours that contain none. The usual penalties
assume independent noise of unit variance: on noise with a lag-one
correlation of 0.7 and no change, `pelt` at its default reported a
changepoint in most series.

## Usage

``` r
cpt_calibrate(
  x,
  method = "pelt",
  target = 0.05,
  null = c("auto", "permute", "ar", "block", "iid"),
  change_in = "mean",
  B = 199,
  seed = NULL,
  ...
)

# S3 method for class 'ggcpt_calibration'
print(x, ...)

# S3 method for class 'ggcpt_calibration'
tidy(x, ...)

# S3 method for class 'ggcpt_calibration'
glance(x, ...)

# S3 method for class 'ggcpt_calibration'
autoplot(object, ...)
```

## Arguments

- x:

  A numeric vector or time series, or a `ggcpt` fit: then its series,
  method and settings are used. For the
  [`print()`](https://rdrr.io/r/base/print.html),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`glance()`](https://generics.r-lib.org/reference/glance.html)
  methods, a `ggcpt_calibration` object.

- method:

  A method that takes a penalty: `"pelt"` (the default), `"binseg"`,
  `"segneigh"`, `"amoc"`, `"np"`, `"fpop"`, `"gfpop"`, `"cpop"`,
  `"decafs"`, `"fastcpd"` or `"kernel"`.

- target:

  Largest acceptable probability of reporting a changepoint in a series
  that has none. Defaults to `0.05`.

- null:

  How the null series are drawn; see Details.

- change_in:

  What may change, as in
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md).

- B:

  Number of null series. Defaults to `199`. The target needs at least
  `1 / target - 1` of them.

- seed:

  Seed for reproducibility.

- ...:

  Arguments of
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md),
  and through it of the method: `min_segment`, `min_effect`, `within`,
  `family`, `na_action`. The calibration holds for the call with those
  arguments. `fixed` changepoints cannot be calibrated.

- object:

  A `ggcpt_calibration` object.

## Value

An object of class `ggcpt_calibration`, for the `penalty` argument of
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md):
a list with `penalty`, `target`, `realised` (the share of `B` fresh null
series with a changepoint at that penalty, and its 95% interval
`realised_ci`), `default_rate` (the share at the method's default
penalty), `null`, `noise` (what the null series were drawn from),
`curve` (the share at every penalty tried), `method`, `change_in`,
`family`, `n` and `args`.
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns the
curve, [`glance()`](https://generics.r-lib.org/reference/glance.html)
one row of the rest, and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the share against the penalty.

## Details

The penalty is found by simulation. The noise of `x` is taken around its
own levels (which are searched for, so a series that does change is not
mistaken for a noisy one), `B` series without a change are drawn from
it, and the penalty is the smallest at which the method, with the
arguments you pass, stays silent on all but a share `target` of them.

How the null series are drawn is `null`:

- `"auto"`:

  `"ar"` when an autoregression describes the noise better than
  independence does, `"permute"` otherwise. The default.

- `"permute"`:

  The residuals in random order: independent observations with the
  distribution of yours, heavy tails included.

- `"ar"`:

  An autoregression of up to five lags fitted to the residuals, driven
  by its own shuffled innovations. Its dependence is an estimate, and
  one that errs low in a short series, so the upper end of its
  uncertainty is used.

- `"block"`:

  Blocks of consecutive residuals in random order, for dependence no
  autoregression describes. Blocks cut the dependence at their ends, so
  this holds the target less well than `"ar"` where both apply.

- `"iid"`:

  Independent Gaussian noise with the variance of the residuals: the
  textbook assumption, for comparison.

For a change in spread or in distribution the residuals are first
divided by the spread of their own stretch of the series. For `cpop`,
which fits slopes, they are taken around that method's own fits.

With a `family` other than Gaussian the null series are draws from the
family at the mean of `x`, as dispersed as `x` is around its own levels:
a negative binomial for overdispersed counts, a gamma for waiting times.
`null = "permute"` shuffles the observations instead.

Strong dependence costs power whatever the penalty: a level that wanders
and a level that shifts look alike. `wcm` and `decafs` model the
dependence and are the better choice there; the printed result says so.

## How well it holds the target

Share of 400 series without a change in which `pelt` found one at a
penalty calibrated on that same series with a target of 5%, at 200 and
at 1,000 observations. Independent Gaussian noise: 5.2% and 2.8%.
Student t noise with three degrees of freedom: 3.2% and 4.0%.
Autocorrelated noise with a lag-one correlation of 0.4: 2.2% and 2.5%.
With 0.7: 2.5% and 2.0%.

## See also

[`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md)
for the usual penalties,
[`cpt_learn_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_learn_penalty.md)
to learn one from labelled series,
[`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md)
for whether a fit needs this.

## Examples

``` r
set.seed(1)
noise <- as.numeric(arima.sim(list(ar = 0.5), 200))
cal <- cpt_calibrate(noise, method = "amoc", B = 39, seed = 1)
cal
#> ggcpt_calibration (method: amoc, change in mean, n = 200)
#>   Penalty:       38.55
#>   Target:        a changepoint in 5% of series like this one without a change
#>   Realised:      7.7% of 39 fresh ones (95% interval 1.6% to 21%)
#>   Default:       15% at the method's own penalty
#>   Drawn from:    AR(1) noise, lag-one correlation 0.48, taken as 0.53, sd 1.09 around 1 level
cpt_detect(noise, method = "amoc", penalty = cal)
#> ggcpt (changepoint detection result)
#>   Method:             amoc
#>   Change in:          mean
#>   Changepoints found: 0
#>   CP convention:      left
#>   Penalty:            calibrated = 38.554 (5% false alarms)
#>   Series length:      200
#> 
#> No changepoints detected. That means either the series is stable or a change was too small to see at this length and noise level: cpt_null_power(fit) gives the smallest shift this analysis would have found, and cpt_test_null(fit) tests for a change anywhere.
```
