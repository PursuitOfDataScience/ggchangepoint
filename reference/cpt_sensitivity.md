# Sensitivity of a segmentation to its tuning parameters

The parameter analogue of
[`cpt_influence()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_influence.md):
instead of asking which observation drives the answer, it asks which
*setting* does. Runs the detector over a grid of tuning values and
reports the detected locations for each, which is the direct answer to
the commonest reviewer question about a changepoint analysis: "is this
robust to the penalty?".

## Usage

``` r
cpt_sensitivity(x, method = "pelt", over = list(), seed = NULL, ...)

# S3 method for class 'ggcpt_sensitivity'
print(x, ...)

# S3 method for class 'ggcpt_sensitivity'
tidy(x, ...)

# S3 method for class 'ggcpt_sensitivity'
autoplot(object, ...)
```

## Arguments

- x:

  A numeric vector (the series), or a `ggcpt` object, in which case its
  series and method are used.

- method:

  Detection method. Taken from `x` when it is a `ggcpt`.

- over:

  A named list of parameter vectors to sweep. Every combination is run,
  so keep the grid small:
  `list(penalty = c(5, 10, 20), minseglen = c(2, 10))`.

- seed:

  Optional seed. The seed is scoped to this call: `.Random.seed` is
  saved and restored, so a seeded call inside a simulation loop does not
  pin the loop's own stream.

- ...:

  Additional arguments held fixed across the grid and passed to
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md).

- object:

  A `ggcpt_sensitivity` object (for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)).

## Value

A `ggcpt_sensitivity` object: a list with a `grid` tibble (one row per
setting: the parameter columns, `n_cp`, a `cpts` list-column, and
`error`, the message of a setting that failed, whose `n_cp` is `NA`),
the `data`, its time `index` if it has one, and the swept parameter
names. Methods: [`print()`](https://rdrr.io/r/base/print.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) (one row per
detected changepoint, with `cp_index` when there is a time index) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
(the series once per setting, with the changepoints that setting finds;
a setting that failed says so in its strip).

## See also

[`cpt_influence()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_influence.md),
[`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md).

## Examples

``` r
set.seed(2026)
x <- c(rnorm(60), rnorm(60, 3))
s <- cpt_sensitivity(x, method = "pelt",
                     over = list(penalty = c(2, 10, 40)))
#> Warning: `pelt` reported 13 changepoints in 120 observations: segments of 8.6 observations on average. That is more often the signature of a penalty on the wrong scale or of autocorrelated noise than of a series that changes this often; see cpt_assumptions() for this fit.
s
#> ggcpt_sensitivity (method: pelt, 3 settings)
#>   Swept: penalty
#>   Changepoints found: 1 to 13
#> 
#> # A tibble: 3 × 2
#>   penalty  n_cp
#>     <dbl> <int>
#> 1       2    13
#> 2      10     1
#> 3      40     1
ggplot2::autoplot(s)
```
