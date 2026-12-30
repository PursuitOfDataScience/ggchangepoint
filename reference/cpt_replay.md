# Replay a series through a sequential detector

Runs a whole series through a monitor in one call, so the alarm timeline
of an online method can be studied retrospectively without hand-rolling
the update loop. This is the honest version of what 0.4.0's `cpm`, `ocd`
and `bocpd` wrappers do implicitly: it reports *alarms*, which arrive
after the change, rather than pretending they are estimated changepoint
locations.

## Usage

``` r
cpt_replay(
  x,
  method = c("edetector", "cpm", "ocd", "cusum", "ewma", "focus"),
  baseline = NULL,
  ...,
  index = NULL
)
```

## Arguments

- x:

  A numeric vector, or a matrix with rows as time points.

- method:

  Sequential detector; see
  [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md).

- baseline:

  Number of leading observations used as pre-change training data (an
  integer), or an explicit baseline vector. Defaults to a quarter of the
  series, at least 5 and at most 100 observations, and to none with
  `self_start = TRUE`.

- ...:

  Additional arguments passed to
  [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md).

- index:

  Optional time stamps, one per observation of `x`; a `ts`, `xts`, `zoo`
  or `tsibble` brings its own.

## Value

A `ggcpt_monitor` that has already consumed the series: the same object
[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
returns, described there, with `alarms` filled in for whatever fired.

## See also

[`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md),
[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md).

## Examples

``` r
set.seed(2026)
mon <- cpt_replay(c(rnorm(200), rnorm(200, 3)), method = "edetector")
alarms(mon)
#> # A tibble: 3 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1    56      112.       100    17
#> 2   110     1590.       100   106
#> 3   217      309.       100   214
```
