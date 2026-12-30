# Detection delay and false-alarm rate

Scores an online result the way the sequential literature does: how long
after each true change did the first alarm arrive, and how many alarms
were raised with no change behind them.
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
is the wrong tool for an online detector: it asks whether the *location*
was recovered, which a sequential procedure never claims. It will not
stop you:
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
takes bare integer vectors and never sees which detector produced them,
so it cannot know. (An earlier version of this sentence said it warns.
It does not, and given that signature it could not.)

## Usage

``` r
cpt_delay(object, truth, max_delay = Inf)

# S3 method for class 'ggcpt_delay'
tidy(x, ...)

# S3 method for class 'ggcpt_delay'
glance(x, ...)

# S3 method for class 'ggcpt_delay'
print(x, ...)

# S3 method for class 'ggcpt_delay'
autoplot(object, ...)
```

## Arguments

- object:

  A `ggcpt_delay` object (for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)).

- truth:

  Integer vector of true changepoint positions, on the same clock as the
  alarms. When `object` is a monitor built by
  [`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md)
  the baseline offset is applied automatically. A changepoint is the
  last observation before the change, so an alarm at that observation is
  a false one and the shortest delay is 1.

- max_delay:

  Alarms further than this after a change are treated as false alarms
  rather than late detections. Defaults to `Inf`.

- x:

  A `ggcpt_delay` object.

- ...:

  Ignored.

## Value

A `ggcpt_delay` object: a list with `per_change` (one row per true
change: `truth`, `alarm`, `delay`, `detected`), `false_alarms`, and the
summary statistics `mean_delay`, `median_delay`, `n_false_alarms` and
`arl`: monitored observations per false alarm. The baseline a
[`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md)
monitor trained on is not counted, because no alarm can fire there;
`n_obs` is the length of the stream in series positions, baseline
included.

## See also

[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md),
[`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md).

## Examples

``` r
set.seed(2026)
mon <- cpt_replay(c(rnorm(200), rnorm(200, 3)), method = "edetector")
cpt_delay(mon, truth = 200)
#> ggcpt_delay
#>   True changes:       1
#>   Detected:           1
#>   Mean delay:         10
#>   Median delay:       10
#>   False alarms:       2
#>   Average run length: 150
#> 
#> # A tibble: 1 × 4
#>   truth alarm delay detected
#>   <int> <int> <dbl> <lgl>   
#> 1   200   210    10 TRUE    
```
