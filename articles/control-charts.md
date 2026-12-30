# Control Charts Are Changepoint Detectors

Statistical process control and sequential changepoint detection are the
same mathematics in two vocabularies. A CUSUM chart is a sequential
likelihood-ratio test for a shift in the mean; an EWMA chart is its
smoothed relative; the in-control average run length a quality engineer
calls ARL0 is the false-alarm budget a changepoint paper calls ARL0 too.
This page translates between the two, with the charts
[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
runs.

## The dictionary

| Process control | Changepoint detection | In this package |
|:---|:---|:---|
| Phase I: establish the in-control process | Offline detection on the history | `cpt_detect(history)` |
| Phase II: monitor new data | Sequential detection | [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md) and [`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md) |
| Out-of-control signal | Alarm | `alarms(monitor)` |
| In-control ARL (ARL0) | Average run length to a false alarm | `arl0 =` |
| Out-of-control ARL (ARL1) | Detection delay | [`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md) |
| CUSUM reference value `k` | Half the shift tuned for | `k = 0.5` for a one-sigma shift |
| Decision interval `h`, EWMA limit `L` | Threshold | solved from `arl0`, or `limit =` |

## Phase I: is the history in control?

A chart is only as good as the baseline it standardises by. Check the
history for changes before trusting it:

``` r

set.seed(2030)
history <- rnorm(400, mean = 10, sd = 2)
cpt_detect(history, method = "pelt", change_in = "meanvar")$changepoints
#> # A tibble: 0 × 2
#> # ℹ 2 variables: cp <int>, cp_value <dbl>
```

No changepoints: the history can serve as the baseline.

## Phase II: monitor

``` r

stream <- c(rnorm(200, 10, 2), rnorm(150, 12, 2))
cusum <- cpt_update(cpt_monitor("cusum", baseline = history, arl0 = 500),
                    stream)
ewma <- cpt_update(cpt_monitor("ewma", baseline = history, arl0 = 500),
                   stream)
cusum
#> ggcpt_monitor (cusum, native implementation)
#>   Chart: k = 0.5, h = 5.071 (in-control ARL 500)
#>   Baseline observations: 400
#>   Monitored observations: 350
#>   Alarms: 1
#>   Restart after alarm: TRUE (re-learning 50 observations)
#> 
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   206      5.55      5.07   200
```

``` r

autoplot(cusum, plot_type = "control_chart")
```

![CUSUM control chart: upper and lower sums against the decision
interval, alarms marked](control-charts_files/figure-html/charts-1.png)

``` r

autoplot(ewma, plot_type = "control_chart")
```

![EWMA control chart: the smoothed statistic between its limits, alarms
marked](control-charts_files/figure-html/ewma-chart-1.png)

The shift of one standard deviation arrives at observation 201. Scored
the way the sequential literature scores it, by delay and false alarms:

``` r

glance(cpt_delay(cusum, truth = 200))
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          6            6              0   Inf   350
glance(cpt_delay(ewma, truth = 200))
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          7            7              0   Inf   350
```

## The calibration

Both limits are solved for `arl0` by the Markov-chain approximation of
the run length (Brook and Evans 1972 for the CUSUM; Lucas and Saccucci
1990 for the EWMA), which reproduces the published tables: a CUSUM with
`k = 0.5` runs 168 in control at `h = 4` and 465 at `h = 5`. Through the
monitor itself, against the target:

``` r

cal <- cpt_calibration
cal[grepl("cusum|ewma", cal$call) & cal$kind == "run_length",
    c("call", "nominal", "realised", "mcse")]
#> # A tibble: 2 × 4
#>   call                                 nominal realised  mcse
#>   <chr>                                  <dbl>    <dbl> <dbl>
#> 1 "cpt_monitor(\"cusum\", arl0 = 500)"     500      495    25
#> 2 "cpt_monitor(\"ewma\", arl0 = 500)"      500      531    28
```

The calibration treats the baseline’s mean and standard deviation as
exact, so a longer baseline keeps the run length on target: a few
hundred observations is a good minimum. The average alone hides what a
short one does, which is to alarm early. Share of in-control streams
with an alarm within the first 50 observations, for a chart set to one
per 500, by the length of its baseline:

``` r

early <- cal[cal$kind == "early_alarm" & grepl("baseline = b", cal$call), ]
early[, c("setting", "realised", "mcse")]
#> # A tibble: 2 × 3
#>   setting                                       realised   mcse
#>   <chr>                                            <dbl>  <dbl>
#> 1 a baseline of 20, in-control N(0, 1), n = 50     0.292 0.01  
#> 2 a baseline of 100, in-control N(0, 1), n = 50    0.138 0.0077
```

## Phase I without a history

A new process has no history to learn from. `self_start = TRUE` compares
every observation with the ones before it, on a scale where in-control
normal data are exactly standard normal however few came before (Hawkins
1987), so the limits hold from the start:

``` r

newborn <- cpt_monitor("cusum", self_start = TRUE)
alarms(cpt_update(newborn, stream))
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   204      5.40      5.07   200
cal[cal$kind == "early_alarm" & grepl("cusum.*self_start", cal$call),
    c("setting", "nominal", "realised")]
#> # A tibble: 3 × 3
#>   setting                                  nominal realised
#>   <chr>                                      <dbl>    <dbl>
#> 1 no baseline, in-control N(0, 1), n = 50      0.1   0.0635
#> 2 no baseline, in-control N(0, 1), n = 200     0.4   0.344 
#> 3 no baseline, in-control N(0, 1), n = 250     0.5   0.374
```

`nominal` is the most that a chart with an average of one false alarm
per 500 observations may raise by then (Ramdas 2026).

## Choosing the chart

| You expect | Use |
|:---|:---|
| A sustained shift of about one standard deviation | `cpt_monitor("cusum", k = 0.5)` |
| A small shift, half a standard deviation or less | `cpt_monitor("ewma", lambda = 0.05)` |
| A shift of unknown size | `cpt_monitor("focus")`, or `"edetector"` for a guaranteed run length |
| A change in distribution, not just the mean | `cpt_monitor("cpm")` |
| One system measured in many coordinates | `cpt_monitor("ocd")` |
| Many separate streams | A chart each, with `arl0` multiplied by their number, so that the plant as a whole raises one false alarm per 500 observations |

Rational subgroups, Western Electric run rules and capability indices
are part of formal process control and are not modelled here; for a
quality programme built on them, use a dedicated package such as `qcc`,
and use this one for the detection, the delay accounting and the plots.

## References

Brook, D. and Evans, D. A. (1972). An approach to the probability
distribution of CUSUM run length. *Biometrika*, 59(3), 539-549.

Hawkins, D. M. (1987). Self-starting cusum charts for location and
scale. *The Statistician*, 36(4), 299-316.

Lucas, J. M. and Saccucci, M. S. (1990). Exponentially weighted moving
average control schemes: properties and enhancements. *Technometrics*,
32(1), 1-12.

Page, E. S. (1954). Continuous inspection schemes. *Biometrika*,
41(1/2), 100-115.

Ramdas, A. (2026). Why ARL control (alone) can be meaningless in
sequential change detection, and a fix. arXiv:2612.19498.

Roberts, S. W. (1959). Control chart tests based on geometric moving
averages. *Technometrics*, 1(3), 239-250.
