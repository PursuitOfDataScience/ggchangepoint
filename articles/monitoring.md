# Streaming and Online Monitoring

Every other vignette in this package segments a series that is already
complete. This one does not. A monitor consumes observations as they
arrive, and the question it answers is not *where* was the change but
**how long did you take to notice, and how often do you cry wolf**.
Those are different quantities, they are scored differently, and
conflating them is the commonest mistake made with online detectors,
including by retrospective plots that draw an alarm time as though it
were a changepoint location.

So a monitor is a different object from a segmentation. Six functions:

| Function | What it does |
|----|----|
| [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md) | build a stateful detector from a clean baseline |
| [`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md) | push new observations through it |
| [`alarms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/alarms.md) | the alarm log: when it fired, and on what statistic |
| [`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md) | when the change behind each alarm began |
| [`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md) | score it: detection delay and false alarms |
| [`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md) | run a whole series through in one call |

## 1. A monitor, one batch at a time

Start from a baseline the detector may assume is in control: its mean
and scale are what the stream is compared with. `cpm` derives its own
from a start-up period and does not need one, and the others can do
without ([section 7](#none)).

``` r

set.seed(2026)
baseline <- rnorm(200)
mon <- cpt_monitor("edetector", baseline = baseline, alpha = 0.002)
mon
#> ggcpt_monitor (edetector, native implementation)
#>   Baseline observations: 200
#>   Monitored observations: 0
#>   Alarms: 0
#>   Restart after alarm: TRUE (re-learning 50 observations)
```

Nothing has been monitored yet. Now feed it 120 observations from the
same distribution, the in-control case, where the right answer is
silence:

``` r

set.seed(5201)
mon <- cpt_update(mon, rnorm(120))
mon
#> ggcpt_monitor (edetector, native implementation)
#>   Baseline observations: 200
#>   Monitored observations: 120
#>   Alarms: 0
#>   Restart after alarm: TRUE (re-learning 50 observations)
```

Then a change arrives. The mean shifts by two standard deviations after
observation 120 of the monitored stream, and the monitor sees it only
one observation at a time:

``` r

set.seed(5202)
mon <- cpt_update(mon, rnorm(80, mean = 2))
alarms(mon)
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   122      969.       500   120
```

The idiom is `mon <- cpt_update(mon, new_obs)`: the monitor is returned
because it is stateful, and each call appends to the same alarm log. The
`time` column counts observations fed to the monitor, so the baseline is
not on the clock. `cp` is the monitor’s estimate of the last observation
before the change.

## 2. Scoring: delay, not location

[`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md)
matches each alarm to the change it plausibly detected, and counts the
rest as false alarms. `truth` is the last observation before each
change, the convention of the whole package.

``` r

d <- cpt_delay(mon, truth = 120)
d
#> ggcpt_delay
#>   True changes:       1
#>   Detected:           1
#>   Mean delay:         2
#>   Median delay:       2
#>   False alarms:       0
#>   Average run length: no false alarms
#> 
#> # A tibble: 1 × 4
#>   truth alarm delay detected
#>   <int> <int> <dbl> <lgl>   
#> 1   120   122     2 TRUE
```

Read the three numbers that matter. **Delay** is how many observations
passed between the change and the first alarm after it. **False alarms**
are the alarms with no change behind them. **Average run length** is
observations per false alarm: the in-control cost of running the
monitor, and the quantity the thresholds are calibrated against.

Only the first alarm after a change counts as its detection. A monitor
that keeps alarming about the same shift is charged with a false alarm
each time, which is the right accounting for a tool whose job is to
raise one flag per change. After an alarm the monitor therefore
re-learns its baseline from the next 50 observations (`relearn`) before
it watches again.

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
[`glance()`](https://generics.r-lib.org/reference/glance.html) give the
same content as data:

``` r

glance(d)
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          2            2              0   Inf   200
```

[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
is the wrong tool here. It asks whether the *location* was recovered,
which a sequential procedure never claims: an alarm is deliberately
late, so scoring it as a location estimate marks a correct detection
wrong by exactly the delay.

``` r

autoplot(mon)
```

![Monitored series with dashed vertical lines at each
alarm](monitoring_files/figure-html/timeline-1.png)

``` r

autoplot(d)
```

![Bar chart of the detection delay at the true
changepoint](monitoring_files/figure-html/delay-plot-1.png)

## 3. Replaying a finished series

[`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md)
does the update loop for you: it takes the leading observations as the
baseline, streams the rest, and returns the same monitor object. This is
how to study an online method’s alarm timeline retrospectively without
pretending its alarms are changepoints.

``` r

set.seed(5203)
stream <- c(rnorm(200), rnorm(200, mean = 2))
rep_e <- cpt_replay(stream, method = "edetector")
alarms(rep_e)
#> # A tibble: 2 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   101     2101.       100   100
#> 2   205      102.       100   190
```

The baseline offset is applied automatically, so `truth` is on the
original clock of `stream`:

``` r

glance(cpt_delay(rep_e, truth = 200))
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          1            1              1   300   400
```

The first alarm found the change at once. The second is a false alarm:
at the default `alpha = 0.01` the guarantee is one per 100 observations
or fewer, and this stream had 300. The next section is about choosing
that rate.

## 4. The six methods

### `edetector`: the default, governed by `alpha`

A mixture Shiryaev-Roberts e-detector for a sub-Gaussian shift (Shin et
al. 2023). For each candidate shift the increment is a likelihood ratio
with unit mean under the null; the running statistics are combined by
**averaging**, which keeps $`M_t - t`$ a mean-zero martingale, so
optional stopping gives $`E_\infty[\tau] \ge 1/\alpha`$, a finite-sample
lower bound on the in-control average run length, with no calibration
run. No R package implements e-detectors, so it is implemented here,
like the three charts below;
[`print()`](https://rdrr.io/r/base/print.html) labels them as such.

`deltas` is the set of shift sizes mixed over, in baseline standard
deviations, each taken in both directions. The mixture is a uniform
average, so adding a shift costs power at the ones already there rather
than inflating the false-alarm rate, and betting on the wrong one is
expensive. Eight replicates, median delay:

``` r

set.seed(2026)
delay_at <- function(deltas, shift, reps = 8, n = 200) {
  v <- vapply(seq_len(reps), function(i) {
    s <- c(rnorm(n), rnorm(n, mean = shift))
    cpt_delay(cpt_replay(s, method = "edetector", deltas = deltas),
              truth = n)$median_delay
  }, numeric(1))
  median(v, na.rm = TRUE)
}
data.frame(
  shift = c(0.75, 3),
  mixture_0.5_1_2 = c(delay_at(c(0.5, 1, 2), 0.75), delay_at(c(0.5, 1, 2), 3)),
  only_0.5 = c(delay_at(0.5, 0.75), delay_at(0.5, 3)),
  only_3 = c(delay_at(3, 0.75), delay_at(3, 3))
)
#>   shift mixture_0.5_1_2 only_0.5 only_3
#> 1  0.75               9       12     37
#> 2  3.00               3        4      2
```

A detector that mixes only over a 3-sigma shift takes several times as
long to notice a 0.75-sigma one, while the mixture is close to the best
single choice at both sizes. That is the argument for mixing: it buys
robustness to not knowing the change size, at a small cost when you do.

### `cpm`: governed by `arl0`

`cpm`’s sequential change-point model (Ross 2015), with a
distribution-free statistic (`cpm_type`, `"Mann-Whitney"` by default)
and a threshold calibrated to a target in-control average run length.

``` r

set.seed(5204)
mon_cpm <- cpt_monitor("cpm", arl0 = 500)
mon_cpm <- cpt_update(mon_cpm, rnorm(120))
mon_cpm <- cpt_update(mon_cpm, rnorm(80, mean = 2))
alarms(mon_cpm)
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   125      3.46      3.20   120
glance(cpt_delay(mon_cpm, truth = 120))
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          5            5              0   Inf   200
```

Its threshold moves with the number of observations since the last
restart, so the `threshold` in the alarm log is the one in force at that
moment.

### `alpha` and `arl0` are alternative parameterisations, not two knobs

[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
exposes both because the two engines are calibrated in different
currencies, and each ignores the other’s. **`edetector` honours
`alpha`** (its threshold is $`1/\alpha`$); **`cpm` and the charts honour
`arl0`**. Setting `arl0` on an e-detector, or `alpha` on `cpm`, changes
nothing.

``` r

set.seed(5205)
ic <- rnorm(400)
vapply(c(0.05, 0.01, 0.001),
       function(a) nrow(alarms(cpt_replay(ic, method = "edetector",
                                          alpha = a))),
       numeric(1))
#> [1] 3 2 0
nrow(alarms(cpt_replay(ic, method = "edetector", arl0 = 5000)))
#> Warning: `arl0` does not affect `method = "edetector"`, which is tuned by
#> `alpha`, `deltas`. See ?cpt_monitor.
#> [1] 2
```

Three alphas, three false-alarm counts; then `arl0 = 5000` on the same
stream, which reproduces the default-`alpha` result exactly because the
argument is not read, and
[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
says so, because an argument that is accepted and then ignored is worth
a warning rather than an unchanged answer. The rough translation is
$`\mathrm{ARL}_0 \approx
1/\alpha`$, so `alpha = 0.002` and `arl0 = 500` ask for comparable
strictness.

### `cusum` and `ewma`: control charts, governed by `arl0`

A CUSUM (Page 1954) and an EWMA are the two charts statistical process
control runs, and they are sequential changepoint detectors under
another name. Both standardise the stream by the baseline, and their
limits are solved for the in-control average run length `arl0`:

``` r

set.seed(11)
chart <- cpt_monitor("cusum", baseline = rnorm(300), arl0 = 500)
chart <- cpt_update(chart, c(rnorm(150), rnorm(100, 1)))
chart
#> ggcpt_monitor (cusum, native implementation)
#>   Chart: k = 0.5, h = 5.071 (in-control ARL 500)
#>   Baseline observations: 300
#>   Monitored observations: 250
#>   Alarms: 2
#>   Restart after alarm: TRUE (re-learning 50 observations)
#> 
#> # A tibble: 2 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1    94      5.07      5.07    82
#> 2   155      5.86      5.07   151
```

``` r

autoplot(chart, plot_type = "control_chart")
```

![CUSUM control chart with its upper and lower sums against the decision
interval](monitoring_files/figure-html/cusum-chart-1.png)

`k` tunes the CUSUM to a shift of `2 * k` standard deviations, `lambda`
the EWMA’s memory, and `limit` sets the limit directly.

### `focus`: when you do not know the size of the change

A CUSUM with `k = 0.5` is quickest for a shift of one standard deviation
and slow for a shift of a quarter. `focus` (Romano et al. 2023) keeps
the likelihood ratio for *every* size and every starting point, exactly,
so there is no `k` to choose:

``` r

set.seed(12)
drift <- cpt_monitor("focus", baseline = rnorm(1000), arl0 = 1000)
drift <- cpt_update(drift, c(rnorm(200), rnorm(300, 0.5)))
alarms(drift)
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   274      16.6      13.8   244
```

It pays little for that. With every chart set to raise a false alarm
within 1,000 observations in 10% of streams, the median delay over 400
streams was

| Shift   | `focus` | `cusum`, `k = 0.5` | `cusum`, `k = 0.25` |
|---------|---------|--------------------|---------------------|
| 0.25 sd | 192     | 443                | 165                 |
| 0.5 sd  | 53      | 54                 | 44                  |
| 1 sd    | 16      | 14                 | 17                  |
| 2 sd    | 5       | 5                  | 8                   |

### `ocd`: multivariate only

`ocd`’s high-dimensional multiscale detector (Chen et al. 2022) tracks a
projection of the whole vector, and **requires at least two
coordinates**. On a single series it does not fall back to a univariate
statistic; it stops, and says which methods do read one series:

``` r

set.seed(5206)
cpt_monitor("ocd", baseline = rnorm(100))
#> Error:
#> ! Method `ocd` is high-dimensional and needs at least two coordinates, but `baseline` has 1. Use method = "edetector", "cpm", "cusum", "ewma" or "focus" for one series.
```

Given a matrix with rows as time points it monitors all coordinates
jointly, and the alarms are shared across them:

``` r

set.seed(11)
base_mv <- matrix(rnorm(200 * 3), ncol = 3)
mon_ocd <- cpt_monitor("ocd", baseline = base_mv, patience = 200,
                       mc_reps = 30)
stream_mv <- rbind(matrix(rnorm(60 * 3), ncol = 3),
                   matrix(rnorm(60 * 3, mean = 1.2), ncol = 3))
mon_ocd <- cpt_update(mon_ocd, stream_mv)
glance(cpt_delay(mon_ocd, truth = 60))
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          7            7              0   Inf   120
```

Two practical notes. The statistic reported is `ocd`’s *normalised*
statistic, already divided by its own threshold, so the comparison point
is 1; printing the raw thresholds alongside it would show an alarm at
1.10 against a threshold of 16.4 and read as a bug. And the Monte Carlo
threshold calibration is the expensive part of building the monitor: a
minute or more at the default `patience = 5000`, which is why `mc_reps`
is lowered here. Pass `thresh` directly when you already have
thresholds.

## 5. Delay is a function of shift size

The whole point of an online detector is that a bigger change is noticed
sooner. This is small enough to measure directly (ten replicates per
cell, median over replicates):

``` r

set.seed(2026)
median_delay <- function(shift, method, reps = 10, n = 200) {
  d <- vapply(seq_len(reps), function(i) {
    s <- c(rnorm(n), rnorm(n, mean = shift))
    cpt_delay(cpt_replay(s, method = method), truth = n)$median_delay
  }, numeric(1))
  median(d, na.rm = TRUE)
}
grid <- expand.grid(shift = c(1, 2, 3),
                    method = if (has_cpm) c("edetector", "cpm") else "edetector",
                    stringsAsFactors = FALSE)
grid$median_delay <- mapply(median_delay, grid$shift, grid$method)
grid
#>   shift    method median_delay
#> 1     1 edetector          7.5
#> 2     2 edetector          4.0
#> 3     3 edetector          1.0
#> 4     1       cpm          9.0
#> 5     2       cpm          5.0
#> 6     3       cpm          4.0
```

Ten replicates is a noisy estimate of a median, and the table above will
wobble with the seed. A larger run of the same design (300 replicates
per cell) gives median detection delays at shifts of 1, 2 and 3 standard
deviations of

| Method      | 1 sd | 2 sd | 3 sd |
|-------------|------|------|------|
| `edetector` | 9    | 3    | 2    |
| `cpm`       | 11   | 5    | 4    |
| `cusum`     | 10   | 4    | 2    |
| `ewma`      | 11   | 4    | 2    |
| `focus`     | 12   | 3    | 2    |

Delay falls steeply in the size of the shift. The differences between
the methods are small beside the spread from one stream to the next: at
one standard deviation the middle half of the delays runs from 6 to 18
observations for `edetector` and from 8 to 16 for `cpm`. Choose by what
you know about the change and by which error rate you want to set, not
by speed.

## 6. Assumptions: the thresholds are for independent observations

Both calibrations (the e-detector’s $`1/\alpha`$ bound and the `arl0` of
the others) assume the in-control observations are independent. On
independent noise they hold up. Over 200 in-control streams of 2,000
observations at the defaults, `cpm` raised **3.6** false alarms on
average and `cusum` **4.2**, where `arl0 = 500` implies about four, and
`edetector` **9.9**, half of what its bound allows. One stream says
little: `cpm`’s counts ranged from 0 to 9 and the e-detector’s from 2 to
19.

Serial dependence breaks them all, and not gently. Autocorrelated noise
wanders; a detector that reads a wander as a level shift alarms on it.

``` r

set.seed(3)
false_alarms <- function(method, gen, reps = 5, n = 400) {
  mean(vapply(seq_len(reps),
              function(i) nrow(alarms(cpt_replay(gen(n), method = method))),
              numeric(1)))
}
iid <- function(n) rnorm(n)
ar1 <- function(n) as.numeric(stats::arima.sim(list(ar = 0.7), n))
methods <- if (has_cpm) c("edetector", "cpm") else "edetector"
data.frame(
  method = methods,
  iid = vapply(methods, false_alarms, numeric(1), gen = iid),
  ar1_rho_0.7 = vapply(methods, false_alarms, numeric(1), gen = ar1),
  row.names = NULL
)
#>      method iid ar1_rho_0.7
#> 1 edetector 1.4         4.2
#> 2       cpm 0.4         8.2
```

All of them inflate at $`\rho = 0.7`$. In the 2,000-observation streams
above `cpm` went from 3.6 false alarms to 50, the CUSUM from 4.2 to 24
and the e-detector from 9.9 to 26. None is broken (they answer the
question they were calibrated for), but a nominal `arl0 = 500` on
autocorrelated data is not a 500-observation run length, and reporting
it as one overstates the evidence behind every alarm. The options, in
order of how much they ask of you:

1.  **Pre-whiten.** Fit an AR model to the baseline and monitor the
    residuals. Cheap, and it restores the calibration when the model is
    about right.
2.  **Aggregate.** Monitor block means rather than raw observations. The
    dependence between blocks is weaker; the cost is delay measured in
    blocks.
3.  **Recalibrate empirically.** Simulate in-control streams with the
    dependence you actually have, and set `alpha` or `arl0` to the level
    that delivers the run length you want. This is the honest route when
    the noise model is not AR.

Two further assumptions are easy to miss. The baseline must be
**clean**: a change inside it is inherited as the in-control state, and
the real change afterwards may be invisible. And `relearn` (50
observations by default) is not cosmetic. A real change is *persistent*,
so a monitor that restarts against the stale pre-change baseline alarms
again at once and keeps alarming for the rest of the stream, reporting
one change as many, all but the first of which
[`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md)
counts as false alarms. Set `relearn = 0` only when you want to see
every threshold crossing.

``` r

nrow(alarms(cpt_replay(stream, method = "edetector")))
#> [1] 2
nrow(alarms(cpt_replay(stream, method = "edetector", relearn = 0)))
#> [1] 73
```

## 7. A short baseline, or none

A monitor treats the mean and scale of its baseline as the truth.
Estimated from few observations they are not, and the stream then looks
wrong from the start. A CUSUM set to one false alarm per 500
observations raised one within the first 50 in 29% of in-control streams
when its baseline had 20 observations, and in 14% when it had 100. The
average run length does not show this, because other baselines make the
chart slower than it should be; Ramdas (2026) proposes 10% as the most
such a chart may do.

`self_start = TRUE` removes the problem. Each observation is compared
with the ones before it, by a transformation that makes in-control
normal data exactly standard normal however few came before (Hawkins
1987). In the same experiment 6% of streams alarmed. No baseline is
needed, and the units do not matter:

``` r

set.seed(5207)
temperature <- c(rnorm(150, 20, 4), rnorm(50, 26, 4))
live <- cpt_monitor("cusum", self_start = TRUE)
live <- cpt_update(live, temperature)
alarms(live)
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   155      5.45      5.07   150
```

The price is paid by changes that come early, before there is much to
compare with: half a standard deviation is then found later than with a
long clean baseline, and larger shifts as fast.

## 8. When did the change begin?

An alarm comes after the change, by an unknown delay.
[`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
on a monitor gives a confidence set for the last observation before the
change behind each alarm, valid although the alarm itself decided when
to stop looking (Saha and Ramdas 2026):

``` r

cpt_confint(live)
#> # A tibble: 1 × 8
#>   alarm    cp ci_lower ci_upper level source     set_size n_after
#>   <int> <int>    <int>    <int> <dbl> <chr>         <int>   <int>
#> 1   155   150      145      154  0.95 sequential       10      45
```

The change was after observation 150.

## 9. What to report

For an online analysis, the summary that belongs in a paper is
`glance(cpt_delay(...))`: how many changes there were, how many were
detected, the delay distribution, the false-alarm count and the realised
run length. A list of alarm times without the delay accounting is not an
evaluation, and a covering or F1 score computed against alarm times is a
category error. Delay against false alarms has been the currency of
sequential monitoring since Page (1954); the tooling here just makes the
accounting automatic.

``` r

glance(cpt_delay(rep_e, truth = 200))
#> # A tibble: 1 × 7
#>   n_changes n_detected mean_delay median_delay n_false_alarms   arl n_obs
#>       <int>      <int>      <dbl>        <dbl>          <int> <dbl> <int>
#> 1         1          1          1            1              1   300   400
```

## References

Chen, Yudong, Tengyao Wang, and Richard J Samworth. 2022.
“High-Dimensional, Multiscale Online Changepoint Detection.” *Journal of
the Royal Statistical Society: Series B* 84 (1): 234–66.
<https://doi.org/10.1111/rssb.12447>.

Hawkins, Douglas M. 1987. “Self-Starting Cusum Charts for Location and
Scale.” *The Statistician* 36 (4): 299–316.
<https://doi.org/10.2307/2348827>.

Page, Ewan S. 1954. “Continuous Inspection Schemes.” *Biometrika* 41
(1/2): 100–115. <https://doi.org/10.1093/biomet/41.1-2.100>.

Ramdas, Aaditya. 2026. “Why ARL Control (Alone) Can Be Meaningless in
Sequential Change Detection, and a Fix.” *arXiv Preprint
arXiv:2612.19498*, ahead of print.
<https://doi.org/10.48550/arXiv.2612.19498>.

Romano, Gaetano, Idris A Eckley, Paul Fearnhead, and Guillem Rigaill.
2023. “Fast Online Changepoint Detection via Functional Pruning CUSUM
Statistics.” *Journal of Machine Learning Research* 24 (81): 1–36.

Ross, Gordon J. 2015. “Parametric and Nonparametric Sequential Change
Detection in r: The Cpm Package.” *Journal of Statistical Software* 66
(3): 1–20. <https://doi.org/10.18637/jss.v066.i03>.

Saha, Aytijhya, and Aaditya Ramdas. 2026. “Distribution-Free Changepoint
Localization After Sequential Change Detection.” *arXiv Preprint
arXiv:2606.01256*, ahead of print.
<https://doi.org/10.48550/arXiv.2606.01256>.

Shin, Jaehyeok, Aaditya Ramdas, and Alessandro Rinaldo. 2023.
“E-Detectors: A Nonparametric Framework for Sequential Change
Detection.” *The New England Journal of Statistics in Data Science* 1
(2): 229–60. <https://doi.org/10.51387/23-NEJSDS51>.
