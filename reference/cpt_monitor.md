# A stateful sequential changepoint monitor

Creates a detector that consumes observations as they arrive and raises
alarms, rather than segmenting a series that is already complete. Feed
it with
[`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md),
read its alarm log with
[`alarms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/alarms.md),
and score it with
[`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md),
because for an online method "did you find the location?" is the wrong
question and "how long did you take, and how often do you false-alarm?"
is the right one.

## Usage

``` r
cpt_monitor(
  method = c("edetector", "cpm", "ocd", "cusum", "ewma", "focus"),
  baseline = NULL,
  alpha = 0.01,
  arl0 = 500,
  cpm_type = "Mann-Whitney",
  patience = 5000,
  deltas = c(0.5, 1, 2),
  reset = TRUE,
  relearn = if (self_start || method == "cpm") 5 else 50,
  thresh = "MC",
  mc_reps = 100,
  ...,
  k = 0.5,
  lambda = 0.2,
  limit = NULL,
  self_start = FALSE
)

# S3 method for class 'ggcpt_monitor'
tidy(x, ...)

# S3 method for class 'ggcpt_monitor'
print(x, ...)

# S3 method for class 'ggcpt_monitor'
autoplot(
  object,
  plot_type = c("timeline", "statistic", "runlength", "control_chart"),
  ...
)
```

## Arguments

- method:

  Which sequential detector:

  `"edetector"`

  :   (default) a mixture Shiryaev-Roberts e-detector; see the section
      below.

  `"cpm"`

  :   cpm's sequential change-point model, tuned by `ARL0`.

  `"ocd"`

  :   ocd's high-dimensional online detector. **Multivariate only**: it
      tracks a projection of the whole vector and needs at least two
      coordinates, so it refuses a single series rather than falling
      back to a univariate statistic.

  `"cusum"`

  :   a two-sided tabular CUSUM control chart (Page 1954) on the
      standardised stream, with reference value `k` and its decision
      interval calibrated to `arl0`. Implemented in this package; see
      the section on control charts.

  `"ewma"`

  :   an EWMA control chart (Roberts 1959) with smoothing `lambda` and
      limits calibrated to `arl0`. Implemented in this package.

  `"focus"`

  :   the likelihood ratio for a shift of any size that started at any
      time, computed exactly by functional pruning (Romano, Eckley,
      Fearnhead and Rigaill 2023). It has no shift size to choose, so
      use it when you do not know how large the change will be.
      Calibrated to `arl0` and implemented in this package.

- baseline:

  A numeric vector (or, for `"ocd"`, a matrix with rows as time points)
  of pre-change training data used to estimate the in-control mean and
  scale. Required unless `self_start = TRUE`; optional for `"cpm"`,
  which has its own start-up period.

- alpha:

  Target false-alarm probability for `"edetector"`: the average run
  length under the null is at least `1 / alpha`, by optional stopping on
  the martingale \\M_t - t\\ (see Details). Defaults to `0.01`.

- arl0:

  Target in-control average run length for `"cpm"`, `"cusum"`, `"ewma"`
  and `"focus"`. Defaults to `500`.

- cpm_type:

  Statistic for `"cpm"`. Defaults to `"Mann-Whitney"`.

- patience:

  Target patience (average run length) for `"ocd"`. Defaults to `5000`.

- deltas:

  Shift sizes, in baseline standard deviations, mixed over by
  `"edetector"`. Defaults to `c(0.5, 1, 2)`, each taken in both
  directions. The mixture is a uniform average, so adding shifts costs
  power at the ones already there rather than inflating the false-alarm
  rate; mix over the range you think the change could fall in, not over
  everything.

- reset:

  After an alarm, restart the detector (`TRUE`, the default) or leave it
  running? Restarting is what makes a monitor report *repeated* changes
  rather than latching on the first one.

- relearn:

  How many observations after an alarm are used to re-learn the
  in-control baseline, during which no further alarm can fire. Defaults
  to `50`, or `5` for a monitor that needs no baseline
  (`self_start = TRUE`, and `"cpm"`). This matters more than it looks: a
  real change is *persistent*, so a detector that restarts against the
  stale pre-change baseline alarms again on the very next observation
  and keeps alarming for the rest of the series: the monitor reports one
  change as hundreds, and
  [`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md)
  then counts them all as false alarms. Set `relearn = 0` to switch the
  behaviour off and see every threshold crossing.

- thresh:

  Threshold rule for `"ocd"`: `"MC"` (default) calibrates by Monte Carlo
  against `patience`, or supply a numeric vector of three thresholds.
  The Monte Carlo calibration is the expensive part of building an
  `"ocd"` monitor (a minute or more at the default `patience`), so pass
  thresholds directly when you already have them, or lower `mc_reps`
  while exploring.

- mc_reps:

  Monte Carlo repetitions for the `"ocd"` threshold.

- ...:

  Additional arguments passed to the engine's constructor (`"cpm"` and
  `"ocd"`; the native monitors take none).

- k:

  CUSUM reference value, in baseline standard deviations: half the shift
  the chart is tuned to detect fastest. Defaults to `0.5` (a
  one-standard-deviation shift).

- lambda:

  EWMA smoothing weight on the newest observation, in (0, 1\]. Defaults
  to `0.2`; smaller values detect small shifts sooner and large ones
  later.

- limit:

  Optional control limit, overriding the calibration to `arl0`: the
  CUSUM decision interval \\h\\, the EWMA limit multiplier \\L\\, both
  in baseline standard deviations, or the `"focus"` threshold (twice the
  log likelihood ratio).

- self_start:

  Standardise each observation by the mean and standard deviation of the
  ones before it, instead of by a fixed baseline? Defaults to `FALSE`.
  For `"edetector"`, `"cusum"`, `"ewma"` and `"focus"`; see the section
  on short baselines.

- x:

  A `ggcpt_monitor` object (for
  [`print()`](https://rdrr.io/r/base/print.html)).

- object:

  A `ggcpt_monitor` object (for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)).

- plot_type:

  `"timeline"` (the monitored series with the alarms dashed and the
  estimated starts of the changes dotted), `"control_chart"` (the
  detection statistic at every observation against its limits, with the
  alarms flagged: for a CUSUM the upper and lower sums against \\\pm
  h\\, for an EWMA the smoothed statistic between its limits),
  `"statistic"` (the statistic at each alarm only, against its
  threshold) or `"runlength"` (the gaps between alarms, which estimate
  the run length). For a multivariate monitor the timeline draws the
  first coordinate: the alarms are shared, so the rules are right
  whichever coordinate is shown, but the line is one of several. With
  time stamps the horizontal axis shows them.

## Value

A `ggcpt_monitor` object: a list carrying the detector's state between
calls, so it is meant to be passed to
[`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md)
and re-assigned rather than read field by field. The parts worth reading
are

- `alarms`:

  the tibble
  [`alarms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/alarms.md)
  and [`tidy()`](https://generics.r-lib.org/reference/tidy.html) return:
  one row per alarm, with `time`, `statistic`, `threshold` and `cp`.
  Empty (zero rows) until something fires.

- `t`:

  how many observations the monitor has consumed through
  [`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md),
  **not** counting the baseline; an alarm's `time` is on this same
  clock. A monitor built by
  [`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md)
  also carries `offset`, the number of leading observations it trained
  on, so `time + offset` is a position in the replayed series
  ([`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md)
  applies it for you).

- `data`:

  every monitored observation so far, baseline excluded (the first
  coordinate, for a multivariate monitor), which is what
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws.

- `index`:

  the time stamps of those observations, when they came with any.

- `method`, `alpha`, `n_baseline`, `reset`, `relearn`, `self_start`:

  the settings this call fixed, kept so a later
  [`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md)
  cannot silently disagree with them.

- `state`:

  the detector's internal statistics. Engine internals: their shape
  differs by `method` and is not part of the interface.

## Short baselines, and starting without one

The calibration of every monitor treats the baseline's mean and standard
deviation as the truth. Estimated from few observations they are not,
and the price is early false alarms. Measured on independent normal data
([`cpt_calibration`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibration.md)),
a CUSUM calibrated to one false alarm per 500 observations raised one
within the first 50 in 29% of streams when its baseline had 20
observations and in 14% when it had 100. A chart that deserves its
average may do so in 10% at most: \\n / b\\ by observation \\n\\ for an
average of \\b\\ (Ramdas 2026). The average hides it, because other
baselines make the chart slower than it should be.

With `self_start = TRUE` each observation is compared with the \\k\\
before it, \\T = \sqrt{k/(k+1)}(x - \bar x_k)/s_k\\, and \\z =
\Phi^{-1}(F\_{k-1}(T))\\ with \\F\_{k-1}\\ the distribution function of
Student's \\t\\ (Hawkins 1987). For independent normal data the \\z\\
are exactly independent standard normal whatever the unknown mean and
variance, so the calibration holds from the start: 6% in the experiment
above, after a warm-up of any length. `baseline` is then optional, and
the first `relearn` observations are the warm-up. The price is paid by
changes that come early, before the average they are compared with has
settled: a shift of half a standard deviation is found later (36
observations against 26, in the same experiment) while shifts of one and
two are found as fast.

## Control charts

`"cusum"` and `"ewma"` are the two charts statistical process control
runs, and they are sequential changepoint detectors under another name.
Each standardises the stream by the baseline's mean and standard
deviation (Phase I; the baseline should be in control) and then monitors
it (Phase II). The CUSUM keeps \\S_t^+ = \max(0, S\_{t-1}^+ + z_t - k)\\
and \\S_t^- = \max(0, S\_{t-1}^- - z_t - k)\\ and alarms when either
reaches \\h\\; the EWMA keeps \\z_t = \lambda x_t + (1 - \lambda)
z\_{t-1}\\ and alarms when it leaves \\\pm L \sqrt{\lambda / (2 -
\lambda)}\\. The limit is solved for `arl0` by the Markov-chain
approximation of the run length (Brook and Evans 1972; Lucas and
Saccucci 1990), which reproduces the published tables: a CUSUM with
`k = 0.5` and \\h = 4\\ or 5 has in-control run lengths of 168 and 465,
and an EWMA with `lambda = 0.1` and \\L = 2.814\\ one of 500. Measured
through this function with a 5,000-observation baseline and
`arl0 = 100`, the first alarm on in-control data came after 99.4
observations on average for the CUSUM and 99.8 for the EWMA (400 runs
each, standard errors about 5). A limit fixed by hand is translated back
into the run length it gives. Rational subgroups, run rules and
capability indices are not modelled; for a formal quality-control
programme use a dedicated package such as qcc.
`autoplot(plot_type = "control_chart")` draws the chart.

## The likelihood ratio chart

`"focus"` alarms when \\\max_s (Z_t - Z_s)^2/(t - s)\\ reaches its
threshold, with \\Z_t\\ the running sum of the standardised stream:
twice the log likelihood ratio of a shift in mean of any size after
observation \\s\\, maximised over every \\s\\. A CUSUM is this chart
with the size fixed at \\2k\\. Only starts on the lower (for a fall,
upper) convex hull of the running sum can be the maximum, so a handful
are kept instead of all of them. The limits were measured by simulation
with this function for `arl0` from 20 to 40,000, and follow the theory
of Siegmund and Venkatraman (1995) beyond. With all charts set to raise
a false alarm in the first 1,000 observations of 10% of streams, the
median delay for shifts of 0.25, 0.5, 1 and 2 standard deviations was
192, 53, 16 and 5 observations; for a CUSUM with `k = 0.5` 443, 54, 14
and 5, and with `k = 0.25` 165, 44, 17 and 8 (400 streams each).

## The e-detector, and why it is implemented rather than wrapped

Shin, Ramdas and Rinaldo (2023) give a nonparametric sequential
framework with non-asymptotic control of the average run length, and it
has no R implementation. The construction used here is the mixture
Shiryaev-Roberts e-detector for a sub-Gaussian shift. For each candidate
shift \\\delta\\ the increment is the likelihood ratio \\e_t^{(\delta)}
= \exp(\delta (X_t - \mu_0)/\sigma^2 - \delta^2/(2\sigma^2))\\, which
has unit mean under the null; the running statistic is \\R_t^{(\delta)}
= (1 + R\_{t-1}^{(\delta)}) e_t^{(\delta)}\\; the shifts are combined by
*averaging*, \\M_t = K^{-1} \sum\_\delta R_t^{(\delta)}\\; and an alarm
is raised the first time \\M_t \ge 1/\alpha\\.

The averaging is not a detail. Under the null \\M_t - t\\ is a mean-zero
martingale, so optional stopping at the alarm time \\\tau\\ gives
\\E\_\infty\[\tau\] = E\_\infty\[M\_\tau\] \ge 1/\alpha\\: a
finite-sample lower bound on the in-control average run length, with no
asymptotics and no calibration run. A convex combination of e-detectors
is an e-detector; a *maximum* of them is not, and taking one silently
multiplies the false-alarm rate by roughly the number of shifts mixed
over. The native monitors are labelled as such wherever they appear;
every other sequential detector wraps published, separately maintained
code.

## When did the change start?

An alarm comes after the change. Its `cp` column is the estimate made at
that moment, the start with the largest likelihood ratio.
[`cpt_confint`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)`(monitor)`
gives a confidence set for it, valid although the alarm chose when to
stop looking; see there.

## References

Shin J, Ramdas A, Rinaldo A (2023). “E-detectors: a nonparametric
framework for sequential change detection.” *The New England Journal of
Statistics in Data Science*, **1**(2), 229–260.
[doi:10.51387/23-NEJSDS51](https://doi.org/10.51387/23-NEJSDS51) .

Page ES (1954). “Continuous inspection schemes.” *Biometrika*,
**41**(1/2), 100–115.
[doi:10.1093/biomet/41.1-2.100](https://doi.org/10.1093/biomet/41.1-2.100)
.

Roberts SW (1959). “Control chart tests based on geometric moving
averages.” *Technometrics*, **1**(3), 239–250.
[doi:10.1080/00401706.1959.10489860](https://doi.org/10.1080/00401706.1959.10489860)
.

Brook D, Evans DA (1972). “An approach to the probability distribution
of CUSUM run length.” *Biometrika*, **59**(3), 539–549.
[doi:10.1093/biomet/59.3.539](https://doi.org/10.1093/biomet/59.3.539) .

Lucas JM, Saccucci MS (1990). “Exponentially weighted moving average
control schemes: properties and enhancements.” *Technometrics*,
**32**(1), 1–12.
[doi:10.1080/00401706.1990.10484583](https://doi.org/10.1080/00401706.1990.10484583)
.

Hawkins DM (1987). “Self-starting cusum charts for location and scale.”
*The Statistician*, **36**(4), 299–316.
[doi:10.2307/2348827](https://doi.org/10.2307/2348827) .

Romano G, Eckley IA, Fearnhead P, Rigaill G (2023). “Fast online
changepoint detection via functional pruning CUSUM statistics.” *Journal
of Machine Learning Research*, **24**(81), 1–36.

Siegmund D, Venkatraman ES (1995). “Using the generalized likelihood
ratio statistic for sequential detection of a change-point.” *The Annals
of Statistics*, **23**(1), 255–271.
[doi:10.1214/aos/1176324466](https://doi.org/10.1214/aos/1176324466) .

Ramdas A (2026). “Why ARL control (alone) can be meaningless in
sequential change detection, and a fix.” *arXiv preprint
arXiv:2612.19498*.
[doi:10.48550/arXiv.2612.19498](https://doi.org/10.48550/arXiv.2612.19498)
.

## See also

[`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md),
[`alarms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/alarms.md),
[`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md),
[`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md).

## Examples

``` r
set.seed(2026)
mon <- cpt_monitor("edetector", baseline = rnorm(100))
mon <- cpt_update(mon, rnorm(50))          # still in control
mon <- cpt_update(mon, rnorm(50, 3))       # a change arrives
alarms(mon)
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1    51      134.       100    50
cpt_confint(mon)                           # when did it start?
#> # A tibble: 1 × 8
#>   alarm    cp ci_lower ci_upper level source     set_size n_after
#>   <int> <int>    <int>    <int> <dbl> <chr>         <int>   <int>
#> 1    51    50       46       50  0.95 sequential        5      49

# no baseline at all: each observation is compared with those before it
mon <- cpt_monitor("focus", self_start = TRUE)
alarms(cpt_update(mon, c(rnorm(100), rnorm(50, 2))))
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   104      15.7      12.3   100
```
