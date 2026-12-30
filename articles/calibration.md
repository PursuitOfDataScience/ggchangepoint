# Calibration: What the Package Promises, and What It Delivers

Every interval in this package has a level, every test a size, and every
monitor a false-alarm rate. A number like that is a promise, and a
promise nobody measures can be wrong for years while every call
succeeds: before 0.5.0 the e-detector’s run-length bound was off by a
factor of two, and it was found only because someone measured it.

This page is the measurement. Each row is one guarantee the
documentation states, checked by simulation, with the realised value and
its Monte Carlo standard error. The 65 rows ship with the package as
`cpt_calibration` and are regenerated for each release by
`data-raw/calibration.R`.

## Intervals: do they cover?

| Call | Setting | Promised | Delivered | MC s.e. | Replicates |
|:---|:---|:---|:---|:---|---:|
| `cpt_detect(x, method = "strucchange")` | native 95% interval, one change of 1.5 sd, n = 200 | 95.0% | 95.3% | 0.5% | 2000 |
| `cpt_detect(x, method = "smuce", alpha = 0.05)` | stepR jump interval at 1 - alpha, one change of 1.5 sd, n = 200 | 95.0% | 100.0% | 0.0% | 2000 |
| `cpt_confint(cpt_detect(x), method = "bootstrap")` | residual bootstrap, B = 199, one change of 1.5 sd, n = 200 | 95.0% | 96.8% | 0.6% | 999 |
| `cpt_confint(cpt_detect(x), method = "conformal")` | CONCH, B = 199, one change of 1.5 sd, n = 200 | 95.0% | 97.0% | 0.5% | 1000 |
| `cpt_confint(<cpt_monitor>)` | CUSUM with a baseline of 100, a shift of 1 sd after 150, N(0, 1) | 95.0% | 99.5% | 0.3% | 643 |
| `cpt_confint(<cpt_monitor>)` | CUSUM with a baseline of 100, a shift of 1 sd after 150, t(3) at unit variance | 95.0% | 100.0% | 0.0% | 393 |
| `cpt_confint(<cpt_monitor>)` | CUSUM with a baseline of 100, a shift of 1 sd after 150, exponential, skewed | 95.0% | 99.1% | 0.5% | 430 |
| `cpt_confint(fit, method = "conformal", score = "rank")` | CONCH on a rank score, B = 199, located by Pettitt’s test, t(2) noise, one change of 2, n = 200 | 95.0% | 95.6% | 0.7% | 999 |

Coverage is scored on one change after observation 100 of 200,
conditional on a changepoint landing within 20 positions of the truth.
SMUCE’s jump intervals are simultaneous over all changepoints at level
`1 - alpha`, and conservative for a single change. The conformal sets
assume no distribution, and `score = "rank"` keeps them short when the
noise has heavy tails.

[`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
on a monitor answers another question, when the shift behind an alarm
began, and covers 99.1% to 100.0% of the time on normal, heavy-tailed
and skewed streams.

## Tests: do they reject 5% of the time?

| Call | Setting | Promised | Delivered | MC s.e. | Replicates |
|:---|:---|:---|:---|:---|---:|
| `cpt_test_at(x, when = 51)` | Welch t, Gaussian noise, n = 100 | 5.0% | 4.0% | 0.4% | 2000 |
| `cpt_test_at(x, when = 51, family = "poisson")` | exact test of two rates, Poisson(4) counts, n = 100 | 5.0% | 3.8% | 0.4% | 2000 |
| `cpt_test_at(x, when = 51, family = "binomial")` | Fisher’s exact test, Bernoulli(0.3), n = 100 | 5.0% | 2.9% | 0.4% | 2000 |
| `cpt_test_at(x, when = 51, family = "exponential")` | exact F test of two rates, exponential waits, n = 100 | 5.0% | 5.9% | 0.5% | 2000 |
| `cpt_test_at(x, when = 51, family = "l1")` | Wilcoxon rank-sum, t(3) noise, n = 100 | 5.0% | 4.9% | 0.5% | 2000 |
| `cpt_test_at(x, when = 51, window = 5)` | largest statistic over +/-5, permutation, B = 199, n = 100 | 5.0% | 4.8% | 0.5% | 2000 |
| `cpt_test_null(x)` | CUSUM on the long-run standard deviation, Gaussian noise, n = 200 | 5.0% | 3.5% | 0.4% | 2000 |
| `cpt_test_null(x, method = "pettitt")` | Pettitt’s approximation, Gaussian noise, n = 200 | 5.0% | 3.1% | 0.4% | 2000 |
| `cpt_test_null(x, method = "supF")` | sup-F, 15% trimming, Gaussian noise, n = 200 | 5.0% | 5.0% | 0.5% | 2000 |
| `cpt_test(cpt_detect(x, method = "amoc", penalty = "None"))` | Welch t at the one changepoint amoc always returns, Gaussian noise, n = 200 (selection_adjusted = FALSE) | 5.0% | 54.6% | 1.1% | 1899 |
| `cpt_attribute(fit, alpha = 0.05)` | ARM, Westfall-Young, B = 199; 8 t(3) coordinates, 2 shifted by 1, location from an aggregate CUSUM, n = 120 | 5.0% | 3.1% | 0.5% | 1000 |
| `cpt_abruptness(cpt_detect(x))` | step rejected for a ramp, level 0.95; one abrupt change of 2 sd, n = 300 | 5.0% | 1.8% | 0.3% | 2000 |
| `cpt_panel(X, pooling = "common", control = "none")` | Wilcoxon at a location the other series chose; three series of 200, one shifted by 1 sd; an unchanged series at the common changepoint | 5.0% | 5.0% | 0.5% | 1985 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, independent N(0, 1), n = 200 | 5.0% | 5.2% | 1.1% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, independent t(3), n = 200 | 5.0% | 3.2% | 0.9% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, AR(1) noise at 0.4, n = 200 | 5.0% | 2.2% | 0.7% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, AR(1) noise at 0.7, n = 200 | 5.0% | 2.5% | 0.8% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, independent N(0, 1), n = 1,000 | 5.0% | 2.8% | 0.8% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, independent t(3), n = 1,000 | 5.0% | 4.0% | 1.0% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, AR(1) noise at 0.4, n = 1,000 | 5.0% | 2.5% | 0.8% | 400 |
| `cpt_detect(x, penalty = cpt_calibrate(x))` | pelt, target 0.05, B = 199, AR(1) noise at 0.7, n = 1,000 | 5.0% | 2.0% | 0.7% | 400 |
| `cpt_count_bound(x)` | 95% bound, no change, N(0, 1), n = 200 | 5.0% | 4.0% | 0.4% | 2000 |
| `cpt_count_bound(x)` | 95% bound, no change, t(2), n = 200 | 5.0% | 4.2% | 0.4% | 2000 |
| `cpt_count_bound(x)` | 95% bound, no change, Cauchy, n = 200 | 5.0% | 4.0% | 0.4% | 2000 |
| `cpt_count_bound(x)` | 95% bound, no change, Poisson(2) with ties, n = 200 | 5.0% | 4.7% | 0.5% | 2000 |
| `cpt_count_bound(x)` | 95% bound, three changes of 2 sd, N(0, 1), n = 200 | 5.0% | 0.7% | 0.2% | 2000 |
| `cpt_test_null(x)` | CUSUM on the long-run standard deviation, t(3) noise, n = 200 | 5.0% | 3.6% | 0.4% | 2000 |
| `cpt_test_null(x)` | CUSUM on the long-run standard deviation, AR(1) noise at 0.3, n = 200 | 5.0% | 5.9% | 0.5% | 2000 |
| `cpt_test_null(x)` | CUSUM on the long-run standard deviation, AR(1) noise at 0.6, n = 200 | 5.0% | 6.3% | 0.5% | 2000 |
| `cpt_test_null(x, variance = "selfnorm")` | self-normalised CUSUM, AR(1) noise at 0.6, n = 200 | 5.0% | 7.5% | 0.6% | 2000 |
| `cpt_test_null(x, variance = "segment")` | CUSUM on the independent-noise standard deviation, AR(1) noise at 0.6, n = 200, where it does not apply | 5.0% | 67.3% | 1.0% | 2000 |
| `cpt_test_at(x, when = 51, variance = "longrun")` | long-run standard error, AR(1) noise at 0.6, n = 100 | 5.0% | 7.0% | 0.6% | 2000 |
| `cpt_detect(x, method = "kernel")` | 99 permutations, level 0.05, t(2) noise, n = 100 | 5.0% | 5.1% | 0.5% | 2000 |
| `cpt_detect(X, method = "kernel")` | 99 permutations, level 0.05, ten coordinates of N(0, 1), n = 100 | 5.0% | 5.0% | 0.5% | 2000 |
| `cpt_detect(d, method = "kernel")` | 99 permutations, level 0.05, distances between letter counts in strings of 40, n = 100 | 5.0% | 5.1% | 0.5% | 2000 |
| `cpt_panel(X, pooling = "none")` | 199 random shifts; 40 series of 200, each with a change of 3 sd at a random place of its own | 5.0% | 5.2% | 0.5% | 2000 |

**A date fixed in advance.** Every family of
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md)
holds its size. The exact Poisson and Fisher tests are conservative, as
tests of discrete data are, and the windowed search pays for looking
across eleven dates with a permutation distribution of the maximum.

**A change anywhere.**
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)
scales its CUSUM by the long-run standard deviation, which keeps it at
6.3% on strongly autocorrelated noise. The same test on the standard
deviation of independent noise rejects 67.3% of such series, all without
a change. That row is here to show what the default avoids.

**A location the data chose.** Forced to report one changepoint on pure
noise, the naive test at it rejects 54.6% of the time at a nominal 5%.
This is the row that explains `selection_adjusted = FALSE`: the p-value
is valid only for a location chosen without the data, which is what
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md)
is for.

**A calibrated penalty.** The penalty
[`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)
finds on a series keeps `pelt` at 2.0% to 5.2% false alarms at a nominal
5%, for independent, heavy-tailed and autocorrelated noise.

**How many changes are certain.**
[`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)
exceeds the true number in at most 5% of series under any noise
distribution, Cauchy included; with real changes present it is far more
careful than that, 0.7%.

**Objects with a distance.** `kernel` compares its scan with
permutations of the same data, so its size is exact for numbers, vectors
and strings alike.

## Many series: how many of the calls are false?

| Call | Setting | Promised | Delivered | MC s.e. | Replicates |
|:---|:---|:---|:---|:---|---:|
| `cpt_screen(panel)` | Pettitt p-values, Benjamini-Hochberg; 100 series of 120, ten with a shift of 1 sd | 5.0% | 2.9% | 0.2% | 400 |
| `cpt_panel(X, pooling = "common")` | Benjamini-Hochberg across the series; 40 series of 200, 20 shifted by 0.5 sd | 5.0% | 2.4% | 0.2% | 400 |
| `cpt_screen(panel, test = "cusum")` | CUSUM on the long-run standard deviation, Benjamini-Hochberg; 100 series of 500 with AR(1) noise at 0.4, ten with a shift of 1 sd | 5.0% | 5.6% | 0.4% | 400 |

## Monitors: how often do they cry wolf?

| Call | Setting | Promised | Delivered | MC s.e. | Replicates |
|:---|:---|:---|:---|:---|---:|
| `cpt_monitor("cpm", arl0 = 500)` | Mann-Whitney statistic, in-control N(0, 1), stream of 4,000 | 500 | 548 | 27 | 400 |
| `cpt_monitor("edetector", baseline = b, alpha = 0.01)` | in-control N(0, 1) after a baseline of 100, stream of 2,000; the guarantee is at least 1 / alpha | 100 | 186 | 11 | 400 |
| `cpt_monitor("cusum", arl0 = 500)` | k = 0.5, limit from the Markov chain, in-control N(0, 1) after a baseline of 2,000, stream of 4,000 | 500 | 495 | 25 | 400 |
| `cpt_monitor("ewma", arl0 = 500)` | lambda = 0.2, limit from the Markov chain, in-control N(0, 1) after a baseline of 2,000, stream of 4,000 | 500 | 531 | 28 | 400 |

The e-detector promises a lower bound, an average run length of at least
`1 / alpha`, and delivers nearly twice that. An average can still hide a
bad start, so the next table counts the streams with a false alarm in
the first observations. For a chart that averages one false alarm per
500 observations, `n / 500` of the streams is the most to expect by time
`n` (Ramdas 2026):

| Call | Setting | Promised | Delivered | MC s.e. | Replicates |
|:---|:---|:---|:---|:---|---:|
| `cpt_monitor("cusum", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 50 | 10.0% | 6.3% | 0.5% | 2000 |
| `cpt_monitor("cusum", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 200 | 40.0% | 34.4% | 1.1% | 2000 |
| `cpt_monitor("cusum", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 250 | 50.0% | 37.4% | 1.1% | 2000 |
| `cpt_monitor("ewma", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 50 | 10.0% | 8.1% | 0.6% | 2000 |
| `cpt_monitor("ewma", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 200 | 40.0% | 32.4% | 1.0% | 2000 |
| `cpt_monitor("ewma", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 250 | 50.0% | 39.6% | 1.1% | 2000 |
| `cpt_monitor("focus", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 50 | 10.0% | 7.6% | 0.6% | 2000 |
| `cpt_monitor("focus", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 200 | 40.0% | 33.2% | 1.1% | 2000 |
| `cpt_monitor("focus", arl0 = 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 250 | 50.0% | 40.2% | 1.1% | 2000 |
| `cpt_monitor("edetector", alpha = 1 / 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 50 | 10.0% | 3.6% | 0.4% | 2000 |
| `cpt_monitor("edetector", alpha = 1 / 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 200 | 40.0% | 17.6% | 0.9% | 2000 |
| `cpt_monitor("edetector", alpha = 1 / 500, self_start = TRUE)` | no baseline, in-control N(0, 1), n = 250 | 50.0% | 22.0% | 0.9% | 2000 |
| `cpt_monitor("cusum", baseline = b, arl0 = 500)` | a baseline of 20, in-control N(0, 1), n = 50 | 10.0% | 29.2% | 1.0% | 2000 |
| `cpt_monitor("cusum", baseline = b, arl0 = 500)` | a baseline of 100, in-control N(0, 1), n = 50 | 10.0% | 13.8% | 0.8% | 2000 |

Every self-starting monitor stays below that line at all three lengths.
The last two rows are charts set from a short baseline, whose estimated
mean and standard deviation are then treated as exact: a baseline of 20
triples the early alarms. `self_start = TRUE` is the answer to a short
history.

## What is not measured here

[`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md)’s
choice of the number of changepoints and the intervals of the Bayesian
engines have no row. A guarantee without a row is a claim, not a
measurement.

## Regenerating it

``` r
# from the package source, with a pinned R
MEASURE_CORES=8 Rscript data-raw/calibration.R
Rscript data-raw/build_measured_data.R
```

Each cell draws from its own random stream, so the rows are independent
measurements.

## Reference

Ramdas, A. (2026). Why ARL control (alone) can be meaningless in
sequential change detection, and a fix. arXiv:2612.19498.
