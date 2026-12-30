# Recommend a detection method

Turns the capability matrix and the package's measurements into an
answer. Given what the analyst knows about their problem (how many
dimensions, what kind of change, what the noise and the data look like,
how long the series is, how many changes they expect, whether they need
uncertainty or an online alarm), this returns the methods that fit, as
calls, with the power and false-alarm rate measured for each in that
situation, a reason and the caveats. It is a decision table, not a
model: everything it knows is in
[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
and the measurement tables
([`cpt_noise_benchmark`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_noise_benchmark.md),
[`cpt_data_types`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_data_types.md),
[`cpt_runtimes`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_runtimes.md)),
and making that explicit and printable is the point.

## Usage

``` r
cpt_recommend(
  dimension = c("univariate", "multivariate"),
  change_in = "mean",
  noise = c("iid", "heavy", "autocorrelated", "heteroscedastic"),
  n = NULL,
  need_uncertainty = FALSE,
  online = FALSE,
  installed_only = FALSE,
  n_expected = NULL,
  data_type = c("continuous", "counts", "binary", "proportion"),
  family = NULL,
  fit = NULL,
  jump = NULL
)

# S3 method for class 'ggcpt_recommendation'
tidy(x, ...)

# S3 method for class 'ggcpt_recommendation'
print(x, top = 5, ...)

# S3 method for class 'ggcpt_recommendation'
autoplot(object, top = 15, ...)
```

## Arguments

- dimension:

  `"univariate"` (default) or `"multivariate"`.

- change_in:

  What kind of change is expected: any value accepted by
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md).
  Defaults to `"mean"`.

- noise:

  Noise structure: `"iid"` (default), `"heavy"` (heavy-tailed),
  `"autocorrelated"`, or `"heteroscedastic"`.

- n:

  Series length. False alarms are scored at this length: a method that
  raises one in 300 correlated observations raises ten in 5,000. Methods
  the runtime table saw fail to finish at that length are left out (and
  listed), and the slow ones carry a caveat. Optional; without it the
  false alarms are those at 300 observations.

- need_uncertainty:

  Does the answer have to come with a confidence interval or
  significance region? Defaults to `FALSE`.

- online:

  Is detection sequential (alarms as data arrive) rather than
  retrospective? Defaults to `FALSE`.

- installed_only:

  Restrict to engines that are installed. Defaults to `FALSE`, so the
  recommendation names the right method even when it needs an install.

- n_expected:

  How many changes you expect, if you know. The single-change designs
  (`amoc`, `pettitt`, `buishand`, `snht`) cannot find a second one, so
  they are ranked down unless this is `1`.

- data_type:

  What the values are: `"continuous"` (default), `"counts"`, `"binary"`
  or `"proportion"`. A Gaussian cost raises many times the false
  positives on 0/1 data that it raises on Gaussian data, so methods are
  scored on what they were measured to do with this type, and those that
  can fit a cost for it (`family = "poisson"` or `"binomial"`) are
  scored, and recommended, with that argument.

- family:

  Optional distribution family the method must fit for this `change_in`
  (see
  [`cpt_families()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_families.md)).
  `"poisson"` and `"binomial"` imply `data_type` counts and binary.

- fit:

  Optional `ggcpt` fit already made. Its dimension, length and change
  type fill in the arguments not given; its values set the data type;
  and when its residuals are autocorrelated (see
  [`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md))
  the noise is taken as `"autocorrelated"` unless `noise` was given.

- jump:

  Optional expected change size, in noise standard deviations. With `n`,
  the top three candidates' power to find it under the stated noise is
  simulated
  ([`cpt_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_power.md)
  with 50 replicates), and the printout says so when no method is likely
  to.

- x:

  A `ggcpt_recommendation` object (for
  [`print()`](https://rdrr.io/r/base/print.html)).

- ...:

  Ignored.

- top:

  How many candidates to print. Defaults to `5`.

- object:

  A `ggcpt_recommendation` object (for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)).

## Value

A `ggcpt_recommendation` tibble ordered by suitability, with columns
`method`, `engine`, `installed`, `score`, `tie` (candidates with the
same score share a number: the recommender cannot tell them apart on
what was supplied), `call` (the
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
call to run, with the change type, the family and the noise model the
recommendation depends on), `hits` and `of` (real changes found per
series in the benchmark, and how many there were), `false_positives` and
`fp_n` (false changes per series, and the length they were measured at),
`power` (when `jump` is given), `why` and `caveat`. The measured columns
are `NA` where nothing was measured for this question.
[`print()`](https://rdrr.io/r/base/print.html) reads as advice and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
shows the scores and the ties.

## How the score is built

It starts from \\3 - E\\, where \\E\\ is the number of errors per series
the method was measured to make: real changes missed, plus false alarms.
For continuous data the misses come from
[`cpt_noise_benchmark`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_noise_benchmark.md)
(two shifts in the mean of 300 observations, in the stated noise), and
the false alarms are those of that benchmark or those on pure noise of
length `n`
([`cpt_null_sizes`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_sizes.md)),
whichever is larger. Between measured lengths they are interpolated;
beyond the longest they are the ones at the longest, and the printout
says so. The method's best setting of its noise-model argument counts,
and is the one in `call`. For counts, 0/1 data and proportions both come
from
[`cpt_data_types`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_data_types.md),
for the family in `call`. \\E\\ is rounded to quarters, which is what
forty series can tell apart. A method with more than one false alarm per
series, or one that finds fewer than a quarter of the real changes,
loses another 3. With a binomial cost, one that puts the change several
observations late loses a quarter, and its caveat says how late.

Both benchmarks are of shifts in the mean of one series. For any other
question a method starts at 1 and the printout says that nothing was
measured.

Then: minus 3 for a single-change design unless `n_expected = 1`; plus 1
for a location interval and 0.5 for a posterior when uncertainty is
needed; at \\n \ge 5000\\, plus 0.5 for a fast engine and minus 1 for a
slow one; and small tie-breakers for the general-purpose methods (0.25)
and for an installed engine (0.1). Sort by `false_positives` instead if
a false alarm costs you more than a miss.

## See also

[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md),
[`cpt_consensus()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_consensus.md),
[`cpt_cite()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_cite.md).

## Examples

``` r
cpt_recommend(noise = "autocorrelated", n = 5000)
#> Recommended methods for: univariate series, change in mean, autocorrelated noise, n = 5000
#> 
#> 1. cpt_detect(x, method = "wcm")
#>    measured: 1.7 of 2 changes found and 0.55 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under autocorrelated noise; fast at this length
#> 2. cpt_detect(x, method = "decafs")
#>    measured: 0.78 of 2 changes found and 0.17 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under autocorrelated noise; fast at this length
#> 3. cpt_detect(x, method = "kcp")
#>    measured: 1.75 of 2 changes found and 0.2 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under autocorrelated noise
#>    caveat: slow at n = 5,000
#> 4. cpt_detect(x, method = "ga")
#>    measured: 1.23 of 2 changes found and 0.22 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under autocorrelated noise
#>    caveat: slow at n = 5,000
#> 5. cpt_detect(x, method = "sn")
#>    measured: 1.57 of 2 changes found and 0.98 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under autocorrelated noise
#>    caveat: slow at n = 5,000
#> 
#> (34 further candidate(s); the full table is the return value.)
#> 
#> Methods with a penalty (pelt, fpop, np, ...) are scored at their default one, which
#> assumes independent Gaussian noise. cpt_calibrate(x) sets it to the noise in your series.
#> 
#> Cite the method you use with cpt_cite(). Cross-check the choice with
#> cpt_robustness() and cpt_assumptions().
cpt_recommend(data_type = "counts", n_expected = 2)
#> Recommended methods for: univariate series, change in mean, iid noise, counts data, 2 change(s) expected
#> 
#> 1. cpt_detect(x, method = "binseg", family = "poisson")
#>    measured: the change found in 100% of series and 0 false per series (n = 400)
#>    why: handles change_in = "mean"; measured on counts data; fits a poisson cost
#> 2. cpt_detect(x, method = "pelt", family = "poisson")
#>    measured: the change found in 100% of series and 0 false per series (n = 400)
#>    why: handles change_in = "mean"; measured on counts data; fits a poisson cost
#> 3. cpt_detect(x, method = "mosum")
#>    measured: the change found in 100% of series and 0.05 false per series (n = 400)
#>    why: handles change_in = "mean"; measured on counts data
#> 4. cpt_detect(x, method = "binsegrcpp", family = "poisson")
#>    measured: the change found in 100% of series and 0 false per series (n = 400)
#>    why: handles change_in = "mean"; measured on counts data; fits a poisson cost
#> 5. cpt_detect(x, method = "bocpd", family = "poisson")
#>    measured: the change found in 100% of series and 0 false per series (n = 400)
#>    why: handles change_in = "mean"; measured on counts data; fits a poisson cost
#> 
#> 3 candidates tie for first on the information supplied: binseg, pelt, mosum. What would separate them: `n_expected`, `n`, `data_type`, `need_uncertainty`, or a `fit` to read the residuals of.
#> 
#> (34 further candidate(s); the full table is the return value.)
#> 
#> Cite the method you use with cpt_cite(). Cross-check the choice with
#> cpt_robustness() and cpt_assumptions().
cpt_recommend(dimension = "multivariate", change_in = "covariance")
#> Recommended methods for: multivariate series, change in covariance, iid noise
#> Note: no benchmark covers several coordinates, so the order rests on what each method can do, not on how well it was measured to do it.
#> 
#> 1. cpt_detect(x, method = "fcov", change_in = "covariance")
#>    why: handles change_in = "covariance"
#> 2. cpt_detect(x, method = "hdcov", change_in = "covariance")
#>    why: handles change_in = "covariance"
#> 3. cpt_detect(x, method = "kwc", change_in = "covariance")
#>    why: handles change_in = "covariance"
#> 4. cpt_detect(x, method = "sbs", change_in = "covariance")
#>    why: handles change_in = "covariance"
#> 
#> 4 candidates tie for first on the information supplied: fcov, hdcov, kwc, sbs. What would separate them: `n_expected`, `n`, `data_type`, `need_uncertainty`, or a `fit` to read the residuals of.
#> 
#> Cite the method you use with cpt_cite(). Cross-check the choice with
#> cpt_robustness() and cpt_assumptions().
```
