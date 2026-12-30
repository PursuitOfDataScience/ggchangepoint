# Compare multiple changepoint detection methods

Runs several detectors on the same data, or takes fits already made, and
draws them side by side. `ggcpt_compare_table()` returns the same
comparison as a tibble. Both take what
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
takes: a time series object or an `index`, missing values (with
`na_action`), several coordinates (for methods that accept them).
Respects
[`future::plan()`](https://future.futureverse.org/reference/plan.html)
for parallel execution if the future.apply package is available.

## Usage

``` r
ggcpt_compare(
  x,
  methods = c("pelt", "binseg", "amoc"),
  layout = c("facet", "overlay"),
  change_in = "mean",
  seed = NULL,
  index = NULL,
  ...
)

ggcpt_compare_table(
  x,
  methods = c("pelt", "binseg", "amoc"),
  change_in = "mean",
  seed = NULL,
  index = NULL,
  ...
)
```

## Arguments

- x:

  The series: anything
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  accepts as one series. Or a `ggcpt` fit, which is shown first and
  whose series the `methods` are run on; or a list of fits of one
  series, in which case no method is run unless `methods` is given.

- methods:

  Character vector of method names, or a list that mixes names and
  finished fits: `list("pelt", tuned = my_fit)`. Names of the list label
  the panels.

- layout:

  Layout type. `"facet"` (default) shows one panel per method;
  `"overlay"` draws all changepoints in one panel, colour-coded. The
  overlay **dodges** the rules horizontally so that two methods agreeing
  on an index are both visible, which moves each rule by up to half an
  observation, so read positions off `"facet"`, or off
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html), and treat
  the overlay as a picture of agreement rather than of location.

- change_in:

  What to detect change in. Passed to each detector.

- seed:

  Optional seed for reproducible parallelism. Passed to
  [`future.apply::future_lapply()`](https://future.apply.futureverse.org/reference/future_lapply.html)
  as `future.seed`, and to
  [`set.seed()`](https://rdrr.io/r/base/Random.html) when running
  sequentially. Left `NULL` under a parallel plan, `future.seed = TRUE`
  is used, so the workers get parallel-safe streams but the run is not
  reproducible. The seed is scoped to this call: `.Random.seed` is saved
  and restored, so a seeded call inside a simulation loop does not pin
  the loop's own stream.

- index:

  Optional time index, one value per observation.

- ...:

  Additional arguments passed to each detector.

## Value

For `ggcpt_compare()`, a ggplot object. For `ggcpt_compare_table()`, a
tibble with one row per changepoint and columns `method`, `cp`,
`cp_index` (when the series has a time index), `cp_value`, `status` and
`message`. A method that found nothing has one row with `cp = NA` and
`status = "none"`; one that did not run has `status = "failed"` and the
reason in `message`; the others have `status = "found"`.

## A method that does not run

An engine that is not installed, or that fails on this series, does not
stop the comparison. Its panel, or its row, says so and why. The call
fails only when no method runs, or when the data or an argument is wrong
for all of them.

## Choosing the method by its answer

Running several methods and reporting the one that found a change, as if
it were the only one run, is a garden of forking paths with a plot
attached, and 56 methods behind one call make it easier here than
anywhere else. A method chosen because of its answer carries no valid
p-value, and neither does any test at its changepoints: the selection
across methods is a second selection on top of the one each method
already makes (see
[`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md)'s
`selection_adjusted`). Choose the method before seeing the data
([`cpt_recommend()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_recommend.md)
answers from what you know about the problem, not from the series), or
report every method you ran. Agreement across methods, as
[`cpt_consensus()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_consensus.md)
counts it, is a robustness display, not a correction: the methods share
engines, costs and assumptions.

## See also

Other plotting:
[`ggcpt_eval()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_eval.md),
[`ggcpt_interactive()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_interactive.md),
[`ggcptplot()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcptplot.md),
[`ggecpplot()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggecpplot.md)

## Examples

``` r
set.seed(2022)
x <- c(rnorm(100, 0, 1), rnorm(100, 10, 1))
ggcpt_compare(x, methods = c("pelt", "binseg"))


# A fit of your own next to two other methods
mine <- cpt_detect(x, method = "pelt", penalty = 40)
ggcpt_compare_table(mine, methods = c("binseg", "amoc"))
#> # A tibble: 3 × 5
#>   method    cp cp_value status message
#>   <chr>  <int>    <dbl> <chr>  <chr>  
#> 1 pelt     100    0.467 found  NA     
#> 2 binseg   100    0.467 found  NA     
#> 3 amoc     100    0.467 found  NA     
```
