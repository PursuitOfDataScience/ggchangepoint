# Choose the number of changepoints

Builds a ladder of candidate segmentations with \\K = 0, 1, \ldots\\
changepoints and scores each one, returning the chosen \\K\\, the
criterion curve behind the choice, and the fitted result at that \\K\\.
Five criteria are available, including the consistent sample-splitting
cross-validation of Zou, Wang and Li (2020) and the segment-length mBIC
of Zhang and Siegmund (2007).

## Usage

``` r
cpt_select(
  x,
  method = "pelt",
  criterion = c("bic", "mbic", "aic", "crops_elbow", "cv", "stability"),
  k_max = 20,
  folds = 5,
  B = 100,
  change_in = "mean",
  index = NULL,
  seed = NULL,
  ...
)

# S3 method for class 'ggcpt_selection'
print(x, ...)

# S3 method for class 'ggcpt_selection'
tidy(x, ...)

# S3 method for class 'ggcpt_selection'
autoplot(
  object,
  plot_type = c("criterion", "segmentation", "ladder"),
  max_facets = 12,
  ...
)
```

## Arguments

- x:

  A numeric vector, or a `ggcpt` object (its series and method are
  used).

- method:

  Detection method used to build the candidate ladder. Defaults to
  `"pelt"`. Taken from `x` when it is a `ggcpt`. Every rung is a
  segmentation the method itself returns; see the section on the ladder.

- criterion:

  Which criterion selects \\K\\:

  `"bic"`

  :   BIC over the ladder: the `cost` column (\\-2\log L\\ up to an
      additive constant) plus \\\log n\\ for each parameter, the \\K\\
      locations included. For a change in mean that is
      \\n\log(\mathrm{RSS}/n) + (2K + 1)\log n\\: \\K\\ locations and
      \\K + 1\\ segment means. The section on the score gives the other
      change types. Stated because the `value` column is otherwise not
      reproducible: both the cost convention and the parameter count
      vary between authors.

  `"mbic"`

  :   the modified BIC of Zhang and Siegmund (2007), \\3K\log n + \sum_i
      \log(l_i/n)\\ on the **deviance** (\\-2\log L\\) scale, which is
      the scale the `cost` column is on; the same criterion is
      \\1.5K\log n + 0.5\sum_i \log(l_i/n)\\ on the log-likelihood
      scale, which is how
      [`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md)
      states it. It depends on the segment lengths \\l_i\\ and so cannot
      be expressed by
      [`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md)'s
      function of \\n\\ and \\k\\ alone. This is the one place in the
      package where the real Zhang-Siegmund penalty is computed. It is
      derived for a change in mean; where a segment has two parameters
      the \\3\\ becomes \\4\\, as in the changepoint package.

  `"aic"`

  :   AIC over the ladder: the same cost and the same parameter count as
      `"bic"`, with \\2\\ in place of \\\log n\\. That penalty does not
      grow with \\n\\, so it over-selects changepoints, often taking
      every rung offered: on a 300-point series with changes at 100 and
      200, `"bic"` and `"mbic"` both choose \\K = 2\\ and `"aic"`
      chooses the largest \\K\\ available. Included because people ask
      for it and because seeing the curve is instructive; `"bic"` or
      `"mbic"` is the better default.

  `"crops_elbow"`

  :   the knee of the CROPS cost-against-\\K\\ curve, made an explicit
      rule (maximum distance from the chord joining the endpoints, the
      standard Kneedle construction) rather than something eyeballed off
      a plot. An elbow needs \\K \ge 1\\, so this criterion **cannot
      return** \\K = 0\\.

  `"cv"`

  :   order-preserved sample-splitting cross-validation (COPPS) via
      crossvalidationCP. This is the criterion with a consistency
      guarantee. It chooses \\K\\ with that package's own least-squares
      estimator (a change in the *mean*), not by re-running `method`,
      which then supplies the segmentation at that \\K\\ (the
      least-squares one where `method` returns none with \\K\\
      changepoints). Note that `cpss`, the authors' own package, was
      removed from CRAN; crossvalidationCP is the supportable route.

  `"stability"`

  :   the largest \\K\\ whose changepoints are all re-detected, within
      five positions, in at least 95% of within-segment bootstrap
      replicates; where no \\K\\ reaches that, the one whose least
      stable changepoint does best. That lowest re-detection rate is the
      `value` column. A robustness criterion, not a model-selection one;
      use it to cross-check the others. It **cannot return** \\K = 0\\.

  `"bic"`, `"mbic"` and `"cv"` can return \\K = 0\\; `"aic"` in
  principle can and in practice (measured at \\n = 400\\) picked `k_max`
  or next to it at every true \\K\\. `cpt_select()` warns (class
  `ggchangepoint_selection_unadjusted`) when `"aic"` lands at the top of
  the ladder, and when `"crops_elbow"` or `"stability"` returns its
  smallest candidate.

- k_max:

  Largest number of changepoints considered. Defaults to `20`, capped at
  `floor(n / 4)`.

- folds:

  Folds for `criterion = "cv"`. Defaults to `5`; `2` gives the original
  COPPS split.

- B:

  Bootstrap replicates for `criterion = "stability"`. Defaults to `100`.

- change_in:

  Passed to the detector, and inherited from `x` when `x` is a `ggcpt`
  (an explicit value still wins). Defaults to `"mean"`.

- index:

  Optional time index (a vector of dates, or a `ts`, `xts`, `zoo` or
  `tsibble` passed as `x`), carried onto the chosen fit so
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  report the changepoint on your scale rather than as a position.
  Inherited from `x` when `x` is an indexed `ggcpt`.

- seed:

  Optional seed. The seed is scoped to this call: `.Random.seed` is
  saved and restored, so a seeded call inside a simulation loop does not
  pin the loop's own stream.

- ...:

  Additional arguments for
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md):
  `family`, `min_segment` and the engine's own. A fit passed as `x`
  brings the ones it was made with. `penalty` is what the ladder varies,
  so a value given here is used only where `criterion = "stability"`
  runs the detector again.

- object:

  A `ggcpt_selection` object (for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)).

- plot_type:

  `"criterion"` (the criterion against \\K\\, with the choice marked),
  `"segmentation"` (the series with the chosen segmentation) or
  `"ladder"` (small multiples showing how the segmentation coarsens as
  \\K\\ falls, the display that makes the choice inspectable rather than
  asserted).

- max_facets:

  Maximum number of rungs drawn by `plot_type = "ladder"`. Defaults to
  `12`.

## Value

A `ggcpt_selection` object: a list with `criterion_table` (one row per
candidate \\K\\: `k`, `value`, `cost`, `chosen`, and a `cpts`
list-column), `k` (the chosen number), `fit` (the `ggcpt` at that
\\K\\), `criterion` and `data`. Methods:
[`print()`](https://rdrr.io/r/base/print.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
with `plot_type = "criterion"`, `"segmentation"` or `"ladder"`.

## The ladder

A rung is a segmentation the method returns, so what a ladder holds
depends on the method:

- `"segneigh"`: the optimal segmentation with exactly \\K\\
  changepoints, for every \\K\\.

- `"binseg"` and `"binsegrcpp"`: the nested path of binary segmentation,
  one split at a time.

- The methods with a penalty (`"pelt"`, `"fpop"`, `"np"`, `"cpop"`,
  ...): every segmentation with up to `k_max` changepoints that is
  returned as the penalty moves over its range, found by interval
  subdivision as CROPS does (Haynes, Eckley and Fearnhead 2017). Some
  values of \\K\\ are optimal under no penalty and are absent. The fit
  chosen from such a ladder records the penalty that gives it, so tools
  that run it again find the same changepoints.

- `"amoc"`: no change, or its one change.

- Methods that tune themselves in another way return one segmentation;
  the function warns that there is nothing to choose.

## The score

The criteria score a candidate with the model it was found under. With
\\l_i\\ the length of segment \\i\\, the `cost` column is

- change in mean: \\n\log(\mathrm{RSS}/n)\\, \\2K + 1\\ parameters;

- change in variance: \\\sum_i l_i\log s_i^2\\ about the mean of the
  series, \\2K + 1\\ parameters;

- change in mean and variance: the same about each segment's own mean,
  \\3K + 2\\ parameters;

- change in slope: \\n\log(\mathrm{RSS}/n)\\ of the best continuous
  broken line, \\2K + 2\\ parameters;

- `family = "poisson"` and the others: minus twice that family's
  log-likelihood, \\2K + 1\\ parameters.

For any other change type (a change in distribution, say) the score is
the one for a change in mean and the function warns;
`criterion = "stability"` scores by re-detection and carries no such
assumption. `"cv"` always looks for changes in the mean.

## References

Zou C, Wang G, Li R (2020). “Consistent selection of the number of
change-points via sample-splitting.” *The Annals of Statistics*,
**48**(1), 413–439.
[doi:10.1214/19-AOS1814](https://doi.org/10.1214/19-AOS1814) .

Zhang NR, Siegmund DO (2007). “A modified Bayes information criterion
with applications to the analysis of comparative genomic hybridization
data.” *Biometrics*, **63**(1), 22–32.
[doi:10.1111/j.1541-0420.2006.00662.x](https://doi.org/10.1111/j.1541-0420.2006.00662.x)
.

Haynes K, Eckley IA, Fearnhead P (2017). “Computationally efficient
changepoint detection for a range of penalties.” *Journal of
Computational and Graphical Statistics*, **26**(1), 134–143.
[doi:10.1080/10618600.2015.1116445](https://doi.org/10.1080/10618600.2015.1116445)
.

## See also

[`cpt_crops()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_crops.md),
[`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md),
[`cpt_sensitivity()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_sensitivity.md).

## Examples

``` r
set.seed(2026)
x <- c(rnorm(80), rnorm(80, 4), rnorm(80, 1))
sel <- cpt_select(x, criterion = "bic", k_max = 6)
sel
#> ggcpt_selection (criterion: bic, method: pelt)
#>   Candidates scored: K = 0 to 6
#>   Chosen K:          2
#>   Locations:         80, 160
#> 
#> # A tibble: 7 × 4
#>       k value   cost chosen
#>   <int> <dbl>  <dbl> <lgl> 
#> 1     0 341.  335.   FALSE 
#> 2     1 233.  217.   FALSE 
#> 3     2  20.8  -6.60 TRUE  
#> 4     3  25.4 -13.0  FALSE 
#> 5     4  29.8 -19.5  FALSE 
#> 6     5  34.4 -25.9  FALSE 
#> 7     6  39.5 -31.8  FALSE 
ggplot2::autoplot(sel)

ggplot2::autoplot(sel, plot_type = "ladder")
```
