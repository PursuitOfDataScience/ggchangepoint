# Changepoints in a panel of related series: shared, partly shared, or not

Detects changepoints across a panel of related series (stores, sensors,
hospitals, the cells of an experiment) by borrowing strength across
them. A change the series share is found from all of them at once, so a
shift too small for any one series to show is found when enough series
carry it; each common changepoint is then tested series by series, so
the answer says which members of the panel moved with it; and, under
partial pooling, each series is searched again for changes of its own.

## Usage

``` r
cpt_panel(
  x,
  method = "pelt",
  pooling = c("partial", "common", "none"),
  alpha = 0.05,
  control = c("fdr", "fdr_dependent", "fwer", "none"),
  change_in = "mean",
  common_penalty = NULL,
  min_segment = NULL,
  tolerance = 5,
  y = NULL,
  index = NULL,
  group = NULL,
  seed = NULL,
  keep_fit = FALSE,
  ...,
  n_shift = 999
)

# S3 method for class 'ggcpt_panel'
print(x, ...)

# S3 method for class 'ggcpt_panel'
tidy(x, ...)

# S3 method for class 'ggcpt_panel'
glance(x, ...)

# S3 method for class 'ggcpt_panel'
autoplot(object, type = c("raster", "support", "series"), ...)
```

## Arguments

- x:

  The panel. Wide: a numeric matrix or data frame with one column per
  series, or a list of numeric vectors, as for
  [`cpt_batch()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_batch.md).
  Long: a data frame with `group` naming the column(s) that identify
  each series, a dplyr-grouped data frame, or a keyed `tsibble`, as for
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md);
  `y` and `index` then select the value and time columns. For the
  [`print()`](https://rdrr.io/r/base/print.html),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`glance()`](https://generics.r-lib.org/reference/glance.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  methods, a `ggcpt_panel` object.

- method:

  Detection method for each series' own search (pooling `"partial"` and
  `"none"`): any method
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  takes. Defaults to `"pelt"`. The common changepoints come from the
  pooled search whatever this is.

- pooling:

  How much the series share:

  `"partial"`

  :   (default) the common changepoints from the pooled search, each
      kept for the series that support it, plus every series' own
      changepoints found by `method` around them (they are passed to
      [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
      as `fixed`).

  `"common"`

  :   the common changepoints only: one segmentation for the panel, with
      each series' support tested.

  `"none"`

  :   every series on its own, as
      [`cpt_batch()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_batch.md)
      does; changepoints of different series within `tolerance` of each
      other are then reported together as aligned events, each with the
      probability that chance alone lines up as many (see the section on
      aligned events). Nothing is pooled, and series may differ in
      length.

- alpha:

  Error level of the support tests. Defaults to `0.05`.

- control:

  How the support tests of one common changepoint are adjusted across
  the series: `"fdr"` (default, Benjamini-Hochberg), `"fdr_dependent"`
  (Benjamini-Yekutieli), `"fwer"` (Holm) or `"none"`, as in
  [`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md).

- change_in:

  What changes. The pooled search finds changes in level, so pooling
  `"partial"` and `"common"` take `"mean"` only; under `"none"`,
  anything `method` supports.

- common_penalty:

  Penalty per common changepoint in the pooled search. Defaults to \\p +
  2\sqrt{p \log n} + 2 \log n\\ for \\p\\ series (constant ones are not
  counted) of length \\n\\; see the section on the pooled search.

- min_segment:

  Shortest segment the pooled search allows. Defaults to 2. When given,
  it is also passed to every series' own
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  call.

- tolerance:

  How far apart, in positions, two changepoints can be and still be one
  event. Under pooling `"partial"` and `"common"`, a series whose
  support test cannot be located by the other series is located within
  this distance of the common changepoint (see the section on support);
  under `"none"`, it is the widest an aligned event can be. Defaults to
  5, the margin
  [`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
  and
  [`cpt_consensus()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_consensus.md)
  use.

- y, index, group:

  For a long `x`: the value column, the time column and the column(s)
  identifying each series, as bare names or strings, as in
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md).
  For a wide `x`, `index` is a time index shared by every series (a
  vector of dates, say), and `y` and `group` do not apply.

- seed:

  Optional seed, scoped to the call, for the series' own fits and for
  the random shifts (passed to future.apply as `future.seed` under a
  parallel
  [`future::plan()`](https://future.futureverse.org/reference/plan.html),
  as in
  [`cpt_batch()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_batch.md)).

- keep_fit:

  Keep each engine's raw fit on the series' results? Defaults to
  `FALSE`, because a panel multiplies whatever an engine keeps by the
  number of series.

- ...:

  Passed to every series' own
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  call (`penalty`, `family`, ...).

- n_shift:

  Under pooling `"none"`, how many times the series' changepoints are
  shifted at random for the p-values of the aligned events. Defaults to
  999.

- object:

  A `ggcpt_panel` object, for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

- type:

  For
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html):
  `"raster"` (default; every series as a row of colour, the common
  changepoints ruled across the panel and each series' own changepoints
  marked on its row), `"support"` (common changepoint by series,
  coloured by the size of each series' shift, with the supporting series
  outlined), or `"series"` (small multiples, for a small panel).

## Value

A `ggcpt_panel` object, a list with:

- `common`:

  one row per common changepoint: `cp` (and `cp_index` with a time
  index), `n_support`, `share` (of the series), `support` (a list-column
  of the supporting series' names), `statistic` (the pooled gain of the
  split, on the score scale) and `source` (`"pooled"`, or `"aligned"`
  under pooling `"none"`, where `statistic` is `NA` and `p_value` says
  how likely chance is to line up as many series).

- `support`:

  one row per common changepoint and series: `cp`, `series`, `location`
  (where that series was tested), `statistic` (the Wilcoxon z),
  `p_value`, `p_adjusted`, `supported`, `shift` (the difference of the
  series' means after and before `location`, in its own units) and
  `shift_sd` (the same in noise standard deviations). `NULL` under
  pooling `"none"`.

- `series`:

  one row per series and changepoint: `series`, `cp` (and `cp_index`),
  `type` (`"common"` or `"own"`) and `common_id` (the row of `common` it
  belongs to, `NA` for a series' own).

- `fits`:

  each series' `ggcpt` result, named by series (`NULL` under pooling
  `"common"`).

- `data`:

  the panel in long form: `series`, `position`, `index` (the time index,
  or the position), `value` and `std` (the value less the series'
  median, in its noise standard deviations).

- `keys`:

  for a long `x`, the grouping columns of each series, with a `series`
  column to join on; otherwise `NULL`.

and the settings: `pooling`, `method`, `change_in`, `alpha`, `control`,
`common_penalty`, `min_segment`, `tolerance`, `n_series`, `n` (`NA` when
the series differ in length), `index_label` and `call`.
[`print()`](https://rdrr.io/r/base/print.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) (the `series`
table, with the grouping columns for a long `x`),
[`glance()`](https://generics.r-lib.org/reference/glance.html),
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) work on it.

## The pooled search

Each series is replaced by its normal scores, the standard normal
quantiles of its ranks, scaled to unit variance. That makes the search
blind to each series' level, scale and marginal distribution (counts and
heavy tails included) and lets the penalty be calibrated exactly. The
common changepoints minimise the sum over series of the within-segment
sum of squares of the scores, plus a penalty per changepoint; the search
is exact (optimal partitioning, with PELT pruning). Under no change, the
gain from a split at one location is a sum of \\p\\ independent
\\\chi^2_1\\ variables, and the default penalty bounds its maximum over
the \\n\\ locations by the Laurent-Massart tail bound: for one series it
is close to the MBIC, and for many it grows as \\p + 2\sqrt{p \log n}\\,
the order of the maximum of a \\\chi^2_p\\ process.

Measured on panels of independent noise, 300 panels per cell, with 1 to
1,000 series of 30 to 500 observations and Gaussian, \\t_3\\ and Poisson
noise alike: the share of panels reporting any common changepoint was at
most 0.053 in every cell, at most 0.017 with 20 series or fewer, and at
most 0.013 at length 500. Power for a common shift of a quarter of a
noise standard deviation after observation 100 of 200 (200 panels per
cell): found within 5 positions in 81% of panels of 20 series and 99.5%
of panels of 100, where the same series segmented one at a time
(`pooling = "none"`) found it 0.3% and 0.4% of the time.

## Which series support a common changepoint

Within the window between its neighbouring common changepoints, a series
is tested with a Wilcoxon rank-sum test for a shift, at a location
chosen by the *other* series: where their pooled gain peaks in the
window when they see the change themselves (their gain clears the
penalty for a panel of their size), and otherwise where it peaks within
`tolerance` of the common changepoint. A series therefore does not
choose the split it is tested at, which keeps the test near its level;
and when the series under test is the only one that moved, the search
stays near the common changepoint instead of following the others'
noise, which keeps its power. Measured on 1,000 panels of 200
observations per setting: an unchanged series was rejected at a nominal
0.05 in 5.2% of tests with three series of which one was shifted by one
standard deviation, 6.0% with two (one shifted by 1.5), and 5.9% with
five (one shifted by 0.8), while the shifted series was found in at
least 99.7% of panels in all three. The p-values of one changepoint are
then adjusted across the series by `control`: on 300 panels of 40
series, 20 of them shifted by half a standard deviation, the false
discovery rate of the support calls was 0.025 at `alpha = 0.05`, with
86% of the shifted series found.

A common changepoint no series supports on its own is not a
contradiction: it is the case pooling exists for, a shift the panel
shows and no single member can certify.

## Aligned events

With enough series, some of their changepoints fall close together
whether or not anything happened to all of them: of 40 series with one
changepoint each, at a place of its own among 200, two or more usually
lie within five observations of each other. So under pooling `"none"`
every event carries a `p_value`: the probability that any stretch of
`tolerance` observations would hold the changepoints of as many series
if each series had changed at times unrelated to the others'. It is
found by shifting every series' changepoints around the series by a
random amount of its own, which keeps their number and spacing, and
recording the most series any one stretch then holds. Because that
maximum is over the whole panel, the p-values need no further adjustment
for the number of events.

Series that bring time stamps of their own are compared by date: an
event's `cp` is then a position among all the time stamps in the panel,
sorted, and `cp_index` is its date.

## Assumptions

The series are taken to be independent of each other given their
changes. A shock that moves every series at once without being a change
(correlated noise across the panel) adds to every series' gain together
and raises the false positive rate, as does autocorrelation within a
series, which inflates every changepoint method's statistic
([`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md)
checks a single fit for it).

## References

Laurent B, Massart P (2000). “Adaptive estimation of a quadratic
functional by model selection.” *The Annals of Statistics*, **28**(5),
1302–1338.
[doi:10.1214/aos/1015957395](https://doi.org/10.1214/aos/1015957395) .

Killick R, Fearnhead P, Eckley IA (2012). “Optimal detection of
changepoints with a linear computational cost.” *Journal of the American
Statistical Association*, **107**(500), 1590–1598.
[doi:10.1080/01621459.2012.737745](https://doi.org/10.1080/01621459.2012.737745)
.

## See also

[`cpt_batch()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_batch.md),
which segments every series and shares nothing;
[`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md),
which asks which series changed at all; the multivariate methods of
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
(`subset(cpt_methods(), multivariate)$method`), which treat the columns
as one object with one set of changepoints.

Other panels and regimes:
[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md),
[`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md)

## Examples

``` r
set.seed(2026)
# 30 stores: all shift a little after week 60, five more after week 90
panel <- sapply(1:30, function(i) {
  rnorm(120) + 0.6 * (seq_len(120) > 60) + 2 * (i <= 5) * (seq_len(120) > 90)
})
colnames(panel) <- paste0("store", 1:30)
pan <- cpt_panel(panel)
pan
#> ggcpt_panel (30 series of 120 observations, pooling = "partial")
#>   Common changepoints: 2 (pooled search, penalty 63.54)
#>   Support tested:     false discovery rate (Benjamini-Hochberg) at 0.05
#>   Own changepoints:   1 in 1 series (pelt)
#> 
#> # A tibble: 2 × 5
#>      cp n_support share statistic source
#>   <int> <chr>     <dbl>     <dbl> <chr> 
#> 1    60 23 of 30  0.767      213. pooled
#> 2    90 5 of 30   0.167      145. pooled
tidy(pan)
#> # A tibble: 29 × 4
#>    series    cp type   common_id
#>    <chr>  <int> <chr>      <int>
#>  1 store1    60 common         1
#>  2 store1    90 common         2
#>  3 store2    60 common         1
#>  4 store2    90 common         2
#>  5 store3    60 common         1
#>  6 store3    90 common         2
#>  7 store4    60 common         1
#>  8 store4    90 common         2
#>  9 store4   110 own           NA
#> 10 store5    60 common         1
#> # ℹ 19 more rows
ggplot2::autoplot(pan)

ggplot2::autoplot(pan, type = "support")
```
