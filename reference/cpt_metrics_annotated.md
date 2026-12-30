# Multi-annotator evaluation

The covering and F1 scores of the Turing Change Point Dataset benchmark
(van den Burg and Williams 2020), for one prediction against several
annotators, so a number computed here can be set beside the ones in that
paper.

## Usage

``` r
cpt_metrics_annotated(pred, annotations, n = NULL, margin = 5)
```

## Arguments

- pred:

  Predicted changepoint indices, or a `ggcpt` fit (see
  [`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)).

- annotations:

  A list of ground-truth annotation vectors.

- n:

  Length of the series; taken from `pred` when it is a fit.

- margin:

  Tolerance margin (default 5).

## Value

A tibble with one row: `n`, `n_annotators`, `n_pred`, `precision`,
`recall`, `f1` and `covering`.

**This is a narrower table than
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
returns**, so a call moved from one to the other loses columns:
`n_truth` (there is no single truth), and the location metrics
`hausdorff`, `mae_matched`, `rmse_matched`, `rand_index` and
`annotation_error`.

The three distance metrics are omitted for a reason worth stating,
because it is not obvious: they are `NA` whenever an annotator shares no
matched pair with the prediction, so averaging them would quietly divide
by fewer annotators than `n_annotators` reports. Measured on three
annotators against one prediction (`list(c(100, 200), integer(0), 150)`
at \\n = 300\\), `mae_matched` was available for **one** of the three
and `hausdorff` for two, while `f1` and `covering` were finite for all
three. Score those per annotator with
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
and combine them yourself if you want them, so the divisor is yours to
choose.

`covering` and `f1` are the pair the benchmark reports; `precision` and
`recall` come along as F1's parts.

## How the scores are defined

These are the definitions of the benchmark's own `metrics.py`, and they
are not averages of
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
over annotators:

- **Precision** is the share of predictions matched by a changepoint
  that *any* annotator marked, so disagreeing with one annotator while
  agreeing with another is not a false positive.

- **Recall** is computed for each annotator and averaged, so finding
  what only one annotator marked is rewarded in proportion.

- **F1** is the harmonic mean of those two.

- The start of the series, position 0, is added to the prediction and to
  every annotator, which keeps all of it defined when somebody marked
  nothing.

- **Covering** is the average over annotators of the covering metric in
  [`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md).

Up to version 0.8.0 the first three were averages of the per-annotator
scores, which is stricter wherever annotators disagree: a prediction
that agrees with one of three annotators scored 0.33 where the benchmark
gives 0.91.

## References

van den Burg, G. J. J. and Williams, C. K. I. (2020). An evaluation of
change point detection algorithms. arXiv:2003.06222.

## See also

[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
for the full single-truth table and what each column means.

## Examples

``` r
# two annotators who disagree slightly about where the change is
cpt_metrics_annotated(c(100, 200),
                      annotations = list(c(98, 200), c(100, 203)),
                      n = 300, margin = 5)
#> # A tibble: 1 × 7
#>       n n_annotators n_pred precision recall    f1 covering
#>   <int>        <int>  <int>     <dbl>  <dbl> <dbl>    <dbl>
#> 1   300            2      2         1      1     1    0.984
```
