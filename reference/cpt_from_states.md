# Turn a state sequence into a changepoint result

Hidden Markov and Markov-switching models describe a series by a state
at every time point, and the moments the state changes are changepoints.
`cpt_from_states()` turns a decoded state sequence into a `ggcpt` result
whose segments carry their state as a `regime` column, so every plot,
metric and comparison in this package applies to the model: score it
against labelled changes with
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md),
set it beside a detector with
[`ggcpt_compare()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_compare.md),
and read its regimes with
[`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md).

## Usage

``` r
cpt_from_states(
  states,
  x = NULL,
  method = "hmm",
  change_in = "mean",
  index = NULL
)
```

## Arguments

- states:

  The state at every time point: an integer, factor or character vector
  (the decoded path of any hidden Markov or Markov-switching model, or a
  labelling of your own), or a model fitted with depmixS4 (class
  `depmix.fitted`), whose Viterbi path is used.

- x:

  The series. May be omitted for a depmixS4 model, whose response is
  used (a matrix when the model has several).

- method:

  Method label for the result. Defaults to `"hmm"`.

- change_in:

  What the states differ in. Defaults to `"mean"`.

- index:

  Optional time index, one value per observation.

## Value

A `ggcpt` object with a changepoint at every state transition (the last
time point before the state changes, this package's convention), a
`regime` column on its segments, the model as `$fit` when one was given,
and, for a depmixS4 model, `regime_prob` on the segments: the mean
posterior (smoothed) probability of the segment's state over its
observations.

## See also

[`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md),
[`as_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_ggcpt.md).

Other panels and regimes:
[`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md),
[`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md)

## Examples

``` r
set.seed(2026)
states <- rep(c(1, 2, 1, 2), times = c(60, 40, 50, 50))
x <- rnorm(200, mean = c(0, 3)[states])
fit <- cpt_from_states(states, x)
fit
#> ggcpt (changepoint detection result)
#>   Method:             hmm
#>   Change in:          mean
#>   Changepoints found: 3
#>   CP convention:      left
#>   Penalty:            user
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 3 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1    60   -0.999
#> 2   100    3.37 
#> 3   150   -1.56 
cpt_regimes(fit)
#> ggcpt_regimes (2 regimes over 4 segments)
#>   Source:             the model's states (cpt_from_states())
#>   Recurring:          regime 1, 2
#> 
#> # A tibble: 2 × 6
#>   regime n_segments n_obs share     mean    sd
#>   <chr>       <int> <dbl> <dbl>    <dbl> <dbl>
#> 1 1               2   110  0.55 -0.00263 0.999
#> 2 2               2    90  0.45  3.03    0.971
mod <- depmixS4::depmix(x ~ 1, data = data.frame(x = x), nstates = 2)
hmm <- depmixS4::fit(mod, verbose = FALSE)
#> converged at iteration 40 with logLik: -295.176 
cpt_from_states(hmm)$changepoints
#> # A tibble: 3 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1    60   -0.999
#> 2   100    3.37 
#> 3   150   -1.56 
```
