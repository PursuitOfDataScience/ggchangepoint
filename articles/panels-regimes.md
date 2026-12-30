# Panels and Regimes: Many Series, and Series That Come Back

A changepoint analysis usually starts from one series and asks where it
changed. Two common situations do not fit that mould. Sometimes there
are many related series, and the question is whether they changed
*together*. Sometimes the series changes and then *comes back*, and the
question is which of its segments are the same state. This page is about
both.

## Many series

Take thirty stores. All of them moved a little after week 60, a
promotion that lifted every store by 0.6 standard deviations of its
weekly noise, and five of them moved a lot after week 90, when a
competitor closed nearby.

``` r

set.seed(2026)
weeks <- seq(as.Date("2024-01-01"), by = "week", length.out = 120)
stores <- sapply(1:30, function(i) {
  rnorm(120) + 0.6 * (seq_len(120) > 60) + 2 * (i <= 5) * (seq_len(120) > 90)
})
colnames(stores) <- paste0("store", 1:30)
```

Segmenting each store on its own is what
[`cpt_batch()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_batch.md)
does, and what `cpt_panel(pooling = "none")` does before lining the
answers up. The competitor is easy to see; the promotion is not, because
a shift of 0.6 standard deviations is near the limit of what one series
of 120 weeks can show:

``` r

alone <- cpt_panel(stores, pooling = "none", index = weeks)
alone$common
#> # A tibble: 3 × 8
#>      cp cp_index   n_support share support   statistic source  p_value
#>   <int> <date>         <int> <dbl> <list>        <dbl> <chr>     <dbl>
#> 1    60 2025-02-17         3 0.1   <chr [3]>        NA aligned   0.542
#> 2    66 2025-03-31         3 0.1   <chr [3]>        NA aligned   0.542
#> 3    90 2025-09-15         5 0.167 <chr [5]>        NA aligned   0.003
```

`p_value` compares each of these with how often as many stores would
line up within a week or two if their changes were unrelated. The
competitor stands out; the promotion does not.

Pooling asks a different question: is there a change that the stores
share? The pooled search adds up the evidence of all thirty at every
candidate week, so a change too small for any one store is plain in the
sum:

``` r

pan <- cpt_panel(stores, index = weeks)
pan
#> ggcpt_panel (30 series of 120 observations, pooling = "partial")
#>   Common changepoints: 2 (pooled search, penalty 63.54)
#>   Support tested:     false discovery rate (Benjamini-Hochberg) at 0.05
#>   Own changepoints:   1 in 1 series (pelt)
#> 
#> # A tibble: 2 × 6
#>      cp cp_index   n_support share statistic source
#>   <int> <date>     <chr>     <dbl>     <dbl> <chr> 
#> 1    60 2025-02-17 23 of 30  0.767      213. pooled
#> 2    90 2025-09-15 5 of 30   0.167      145. pooled
autoplot(pan)
```

![Thirty stores as rows of colour; two common changepoints ruled across
the panel, solid on the rows of the stores that support
them](panels-regimes_files/figure-html/pooled-1.png)

The pooled search found both, and each store was then tested at each
common changepoint, so the answer also says *who* moved: the
competitor’s closure is carried by stores 1 to 5 and nobody else. The
support map shows the size and direction of every store’s shift, with
the stores that clear the false discovery rate outlined:

``` r

autoplot(pan, type = "support")
```

![Support map: common changepoints by store, coloured by each store's
shift, supporting stores
outlined](panels-regimes_files/figure-html/support-1.png)

Two details make those tests trustworthy. Each store is tested at a week
chosen by the *other* stores, so no store can pick the split that suits
its own noise; and the p-values of one changepoint are adjusted across
the stores. On panels like this one the false discovery rate of the
support calls was 0.024 at a nominal 0.05 (the full measurements are in
[`?cpt_panel`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md),
and three of them ship in `cpt_calibration`).

A common changepoint that no single store supports is not a
contradiction. It is the case pooling exists for: a shift the panel
shows and no member can certify alone. Under the default partial
pooling, every store is also searched for changes of its own around the
common ones (`subset(tidy(pan), type == "own")`).

### When not to pool

Pooling assumes the series are independent given their changes. A shock
that moves every series at once without being a change, such as a common
weather effect in a sensor network, adds to every series’ evidence
together and looks like a common change. Remove shared variation first
(subtract the panel mean, or model it), or read the pooled answer as
“something moved all of them”, which may be exactly the point.

## Series that come back

Here is a series that leaves its usual level twice and returns twice:

``` r

set.seed(7)
y <- c(rnorm(80), rnorm(60, 3), rnorm(80), rnorm(60, 3), rnorm(80))
fit <- cpt_detect(y, method = "pelt")
reg <- cpt_regimes(fit)
reg
#> ggcpt_regimes (2 regimes over 5 segments)
#>   Source:             estimated from the segments' mean, their number chosen by BIC
#>   Recurring:          regime 1, 2
#> 
#> # A tibble: 2 × 6
#>   regime n_segments n_obs share   mean    sd
#>   <chr>       <int> <dbl> <dbl>  <dbl> <dbl>
#> 1 1               3   238 0.661 0.0149 0.995
#> 2 2               2   122 0.339 3.08   0.993
autoplot(reg)
```

![A series alternating between two levels over five segments, coloured
by regime](panels-regimes_files/figure-html/returning-1.png)

A segmentation reports five segments and treats each as new.
[`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md)
groups them by level and chooses the number of groups by BIC, so the
answer becomes two regimes, each visited more than once, with the moves
between them counted:

``` r

reg$transitions
#>     to
#> from 1 2
#>    1 0 2
#>    2 2 0
```

Measured on 2,000 such series (two levels alternating over five segments
of 100), two regimes were chosen in 90% of series when the levels were
one noise standard deviation apart and 94% at 1.5.

### When a changepoint model is the wrong tool

A segmentation estimates where the series changed and then, here, which
segments match. A hidden Markov model estimates the states and the
switching between them together. Reach for the hidden Markov model when:

- the states recur many times, and how often the series switches is part
  of the question;
- an observation’s state is uncertain and a probability is more honest
  than a hard label;
- the number of states is known from the science.

Reach for a changepoint method when each change is an event, when the
segments need not match, or when the question is *when* something
happened rather than *which state* the series is in.

The two answers can be compared directly.
[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md)
turns any decoded state sequence into a result like a detector’s, with
the states as regimes:

``` r

mod <- depmixS4::depmix(y ~ 1, data = data.frame(y = y), nstates = 2)
invisible(capture.output(hmm <- depmixS4::fit(mod, verbose = FALSE)))
hmm_fit <- cpt_from_states(hmm, method = "hmm")
hmm_fit$segments
#> # A tibble: 5 × 7
#>   seg_id start   end     n param_estimate regime regime_prob
#>    <int> <int> <int> <int>          <dbl> <chr>        <dbl>
#> 1      1     1    79    79        0.168   1            0.997
#> 2      2    80   140    61        3.16    2            0.999
#> 3      3   141   220    80        0.00521 1            0.999
#> 4      4   221   281    61        3.01    2            0.995
#> 5      5   282   360    79       -0.129   1            0.998
cpt_regimes(hmm_fit)
#> ggcpt_regimes (2 regimes over 5 segments)
#>   Source:             the model's states (cpt_from_states())
#>   Recurring:          regime 1, 2
#> 
#> # A tibble: 2 × 6
#>   regime n_segments n_obs share   mean    sd
#>   <chr>       <int> <dbl> <dbl>  <dbl> <dbl>
#> 1 1               3   238 0.661 0.0149 0.995
#> 2 2               2   122 0.339 3.08   0.993
```

Registered as a method, the hidden Markov model joins every tool that
runs detectors by name, so it can be set beside a changepoint method on
the same series:

``` r

cpt_register_method(
  "hmm2",
  fn = function(x, ...) {
    m <- depmixS4::depmix(y ~ 1, data = data.frame(y = x), nstates = 2)
    invisible(capture.output(h <- depmixS4::fit(m, verbose = FALSE)))
    cpt_from_states(h, x, method = "hmm2")
  },
  engine = "depmixS4",
  citation = paste("Visser, I. and Speekenbrink, M. (2010). depmixS4: An R",
                   "package for hidden Markov models. Journal of Statistical",
                   "Software, 36(7), 1-21."))
ggcpt_compare(y, methods = c("hmm2", "pelt"), seed = 1)
```

![The hidden Markov model's changepoints and pelt's, set against the
same series](panels-regimes_files/figure-html/compare-1.png)

``` r

cpt_metrics(hmm_fit, c(80, 140, 220, 280))[, c("precision", "recall", "f1")]
#> # A tibble: 1 × 3
#>   precision recall    f1
#>       <dbl>  <dbl> <dbl>
#> 1         1      1     1
cpt_unregister_method("hmm2")
```

Here the two agree, as they should on a series this clean. Where they
disagree, the disagreement is informative: a changepoint the model does
not see is a change that does not match either state, and a state switch
the detector does not see is one too brief to clear its penalty.
