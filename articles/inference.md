# Inference, Selection and Diagnostics

Detection gives you locations. This vignette is about the four questions
that come next, and that a bare list of locations cannot answer:

1.  **How sure are we about *where*?**
    [`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md),
    [`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md).
2.  **Is the change real at all?**
    [`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md),
    and why the answer is harder than it looks.
3.  **How many changes are there?**
    [`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md),
    and
    [`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)
    for how many are certain.
4.  **What is driving this answer?**
    [`cpt_influence()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_influence.md),
    [`cpt_sensitivity()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_sensitivity.md),
    [`cpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md).

``` r

set.seed(2026)
x <- c(rnorm(120), rnorm(120, 3), rnorm(120, 0.5))
fit <- cpt_detect(x, method = "pelt")
fit
#> ggcpt (changepoint detection result)
#>   Method:             pelt
#>   Change in:          mean
#>   Changepoints found: 2
#>   CP convention:      left
#>   Penalty:            MBIC
#>   Series length:      360
#> 
#> Changepoints:
#> # A tibble: 2 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   120    -1.07
#> 2   240     5.05
```

## 1. Where could the changepoint be?

### Five provenances, one contract

Only a handful of engines ship an interval of their own.
[`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
covers the rest and, because the five routes mean genuinely different
things, reports which one it used in a `source` column rather than
presenting them as interchangeable.

The conformal route (Hore and Ramdas 2026a) is the one `method = "auto"`
takes for a change between exchangeable segments. Each candidate split
of the window is tested by permuting the observations within each side
of it, and the candidates that survive form a set that holds the true
location with probability at least `level`, whatever the distribution of
the noise:

``` r

ci <- cpt_confint(fit, method = "conformal", B = 99, seed = 1)
ci
#> # A tibble: 2 × 6
#>      cp ci_lower ci_upper level source    set_size
#>   <int>    <int>    <int> <dbl> <chr>        <int>
#> 1   120      120      120  0.95 conformal        1
#> 2   240      240      240  0.95 conformal        1
```

`set_size` says how many locations the set holds, and the p-value of
every candidate is attached, so the uncertainty can be drawn as a
profile rather than a bar:

``` r

ggplot(attr(ci, "profile"), aes(position, p_value)) +
  geom_col(width = 1) +
  geom_hline(yintercept = 0.05, linetype = "dashed") +
  facet_wrap(~cp, scales = "free_x") +
  labs(x = "Candidate location", y = "Conformal p-value")
```

![Conformal p-value of every candidate location around each
changepoint](inference_files/figure-html/confint-profile-1.png)

What the permutations compare is the `score`. The default, `"mean"` for
a change in mean, is the most precise when the noise is close to normal.
One wild observation can stretch it a long way, and ranks cannot be
stretched (Peng, Wu, Yan, Shen, et al. 2026). On Student t noise with
two degrees of freedom, the ranks give a set a fraction of the size at
the same guarantee:

``` r

set.seed(8)
heavy <- c(rt(100, 2), rt(100, 2) + 2)
heavy_fit <- as_ggcpt(100, heavy, method = "known date")
rbind(cpt_confint(heavy_fit, method = "conformal", score = "mean", seed = 1),
      cpt_confint(heavy_fit, method = "conformal", score = "rank", seed = 1)
      )[, c("cp", "ci_lower", "ci_upper", "set_size")]
#> # A tibble: 2 × 4
#>      cp ci_lower ci_upper set_size
#>   <int>    <int>    <int>    <int>
#> 1   100       93      111       14
#> 2   100       97      105        8
```

The bootstrap route remains for everything else:

``` r

cpt_confint(fit, method = "bootstrap", B = 100, seed = 1)
#> # A tibble: 2 × 6
#>      cp ci_lower ci_upper level source    n_replicates
#>   <int>    <int>    <int> <dbl> <chr>            <int>
#> 1   120      119      120  0.95 bootstrap          100
#> 2   240      238      241  0.95 bootstrap          100
```

The bootstrap route resamples residuals *within* the fitted segments,
re-runs the detector, and takes quantiles of the re-detected location.
It measures the sampling variability of the procedure conditional on the
fitted segmentation. It is model-agnostic and available for every
engine; it is not exact.

When the engine has its own interval, `method = "auto"` uses it:

``` r

sm <- smuce_wrapper(x)
cpt_confint(sm)
#> # A tibble: 2 × 5
#>      cp ci_lower ci_upper level source
#>   <int>    <int>    <int> <dbl> <chr> 
#> 1   120      117      120   0.5 native
#> 2   240      239      244   0.5 native
```

Those are SMUCE’s *simultaneous* confidence sets, a different object
from a bootstrap frequency band, which is exactly why the `source`
column exists. Their level is the engine’s own: SMUCE’s is `1 - alpha`,
and its default `alpha = 0.5` is chosen for counting changes. Ask for
`smuce_wrapper(x, alpha = 0.05)` to have 95% intervals.

### A changepoint that is an interval

Narrowest Significance Pursuit (Fryzlewicz 2024) inverts the usual
framing. Rather than estimating locations and then asking whether they
are real, it returns a set of intervals, each of which contains at least
one changepoint, with the guarantee holding **globally** across all the
intervals at level $`\alpha`$. The coverage is exact and finite-sample.

``` r

res_nsp <- nsp_wrapper(x, alpha = 0.1, M = 200, seed = 1)
cpt_regions(res_nsp)
#> # A tibble: 2 × 4
#>   start   end length value
#>   <int> <int>  <int> <dbl>
#> 1   113   122     10  4.31
#> 2   222   253     32  4.47
```

``` r

autoplot(res_nsp)
```

![Series with shaded vertical bands marking NSP significance
regions](inference_files/figure-html/nsp-plot-1.png)

Read the widths. A narrow band is a sharply located change; a wide one
is the honest statement that the data pin the change down only loosely.
Note what the result does **not** claim: NSP produces no point estimate,
so the `cp` column holds the interval midpoint, is labelled
`region_midpoint` in `cp_source`, and says so when the object prints.
The region is the inferential object.

The self-normalised and autoregressive variants keep the guarantee under
heavy tails, heteroscedasticity and serial dependence. The guarantee is
paid for in power: in autoregressive noise with a coefficient of 0.6, a
shift of 5 is found in most series and one of 3 in few.

``` r

set.seed(2026)
y_ar <- as.numeric(stats::arima.sim(list(ar = 0.6), 300)) +
  rep(c(0, 5), each = 150)
cpt_regions(nsp_wrapper(y_ar, variant = "ar", ord = 1, M = 200, seed = 1))
#> # A tibble: 1 × 4
#>   start   end length value
#>   <int> <int>  <int> <dbl>
#> 1   143   154     12  3.84
```

## 2. Is the change real?

This is where changepoint analysis is most often done wrong. Testing a
change at a location that was *chosen because the data looked like it
changed there* is circular, and the resulting p-values are
anti-conservative, often severely.

[`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md)
never hides that. It uses the engine’s own test where one exists and an
explicitly unadjusted two-sample test where none does, and the
`selection_adjusted` column records *whether the p-value accounts for
selection*, which is not the same question. `segmented`’s Davies test is
built for it and reads `TRUE`; `strucchange`’s route is the Chow F
evaluated at an estimated break date, which is conventional to report
and still assumes the date was fixed in advance, so it reads `FALSE`
alongside the generic fallback:

``` r

suppressWarnings(cpt_test(fit))
#> # A tibble: 2 × 6
#>      cp estimate statistic  p_value method                    selection_adjusted
#>   <int>    <dbl>     <dbl>    <dbl> <chr>                     <lgl>             
#> 1   120     3.25      25.6 4.24e-70 Welch two-sample t (unad… FALSE             
#> 2   240    -2.60     -21.7 2.38e-58 Welch two-sample t (unad… FALSE
```

``` r

suppressWarnings(cpt_test(strucchange_wrapper(x)))
#> # A tibble: 2 × 6
#>      cp estimate statistic  p_value method                    selection_adjusted
#>   <int>    <dbl>     <dbl>    <dbl> <chr>                     <lgl>             
#> 1   120     3.25      654. 3.15e-70 Chow F at estimated brea… FALSE             
#> 2   240    -2.60      472. 2.05e-58 Chow F at estimated brea… FALSE
```

If you need a guarantee that survives selection, the route is NSP
(above) or `cpt_confint(method = "nsp")`, which maps each detected
changepoint to the narrowest region covering it and returns `NA` for one
that no region covers, because “no region supports this at level
$`\alpha`$” is a finding, not a missing value.

``` r

cpt_confint(fit, method = "nsp", level = 0.9, seed = 1)
#> # A tibble: 2 × 5
#>      cp ci_lower ci_upper level source    
#>   <int>    <int>    <int> <dbl> <chr>     
#> 1   120      113      122   0.9 nsp_region
#> 2   240      222      253   0.9 nsp_region
```

### Two tests with nothing to adjust for

Two questions carry no selection, because neither uses a detected
location. *Did the series change on a date known in advance?* is
[`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md).
*Did it change at all?* is
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md).
Correlated noise can still fool a test that assumes independence, so
[`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)
scales by the long-run standard deviation. `variance = "selfnorm"`
avoids estimating one (Shao and Zhang 2010). This series is correlated
and does not change:

``` r

set.seed(8)
drifting <- as.numeric(arima.sim(list(ar = 0.6), 300))
vapply(c("segment", "longrun", "selfnorm"), function(v) {
  suppressWarnings(cpt_test_null(drifting, variance = v)$p_value)
}, numeric(1))
#>   segment   longrun  selfnorm 
#> 0.0217446 0.4153782 0.3955600
```

`"segment"`, the scale of independent noise, sees a change that is not
there.

## 3. How many changepoints?

[`cpt_crops()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_crops.md)
draws the penalty path.
[`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md)
chooses from it, over one candidate ladder shared by every criterion, so
“BIC says 2, cross-validation says 3” is a comparison of criteria and
not of two different searches.

``` r

sel <- cpt_select(x, criterion = "mbic", k_max = 8)
sel
#> ggcpt_selection (criterion: mbic, method: pelt)
#>   Candidates scored: K = 0, 2, 3, 5, 7, 8
#>   Chosen K:          2
#>   Locations:         120, 240
#> 
#> # A tibble: 6 × 4
#>       k  value  cost chosen
#>   <int>  <dbl> <dbl> <lgl> 
#> 1     0 382.   382.  FALSE 
#> 2     2  -1.55 -33.6 TRUE  
#> 3     3   3.01 -41.5 FALSE 
#> 4     5  15.5  -57.2 FALSE 
#> 5     7  29.2  -71.8 FALSE 
#> 6     8  36.2  -78.3 FALSE
```

`criterion = "mbic"` is the segment-length modified BIC of Zhang and
Siegmund (2007): the real one, which reads the segment lengths and so
cannot be expressed by
[`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md)’s
function of $`n`$ and $`k`$ alone.

``` r

autoplot(sel)
```

![Criterion value against the number of changepoints, with the chosen
model highlighted](inference_files/figure-html/select-criterion-1.png)

The ladder plot is more informative than the criterion curve, because it
shows what each candidate actually *is*:

``` r

autoplot(sel, plot_type = "ladder", max_facets = 6)
```

![Small multiples showing how the segmentation coarsens as the number of
changepoints falls](inference_files/figure-html/select-ladder-1.png)

Cross-validation is the criterion with a consistency proof (Zou et al.
2020):

``` r

cpt_select(x, criterion = "cv", k_max = 8)$k
#> [1] 2
```

A note on AIC: its $`2k`$ penalty does not grow with $`n`$, so it
over-selects and will usually take every rung the ladder offers. It is
available because people ask for it and because seeing the curve is
instructive, not because it is a good default.

### How many are certain?

A criterion picks one number.
[`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)
answers a different question: what is the *smallest* number of changes
these data are compatible with, at 95% confidence? It uses ranks, so it
needs no noise model, only independent observations between changes
(Hore and Ramdas 2026b).

``` r

bound <- cpt_count_bound(fit)
bound
#> ggcpt_count_bound (n = 360)
#> At least 2 changes in level (95% confidence).
#> `pelt` reports 2: none beyond what is certain.
```

``` r

autoplot(bound)
```

![P-value of every number of changes up to the bound, against the 5 per
cent line](inference_files/figure-html/count-bound-plot-1.png)

When a detector reports more than the bound, the rest are changes too
small to be certain about, or no changes at all. On the heavy-tailed
series below, which changes once in the middle, `pelt` takes outliers
for changes. The bound does not:

``` r

set.seed(6)
outliers <- c(rt(150, 3), rt(150, 3) + 2)
cpt_count_bound(cpt_detect(outliers, method = "pelt"))
#> ggcpt_count_bound (n = 300)
#> At least 1 change in level (95% confidence).
#> `pelt` reports 5: 4 more than is certain.
```

## 4. What is driving the answer?

### Which observation

[`cpt_stability()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_stability.md)
answers “would I find this again?”.
[`cpt_influence()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_influence.md)
asks the sharper question (which single observation, if perturbed,
changes the segmentation), following Wilms et al. (2022).

``` r

inf <- cpt_influence(fit, engine = if (has_infl) "auto" else "recompute",
                     subset = if (has_infl) NULL else seq(1, 360, by = 6))
inf
#> ggcpt_influence (delete perturbation, method: pelt, engine: changepoint.influence)
#>   Observations perturbed: 360
#>   Unperturbed changepoints: 2
#>   Perturbations changing the number of changepoints: 0 (0%)
#> 
#> Most influential observations:
#> # A tibble: 5 × 5
#>   index delta_n_cp max_shift param_shift leverage
#>   <int>      <int>     <dbl>       <dbl>    <dbl>
#> 1   120          0         2      3.25    35.8   
#> 2   240          0         1      0.0160   8.43  
#> 3   222          0         0      0.0226  -0.0292
#> 4    90          0         0      0.0212  -0.0374
#> 5   132          0         0      0.0209  -0.0388
```

``` r

autoplot(inf)
```

![Series with each observation sized and coloured by its influence on
the segmentation](inference_files/figure-html/influence-overview-1.png)

``` r

autoplot(inf, plot_type = "map")
```

![Influence map: perturbed observation on the horizontal axis, position
on the vertical, segment-parameter shift as
fill](inference_files/figure-html/influence-map-1.png)

[`cpt_leverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_leverage.md)
ranks the observations:

``` r

head(cpt_leverage(inf), 5)
#> # A tibble: 5 × 5
#>   index delta_n_cp max_shift param_shift leverage
#>   <int>      <int>     <dbl>       <dbl>    <dbl>
#> 1   120          0         2      3.25    35.8   
#> 2   240          0         1      0.0160   8.43  
#> 3   222          0         0      0.0226  -0.0292
#> 4    90          0         0      0.0212  -0.0374
#> 5   132          0         0      0.0209  -0.0388
```

### Which setting

``` r

sens <- cpt_sensitivity(x, method = "pelt",
                        over = list(penalty = c(2, 8, 20, 60)))
sens
#> ggcpt_sensitivity (method: pelt, 4 settings)
#>   Swept: penalty
#>   Changepoints found: 2 to 33
#> 
#> # A tibble: 4 × 2
#>   penalty  n_cp
#>     <dbl> <int>
#> 1       2    33
#> 2       8     2
#> 3      20     2
#> 4      60     2
autoplot(sens)
```

![One facet per penalty setting, each showing the changepoints that
setting finds](inference_files/figure-html/sensitivity-1.png)

This is the direct answer to the commonest reviewer question about a
changepoint analysis, and it is worth running before the analysis is
written up rather than after it is questioned.

### What the detector computed

Every detector evaluates something at every location and then keeps only
the argmax. Three accessors give the discarded object back.

``` r

res_mosum <- cpt_detect(x, method = "mosum")
autoplot(res_mosum, type = "statistic")
```

![Two-panel display: the series above, the MOSUM statistic against its
threshold below](inference_files/figure-html/statistic-1.png)

`autoplot(type = "statistic")` is a thin wrapper:
[`ggcpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md)
is the plotting function itself, and
[`cpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md)
returns the numbers behind it.

``` r

ggcpt_statistic(res_mosum)
```

![The same two-panel statistic display, drawn by ggcpt_statistic()
directly](inference_files/figure-html/ggcpt-statistic-1.png)

The scale-space view answers a question a single-bandwidth fit cannot:
*at which resolutions does this feature exist?* A change visible only at
a wide bandwidth is a slow shift; one visible only at a narrow bandwidth
is a spike.

``` r

ggcpt_scale_space(res_mosum, bandwidths = c(15, 30, 60, 90))
```

![Heatmap of the MOSUM statistic by location and bandwidth, with
accepted changepoints
marked](inference_files/figure-html/scale-space-1.png)

[`cpt_scale_space()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scale_space.md)
returns the sweep as data, one row per (location, bandwidth) pair, so
the picture can be counted rather than eyeballed. How many locations
cross the threshold at each bandwidth:

``` r

ss <- cpt_scale_space(x, bandwidths = c(15, 30, 60, 90))
aggregate(significant ~ bandwidth, data = ss, FUN = sum)
#>   bandwidth significant
#> 1        15          20
#> 2        30          61
#> 3        60         171
#> 4        90         302
```

A wide bandwidth flags a broad neighbourhood of each change and a narrow
one flags a few points, which is the resolution trade-off made numeric.

And the solution path shows the order in which candidates entered the
model, and how decisively each beat the next:

``` r

ggcpt_solution_path(cpt_detect(x, method = "wbs"), max_steps = 20)
```

![Solution path: each candidate changepoint against the step at which it
entered, with the proposing interval
drawn](inference_files/figure-html/path-1.png)

[`cpt_solution_path()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_solution_path.md)
is the same object as a tibble. The `contrast` column is the margin by
which each candidate beat the next, and `selected` marks the ones the
penalty kept, so the gap between the last selected row and the first
rejected one is how close the decision was:

``` r

head(cpt_solution_path(cpt_detect(x, method = "wbs")), 5)
#> # A tibble: 5 × 6
#>    step    cp contrast start   end selected
#>   <int> <int>    <dbl> <int> <int> <lgl>   
#> 1     1   120    25.2      1   360 TRUE    
#> 2     2   240    20.2    121   360 TRUE    
#> 3     3   318     4.24   241   360 FALSE   
#> 4     4   314     3.65   241   318 FALSE   
#> 5     5    15     3.30     1   120 FALSE
```

An engine that exposes none of these says so, and names the ones that
do:

``` r

cpt_statistic(fit)
#> Error:
#> ! Engine `pelt` does not expose a per-location statistic. These do: amoc, wbs, not, mosum, bcp, beast, npmojo, nsp, pettitt, buishand, snht.
```

## 5. Beyond the location

Four questions follow a detection, and each has a function.

**Which coordinates changed?** For a multivariate fit,
[`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md)
certifies the coordinates that changed at each changepoint, with
family-wise error control that holds however the location was found
(Peng, Wu, Yan, Chen, et al. 2026):

``` r

set.seed(7)
X <- matrix(rnorm(160 * 5), 160, 5,
            dimnames = list(NULL, paste0("sensor", 1:5)))
X[81:160, 2] <- X[81:160, 2] + 1.5
X[81:160, 4] <- X[81:160, 4] * 2.5
att <- cpt_attribute(cpt_detect(X, method = "ecp"), B = 199, seed = 1)
glance(att)
#> # A tibble: 1 × 7
#>      cp n_coordinates n_changed n_location n_scale alpha control
#>   <int>         <int>     <int>      <int>   <int> <dbl> <chr>  
#> 1    81             5         2          1       1  0.05 fwer
att[att$changed, c("cp", "coordinate", "type", "p_adjusted")]
#> # A tibble: 2 × 4
#>      cp coordinate type     p_adjusted
#>   <int> <chr>      <chr>         <dbl>
#> 1    81 sensor2    location      0.005
#> 2    81 sensor4    scale         0.005
```

**What would have happened without it?**
[`cpt_counterfactual()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_counterfactual.md)
carries the segment before each change forward with its own model:

``` r

cf <- cpt_counterfactual(fit)
glance(cf)
#> # A tibble: 2 × 5
#>      cp     n mean_effect cumulative_effect share_outside
#>   <int> <int>       <dbl>             <dbl>         <dbl>
#> 1   120   120        3.25              390.         0.925
#> 2   240   120       -2.60             -312.         0.783
autoplot(cf)
```

![Series with the pre-change level carried forward as a dashed
counterfactual](inference_files/figure-html/counterfactual-1.png)

**Was the change abrupt?** A step and a ramp, compared at each
changepoint:

``` r

cpt_abruptness(fit)
#> ggcpt_abruptness (a step against a ramp at each changepoint)
#>   Changepoint 120:    abrupt, transition width 0 (0 to 1)
#>   Changepoint 240:    abrupt, transition width 0 (0 to 3)
#> 
#> # A tibble: 2 × 10
#>      cp window_start window_end width width_lower width_upper centre statistic
#>   <int>        <int>      <int> <dbl>       <dbl>       <dbl>  <dbl>     <dbl>
#> 1   120            1        240     0           0           1    120         0
#> 2   240          121        360     0           0           3    240         0
#> # ℹ 2 more variables: p_value <dbl>, verdict <chr>
```

**How sure is the number of changes?**
[`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md)
turns the criterion curve into weights over K:

``` r

cpt_k_weights(cpt_select(x, criterion = "bic", k_max = 6))
#> ggcpt_k_weights (weights over the number of changepoints, from bic)
#>   Chosen:             K = 2, weight 0.872
#>   Largest weights:    K = 2: 0.872; K = 3: 0.125; K = 5: 0.003
#>   95% of the weight:  K in {2, 3}
#> 
#> # A tibble: 4 × 5
#>       k   value  delta   weight chosen
#>   <int>   <dbl>  <dbl>    <dbl> <lgl> 
#> 1     0 387.    392.   8.00e-86 FALSE 
#> 2     2  -4.14    0    8.72e- 1 TRUE  
#> 3     3  -0.254   3.88 1.25e- 1 FALSE 
#> 4     5   7.56   11.7  2.52e- 3 FALSE
```

For many series at once,
[`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md)
tests each one and controls the false discovery rate across the panel,
and
[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md)
measures how often each interval route covers on data like yours.

## Putting it together

``` r

cat(head(cpt_report(fit, session = FALSE), 20), sep = "\n")
```

    #> # Changepoint analysis report
    #> 
    #> - Method: `pelt`
    #> - Change in: mean
    #> - Penalty: MBIC
    #> - Series length: 360
    #> - Changepoints found: 2
    #> - Detection runtime: 0.037 s
    #> 
    #> ## Changepoints
    #> 
    #> ```
    #> # A tibble: 2 × 2
    #>      cp cp_value
    #>   <int>    <dbl>
    #> 1   120    -1.07
    #> 2   240     5.05
    #> ```
    #> 
    #> ## Segments

## References

Fryzlewicz, Piotr. 2024. “Narrowest Significance Pursuit: Inference for
Multiple Change-Points in Linear Models.” *Journal of the American
Statistical Association* 119 (546): 1633–46.
<https://doi.org/10.1080/01621459.2023.2211733>.

Hore, Rohan, and Aaditya Ramdas. 2026a. “Conformal Changepoint
Localization.” *Biometrika*, asag074.
<https://doi.org/10.1093/biomet/asag074>.

Hore, Rohan, and Aaditya Ramdas. 2026b. “Distribution-Free Inference on
the Number of Changepoints.” *arXiv Preprint arXiv:2609.08234*, ahead of
print. <https://doi.org/10.48550/arXiv.2609.08234>.

Peng, Chenchen, Mixia Wu, Qijing Yan, Da Chen, and Zhiqi Shen. 2026.
“ARM: Detector-Agnostic Changepoint Attribution with Finite-Sample Error
Control.” *arXiv Preprint arXiv:2608.01691*, ahead of print.
<https://doi.org/10.48550/arXiv.2608.01691>.

Peng, Chenchen, Mixia Wu, Qijing Yan, Zhiqi Shen, and Jie Zhang. 2026.
“ARC: Augmented-Rank Conformalization for Changepoint Localization:
Finite-Sample Validity and Distribution-Robust Efficiency.” *arXiv
Preprint arXiv:2608.08424*, ahead of print.
<https://doi.org/10.48550/arXiv.2608.08424>.

Shao, Xiaofeng, and Xianyang Zhang. 2010. “Testing for Change Points in
Time Series.” *Journal of the American Statistical Association* 105
(491): 1228–40. <https://doi.org/10.1198/jasa.2010.tm10103>.

Wilms, Ines, Rebecca Killick, and David S Matteson. 2022. “Graphical
Influence Diagnostics for Changepoint Models.” *Journal of Computational
and Graphical Statistics* 31 (3): 753–65.
<https://doi.org/10.1080/10618600.2021.2000873>.

Zhang, Nancy R, and David O Siegmund. 2007. “A Modified Bayes
Information Criterion with Applications to the Analysis of Comparative
Genomic Hybridization Data.” *Biometrics* 63 (1): 22–32.
<https://doi.org/10.1111/j.1541-0420.2006.00662.x>.

Zou, Changliang, Guanghui Wang, and Runze Li. 2020. “Consistent
Selection of the Number of Change-Points via Sample-Splitting.” *The
Annals of Statistics* 48 (1): 413–39.
<https://doi.org/10.1214/19-AOS1814>.
