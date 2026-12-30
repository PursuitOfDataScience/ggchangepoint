# Beyond the Location: Which, How Sure, and What If

A detector answers *where*. Every applied field then asks the same few
questions: which of the measured quantities changed, how sure the
location is, what the series would have done otherwise, whether the
change was a jump at all, and, with many series, which ones changed.
This page answers each with one function, on data where the answer is
known.

## Which coordinates changed

Testing each sensor at the detected changepoint is the obvious answer
and an invalid one: the location was chosen where the evidence across
all of them peaks, so an unchanged sensor is tested at the split most
favourable to it.
[`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md)
scores each coordinate by the maximum of a rank statistic over every
split instead (ARM, Peng et al. 2026), so the certificate cannot depend
on how the location was found.

``` r

set.seed(1)
n <- 200
X <- matrix(rnorm(n * 8), n, 8, dimnames = list(NULL, paste0("sensor", 1:8)))
X[101:n, 3] <- X[101:n, 3] + 1.2      # a shift in sensor3
X[101:n, 6] <- X[101:n, 6] * 2.5      # a scale change in sensor6
fit_mv <- cpt_detect(X, method = "ecp")
att <- cpt_attribute(fit_mv, B = 499, seed = 1)
att
#> ggcpt_attribution (ARM: attribution by rank maxima)
#>   Controls:           family-wise error (Westfall-Young) at 0.05
#>   Permutations:       499
#>   Changepoint 100:    2 of 8: sensor3 (location), sensor6 (scale)
#> 
#> # A tibble: 8 × 13
#>      cp coordinate statistic statistic_location statistic_scale p_value
#>   <int> <chr>          <dbl>              <dbl>           <dbl>   <dbl>
#> 1   100 sensor1         2.57               2.15           2.57    0.316
#> 2   100 sensor2         1.59               1.59           0.996   0.952
#> 3   100 sensor3         7.10               7.10           1.25    0.002
#> 4   100 sensor4         1.76               1.76           1.18    0.878
#> 5   100 sensor5         2.16               1.38           2.16    0.564
#> 6   100 sensor6         6.48               2.51           6.48    0.002
#> 7   100 sensor7         3.06               3.06           2.70    0.1  
#> 8   100 sensor8         2.06               2.06           1.88    0.704
#> # ℹ 7 more variables: p_adjusted <dbl>, changed <lgl>, type <chr>,
#> #   window_start <int>, window_end <int>, n_window <int>, source <chr>
```

``` r

autoplot(att)
```

![Coordinate by changepoint map with the two certified sensors
outlined](beyond-detection_files/figure-html/attribute-plot-1.png)

The two changed sensors are certified, each with its type, and the six
that did not change are left alone. Measured on the calibration design,
the family-wise error over the unchanged coordinates is:

``` r

cal <- cpt_calibration
cal[grepl("cpt_attribute", cal$call), c("setting", "nominal", "realised", "mcse")]
#> # A tibble: 1 × 4
#>   setting                                                nominal realised   mcse
#>   <chr>                                                    <dbl>    <dbl>  <dbl>
#> 1 ARM, Westfall-Young, B = 199; 8 t(3) coordinates, 2 s…    0.05    0.031 0.0055
```

## How sure is the location, with no model

`cpt_confint(method = "conformal")` returns a set of locations that
holds the true one with probability at least the level, for any
distribution of the noise, provided the observations within each segment
are exchangeable (Hore and Ramdas 2026). Here on heavy-tailed noise,
where a Gaussian interval has no footing:

``` r

set.seed(2)
y <- c(rt(150, df = 3), rt(150, df = 3) + 1.5)
fit <- cpt_detect(y, method = "pelt")
ci <- cpt_confint(fit, method = "conformal", B = 199, seed = 1)
ci
#> # A tibble: 1 × 6
#>      cp ci_lower ci_upper level source    set_size
#>   <int>    <int>    <int> <dbl> <chr>        <int>
#> 1   149      137      151  0.95 conformal       13
```

``` r

prof <- attr(ci, "profile")
ggplot(prof, aes(position, p_value)) +
  geom_col(width = 1, fill = "#5e3c99") +
  geom_hline(yintercept = 0.05, linetype = "dashed") +
  coord_cartesian(xlim = c(120, 180)) +
  labs(x = "Candidate location", y = "Conformal p-value")
```

![Conformal p-value of every candidate location, with the 0.05
line](beyond-detection_files/figure-html/conformal-profile-1.png)

The coverage, measured on the calibration design and against the
bootstrap:

``` r

cal[grepl("location", cal$guarantee) & grepl("conformal|bootstrap", cal$call),
    c("call", "nominal", "realised", "mcse")]
#> # A tibble: 3 × 4
#>   call                                                   nominal realised   mcse
#>   <chr>                                                    <dbl>    <dbl>  <dbl>
#> 1 "cpt_confint(cpt_detect(x), method = \"bootstrap\")"      0.95    0.968 0.0056
#> 2 "cpt_confint(cpt_detect(x), method = \"conformal\")"      0.95    0.97  0.0054
#> 3 "cpt_confint(fit, method = \"conformal\", score = \"r…    0.95    0.956 0.0065
```

[`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md)
runs the same study for your own length, jump and noise. When a few
extreme values dominate the noise, `score = "rank"` compares ranks
instead of values and gives a shorter set with the same guarantee (Peng,
Wu, Yan, Shen and Zhang 2026). It is the default for a detector that
looks for any change in distribution, such as `np`:

``` r

set.seed(28)
wild <- c(rt(100, df = 2), rt(100, df = 2) + 2)
at <- cpt_detect(wild, method = "np")
sapply(c("mean", "rank"), function(s) {
  cpt_confint(at, method = "conformal", score = s, B = 199, seed = 1)$set_size
})
#> mean rank 
#>   46    7
```

And when the question is only how many changes are beyond doubt,
[`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)
answers with a number that is too large in at most 5% of series,
whatever the noise:

``` r

cpt_count_bound(wild)
#> ggcpt_count_bound (n = 200)
#> At least 1 change in level (95% confidence).
```

## What would have happened

[`cpt_counterfactual()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_counterfactual.md)
carries the segment before each change forward with its own model, with
a prediction band, and the gap is the effect in the data’s units: the
figure interrupted-time-series studies report.

``` r

nile <- cpt_detect(Nile, method = "amoc", change_in = "meanvar")
cf <- cpt_counterfactual(nile)
glance(cf)
#> # A tibble: 1 × 5
#>      cp     n mean_effect cumulative_effect share_outside
#>   <int> <int>       <dbl>             <dbl>         <dbl>
#> 1    28    72       -248.           -17840.         0.389
autoplot(cf)
```

![Nile flow with the pre-1898 level carried forward as a dashed
counterfactual](beyond-detection_files/figure-html/counterfactual-1.png)

## Was it a jump?

Every engine looks for a jump, and given a transition that took thirty
observations it reports one confidently placed changepoint in the
middle.
[`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md)
fits a step and a ramp at each changepoint and reports the transition
width with an interval:

``` r

sim <- cpt_simulate(300, changepoints = 150, params = c(0, 3),
                    transition = 40, seed = 3)
ab <- cpt_abruptness(cpt_detect(sim$value, method = "pelt"))
ab
#> ggcpt_abruptness (a step against a ramp at each changepoint)
#>   Changepoint 148:    gradual, transition width 24 (8 to 31)
#> 
#> # A tibble: 1 × 10
#>      cp window_start window_end width width_lower width_upper centre statistic
#>   <int>        <int>      <int> <dbl>       <dbl>       <dbl>  <dbl>     <dbl>
#> 1   148            1        300    24           8          31   150.      5.62
#> # ℹ 2 more variables: p_value <dbl>, verdict <chr>
autoplot(ab)
```

![A gradual transition with the fitted step and the fitted
ramp](beyond-detection_files/figure-html/abruptness-1.png)

## A change that comes back

An outbreak that subsides or a fault that is repaired is a stretch away
from a baseline, not a new regime. CAPA models exactly that, and reports
the stretches and the single outliers:

``` r

set.seed(4)
z <- c(rnorm(150), rnorm(40, 2.5), rnorm(150))
z[60] <- 7
ep <- cpt_detect(z, method = "capa")
cpt_regions(ep)
#> # A tibble: 2 × 7
#>   start   end length type       coordinates mean_change strength
#>   <int> <int>  <int> <chr>      <chr>             <dbl>    <dbl>
#> 1    60    60      1 point      V1                NA        5.93
#> 2   151   190     40 collective V1                 3.75    NA
autoplot(ep)
```

![Series with an anomalous stretch shaded and a point anomaly
ringed](beyond-detection_files/figure-html/capa-1.png)

## When an observation is not a number

A document, a network or an image has no mean to shift, but two of them
have a distance. `method = "kernel"` takes the distances and finds where
the objects start to differ, with a permutation test so that the level
holds for any kind of object (Arlot et al. 2019; Garreau and Arlot
2018). Here 80 short texts whose words change after the fiftieth:

``` r

set.seed(8)
before <- c("the river was calm and low", "a calm morning by the river",
            "low water and calm wind", "the river ran low all day")
after <- c("the storm broke the dam at night", "flood water took the bridge",
           "a storm and then the flood", "the dam and the bridge are gone")
texts <- c(sample(before, 50, replace = TRUE),
           sample(after, 30, replace = TRUE))
d <- as.dist(adist(texts))             # edit distance between the texts
fit_text <- cpt_detect(d, method = "kernel", seed = 1)
fit_text$changepoints
#> # A tibble: 1 × 3
#>      cp cp_value strength
#>   <int>    <dbl>    <dbl>
#> 1    50     13.5     121.
autoplot(fit_text)
```

![Distances between 80 texts as a map, with the changepoint at the
fiftieth](beyond-detection_files/figure-html/kernel-1.png)

## How many changes, and which series

[`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md)
turns the criterion curve of
[`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md)
into weights over the number of changes, and averages the candidate
segmentations into a probability at each location:

``` r

set.seed(5)
w <- cpt_k_weights(cpt_select(c(rnorm(100), rnorm(100, 0.8), rnorm(100)),
                              criterion = "bic", k_max = 6))
w
#> ggcpt_k_weights (weights over the number of changepoints, from bic)
#>   Chosen:             K = 2, weight 0.616
#>   Largest weights:    K = 2: 0.616; K = 3: 0.383; K = 6: 0.001
#>   95% of the weight:  K in {2, 3}
#> 
#> # A tibble: 4 × 5
#>       k value  delta     weight chosen
#>   <int> <dbl>  <dbl>      <dbl> <lgl> 
#> 1     0  35.1 23.0   0.00000625 FALSE 
#> 2     2  12.1  0     0.616      TRUE  
#> 3     3  13.1  0.952 0.383      FALSE 
#> 4     6  24.5 12.4   0.00128    FALSE
autoplot(w)
```

![Weights over the number of
changepoints](beyond-detection_files/figure-html/k-weights-1.png)

And for a panel,
[`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md)
tests every series for a change anywhere and controls the false
discovery rate across them:

``` r

set.seed(6)
panel <- c(lapply(1:52, function(i) rnorm(120)),
           lapply(1:8, function(i) c(rnorm(60), rnorm(60, 1.2))))
names(panel) <- paste0("store", 1:60)
sc <- cpt_screen(panel)
glance(sc)
#> # A tibble: 1 × 6
#>   n_series n_tested n_flagged alpha control test   
#>      <int>    <int>     <int> <dbl> <chr>   <chr>  
#> 1       60       60         9  0.05 fdr     pettitt
autoplot(sc)
```

![Sorted p-values of 60 series against the Benjamini-Hochberg
line](beyond-detection_files/figure-html/screen-1.png)

## References

Arlot, S., Celisse, A. and Harchaoui, Z. (2019). A kernel multiple
change-point algorithm via model selection. *Journal of Machine Learning
Research*, 20(162), 1-56.

Fisch, A. T. M., Eckley, I. A. and Fearnhead, P. (2022). A linear time
method for the detection of collective and point anomalies. *Statistical
Analysis and Data Mining*, 15(4), 494-508.

Garreau, D. and Arlot, S. (2018). Consistent change-point detection with
kernels. *Electronic Journal of Statistics*, 12(2), 4440-4486.

Hore, R. and Ramdas, A. (2026). Conformal changepoint localization.
arXiv:2602.06267.

Peng, C., Wu, M., Yan, Q., Chen, D. and Shen, Z. (2026). ARM:
Detector-agnostic changepoint attribution with finite-sample error
control. arXiv:2608.01691.

Peng, C., Wu, M., Yan, Q., Shen, Z. and Zhang, J. (2026). ARC:
Augmented-Rank Conformalization for changepoint localization:
finite-sample validity and distribution-robust efficiency.
arXiv:2608.08424.
