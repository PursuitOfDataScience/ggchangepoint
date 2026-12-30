# The ggchangepoint Feature Tour: A Complete Map of the Package Surface

## Abstract

**ggchangepoint** provides a unified, tidy, `ggplot2`-native interface
to changepoint detection in R: one dispatcher
([`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md))
covering 56 methods across six methodological families, one result class
(`ggcpt`) with a stable tidy contract, and one visualisation entry point
([`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html))
that draws everything a method reports, including confidence intervals
and posterior probabilities (Wickham 2016; Robinson 2014). This vignette
is the *feature tour*: it runs the functions an analysis calls, at the
point where each belongs in the workflow, and closes with a table of
[the rest](#the-rest), so a reader can map the full surface in one
sitting.

Six companion vignettes go deeper:
[`vignette("introduction")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/introduction.md)
develops the methodology,
[`vignette("comparison")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/comparison.md)
treats method comparison and evaluation,
[`vignette("inference")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/inference.md)
covers confidence intervals, significance regions, selecting the number
of changepoints and the diagnostic displays,
[`vignette("supervised")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/supervised.md)
covers labelled regions and learned penalties,
[`vignette("extending")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/extending.md)
shows how to bring an external detector into the same grammar, and
[`vignette("monitoring")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/monitoring.md)
covers sequential detection on a stream and its detection-delay
accounting.

> **New in 0.5.0.** Nineteen further methods; a time index that survives
> the round trip (`cpt_detect(x, index = dates)` and `ts`/`xts`/`zoo`/
> `tsibble` input); significance regions and the
> [`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
> /
> [`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md)
> inference pair;
> [`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md)
> for the number of changepoints; influence, sensitivity, statistic,
> solution-path and scale-space diagnostics; supervised detection;
> consensus and method recommendation; event annotation and reports;
> benchmarking; sequential monitoring; power analysis; and
> [`as_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_ggcpt.md)
> /
> [`cpt_register_method()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_register_method.md)
> for detectors this package does not wrap. Each has its own section
> below or its own vignette.

> **New in 0.7.0.** Which coordinates of a multivariate series changed
> ([`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md));
> distribution-free confidence sets
> (`cpt_confint(method = "conformal")`) and their measured coverage
> ([`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md));
> what the series would have done without each change
> ([`cpt_counterfactual()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_counterfactual.md));
> whether a change was abrupt
> ([`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md));
> which of many series changed
> ([`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md));
> weights over the number of changes
> ([`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md));
> CUSUM and EWMA control charts in
> [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md);
> and `capa`
> ([`capa_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/capa_wrapper.md))
> for stretches that return to a baseline.
> [`vignette("inference")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/inference.md)
> covers the first six and
> [`vignette("monitoring")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/monitoring.md)
> the charts.

> **New in 0.8.0.** Panels of related series:
> [`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md)
> finds the changes they share from all of them at once and tests which
> series carry each. Regimes:
> [`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md)
> says which segments are the same state, returned to, and
> [`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md)
> turns a hidden Markov model’s states into a result. Two engines:
> `gfpop`
> ([`gfpop_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/gfpop_wrapper.md)),
> optimal partitioning under constraints such as “the level only rises”
> and with a loss outliers cannot pull, and `ga`
> ([`ga_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ga_wrapper.md)),
> a genetic search for mean changes under autocorrelated errors. The
> “Panels and regimes” article on the package website goes further.

> **New in 0.9.0.** Error rates that belong to your series rather than
> to a textbook: a penalty calibrated to it
> ([`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)),
> the number of changes that are certain
> ([`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)),
> confidence sets from ranks that heavy tails cannot stretch, and
> monitors that need no baseline. Three methods: `kernel`
> ([`kernel_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kernel_wrapper.md))
> for texts, networks and anything else with a distance, `wcm`
> ([`wcm_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wcm_wrapper.md))
> for autocorrelated series, and `sbs`
> ([`sbs_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/sbs_wrapper.md))
> for many series that change together. [The last
> section](#the-0.9.0-surface) runs them.

``` r

set.seed(2026)
x <- c(rnorm(100, 0, 1), rnorm(100, 6, 1))    # one mean shift at t = 100
x3 <- c(rnorm(100), rnorm(100, 4), rnorm(100, 1))  # shifts at 100, 200
```

## The result object and its methods

Every detector returns a `ggcpt` object: a list carrying the tidy
`changepoints` tibble (`cp` = last index of the left segment, `cp_value`
= series value there, plus any method-specific columns), a `segments`
table, the `data`, the raw engine `fit`, and metadata (method,
`change_in`, penalty, convention, runtime).
[`new_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/new_ggcpt.md)
is the low-level constructor and
[`is_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/is_ggcpt.md)
the class test; most users never call either directly.

``` r

res <- cpt_detect(x, method = "pelt", change_in = "mean")
is_ggcpt(res)
#> [1] TRUE
print(res)
#> ggcpt (changepoint detection result)
#>   Method:             pelt
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            MBIC
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

manual <- new_ggcpt(
  changepoints = tibble::tibble(cp = 100L, cp_value = x[100]),
  data = tibble::tibble(index = seq_along(x), value = x),
  method = "manual"
)
is_ggcpt(manual)
#> [1] TRUE
```

The `broom` verbs give one row per changepoint
([`tidy()`](https://generics.r-lib.org/reference/tidy.html)), a one-row
model summary
([`glance()`](https://generics.r-lib.org/reference/glance.html)), and
the data augmented with segment ids, fitted levels, residuals, and a
changepoint flag
([`augment()`](https://generics.r-lib.org/reference/augment.html)):

``` r

tidy(res)
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
glance(res)
#> # A tibble: 1 × 11
#>       n n_changepoints method change_in penalty_type penalty_value cp_convention
#>   <int>          <int> <chr>  <chr>     <chr>                <dbl> <chr>        
#> 1   200              1 pelt   mean      MBIC                    NA left         
#> # ℹ 4 more variables: total_cost <dbl>, runtime <dbl>, engine_version <chr>,
#> #   family <chr>
head(augment(res))
#> # A tibble: 6 × 6
#>   index   value seg_id .fitted  .resid is_changepoint
#>   <int>   <dbl>  <int>   <dbl>   <dbl> <lgl>         
#> 1     1  0.521       1 -0.0980  0.619  FALSE         
#> 2     2 -1.08        1 -0.0980 -0.982  FALSE         
#> 3     3  0.139       1 -0.0980  0.237  FALSE         
#> 4     4 -0.0847      1 -0.0980  0.0133 FALSE         
#> 5     5 -0.667       1 -0.0980 -0.569  FALSE         
#> 6     6 -2.52        1 -0.0980 -2.42   FALSE
```

The remaining S3 surface: a human-readable digest, tibble/data-frame
coercion, a one-line format, and a
base-[`plot()`](https://rdrr.io/r/graphics/plot.default.html) fallback
that delegates to
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

``` r

summary(res)
#> ggcpt Summary
#>   Method:             pelt
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Series length:      200
#>   Penalty:            MBIC
#>   Runtime (seconds):  0.032
#> 
#> Segments:
#> # A tibble: 2 × 5
#>   seg_id start   end     n param_estimate
#>    <int> <int> <int> <int>          <dbl>
#> 1      1     1   100   100        -0.0980
#> 2      2   101   200   100         6.12  
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
as_tibble(res)
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
head(as.data.frame(res))
#>    cp  cp_value
#> 1 100 0.3694259
format(res)
#> [1] "ggcpt [pelt] 1 changepoint(s) on 200 observations"
```

``` r

plot(res)
```

![The default plot: the series with its changepoint rules, drawn by
plot() delegating to
autoplot()](ggchangepoint_files/figure-html/plot-fallback-1.png)

## Unified detection

[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
is the recommended entry point: pick a `method`, say what the change is
in (`change_in` = `"mean"`, `"var"`, `"meanvar"`, `"slope"`,
`"distribution"`, `"covariance"`, `"network"`, `"regression"` or
`"seasonality"`, the values
[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
lists in its `change_in` column), and optionally set a `penalty`.
Incompatible `method`/`change_in` combinations error; they are never
silently substituted.

``` r

cpt_detect(x, method = "binseg", change_in = "mean")
#> ggcpt (changepoint detection result)
#>   Method:             binseg
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            MBIC
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

Anything else in `...` reaches the underlying wrapper, and takes
precedence over the value the dispatcher would otherwise derive from
`change_in`. Here the NOT contrast is set directly rather than
inherited:

``` r

tidy(cpt_detect(x, method = "not", contrast = "pcwsLinMean"))
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
is the live capability table: every method the package knows, its engine
package, what it can detect, and whether the engine is installed. One
row carries status `"planned"`: `changeforest`, whose engine is not on
CRAN, is not wired to
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
yet.

``` r

print(cpt_methods(), n = Inf)
#> # A tibble: 57 × 29
#>    method       change_in    engine status installed target_release multivariate
#>    <chr>        <chr>        <chr>  <chr>  <lgl>     <chr>          <lgl>       
#>  1 pelt         mean, var, … chang… avail… TRUE      NA             FALSE       
#>  2 binseg       mean, var, … chang… avail… TRUE      NA             FALSE       
#>  3 segneigh     mean, var, … chang… avail… TRUE      NA             FALSE       
#>  4 amoc         mean, var, … chang… avail… TRUE      NA             FALSE       
#>  5 np           distribution chang… avail… TRUE      NA             FALSE       
#>  6 ecp          distributio… ecp    avail… TRUE      NA             TRUE        
#>  7 fpop         mean         fpop   avail… TRUE      NA             FALSE       
#>  8 wbs          mean         wbs    avail… TRUE      NA             FALSE       
#>  9 wbs2         mean         break… avail… TRUE      NA             FALSE       
#> 10 not          mean, var, … not    avail… TRUE      NA             FALSE       
#> 11 mosum        mean         mosum  avail… TRUE      NA             FALSE       
#> 12 idetect      mean, slope  IDete… avail… TRUE      NA             FALSE       
#> 13 tguh         mean         break… avail… TRUE      NA             FALSE       
#> 14 smuce        mean (with … stepR  avail… TRUE      NA             FALSE       
#> 15 hsmuce       mean (heter… stepR  avail… TRUE      NA             FALSE       
#> 16 cpop         slope        cpop   avail… TRUE      NA             FALSE       
#> 17 bcp          mean (Bayes… bcp    avail… TRUE      NA             FALSE       
#> 18 bocpd        mean (Bayes… ocp    avail… TRUE      NA             FALSE       
#> 19 beast        mean/trend … Rbeast avail… TRUE      NA             FALSE       
#> 20 cpm          distributio… cpm    avail… TRUE      NA             FALSE       
#> 21 kcp          running sta… kcpRS  avail… TRUE      NA             TRUE        
#> 22 npmojo       distributio… CptNo… avail… TRUE      NA             TRUE        
#> 23 decafs       mean (drift… DeCAFS avail… TRUE      NA             FALSE       
#> 24 sn           mean, var, … SNSeg  avail… TRUE      NA             FALSE       
#> 25 inspect      mean (high-… Inspe… avail… TRUE      NA             TRUE        
#> 26 ocd          mean (high-… ocd    avail… TRUE      NA             TRUE        
#> 27 geomcp       distributio… chang… avail… TRUE      NA             TRUE        
#> 28 strucchange  mean, regre… struc… avail… TRUE      NA             FALSE       
#> 29 segmented    slope (with… segme… avail… TRUE      NA             FALSE       
#> 30 envcpt       mean/trend … EnvCpt avail… TRUE      NA             FALSE       
#> 31 fastcpd      mean, var, … fastc… avail… TRUE      NA             TRUE        
#> 32 nsp          mean (signi… nsp    avail… TRUE      NA             FALSE       
#> 33 mcp          mean, slope… mcp    avail… TRUE      NA             FALSE       
#> 34 esac         mean (high-… HDCD   avail… TRUE      NA             TRUE        
#> 35 pilliat      mean (high-… HDCD   avail… TRUE      NA             TRUE        
#> 36 hdcov        covariance … chang… avail… TRUE      NA             TRUE        
#> 37 network      network str… chang… avail… TRUE      NA             TRUE        
#> 38 var          VAR(1) tran… chang… avail… TRUE      NA             TRUE        
#> 39 hdreg        high-dimens… chang… avail… TRUE      NA             TRUE        
#> 40 fmean        functional … fChan… avail… TRUE      NA             TRUE        
#> 41 fcov         functional … fChan… avail… TRUE      NA             TRUE        
#> 42 kwc          covariance … KWCCh… avail… TRUE      NA             TRUE        
#> 43 fabisearch   network str… fabis… avail… TRUE      NA             TRUE        
#> 44 wbsts        mean (nonst… wbsts  avail… TRUE      NA             FALSE       
#> 45 bfast        trend and s… bfast  avail… TRUE      NA             FALSE       
#> 46 pettitt      mean (singl… trend  avail… TRUE      NA             FALSE       
#> 47 buishand     mean (singl… trend  avail… TRUE      NA             FALSE       
#> 48 snht         mean (stand… trend  avail… TRUE      NA             FALSE       
#> 49 taylor       mean (Taylo… Chang… avail… TRUE      NA             FALSE       
#> 50 binsegrcpp   mean, meanv… binse… avail… TRUE      NA             FALSE       
#> 51 capa         mean, meanv… anoma… avail… TRUE      NA             TRUE        
#> 52 gfpop        mean, var (… gfpop  avail… TRUE      NA             FALSE       
#> 53 ga           mean (AR er… chang… avail… TRUE      NA             FALSE       
#> 54 wcm          mean (AR no… break… avail… TRUE      NA             FALSE       
#> 55 kernel       distributio… ggcha… avail… TRUE      NA             TRUE        
#> 56 sbs          mean, covar… hdbin… avail… TRUE      NA             TRUE        
#> 57 changeforest distributio… chang… plann… NA        when on CRAN   NA          
#> # ℹ 22 more variables: univariate <lgl>, online <lgl>, ci <lgl>, fitted <lgl>,
#> #   posterior <lgl>, statistic <lgl>, path <lgl>, scale_space <lgl>,
#> #   families <chr>, choices <chr>, formula <lgl>, min_segment <chr>,
#> #   na_handling <chr>, cp_convention_upstream <chr>, scale_invariant <lgl>,
#> #   sequential <lgl>, max_cp <int>, tier <chr>, noise_model_arg <chr>,
#> #   rate_arg <chr>, cost <chr>, max_n <dbl>
```

[`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md)
constructs standard penalty values for the engines that take numeric
penalties; see its help for the per-engine penalty semantics.

``` r

cpt_penalty("BIC", n = 200)
#> [1] 5.298317
cpt_penalty("MBIC", n = 200)
#> [1] 10.59663
cpt_penalty("Manual", value = 10)
#> [1] 10
```

## Engine wrappers

Each engine also has a direct wrapper exposing its native arguments.
Every wrapper from 0.2.0 onwards returns a `ggcpt` object; only the two
original wrappers below predate the class and still return a bare
tibble.

### The classical core (0.1.0)

[`cpt_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_wrapper.md)
and
[`ecp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ecp_wrapper.md)
are the original interface to the *changepoint*/*changepoint.np*
(Killick et al. 2012; Killick and Eckley 2014; Haynes et al. 2017) and
*ecp* (Matteson and James 2014; James and Matteson 2014) engines; they
return bare tibbles for backward compatibility.

``` r

cpt_wrapper(x, change_in = "mean", cp_method = "PELT")
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
ecp_wrapper(x, algorithm = "divisive", seed = 1)
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <dbl>    <dbl>
#> 1   101     7.22
```

### The search and pruning wave (0.2.0)

Seven multiscale, randomised, and functional-pruning engines (Fryzlewicz
2014, 2020, 2018; Baranowski et al. 2019; Eichinger and Kirch 2018;
Anastasiou and Fryzlewicz 2022; Maidstone et al. 2017), one call each:

``` r

fpop_wrapper(x, penalty = 2 * log(length(x)))
#> ggcpt (changepoint detection result)
#>   Method:             fpop
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            Manual = 10.597
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

wbs_wrapper(x, n_intervals = 2000, seed = 1)
#> ggcpt (changepoint detection result)
#>   Method:             wbs
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            sSIC
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

wbs2_wrapper(x)
#> ggcpt (changepoint detection result)
#>   Method:             wbs2
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            SDLL
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

not_wrapper(x, contrast = "pcwsConstMean", seed = 1)
#> ggcpt (changepoint detection result)
#>   Method:             not
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            sSIC
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

mosum_wrapper(x)
#> ggcpt (changepoint detection result)
#>   Method:             mosum
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            threshold = 3.6342
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
mosum_wrapper(x3, multiscale = TRUE)
#> ggcpt (changepoint detection result)
#>   Method:             mosum
#>   Change in:          mean
#>   Changepoints found: 2
#>   CP convention:      left
#>   Penalty:            threshold
#>   Series length:      300
#> 
#> Changepoints:
#> # A tibble: 2 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100   -0.100
#> 2   200    2.90
```

``` r

idetect_wrapper(x, seed = 1)
#> ggcpt (changepoint detection result)
#>   Method:             idetect
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            threshold
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

tguh_wrapper(x)
#> ggcpt (changepoint detection result)
#>   Method:             tguh
#>   Change in:          mean
#>   Changepoints found: 1
#>   CP convention:      left
#>   Penalty:            sSIC
#>   Series length:      200
#> 
#> Changepoints:
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

### The engine wave (0.4.0)

**Multiscale inference with confidence.**
[`smuce_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/smuce_wrapper.md)
implements SMUCE (Frick et al. 2014), which bounds the probability of
over-estimating the number of changes at the level `alpha` and returns a
confidence interval for every changepoint location
(`ci_lower`/`ci_upper`); `family = "hsmuce"` switches to the
heteroskedastic extension HSMUCE (Pein et al. 2017), which estimates a
variance per segment:

``` r

res_smuce <- smuce_wrapper(x, alpha = 0.5)
tidy(res_smuce)
#> # A tibble: 1 × 4
#>      cp cp_value ci_lower ci_upper
#>   <int>    <dbl>    <int>    <int>
#> 1   100    0.369      100      100
```

**Change in slope.**
[`cpop_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpop_wrapper.md)
performs exact penalised estimation of a continuous piecewise-linear
mean (Fearnhead et al. 2019; Fearnhead and Grose 2024):

``` r

set.seed(5101)
y_slope <- cumsum(c(rep(0.4, 100), rep(-0.3, 100))) + rnorm(200)
res_cpop <- cpop_wrapper(y_slope)
tidy(res_cpop)
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1    99     40.8
```

**Bayesian detection.**
[`bcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bcp_wrapper.md)
implements the Barry-Hartigan product-partition model (Barry and
Hartigan 1993; Erdman and Emerson 2007);
[`bocpd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bocpd_wrapper.md)
runs Bayesian online changepoint detection over the run-length posterior
(Adams and MacKay 2007);
[`beast_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/beast_wrapper.md)
wraps the BEAST Bayesian model-averaging ensemble (Zhao et al. 2019).
The first and third keep the locations whose posterior probability
clears `prob_threshold` and record it in a `posterior_prob` column;
BOCPD returns the maximum a posteriori changepoint set.

``` r

res_bcp <- bcp_wrapper(x, seed = 1)
tidy(res_bcp)
#> # A tibble: 1 × 3
#>      cp cp_value posterior_prob
#>   <int>    <dbl>          <dbl>
#> 1   100    0.369              1
```

``` r

res_bocpd <- bocpd_wrapper(x)
tidy(res_bocpd)
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

res_beast <- beast_wrapper(x, seed = 1)
tidy(res_beast)
#> # A tibble: 1 × 3
#>      cp cp_value posterior_prob
#>   <int>    <dbl>          <dbl>
#> 1   100    0.369              1
```

**Sequential and kernel nonparametrics.**
[`cpm_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpm_wrapper.md)
runs distribution-free sequential tests and reports, alongside each
estimated location, the `detection_time` at which a stream monitor would
have flagged it (Ross 2015);
[`kcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kcp_wrapper.md)
applies kernel change point analysis to running statistics (mean,
variance, autocorrelation, correlation) (Arlot et al. 2019; Cabrieto et
al. 2018);
[`npmojo_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/npmojo_wrapper.md)
detects distributional changes under serial dependence (McGonigle and
Cho 2025):

``` r

tidy(cpm_wrapper(x, cpm_type = "Mann-Whitney"))
#> # A tibble: 1 × 3
#>      cp cp_value detection_time
#>   <int>    <dbl>          <int>
#> 1   100    0.369            105
```

``` r

tidy(kcp_wrapper(x, running_stat = "mean", nperm = 100, seed = 1))
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   101     7.22
```

``` r

tidy(npmojo_wrapper(x))
#> # A tibble: 2 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
#> 2   122    8.13
```

**Robustness to drift and dependence.**
[`decafs_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/decafs_wrapper.md)
detects abrupt changes when the signal also drifts and the noise is
autocorrelated (Romano et al. 2022);
[`sn_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/sn_wrapper.md)
segments a chosen `parameter` (mean, variance, autocorrelation, or
bivariate correlation) by self-normalisation, avoiding long-run variance
estimation entirely (Zhao et al. 2022);
[`envcpt_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/envcpt_wrapper.md)
reports changepoints only when a changepoint model beats the trend and
autoregressive alternatives (Beaulieu and Killick 2018):

``` r

tidy(decafs_wrapper(x))
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

``` r

tidy(sn_wrapper(x3, parameter = "mean"))
#> # A tibble: 2 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100   -0.100
#> 2   199    5.53
```

``` r

res_env <- envcpt_wrapper(x, models = c("mean", "meancpt", "trendcpt"))
tidy(res_env)
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
res_env$penalty$type   # criterion and winning model
#> [1] "AIC: meancpt"
```

**High-dimensional and multivariate.** These wrappers take a matrix or
data frame with one row per time point.
[`inspect_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/inspect_wrapper.md)
finds sparse mean changes by projection (Wang and Samworth 2018);
[`ocd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ocd_wrapper.md)
monitors a high-dimensional stream online (Chen et al. 2022);
[`geomcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geomcp_wrapper.md)
maps each observation to a distance and an angle and segments both
(Grundy et al. 2020); multivariate `ecp` input flows through
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
unchanged. The univariate wrappers, by contrast, reject a multi-column
argument rather than silently flattening it.

``` r

set.seed(1)
X <- cbind(a = c(rnorm(80), rnorm(80, 4)),
           b = c(rnorm(80), rnorm(80, -3)),
           c = rnorm(160))
```

``` r

res_hd <- inspect_wrapper(X)
tidy(res_hd)
#> # A tibble: 1 × 3
#>      cp cp_value strength
#>   <int>    <dbl>    <dbl>
#> 1    80   -0.590     30.8
```

``` r

# Online detection: the reported locations are declaration times (the change
# plus the detection delay), in a `declared_at` column. Monte Carlo threshold
# calibration makes this the slowest wrapper, so it is shown but not run
# here. It needs at least two coordinates and rejects a univariate series.
res_ocd <- ocd_wrapper(X, mc_reps = 100)
tidy(res_ocd)
```

``` r

tidy(geomcp_wrapper(X))
#> # A tibble: 0 × 2
#> # ℹ 2 variables: cp <int>, cp_value <dbl>
```

``` r

tidy(cpt_detect(X, method = "ecp", seed = 1))
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1    80   -0.590
```

**Regression structure.**
[`strucchange_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/strucchange_wrapper.md)
dates Bai-Perron breaks, either in a bare series or in the coefficients
of a formula (Bai and Perron 1998, 2003; Zeileis et al. 2002);
[`segmented_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/segmented_wrapper.md)
fits a continuous broken-line regression, so the change it reports is a
kink in the trend rather than a jump in the level (Muggeo 2003, 2008).
Both carry a confidence interval for every break:

``` r

tidy(strucchange_wrapper(x))
#> # A tibble: 1 × 4
#>      cp cp_value ci_lower ci_upper
#>   <int>    <dbl>    <int>    <int>
#> 1   100    0.369       99      101
```

``` r

tidy(segmented_wrapper(y_slope, npsi = 1, seed = 1))
#> # A tibble: 1 × 4
#>      cp cp_value ci_lower ci_upper
#>   <int>    <dbl>    <int>    <int>
#> 1    99     40.8       98      101
```

**The modern PELT family.**
[`fastcpd_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fastcpd_wrapper.md)
exposes the *fastcpd* engine, whose `family` argument covers changes in
the mean, the variance, or both, as well as changes in a fitted
AR/ARMA/GARCH model (Li and Zhang 2026):

``` r

tidy(fastcpd_wrapper(x, family = "mean"))
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100    0.369
```

## The penalty path

Rather than guessing one penalty,
[`cpt_crops()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_crops.md)
computes *every* optimal segmentation over a penalty interval (the CROPS
algorithm, via *changepoint* (Killick and Eckley 2014)) and returns a
`ggcpt_path` object with its own
[`print()`](https://rdrr.io/r/base/print.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html), and three
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
types:

``` r

path <- cpt_crops(x3)
path
#> ggcpt_path (CROPS penalty path)
#>   Change in:              mean
#>   Penalty range:          [5.704, 57.04]
#>   Series length:          300
#>   Distinct segmentations: 5
#> 
#> # A tibble: 5 × 3
#>   penalty n_cpts  cost
#>     <dbl>  <int> <dbl>
#> 1    6.69      2  327.
#> 2    6.27      5  307.
#> 3    6.19      8  288.
#> 4    5.76      9  282.
#> 5    5.70     10  276.
tidy(path)
#> # A tibble: 5 × 4
#>   penalty n_cpts  cost cpts      
#>     <dbl>  <int> <dbl> <list>    
#> 1    6.69      2  327. <int [2]> 
#> 2    6.27      5  307. <int [5]> 
#> 3    6.19      8  288. <int [8]> 
#> 4    5.76      9  282. <int [9]> 
#> 5    5.70     10  276. <int [10]>
```

``` r

autoplot(path)                          # the cost elbow
```

![CROPS cost elbow: segmentation cost against the number of changepoints
for each solution on the penalty
path](ggchangepoint_files/figure-html/crops-elbow-1.png)

``` r

autoplot(path, type = "path")           # changepoints vs penalty
```

![Changepoint locations against the penalty, showing which locations
survive as the penalty
rises](ggchangepoint_files/figure-html/crops-path-1.png)

``` r

autoplot(path, type = "segmentations")  # the candidate models themselves
```

![The candidate CROPS segmentations, faceted by number of changepoints,
each panel showing the series with that solution's
changepoints](ggchangepoint_files/figure-html/crops-seg-1.png)

## The visualisation layer

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
renders any `ggcpt`. Options: `show_segments` (fitted segment means),
`show_fit` (the engine’s own fitted signal, where provided: the methods
[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
marks in its `fitted` column, which are `smuce`, `hsmuce`, `cpop`,
`bcp`, `bocpd`, `beast`, `decafs`, `segmented`, `envcpt`, `mcp`,
`bfast`, `gfpop`), `show_ci` (changepoint-location confidence intervals,
where provided: those marked in its `ci` column, which are `smuce`,
`hsmuce`, `strucchange`, `segmented`, `nsp`, `mcp`, `bfast`, `taylor`;
`nsp` reports a region, drawn by `show_regions`),
`show_points`/`show_line`, an `index` for a date axis, and the
`cptline_*` styling arguments (`cptline_color`, `cptline_alpha`,
`cptline_type`, `cptline_linewidth`). Asking for an overlay the result
cannot supply warns rather than failing silently.

``` r

autoplot(res, show_segments = TRUE, cptline_color = "firebrick",
         cptline_type = "dashed", cptline_linewidth = 0.8)
```

![Series with its changepoints drawn as firebrick rules and the fitted
segment levels as horizontal
steps](ggchangepoint_files/figure-html/autoplot-1.png)

``` r

autoplot(res_smuce, show_ci = TRUE, show_fit = TRUE)
```

![SMUCE step fit overlaid on the series, with horizontal whiskers giving
each changepoint's confidence
interval](ggchangepoint_files/figure-html/autoplot-ci-1.png)

Multivariate results facet automatically:

``` r

autoplot(res_hd)
```

![Faceted small-multiples, one panel per coordinate, sharing the
detected changepoint
rules](ggchangepoint_files/figure-html/autoplot-mv-1.png)

The composable layers work inside any ggplot pipeline:
[`geom_changepoint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_changepoint.md)
draws vertical rules,
[`geom_cpt_segment()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_segment.md)
draws segment levels,
[`geom_cpt_ci()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_ci.md)
draws horizontal interval whiskers, and
[`stat_changepoint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/stat_changepoint.md)
runs detection *inside* the plot.
[`theme_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/theme_ggcpt.md)
is a publication theme and
[`annotate_segments()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/annotate_segments.md)
shades alternating segments.

``` r

cp_tbl <- tidy(res)
df <- data.frame(index = seq_along(x), value = x)

ggplot(df, aes(index, value)) +
  annotate_segments(cp = cp_tbl$cp, n = length(x)) +
  geom_line() +
  geom_changepoint(data = cp_tbl, aes(xintercept = cp), color = "red") +
  geom_cpt_segment(
    data = res$segments,
    aes(x = start, xend = end, y = param_estimate, yend = param_estimate),
    inherit.aes = FALSE, color = "darkred", linewidth = 1
  ) +
  theme_ggcpt()
```

![The same plot assembled layer by layer: shaded segment bands behind
the series, a red rule at each changepoint, and the fitted level drawn
as a segment across each
span](ggchangepoint_files/figure-html/geoms-1.png)

``` r

ggplot(df, aes(index, value)) +
  geom_line() +
  stat_changepoint(method = "pelt", color = "blue")
```

![Series with changepoints added by stat_changepoint(), which runs the
detector inside the layer](ggchangepoint_files/figure-html/stat-1.png)

``` r

ci_tbl <- tidy(res_smuce)
ci_tbl$y_pos <- min(x) - 1
ggplot(df, aes(index, value)) +
  geom_line(color = "grey60") +
  geom_cpt_ci(
    data = ci_tbl,
    aes(y = y_pos, xmin = ci_lower, xmax = ci_upper),
    width = 0.6, color = "blue", inherit.aes = FALSE
  ) +
  geom_changepoint(data = ci_tbl, aes(xintercept = cp), color = "blue")
```

![Series in grey with a row of blue horizontal whiskers below it, one
per changepoint, each spanning that changepoint's confidence
interval](ggchangepoint_files/figure-html/geom-ci-1.png)

[`ggcptplot()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcptplot.md)
and
[`ggecpplot()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggecpplot.md)
are the original one-call plots for the two classical engines:

``` r

ggcptplot(x, change_in = "mean", cp_method = "PELT")
```

![The original one-call plot: the series with its PELT changepoints
marked, drawn by
ggcptplot()](ggchangepoint_files/figure-html/original-plots-1.png)

``` r

ggecpplot(x, algorithm = "divisive", seed = 1)
```

![The original one-call ecp plot: the series with the divisive
algorithm's changepoints
marked](ggchangepoint_files/figure-html/ggecpplot-1.png)

The Bayesian engines get the field’s signature displays:
[`ggcpt_posterior()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_posterior.md)
shows the posterior mean over the series and the per-location
changepoint probability (for `bcp` and BEAST results);
[`ggcpt_runlength()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_runlength.md)
shows the BOCPD run-length posterior as a heatmap.

``` r

ggcpt_posterior(res_bcp)
```

![Two-panel Bayesian display: the series with its posterior mean above,
per-location posterior changepoint probability
below](ggchangepoint_files/figure-html/posterior-1.png)

``` r

ggcpt_runlength(res_bocpd)
```

![Run-length heatmap: posterior probability of each run length over
time](ggchangepoint_files/figure-html/runlength-1.png)

Finally,
[`ggcpt_interactive()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_interactive.md)
turns any result (or any ggplot built from one) into a `plotly` widget
with values on hover. The widget itself is not embedded here, only its
class:

``` r

class(ggcpt_interactive(res))   # requires plotly
#> [1] "plotly"     "htmlwidget"
```

## Comparing methods

[`ggcpt_compare()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_compare.md)
runs several detectors on the same series and renders them faceted
(default) or overlaid, honouring
[`future::plan()`](https://future.futureverse.org/reference/plan.html)
for parallel execution;
[`ggcpt_compare_table()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_compare.md)
returns the tidy union of the same runs. A method that finds nothing
keeps its panel and contributes an `NA` row: “no changepoints” is a
result, not a missing one.

``` r

ggcpt_compare(x, methods = c("pelt", "binseg", "amoc"))
```

![One panel per method, each showing the same series with that method's
changepoints](ggchangepoint_files/figure-html/compare-1.png)

``` r

ggcpt_compare(x, methods = c("pelt", "binseg"), layout = "overlay")
```

![All three methods' changepoints overlaid on one copy of the series,
coloured by
method](ggchangepoint_files/figure-html/compare-overlay-1.png)

``` r

ggcpt_compare_table(x, methods = c("pelt", "binseg", "amoc"))
#> # A tibble: 3 × 5
#>   method    cp cp_value status message
#>   <chr>  <int>    <dbl> <chr>  <chr>  
#> 1 pelt     100    0.369 found  NA     
#> 2 binseg   100    0.369 found  NA     
#> 3 amoc     100    0.369 found  NA
```

## Batch detection and stability

[`cpt_batch()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_batch.md)
runs one detector over many series (matrix, data frame, or list of
vectors), also under
[`future::plan()`](https://future.futureverse.org/reference/plan.html),
and returns a tidy `ggcpt_batch` tibble with list-columns for the
per-series changepoints and the `ggcpt` objects themselves:

``` r

set.seed(5103)
XB <- cbind(shifted = x, pure_noise = rnorm(200))
batch <- cpt_batch(XB, method = "pelt")
batch
#> ggcpt_batch (2 series, method: pelt)
#> 
#> # A tibble: 2 × 2
#>   series     n_changepoints
#>   <chr>               <int>
#> 1 shifted                 1
#> 2 pure_noise              0
tidy(batch)
#> # A tibble: 1 × 3
#>   series     cp cp_value
#>   <chr>   <int>    <dbl>
#> 1 shifted   100    0.369
autoplot(batch)
```

![Small-multiples of a panel of series, each with its own detected
changepoints](ggchangepoint_files/figure-html/batch-1.png)

[`cpt_stability()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_stability.md)
quantifies how fragile a segmentation is: it resamples residuals within
the fitted segments, re-runs the detector, and reports the re-detection
frequency at every location, a model-agnostic confidence signal for
engines with no native intervals:

``` r

st <- cpt_stability(x, method = "pelt", B = 30, seed = 1)
st
#> ggcpt_stability (30 iid bootstrap replicates, method: pelt)
#> 
#> Original changepoints and their re-detection frequency:
#> # A tibble: 1 × 3
#>      cp stability survives_reversal
#>   <int>     <dbl> <lgl>            
#> 1   100         1 TRUE             
#> 
#> A high score means reproducible under resampling, not real; see ?cpt_stability.
autoplot(st)
```

![Bootstrap detection-frequency profile along the series, with the
original changepoints marked as dashed
rules](ggchangepoint_files/figure-html/stability-1.png)

## Evaluation against ground truth

[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md)
scores predictions against a known truth: precision, recall and F1 under
one-to-one matching, the covering metric and adjusted Rand index in the
conventions of van den Burg and Williams (2020), Hausdorff distance,
annotation error, and matched MAE/RMSE.
[`cpt_metrics_annotated()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics_annotated.md)
averages over multiple annotators, and
[`ggcpt_eval()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_eval.md)
draws the agreement (true positives, false positives, and misses):

``` r

truth <- 100
pred <- tidy(res)$cp
cpt_metrics(pred, truth, n = length(x), margin = 5)
#> # A tibble: 1 × 14
#>       n n_pred n_truth precision recall    f1 covering covering_floor
#>   <int>  <int>   <int>     <dbl>  <dbl> <dbl>    <dbl>          <dbl>
#> 1   200      1       1         1      1     1        1            0.5
#> # ℹ 6 more variables: covering_scaled <dbl>, hausdorff <dbl>, rand_index <dbl>,
#> #   annotation_error <int>, mae_matched <dbl>, rmse_matched <dbl>
cpt_metrics_annotated(pred, list(100, 101, 99), n = length(x))
#> # A tibble: 1 × 7
#>       n n_annotators n_pred precision recall    f1 covering
#>   <int>        <int>  <int>     <dbl>  <dbl> <dbl>    <dbl>
#> 1   200            3      1         1      1     1    0.993
```

``` r

ggcpt_eval(pred, truth, x, margin = 5)
```

![Series with predictions coloured as true positives and false
positives, shaded tolerance windows around each true changepoint, and
missed truths as dashed
rules](ggchangepoint_files/figure-html/eval-plot-1.png)

## Simulation and canonical signals

[`cpt_simulate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_simulate.md)
(alias
[`rcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_simulate.md))
generates series with known changepoints in mean, variance, both, or
slope, under Gaussian, Student-t, AR(1), or random-walk noise; the truth
travels with the data in the `true_changepoints` and `true_segments`
attributes. Five canonical test signals from the literature ship
ready-made:
[`signal_blocks()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_blocks.md)
(the Donoho-Johnstone blocks signal (Donoho and Johnstone 1994)),
[`signal_fms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_fms.md),
[`signal_mix()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_mix.md),
[`signal_teeth()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_teeth.md),
and
[`signal_stairs()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_stairs.md).

``` r

sim <- cpt_simulate(300, changepoints = c(100, 200), change_in = "mean",
                    params = c(0, 5, 1), seed = 1)
attr(sim, "true_changepoints")
#> [1] 100 200
sim2 <- rcpt(300, changepoints = 150, params = c(0, 3), seed = 2)  # the alias
attr(sim2, "true_changepoints")
#> [1] 150

signals <- list(blocks = signal_blocks(1024, seed = 1),
                fms    = signal_fms(500, seed = 1),
                mix    = signal_mix(500, seed = 1),
                teeth  = signal_teeth(400, seed = 1),
                stairs = signal_stairs(500, seed = 1))
vapply(signals, function(s) length(attr(s, "true_changepoints")), integer(1))
#> blocks    fms    mix  teeth stairs 
#>     11      7      5      3      9
```

``` r

blocks <- signals$blocks
ggplot(blocks, aes(index, value)) +
  geom_line(color = "grey50") +
  geom_vline(xintercept = attr(blocks, "true_changepoints"),
             color = "blue", linewidth = 0.3) +
  labs(title = "The blocks test signal with its true changepoints")
```

![The Donoho-Johnstone blocks test signal, with its true changepoints
marked by thin blue
rules](ggchangepoint_files/figure-html/blocks-plot-1.png)

## Citing the methodology

[`cpt_cite()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_cite.md)
returns the verified reference(s) behind a result or a method name, so a
write-up can cite the right paper without leaving R; called with no
argument it returns the whole method-to-reference table.

``` r

cpt_cite("pelt")
#> [pelt] Killick, R., Fearnhead, P. and Eckley, I. A. (2012). Optimal detection of changepoints with a linear computational cost. Journal of the American Statistical Association, 107(500), 1590-1598.
cpt_cite(res)
#> [pelt] Killick, R., Fearnhead, P. and Eckley, I. A. (2012). Optimal detection of changepoints with a linear computational cost. Journal of the American Statistical Association, 107(500), 1590-1598.
```

## The 0.5.0 surface

The sections above are the 0.4.0 tour. What follows visits the rest of
the exported surface, one example each; four companion vignettes develop
these properly.

### Time indices

`cpt_detect(index = )` attaches a clock. Detection still runs on
positions, because every engine assumes an equally spaced sequence, but
[`tidy()`](https://generics.r-lib.org/reference/tidy.html),
[`augment()`](https://generics.r-lib.org/reference/augment.html),
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
and the reporting functions all speak in the user’s units.
[`as_cpt_series()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_cpt_series.md)
is the coercion underneath, and it accepts `ts`, `xts`, `zoo` and
`tsibble` directly.

``` r

dates <- as.Date("2020-01-01") + seq_along(x) - 1
dated <- cpt_detect(x, method = "pelt", index = dates)
tidy(dated)
#> # A tibble: 1 × 3
#>      cp cp_index   cp_value
#>   <int> <date>        <dbl>
#> 1   100 2020-04-09    0.369
cpt_detect(data.frame(day = dates, v = x), y = v, index = day,
           method = "pelt")$changepoints$cp_index
#> [1] "2020-04-09"
```

[`as_cpt_series()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_cpt_series.md)
is that coercion on its own, returning the values, the index, a label
for the axis, and any seasonal frequency the input carried (which is how
`cpt_detect(monthly_ts, method = "bfast")` fits at the right frequency
instead of the wrapper’s default):

``` r

str(as_cpt_series(x, index = dates), max.level = 1)
#> List of 4
#>  $ values     : num [1:200] 0.5206 -1.0797 0.1392 -0.0847 -0.6666 ...
#>  $ index      : Date[1:200], format: "2020-01-01" "2020-01-02" ...
#>  $ index_label: chr "Index"
#>  $ frequency  : NULL
as_cpt_series(ts(x, start = c(2020, 1), frequency = 12))$index_label
#> [1] "Time"
as_cpt_series(ts(x, start = c(2020, 1), frequency = 4))$frequency
#> [1] 4
```

### Inference

[`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md)
returns significance regions, read with
[`cpt_regions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regions.md)
and drawn by
[`geom_cpt_region()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_region.md).
[`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
unifies five interval routes;
[`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md)
attaches a test and flags whether it is selection-adjusted.

``` r

cpt_confint(res, method = "bootstrap", B = 30, seed = 1)
#> # A tibble: 1 × 6
#>      cp ci_lower ci_upper level source    n_replicates
#>   <int>    <int>    <int> <dbl> <chr>            <int>
#> 1   100      100      100  0.95 bootstrap           30
suppressWarnings(cpt_test(res))[, c("cp", "estimate", "p_value",
                                    "selection_adjusted")]
#> # A tibble: 1 × 4
#>      cp estimate   p_value selection_adjusted
#>   <int>    <dbl>     <dbl> <lgl>             
#> 1   100     6.22 1.61e-105 FALSE
```

``` r

autoplot(nsp_wrapper(x, M = 100, seed = 1))
```

![Series with a shaded band marking an NSP significance
region](ggchangepoint_files/figure-html/nsp-tour-1.png)

### Selecting the number of changepoints

``` r

sel <- cpt_select(x3, criterion = "bic", k_max = 6)
sel$k
#> [1] 2
autoplot(sel)
```

![Criterion value against the number of changepoints, with the chosen
model marked](ggchangepoint_files/figure-html/select-tour-1.png)

### Diagnostics

[`cpt_influence()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_influence.md)
and
[`cpt_leverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_leverage.md)
say which observation drives the answer;
[`cpt_sensitivity()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_sensitivity.md)
says which setting does;
[`cpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md),
[`cpt_solution_path()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_solution_path.md)
and
[`cpt_scale_space()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scale_space.md)
(with their `ggcpt_*()` plots, reachable from `autoplot(type = )`) say
what the detector actually computed.

``` r

inf <- cpt_influence(res, engine = "recompute", subset = seq(1, 200, by = 20))
head(cpt_leverage(inf), 3)
#> # A tibble: 3 × 5
#>   index delta_n_cp max_shift param_shift leverage
#>   <int>      <int>     <dbl>       <dbl>    <dbl>
#> 1   121          0         0      0.0180    1.75 
#> 2   161          0         0      0.0130    0.832
#> 3   101          0         0      0.0111    0.484
cpt_sensitivity(x, method = "pelt", over = list(penalty = c(4, 40)))$grid[, 1:2]
#> # A tibble: 2 × 2
#>   penalty  n_cp
#>     <dbl> <int>
#> 1       4     7
#> 2      40     1
```

``` r

autoplot(cpt_detect(x, method = "mosum"), type = "statistic")
```

![Two-panel display: the series above, the MOSUM statistic
below](ggchangepoint_files/figure-html/stat-tour-1.png)

### Supervised detection

``` r

labs <- cpt_labels(c(80, 140), c(120, 190), c("one_change", "no_change"))
cpt_label_error(res, labs)[, c("start", "end", "change", "status")]
#> # A tibble: 2 × 4
#>   start   end change     status 
#>   <int> <int> <chr>      <chr>  
#> 1    80   120 one_change correct
#> 2   140   190 no_change  correct
```

[`as_cpt_labels()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_cpt_labels.md)
converts a plain ground-truth set into labels,
[`cpt_label_error_curve()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_label_error_curve.md)
traces the errors across a penalty grid, and
[`cpt_learn_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_learn_penalty.md)
fits a penalty from several labelled series; see
[`vignette("supervised", package = "ggchangepoint")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/supervised.md).

### Choosing and combining methods

``` r

cpt_recommend(noise = "heavy")
#> Recommended methods for: univariate series, change in mean, heavy noise
#> 
#> 1. cpt_detect(x, method = "not")
#>    measured: 1.98 of 2 changes found and 0.17 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under heavy noise
#> 2. cpt_detect(x, method = "mosum")
#>    measured: 1.93 of 2 changes found and 0.12 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under heavy noise
#> 3. cpt_detect(x, method = "binseg")
#>    measured: 2 of 2 changes found and 0.2 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under heavy noise
#> 4. cpt_detect(x, method = "kcp")
#>    measured: 1.98 of 2 changes found and 0.04 false per series (n = 300)
#>    why: handles change_in = "mean"; measured under heavy noise
#> 5. cpt_detect(x, method = "gfpop", robust_k = 3)
#>    measured: 1.98 of 2 changes found and 0.05 false per series (n = 300)
#>    why: handles change_in = "mean"; its best setting under heavy noise is robust_k = 3; measured under heavy noise
#> 
#> 11 candidates tie for first on the information supplied: not, mosum, binseg, kcp, gfpop, strucchange, sn, hsmuce, .... What would separate them: `n_expected`, `n`, `data_type`, `need_uncertainty`, or a `fit` to read the residuals of.
#> 
#> (34 further candidate(s); the full table is the return value.)
#> 
#> Methods with a penalty (pelt, fpop, np, ...) are scored at their default one, which
#> assumes independent Gaussian noise. cpt_calibrate(x) sets it to the noise in your series.
#> 
#> Cite the method you use with cpt_cite(). Cross-check the choice with
#> cpt_robustness() and cpt_assumptions().
tidy(cpt_consensus(x3, methods = c("pelt", "binseg", "amoc")))
#> # A tibble: 2 × 5
#>      cp cp_value votes methods            spread
#>   <int>    <dbl> <int> <chr>               <int>
#> 1   100   -0.100     3 amoc, binseg, pelt      0
#> 2   200    2.90      2 binseg, pelt            0
```

### Communication

``` r

cpt_annotate_events(dated,
                    data.frame(when = as.Date("2020-04-10"),
                               what = "policy change"))
#> ggcpt_events (tolerance 5 position(s))
#>   Changepoints explained by an event: 1
#>   Changepoints with no event:         0
#>   Events with no changepoint:         0
#> 
#> Matched:
#> # A tibble: 1 × 6
#>      cp cp_index   event         event_value event_position distance
#>   <int> <date>     <chr>         <date>               <int>    <int>
#> 1   100 2020-04-09 policy change 2020-04-10             101        1
```

[`cpt_report()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_report.md)
assembles the whole analysis into markdown, and
[`cpt_gt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gt.md)
renders a publication table (falling back to a tibble, with a note, when
`gt` is not installed):

``` r

cpt_gt(res, title = "Detected changepoints")
```

| Detected changepoints |  |  |  |  |  |
|----|----|----|----|----|----|
| 1 changepoint(s) in mean over 200 observations; penalty MBIC |  |  |  |  |  |
| \# | Location | Value at change | Level before | Level after | Change |
| 1 | 100 | 0.369 | -0.098 | 6.122 | 6.22 |

[`geom_cpt_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_event.md)
draws the events.
[`scale_colour_cpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/scale_colour_cpt.md),
[`scale_fill_cpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/scale_colour_cpt.md),
[`scale_linetype_cpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/scale_colour_cpt.md),
[`scale_fill_cpt_label()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/scale_fill_cpt_label.md)
and
[`scale_colour_cpt_label()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/scale_fill_cpt_label.md)
are the colour-vision-safe scales: the Okabe-Ito palette, plus a
linetype scale so that colour is never the only channel carrying a
distinction. All three at once, on the fitted segmentation:

``` r

aug <- augment(res)
ggplot(aug, aes(index, .fitted, colour = factor(seg_id),
                linetype = factor(seg_id))) +
  geom_line(aes(y = value), colour = "grey75", linetype = "solid") +
  geom_ribbon(aes(ymin = .fitted - 1, ymax = .fitted + 1,
                  fill = factor(seg_id)), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_cpt() + scale_fill_cpt() + scale_linetype_cpt() +
  labs(x = "Index", y = "Value", colour = "Segment", fill = "Segment",
       linetype = "Segment")
```

![Fitted segment levels drawn with the Okabe-Ito palette, a matching
fill band and a redundant linetype per
segment](ggchangepoint_files/figure-html/accessibility-tour-1.png)

### Benchmarking

``` r

bm <- cpt_benchmark(cpt_datasets(n = 200, seed = 1,
                                 names = c("step", "teeth", "ar1")),
                    methods = c("pelt", "binseg", "amoc"), progress = FALSE)
autoplot(bm)
```

![Heatmap of the covering metric for each method on each benchmark
dataset](ggchangepoint_files/figure-html/benchmark-tour-1.png)

``` r

cpt_annotations(cpt_datasets(n = 200, names = "step"))
#> # A tibble: 2 × 3
#>   dataset annotator    cp
#>   <chr>   <chr>     <int>
#> 1 step    1            66
#> 2 step    1           133
```

[`cpt_load_tcpd()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_load_tcpd.md)
downloads and caches the Turing Change Point Dataset; it is not run here
because it needs a network connection.

### Streaming

``` r

set.seed(5104)
mon <- cpt_replay(c(rnorm(200), rnorm(200, 3)), method = "edetector")
alarms(mon)
#> # A tibble: 2 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1    65      223.       100    60
#> 2   124      134.       100   116
cpt_delay(mon, truth = 200)
#> ggcpt_delay
#>   True changes:       1
#>   Detected:           1
#>   Mean delay:         24
#>   Median delay:       24
#>   False alarms:       1
#>   Average run length: 300
#> 
#> # A tibble: 1 × 4
#>   truth alarm delay detected
#>   <int> <int> <dbl> <lgl>   
#> 1   200   224    24 TRUE
```

[`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
and
[`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md)
are the incremental form: `mon <- cpt_update(mon, new_obs)` as data
arrive.

### Power and study design

``` r

pw <- cpt_power(n = 200, jump = c(0.5, 1, 2), n_sim = 30, seed = 1)
autoplot(pw)
```

![Power curve: detection probability against change
size](ggchangepoint_files/figure-html/power-tour-1.png)

[`cpt_min_detectable()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_min_detectable.md)
inverts the curve: it bisects for the change size that reaches a target
power, which is the number a pre-registration needs:

``` r

cpt_min_detectable(n = 150, n_sim = 15, max_iter = 3, seed = 1)$jump
#> [1] 1.325
```

[`cpt_scenarios()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scenarios.md)
builds the grid a simulation study varies over as data rather than as
nested loops, so it can be inspected, filtered and passed straight to
[`cpt_benchmark()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_benchmark.md):

``` r

cpt_scenarios(n = c(200, 500), jump = c(1, 2), as_datasets = FALSE)
#> # A tibble: 4 × 7
#>       n  jump location noise change_in   rho scenario          
#>   <int> <dbl>    <dbl> <chr> <chr>     <dbl> <chr>             
#> 1   200     1      0.5 gauss mean          0 mean_n200_j1_gauss
#> 2   500     1      0.5 gauss mean          0 mean_n500_j1_gauss
#> 3   200     2      0.5 gauss mean          0 mean_n200_j2_gauss
#> 4   500     2      0.5 gauss mean          0 mean_n500_j2_gauss
```

### Extending

``` r

fit_ext <- as_ggcpt(c(100), x, method = "external_detector")
glance(fit_ext)[, c("method", "n_changepoints")]
#> # A tibble: 1 × 2
#>   method            n_changepoints
#>   <chr>                      <int>
#> 1 external_detector              1

cpt_register_method("biggest_jump",
                    fn = function(x, ...) which.max(abs(diff(x))),
                    engine = "example")
cpt_detect(x, method = "biggest_jump")$changepoints$cp
#> [1] 100
subset(cpt_methods(), status == "registered")[, c("method", "engine")]
#> # A tibble: 1 × 2
#>   method       engine 
#>   <chr>        <chr>  
#> 1 biggest_jump example
cpt_registered_methods()
#> # A tibble: 1 × 4
#>   method       change_in engine  has_citation
#>   <chr>        <chr>     <chr>   <lgl>       
#> 1 biggest_jump mean      example FALSE
cpt_unregister_method("biggest_jump")
```

[`cpt_install_engines()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_install_engines.md)
installs a family of engines at a time:

``` r

cpt_install_engines("bayesian", dry_run = TRUE)[, c("package",
                                                    "installed_before")]
#> # A tibble: 4 × 2
#>   package installed_before
#>   <chr>   <lgl>           
#> 1 bcp     TRUE            
#> 2 ocp     TRUE            
#> 3 Rbeast  TRUE            
#> 4 mcp     TRUE
```

## The 0.8.0 surface

### Panels

[`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md)
is for many related series: a fleet of sensors, a chain of stores. It
finds the changes the series share from all of them at once, so a shift
too small for any one series to show is found when enough of them carry
it, then tests each series at each common changepoint and, under the
default partial pooling, searches each series for changes of its own:

``` r

set.seed(2026)
stores <- sapply(1:30, function(i) {
  rnorm(120) + 0.6 * (seq_len(120) > 60) + 2 * (i <= 5) * (seq_len(120) > 90)
})
colnames(stores) <- paste0("store", 1:30)
pan <- cpt_panel(stores)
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
head(tidy(pan))
#> # A tibble: 6 × 4
#>   series    cp type   common_id
#>   <chr>  <int> <chr>      <int>
#> 1 store1    60 common         1
#> 2 store1    90 common         2
#> 3 store2    60 common         1
#> 4 store2    90 common         2
#> 5 store3    60 common         1
#> 6 store3    90 common         2
glance(pan)[, c("n_common", "n_supported", "n_own")]
#> # A tibble: 1 × 3
#>   n_common n_supported n_own
#>      <int>       <int> <int>
#> 1        2          28     1
autoplot(pan)
```

![Thirty series as rows of colour, with two common changepoints ruled
across the panel and the supporting series
marked](ggchangepoint_files/figure-html/panel-tour-1.png)

Pooling is the point: every store moved by 0.6 standard deviations after
week 60, and segmented one at a time only a handful show it.

``` r

nrow(subset(tidy(cpt_panel(stores, pooling = "none")), cp > 55 & cp < 65))
#> [1] 3
```

### Regimes

A segmentation treats every segment as new;
[`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md)
asks which segments are the same regime, choosing the number of regimes
by BIC:

``` r

set.seed(7)
y_reg <- c(rnorm(80), rnorm(60, 3), rnorm(80), rnorm(60, 3), rnorm(80))
reg <- cpt_regimes(cpt_detect(y_reg, method = "pelt"))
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

![A series coloured by regime: two levels it alternates between, with
each regime's mean drawn over its
segments](ggchangepoint_files/figure-html/regimes-tour-1.png)

[`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md)
goes the other way: the decoded states of a hidden Markov model (any
package’s, or a labelling of your own) become a result, with the states
as regimes, so the model can be scored and compared like any detector:

``` r

states <- rep(c(1, 2, 1, 2, 1), times = c(80, 60, 80, 60, 80))
hmm_fit <- cpt_from_states(states, y_reg)
hmm_fit$segments
#> # A tibble: 5 × 6
#>   seg_id start   end     n param_estimate regime
#>    <int> <int> <int> <int>          <dbl> <chr> 
#> 1      1     1    80    80        0.197   1     
#> 2      2    81   140    60        3.17    2     
#> 3      3   141   220    80        0.00521 1     
#> 4      4   221   280    60        3.02    2     
#> 5      5   281   360    80       -0.101   1
cpt_metrics(hmm_fit, c(80, 140, 220, 280))$f1
#> [1] 1
```

``` r

mod <- depmixS4::depmix(y ~ 1, data = data.frame(y = y_reg), nstates = 2)
invisible(capture.output(hmm <- depmixS4::fit(mod, verbose = FALSE)))
cpt_from_states(hmm)$changepoints$cp
#> [1]  79 140 220 281
```

### Two more engines

`gfpop` searches under a graph of allowed changes, and with a finite
`robust_k` its loss stops an outlier from buying a segment:

``` r

x_out <- x3
x_out[c(50, 250)] <- c(12, -10)
cpt_detect(x_out, method = "gfpop")$changepoints$cp
#> [1]  49  50 100 200 249 250
cpt_detect(x_out, method = "gfpop", robust_k = 3)$changepoints$cp
#> [1] 100 200
gfpop_wrapper(x3, graph = "isotonic")$changepoints$cp
#> [1] 100
```

`ga` searches for mean changes with a model of autocorrelated errors,
which is what an exact dynamic programme cannot optimise; under AR(1)
noise it rarely reports a change that is not there:

``` r

set.seed(11)
ar_noise <- as.numeric(arima.sim(list(ar = 0.5), n = 200))
ga_wrapper(ar_noise + rep(c(0, 1.5), each = 100), seed = 1)$changepoints
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1    98   -0.863
nrow(ga_wrapper(ar_noise, seed = 1)$changepoints)
#> [1] 0
```

## The 0.9.0 surface

### A penalty calibrated to this series

The usual penalties assume independent noise of known variance. On the
series below neither holds: neighbouring observations are correlated, so
the noise alone drifts far enough to look like changes.
[`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)
simulates series with this noise and no change, and returns the smallest
penalty at which the method stays silent on all but 5% of them:

``` r

set.seed(40)
wander <- as.numeric(arima.sim(list(ar = 0.6), n = 200)) +
  rep(c(0, 4), each = 100)
cpt_detect(wander, method = "pelt")$changepoints$cp
#> [1] 100 114 135
cal <- cpt_calibrate(wander, method = "pelt", B = 99, seed = 1)
cal
#> ggcpt_calibration (method: pelt, change in mean, n = 200)
#>   Penalty:       57.79
#>   Target:        a changepoint in 5% of series like this one without a change
#>   Realised:      2% of 99 fresh ones (95% interval 0.2% to 7.1%)
#>   Default:       75% at the method's own penalty
#>   Drawn from:    AR(1) noise, lag-one correlation 0.5, taken as 0.57, sd 1.19 around 2 levels
cpt_detect(wander, method = "pelt", penalty = cal)$changepoints$cp
#> [1] 100
```

`wcm` (Cho and Fryzlewicz 2024) compares each set of changepoints with
an autoregression that has none, so it needs no calibration:

``` r

wcm_wrapper(wander)$changepoints
#> # A tibble: 1 × 2
#>      cp cp_value
#>   <int>    <dbl>
#> 1   100   -0.344
```

### How many changes are certain

[`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)
gives a lower confidence bound on the number of changes, valid for
observations of any distribution as long as they are independent (Hore
and Ramdas 2026). Beside a fit it says how many of the reported changes
the data insist on:

``` r

cpt_count_bound(cpt_detect(x3, method = "pelt"))
#> ggcpt_count_bound (n = 300)
#> At least 2 changes in level (95% confidence).
#> `pelt` reports 2: none beyond what is certain.
```

### Anything with a distance

A text or a network has no mean, but two of them can be compared.
`kernel` takes the distances (Arlot et al. 2019; Garreau and Arlot
2018), here between the letter counts of sixty short strings:

``` r

set.seed(2026)
word <- function(p) sample(letters[1:4], 30, replace = TRUE, prob = p)
words <- c(replicate(30, word(c(1, 1, 1, 1)), simplify = FALSE),
           replicate(30, word(c(6, 2, 1, 1)), simplify = FALSE))
counts <- t(sapply(words, function(w) table(factor(w, letters[1:4]))))
texts <- cpt_detect(dist(counts, "manhattan"), method = "kernel", seed = 1)
texts$changepoints
#> # A tibble: 1 × 3
#>      cp cp_value strength
#>   <int>    <dbl>    <dbl>
#> 1    31    -4.63     220.
autoplot(texts, type = "distance")
```

![Matrix of distances between sixty strings, with two pale blocks on the
diagonal and the changepoint ruled between
them](ggchangepoint_files/figure-html/kernel-tour-1.png)

### A monitor that starts without a baseline

A control chart compares the stream with a baseline, and a short one
gives early false alarms. With `self_start = TRUE` each observation is
compared with the ones before it (Hawkins 1987), and
[`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
on the monitor says when the change behind each alarm began (Saha and
Ramdas 2026):

``` r

set.seed(5105)
stream <- c(rnorm(150, 20, 4), rnorm(50, 26, 4))
live <- cpt_update(cpt_monitor("cusum", self_start = TRUE), stream)
alarms(live)
#> # A tibble: 1 × 4
#>    time statistic threshold    cp
#>   <int>     <dbl>     <dbl> <int>
#> 1   155      5.53      5.07   152
cpt_confint(live)
#> # A tibble: 1 × 8
#>   alarm    cp ci_lower ci_upper level source     set_size n_after
#>   <int> <int>    <int>    <int> <dbl> <chr>         <int>   <int>
#> 1   155   152      145      154  0.95 sequential       10      45
```

### Many series that change together

`sbs` adds up the evidence of the series that show a change and ignores
the rest (Cho and Fryzlewicz 2015):

``` r

set.seed(2026)
many <- matrix(rnorm(120 * 10), nrow = 120)
many[61:120, 1:3] <- many[61:120, 1:3] + 2
sbs_wrapper(many, B = 200, seed = 1)$changepoints
#> # A tibble: 1 × 4
#>      cp cp_value statistic depth
#>   <int>    <dbl>     <dbl> <int>
#> 1    60   -0.999      29.4     1
```

## The rest

What the sections above did not run, by the question it answers:

| Question | Functions |
|:---|:---|
| How big was each change? | [`cpt_effect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_effect.md), [`cpt_segment_models()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_segment_models.md) |
| Did anything change on a date I had in mind, or at all? | [`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md), [`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md), [`cpt_null_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_power.md) |
| Was the change the event I know about? | [`cpt_attribute_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute_event.md) |
| Do the assumptions hold, and does the answer survive without them? | [`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md), [`cpt_gof()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gof.md), [`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md) |
| What did the detector compute? | [`ggcpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md), [`ggcpt_solution_path()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_solution_path.md), [`ggcpt_scale_space()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scale_space.md) |
| Which families of distribution can a method take? | [`cpt_families()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_families.md) |
| Can this result be saved, sent and reproduced? | [`as_json()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_json.md), [`cpt_export()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_export.md), [`cpt_import()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_export.md), [`cpt_verify()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_verify.md) |
| How do I label changes in my own plot? | [`geom_cpt_label()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_label.md), [`stat_cpt_region()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/stat_cpt_region.md), [`scale_color_cpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/scale_colour_cpt.md) |

And the wrappers of engines from the 0.5.0 wave, each also reachable as
`cpt_detect(method = )`:

| Data or change | Wrappers |
|:---|:---|
| Means of many coordinates | [`esac_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/esac_wrapper.md), [`pilliat_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/pilliat_wrapper.md) |
| Covariances and networks | [`hdcov_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/hdcov_wrapper.md), [`network_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/network_wrapper.md), [`fabisearch_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fabisearch_wrapper.md) |
| Coefficients of a regression or a vector autoregression | [`mcp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/mcp_wrapper.md), [`hdreg_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/hdreg_wrapper.md), [`var_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/var_wrapper.md) |
| Trend and season together | [`bfast_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/bfast_wrapper.md) |
| Curves | [`fmean_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fmean_wrapper.md), [`fcov_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/fcov_wrapper.md), [`kwc_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kwc_wrapper.md) |
| One change, by the classical tests | [`trend_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/trend_wrapper.md) (Pettitt, Buishand, SNHT) |
| Quality-control charts read backwards | [`taylor_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/taylor_wrapper.md) |
| Spread and autocorrelation | [`wbsts_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/wbsts_wrapper.md) |
| Long series, or a loss other than squared error | [`binsegrcpp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/binsegrcpp_wrapper.md) |

## Closing note

For the framework’s design, the mathematics of the wrapped methods, and
worked analyses, see
[`vignette("introduction", package = "ggchangepoint")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/introduction.md);
for method comparison and accuracy evaluation in depth, see
[`vignette("comparison", package = "ggchangepoint")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/comparison.md);
and for the 0.5.0 additions in depth, see
[`vignette("inference")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/inference.md),
[`vignette("supervised")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/supervised.md),
[`vignette("extending")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/extending.md)
and
[`vignette("monitoring")`](https://pursuitofdatascience.github.io/ggchangepoint/articles/monitoring.md).

## References

Adams, Ryan Prescott, and David JC MacKay. 2007. “Bayesian Online
Changepoint Detection.” *arXiv Preprint arXiv:0710.3742*, ahead of
print. <https://doi.org/10.48550/arXiv.0710.3742>.

Anastasiou, Andreas, and Piotr Fryzlewicz. 2022. “Detecting Multiple
Generalized Change-Points by Isolating Single Ones.” *Metrika* 85 (2):
141–74. <https://doi.org/10.1007/s00184-021-00821-6>.

Arlot, Sylvain, Alain Celisse, and Zaid Harchaoui. 2019. “A Kernel
Multiple Change-Point Algorithm via Model Selection.” *Journal of
Machine Learning Research* 20 (162): 1–56.

Bai, Jushan, and Pierre Perron. 1998. “Estimating and Testing Linear
Models with Multiple Structural Changes.” *Econometrica* 66 (1): 47–78.
<https://doi.org/10.2307/2998540>.

Bai, Jushan, and Pierre Perron. 2003. “Computation and Analysis of
Multiple Structural Change Models.” *Journal of Applied Econometrics* 18
(1): 1–22. <https://doi.org/10.1002/jae.659>.

Baranowski, Rafał, Yining Chen, and Piotr Fryzlewicz. 2019.
“Narrowest-over-Threshold Detection of Multiple Change Points and
Change-Point-Like Features.” *Journal of the Royal Statistical Society
Series B* 81 (3): 649–72. <https://doi.org/10.1111/rssb.12322>.

Barry, Daniel, and John A Hartigan. 1993. “A Bayesian Analysis for
Change Point Problems.” *Journal of the American Statistical
Association* 88 (421): 309–19.
<https://doi.org/10.1080/01621459.1993.10594323>.

Beaulieu, Claudie, and Rebecca Killick. 2018. “Distinguishing Trends and
Shifts from Memory in Climate Data.” *Journal of Climate* 31 (23):
9519–43. <https://doi.org/10.1175/jcli-d-17-0863.1>.

Cabrieto, Jedelyn, Janne Adolf, Francis Tuerlinckx, Peter Kuppens, and
Eva Ceulemans. 2018. “Detecting Long-Lived Autodependency Changes in a
Multivariate System via Change Point Detection and Regime Switching
Models.” *Scientific Reports* 8: 15637.
<https://doi.org/10.1038/s41598-018-33819-8>.

Chen, Yudong, Tengyao Wang, and Richard J Samworth. 2022.
“High-Dimensional, Multiscale Online Changepoint Detection.” *Journal of
the Royal Statistical Society: Series B* 84 (1): 234–66.
<https://doi.org/10.1111/rssb.12447>.

Cho, Haeran, and Piotr Fryzlewicz. 2015. “Multiple-Change-Point
Detection for High Dimensional Time Series via Sparsified Binary
Segmentation.” *Journal of the Royal Statistical Society: Series B* 77
(2): 475–507. <https://doi.org/10.1111/rssb.12079>.

Cho, Haeran, and Piotr Fryzlewicz. 2024. “Multiple Change Point
Detection Under Serial Dependence: Wild Contrast Maximisation and Gappy
Schwarz Algorithm.” *Journal of Time Series Analysis* 45 (3): 479–94.
<https://doi.org/10.1111/jtsa.12722>.

Donoho, David L, and John M Johnstone. 1994. “Ideal Spatial Adaptation
by Wavelet Shrinkage.” *Biometrika* 81 (3): 425–55.
<https://doi.org/10.1093/biomet/81.3.425>.

Eichinger, Birte, and Claudia Kirch. 2018. “A MOSUM Procedure for the
Estimation of Multiple Random Change Points.” *Bernoulli* 24 (1):
526–64. <https://doi.org/10.3150/16-BEJ887>.

Erdman, Chandra, and John W Emerson. 2007. “Bcp: An r Package for
Performing a Bayesian Analysis of Change Point Problems.” *Journal of
Statistical Software* 23 (3): 1–13.
<https://doi.org/10.18637/jss.v023.i03>.

Fearnhead, Paul, and Daniel Grose. 2024. “Cpop: Detecting Changes in
Piecewise-Linear Signals.” *Journal of Statistical Software* 109 (7):
1–30. <https://doi.org/10.18637/jss.v109.i07>.

Fearnhead, Paul, Robert Maidstone, and Adam Letchford. 2019. “Detecting
Changes in Slope with an L0 Penalty.” *Journal of Computational and
Graphical Statistics* 28 (2): 265–75.
<https://doi.org/10.1080/10618600.2018.1512868>.

Frick, Klaus, Axel Munk, and Hannes Sieling. 2014. “Multiscale Change
Point Inference.” *Journal of the Royal Statistical Society: Series B*
76 (3): 495–580. <https://doi.org/10.1111/rssb.12047>.

Fryzlewicz, Piotr. 2014. “Wild Binary Segmentation for Multiple
Change-Point Detection.” *The Annals of Statistics* 42 (6): 2243–81.
<https://doi.org/10.1214/14-AOS1245>.

Fryzlewicz, Piotr. 2018. “Tail-Greedy Bottom-up Data Decompositions and
Fast Multiple Change-Point Detection.” *The Annals of Statistics* 46
(6B): 3390–421. <https://doi.org/10.1214/17-aos1662>.

Fryzlewicz, Piotr. 2020. “Detecting Possibly Frequent Change-Points:
Wild Binary Segmentation 2 and Steepest-Drop Model Selection.” *Journal
of the Korean Statistical Society* 49 (4): 1027–70.
<https://doi.org/10.1007/s42952-020-00060-x>.

Garreau, Damien, and Sylvain Arlot. 2018. “Consistent Change-Point
Detection with Kernels.” *Electronic Journal of Statistics* 12 (2):
4440–86. <https://doi.org/10.1214/18-EJS1513>.

Grundy, Thomas, Rebecca Killick, and Gueorgui Mihaylov. 2020.
“High-Dimensional Changepoint Detection via a Geometrically Inspired
Mapping.” *Statistics and Computing* 30 (4): 1155–66.
<https://doi.org/10.1007/s11222-020-09940-y>.

Hawkins, Douglas M. 1987. “Self-Starting Cusum Charts for Location and
Scale.” *The Statistician* 36 (4): 299–316.
<https://doi.org/10.2307/2348827>.

Haynes, Kaylea, Paul Fearnhead, and Idris A Eckley. 2017. “A
Computationally Efficient Nonparametric Approach for Changepoint
Detection.” *Statistics and Computing* 27 (5): 1293–305.
<https://doi.org/10.1007/s11222-016-9687-5>.

Hore, Rohan, and Aaditya Ramdas. 2026. “Distribution-Free Inference on
the Number of Changepoints.” *arXiv Preprint arXiv:2609.08234*, ahead of
print. <https://doi.org/10.48550/arXiv.2609.08234>.

James, Nicholas A, and David S Matteson. 2014. “Ecp: An R Package for
Nonparametric Multiple Change Point Analysis of Multivariate Data.”
*Journal of Statistical Software* 62 (7): 1–25.
<https://doi.org/10.18637/jss.v062.i07>.

Killick, Rebecca, and Idris Eckley. 2014. “Changepoint: An R Package for
Changepoint Analysis.” *Journal of Statistical Software* 58 (3): 1–19.
<https://doi.org/10.18637/jss.v058.i03>.

Killick, Rebecca, Paul Fearnhead, and Idris A Eckley. 2012. “Optimal
Detection of Changepoints with a Linear Computational Cost.” *Journal of
the American Statistical Association* 107 (500): 1590–98.
<https://doi.org/10.1080/01621459.2012.737745>.

Li, Xingchi, and Xianyang Zhang. 2026. “Fastcpd: Fast Change Point
Detection in R.” *Journal of Statistical Software* 116 (6).
<https://doi.org/10.18637/jss.v116.i06>.

Maidstone, Robert, Toby Hocking, Guillem Rigaill, and Paul Fearnhead.
2017. “On Optimal Multiple Changepoint Algorithms for Large Data.”
*Statistics and Computing* 27 (2): 519–33.
<https://doi.org/10.1007/s11222-016-9636-3>.

Matteson, David S, and Nicholas A James. 2014. “A Nonparametric Approach
for Multiple Change Point Analysis of Multivariate Data.” *Journal of
the American Statistical Association* 109 (505): 334–45.
<https://doi.org/10.1080/01621459.2013.849605>.

McGonigle, Euan T, and Haeran Cho. 2025. “Nonparametric Data
Segmentation in Multivariate Time Series via Joint Characteristic
Functions.” *Biometrika* 112 (2): asaf024.
<https://doi.org/10.1093/biomet/asaf024>.

Muggeo, Vito MR. 2003. “Estimating Regression Models with Unknown
Break-Points.” *Statistics in Medicine* 22 (19): 3055–71.
<https://doi.org/10.1002/sim.1545>.

Muggeo, Vito MR. 2008. “Segmented: An r Package to Fit Regression Models
with Broken-Line Relationships.” *R News* 8 (1): 20–25.

Pein, Florian, Hannes Sieling, and Axel Munk. 2017. “Heterogeneous
Change Point Inference.” *Journal of the Royal Statistical Society:
Series B* 79 (4): 1207–27. <https://doi.org/10.1111/rssb.12202>.

Robinson, David. 2014. “Broom: An R Package for Converting Statistical
Analysis Objects into Tidy Data Frames.” *arXiv Preprint
arXiv:1412.3565*, ahead of print.
<https://doi.org/10.48550/arXiv.1412.3565>.

Romano, Gaetano, Guillem Rigaill, Vincent Runge, and Paul Fearnhead.
2022. “Detecting Abrupt Changes in the Presence of Local Fluctuations
and Autocorrelated Noise.” *Journal of the American Statistical
Association* 117 (540): 2147–62.
<https://doi.org/10.1080/01621459.2021.1909598>.

Ross, Gordon J. 2015. “Parametric and Nonparametric Sequential Change
Detection in r: The Cpm Package.” *Journal of Statistical Software* 66
(3): 1–20. <https://doi.org/10.18637/jss.v066.i03>.

Saha, Aytijhya, and Aaditya Ramdas. 2026. “Distribution-Free Changepoint
Localization After Sequential Change Detection.” *arXiv Preprint
arXiv:2606.01256*, ahead of print.
<https://doi.org/10.48550/arXiv.2606.01256>.

van den Burg, Gerrit J J, and Christopher K I Williams. 2020. “An
Evaluation of Change Point Detection Algorithms.” *arXiv Preprint
arXiv:2003.06222*, ahead of print.
<https://doi.org/10.48550/arXiv.2003.06222>.

Wang, Tengyao, and Richard J Samworth. 2018. “High Dimensional Change
Point Estimation via Sparse Projection.” *Journal of the Royal
Statistical Society: Series B* 80 (1): 57–83.
<https://doi.org/10.1111/rssb.12243>.

Wickham, Hadley. 2016. *Ggplot2: Elegant Graphics for Data Analysis*.
Springer. <https://doi.org/10.1007/978-3-319-24277-4>.

Zeileis, Achim, Friedrich Leisch, Kurt Hornik, and Christian Kleiber.
2002. “Strucchange: An r Package for Testing for Structural Change in
Linear Regression Models.” *Journal of Statistical Software* 7 (2):
1–38. <https://doi.org/10.18637/jss.v007.i02>.

Zhao, Kaiguang, Michael A Wulder, Tongxi Hu, et al. 2019. “Detecting
Change-Point, Trend, and Seasonality in Satellite Time Series Data to
Track Abrupt Changes and Nonlinear Dynamics: A Bayesian Ensemble
Algorithm.” *Remote Sensing of Environment* 232: 111181.
<https://doi.org/10.1016/j.rse.2019.04.034>.

Zhao, Zifeng, Feiyu Jiang, and Xiaofeng Shao. 2022. “Segmenting Time
Series via Self-Normalisation.” *Journal of the Royal Statistical
Society: Series B* 84 (5): 1699–725.
<https://doi.org/10.1111/rssb.12552>.
