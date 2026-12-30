# Choosing a Method: a Decision Tree and a Cheatsheet

“Which of these 56 do I want?” is the first question every new user has.
This page answers it three ways: a tree to walk, a cheatsheet to scan,
and
[`cpt_recommend()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_recommend.md),
which answers from the same measurements in code. Every list below is
computed from
[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
when the page is built, so it cannot drift from the registry.

## Decide before you look

Pick the method from what you know about the problem, before you see
what each method says about your series. A method chosen because it
found a change carries no valid p-value, and that selection is the
easiest mistake to make with 56 methods behind one call.

## The tree

    What arrives?
    |
    +-- data still arriving, and you want an alarm ---> cpt_monitor()
    |       one stream         --> "edetector", "cusum", "ewma", "focus", "cpm"
    |       no baseline yet    --> self_start = TRUE
    |       a vector at a time --> "ocd"
    |
    +-- a formula: did a regression's relationship change?
    |       ---> cpt_detect(y ~ x, data, method = "strucchange" | "segmented" | "fastcpd")
    |
    +-- texts, networks, images, curves: anything with a distance
    |       ---> cpt_detect(dist(...), method = "kernel")
    |
    +-- several measurements of one system, changing at the same moments
    |       ---> the multivariate methods; cpt_attribute() says which changed
    |
    +-- many related series
    |       which changes do they share, and who carries them? ---> cpt_panel()
    |       which of them changed at all?                      ---> cpt_screen()
    |       each on its own                                    ---> cpt_batch()
    |
    +-- one finished series. What changes?
        |
        +-- its level (the mean)
        |     is the noise independent?   yes --> see "A change in mean" below
        |                                 no  --> cpt_assumptions() says so; see
        |                                         "Autocorrelated noise"
        +-- its level, for a while, and then it returns --> method = "capa"
        +-- its state, among a few that recur           --> cpt_regimes()
        +-- its spread, or level and spread together    --> change_in = "var" / "meanvar"
        +-- its slope, the level staying continuous     --> change_in = "slope"
        +-- its whole distribution                      --> change_in = "distribution"
        +-- counts, 0/1 outcomes, waiting times         --> family = "poisson" |
                                                            "binomial" | "exponential"

## A change in mean

42 methods detect a change in mean. Which of them depends on three
things.

**How long is the series?** The univariate ones measured to fit a
1,000,000-point series within five minutes (`cpt_runtimes`):

``` r

long <- subset(wired, max_n >= 1e6 & univariate &
                 method %in% supports("mean"))
long[order(long$method), c("method", "engine", "cost", "scale_invariant")]
#> # A tibble: 13 × 4
#>    method     engine      cost  scale_invariant
#>    <chr>      <chr>       <chr> <lgl>          
#>  1 amoc       changepoint fast  FALSE          
#>  2 binsegrcpp binsegRcpp  fast  TRUE           
#>  3 capa       anomaly     fast  TRUE           
#>  4 decafs     DeCAFS      fast  TRUE           
#>  5 fastcpd    fastcpd     fast  TRUE           
#>  6 fpop       fpop        fast  FALSE          
#>  7 gfpop      gfpop       fast  TRUE           
#>  8 idetect    IDetect     fast  TRUE           
#>  9 mosum      mosum       fast  TRUE           
#> 10 not        not         fast  TRUE           
#> 11 pelt       changepoint fast  FALSE          
#> 12 tguh       breakfast   fast  TRUE           
#> 13 wbs        wbs         fast  TRUE
```

**Do you need to say where it could be?** Methods returning a location
interval or a significance region: `smuce`, `hsmuce`, `strucchange`,
`segmented`, `nsp`, `mcp`, `bfast`, `taylor`. Methods returning a
posterior over locations: `bcp`, `bocpd`, `beast`, `mcp`.

**Is the noise on unit scale?** These were measured to give a different
answer on the same series in different units, so standardise first or
choose another: `pelt`, `binseg`, `segneigh`, `amoc`, `fpop`, `geomcp`,
`var`.

## How large a penalty?

`pelt`, `binseg`, `segneigh`, `fpop`, `gfpop`, `np`, `cpop`, `decafs`,
`fastcpd` weigh every changepoint against a penalty. The usual ones
assume independent noise of unit variance.
[`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)
finds the one that fits your series: it simulates series with the same
noise and no change, and returns the smallest penalty at which the
method stays silent on 95% of them.

``` r

set.seed(5)
y <- as.numeric(arima.sim(list(ar = 0.5), 300)) + rep(c(0, 2.5), each = 150)
cpt_detect(y, method = "pelt")$changepoints$cp
#> [1]  10  26 151
cal <- cpt_calibrate(y, method = "pelt", seed = 1)
cal
#> ggcpt_calibration (method: pelt, change in mean, n = 300)
#>   Penalty:       41.88
#>   Target:        a changepoint in 5% of series like this one without a change
#>   Realised:      3.5% of 199 fresh ones (95% interval 1.4% to 7.1%)
#>   Default:       73% at the method's own penalty
#>   Drawn from:    AR(1) noise, lag-one correlation 0.53, taken as 0.58, sd 1.14 around 2 levels
cpt_detect(y, method = "pelt", penalty = cal)$changepoints$cp
#> [1] 151
```

``` r

ggplot2::autoplot(cal)
```

![Share of simulated series without a change in which one is reported,
falling as the penalty rises, with the chosen penalty
marked](choosing_files/figure-html/calibrate-plot-1.png)

On series without a change, the penalty calibrated on the same series
kept false alarms at 5% or below for independent, heavy-tailed and
autocorrelated noise (`cpt_calibration`). A calibrated penalty cannot
give back the power that dependence costs. When the printed result says
the dependence is strong, a method that models it is the better choice:

## Autocorrelated noise

Measured on AR(1) noise with a lag-one correlation of 0.7, two real
changes and 300 observations, the calls with the fewest false positives
that still find the changes (`cpt_noise_benchmark`):

``` r

ar <- subset(cpt_noise_benchmark, regime == "ar1" & fp <= 1)
head(ar[order(-ar$hits, ar$fp), c("call", "hits", "fp")], 6)
#> # A tibble: 6 × 3
#>   call                                                       hits    fp
#>   <chr>                                                     <dbl> <dbl>
#> 1 "cpt_detect(x, method = \"kcp\")"                          1.75  0.2 
#> 2 "cpt_detect(x, method = \"wcm\")"                          1.7   0.55
#> 3 "cpt_detect(x, method = \"sn\")"                           1.57  0.98
#> 4 "cpt_detect(x, method = \"nsp\", variant = \"selfnorm\")"  1.4   0.6 
#> 5 "cpt_detect(x, method = \"ga\")"                           1.23  0.22
#> 6 "cpt_detect(x, method = \"buishand\")"                     0.85  0.15
```

A general-purpose detector on the same data, for comparison:

``` r

subset(cpt_noise_benchmark, regime == "ar1" & method == "pelt" &
         setting == "default")[, c("call", "hits", "fp")]
#> # A tibble: 1 × 3
#>   call                                hits    fp
#>   <chr>                              <dbl> <dbl>
#> 1 "cpt_detect(x, method = \"pelt\")"  1.77  1.23
```

## Counts, binary outcomes and waiting times

Methods that fit a Poisson cost: `pelt`, `binseg`, `segneigh`, `amoc`,
`smuce`, `bocpd`, `segmented`, `fastcpd`, `binsegrcpp`, `gfpop`. A
binomial cost: `smuce`, `cpm`, `segmented`, `fastcpd`. An exponential
cost: `pelt`, `binseg`, `segneigh`, `amoc`, `cpm`, `fastcpd`, `gfpop`.
[`cpt_families()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_families.md)
has the engine call each combination becomes.

## One change, or several?

Some designs return at most one changepoint, which is right for a
before-and-after question and wrong for everything else: `amoc`,
`segmented`, `mcp`, `pettitt`, `buishand`, `snht`. Two of them
(`segmented` and `mcp`) return exactly as many as they are asked for,
one by default, whether or not the data change: test the answer with
[`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md)
before reporting it.

## The cheatsheet

| I need | Start with |
|:---|:---|
| A default for one series, one kind of change | `cpt_detect(x)` (`pelt`, on standardised data) |
| Intervals for the locations | `cpt_detect(x, method = "smuce")`, `"strucchange"`, `"nsp"` |
| A posterior probability of change at each time | `method = "bcp"`, `"beast"`, `"bocpd"` |
| A penalty that fits my noise | `cpt_detect(x, penalty = cpt_calibrate(x))` |
| Autocorrelated noise | `method = "wcm"`, `"kcp"`, `"ga"`, `"decafs"` |
| Robustness to outliers | `cpt_detect(x, method = "gfpop", robust_k = 3)`, or `method = "binsegrcpp", family = "l1"` |
| A change in slope | `cpt_detect(x, method = "cpop", change_in = "slope")` |
| Counts | `cpt_detect(x, method = "pelt", family = "poisson")` |
| 0/1 outcomes | `cpt_detect(x, method = "smuce", family = "binomial")` |
| A regression break | `cpt_detect(y ~ x, data = d, method = "strucchange")` |
| Several measurements at once | `cpt_detect(X, method = "inspect")`, `"geomcp"`, `"ecp"`, `"sbs"` |
| Many related series | `cpt_panel(X)` |
| Which of many series changed | `cpt_screen(X)` |
| A stretch that returns to normal | `cpt_detect(x, method = "capa")` |
| States that recur | `cpt_regimes(fit)` |
| Texts, networks, images | `cpt_detect(dist(features), method = "kernel")` |
| A long series (10^6) | `method = "pelt"`, `"fpop"`, `"binsegrcpp"`, `"mosum"` |
| An alarm as data arrive | `cpt_monitor("edetector", baseline = b)` |
| An alarm, with no history | `cpt_monitor("cusum", self_start = TRUE)` |
| A test at a date fixed in advance | `cpt_test_at(x, when = date)` |
| How many changes are beyond doubt | `cpt_count_bound(fit)` |
| To know whether to believe the answer | `cpt_assumptions(fit)`, `cpt_robustness(fit)` |

## The same answer in code

[`cpt_recommend()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_recommend.md)
reads the same tables and scores every method on what you tell it; it
returns the call to run, the measured numbers behind the score, and a
reason:

``` r

cpt_recommend(noise = "autocorrelated", n = 5000, n_expected = 2)
#> Recommended methods for: univariate series, change in mean, autocorrelated noise, n = 5000, 2 change(s) expected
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
```

Given a fit you already made, it fills in what the fit knows (length,
dimension, data type, and whether the residuals are autocorrelated):

``` r

set.seed(1)
fit <- suppressWarnings(cpt_detect(as.numeric(arima.sim(list(ar = 0.7), 400)),
                                   method = "pelt"))
head(cpt_recommend(fit = fit)[, c("method", "call", "why")], 3)
#> # A tibble: 3 × 3
#>   method call                              why                                  
#>   <chr>  <chr>                             <chr>                                
#> 1 kcp    "cpt_detect(x, method = \"kcp\")" "handles change_in = \"mean\"; measu…
#> 2 wcm    "cpt_detect(x, method = \"wcm\")" "handles change_in = \"mean\"; measu…
#> 3 ga     "cpt_detect(x, method = \"ga\")"  "handles change_in = \"mean\"; measu…
```
