
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggchangepoint <img src="man/figures/logo.png" align="right" height="139" alt="ggchangepoint hex sticker" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/PursuitOfDataScience/ggchangepoint/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/PursuitOfDataScience/ggchangepoint/actions/workflows/R-CMD-check.yaml) [![CRAN status](https://www.r-pkg.org/badges/version/ggchangepoint)](https://CRAN.R-project.org/package=ggchangepoint) <!-- badges: end -->

**Find where a time series changed with any of 56 methods, and get the same tidy, plottable answer from every one.**

## 🔍 One series, one call, one picture

``` r
library(ggchangepoint)
fit <- cpt_detect(Nile, method = "smuce", alpha = 0.05)
fit$changepoints
#> # A tibble: 1 × 5
#>      cp cp_index cp_value ci_lower ci_upper
#>   <int>    <dbl>    <dbl>    <int>    <int>
#> 1    28     1898     1100       25       34
autoplot(fit, show_ci = TRUE)
```

<img src="man/figures/README-nile-1.png" alt="Annual Nile flow 1871 to 1970 with a changepoint at 1898 and its confidence interval" width="100%" />

Five detectors built on different ideas agree on 1898:

``` r
ggcpt_compare_table(Nile, methods = c("smuce", "not", "wbs", "mosum", "strucchange"))$cp
#> [1] 28 28 28 28 28
```

## 🧰 Then ask the next question

| You want to know | Call |
|:---|:---|
| How big was the change? | `cpt_effect(fit)` |
| Where exactly, with no model assumed? | `cpt_confint(fit, method = "conformal")` |
| How many changes are certain? | `cpt_count_bound(fit)` |
| What would have happened without it? | `cpt_counterfactual(fit)` |
| Did anything change in a year I already had in mind? | `cpt_test_at(Nile, when = 1899)` |
| Which of my sensors changed? | `cpt_attribute(fit)` |
| Did my stores change together, and which ones? | `cpt_panel(sales)` |
| Is the series going back to an earlier state? | `cpt_regimes(fit)` |
| Did my texts, networks or images change? | `cpt_detect(distances, method = "kernel")` |
| Watching a live stream? | `cpt_monitor("cusum", self_start = TRUE)` |
| Which method suits my data? | `cpt_recommend(noise = "autocorrelated")` |
| What can each of the 56 methods do? | `cpt_methods()` |

## 🚀 Setup

1.  `install.packages("ggchangepoint")`
2.  `ggchangepoint::cpt_install_engines(c("core", "regression"))` adds the engines this page uses (`"all"` for every one; three ship with the package).
3.  `cpt_detect(your_series)`, then `autoplot()` the result.

## 💡 Good to know

| For | Do |
|:---|:---|
| Data far from unit scale | Use `change_in = "meanvar"`, or standardise first: `pelt`, `binseg` and `fpop` assume unit noise |
| Autocorrelated series | Check with `cpt_assumptions(fit)`; pass `penalty = cpt_calibrate(x)`, or use `method = "wcm"` |
| Outliers | `method = "gfpop", robust_k = 3` ignores single wild values |
| A stretch that returns to normal | `method = "capa"` reports it as one episode |
| Gaps in the series | `na_action = "omit"` keeps the original positions |

## 📚 Learn more

[Reference](https://pursuitofdatascience.github.io/ggchangepoint/reference/) · [Choosing a method](https://pursuitofdatascience.github.io/ggchangepoint/articles/choosing.html) · [Beyond the location](https://pursuitofdatascience.github.io/ggchangepoint/articles/beyond-detection.html) · [Panels and regimes](https://pursuitofdatascience.github.io/ggchangepoint/articles/panels-regimes.html) · [Best practice](https://pursuitofdatascience.github.io/ggchangepoint/articles/pitfalls.html) · [Introduction](https://pursuitofdatascience.github.io/ggchangepoint/articles/introduction.html)
