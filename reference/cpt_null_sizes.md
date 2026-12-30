# False alarms on pure noise, by length and kind of noise

Series without a changepoint, so every one reported is a false alarm.
Independent Gaussian, heavy-tailed, AR(1) and heteroscedastic noise (as
in
[`cpt_noise_benchmark`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_noise_benchmark.md);
the heteroscedastic series does change, in variance and not in mean) at
300, 1,000 and 5,000 observations, and independent noise at 10,000 and
100,000 too. Up to 50 replicates at the first two lengths, then 20, 10
and 6, with fewer for slow engines and none where the runtime table
shows an engine would not finish.

## Usage

``` r
cpt_null_sizes
```

## Format

A tibble with one row per engine, setting, kind of noise and length:

- method, setting:

  the engine and the setting of its noise-model argument (`"default"` or
  the argument as written).

- noise:

  `"iid"`, `"heavy"`, `"ar1"` or `"hetero"`.

- n:

  the series length.

- reps:

  replicates that ran.

- size:

  share of replicates reporting at least one changepoint.

- mean_fp:

  mean number of changepoints reported.

## Source

`data-raw/measure_engines.R` (part `null`).

## Details

A rate measured at one length does not carry over to another: under
correlated noise most engines raise false alarms in proportion to the
length.
[`cpt_recommend()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_recommend.md)
and
[`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md)
read the rate at the length of your series from this table.

## See also

Other measurement tables:
[`cpt_calibration`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibration.md),
[`cpt_data_types`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_data_types.md),
[`cpt_invariances`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_invariances.md),
[`cpt_noise_benchmark`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_noise_benchmark.md),
[`cpt_runtimes`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_runtimes.md)

## Examples

``` r
subset(cpt_null_sizes, method == "pelt" & noise == "ar1")
#> # A tibble: 6 × 7
#>   method setting                   noise     n  reps  size mean_fp
#>   <chr>  <chr>                     <chr> <int> <int> <dbl>   <dbl>
#> 1 pelt   "default"                 ar1     300    50  0.62    1.96
#> 2 pelt   "default"                 ar1    1000    50  0.88    3.66
#> 3 pelt   "default"                 ar1    5000    20  0.95    7.2 
#> 4 pelt   "change_in = \"meanvar\"" ar1     300    50  0.76    2.14
#> 5 pelt   "change_in = \"meanvar\"" ar1    1000    50  0.84    3.24
#> 6 pelt   "change_in = \"meanvar\"" ar1    5000    20  0.85    4.85
```
