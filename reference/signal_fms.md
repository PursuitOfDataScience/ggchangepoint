# FMS test signal

A piecewise-constant test signal with short and long segments. The
published one is named after Frick, Munk and Sieling, who introduced it
with SMUCE; this package's own has the same character at any length.

## Usage

``` r
signal_fms(n = 2000, seed = NULL, version = c("package", "published"))
```

## Arguments

- n:

  Length of the signal. Defaults to 2000.

- seed:

  Optional seed. The seed is scoped to this call: `.Random.seed` is
  saved and restored, so a seeded call inside a simulation loop does not
  pin the loop's own stream.

- version:

  `"package"` (the default) for this package's own signal of any length,
  or `"published"` for the one in Appendix B of Fryzlewicz (2014), whose
  length is fixed at 497 and whose noise has standard deviation 0.3. Use
  the published one to compare with numbers in the literature.

## Value

A tibble with columns `index` and `value`.

## References

Fryzlewicz, P. (2014). Wild binary segmentation for multiple
change-point detection. *Annals of Statistics*, 42(6), 2243-2281.
[doi:10.1214/14-AOS1245](https://doi.org/10.1214/14-AOS1245)

## See also

Other test signals:
[`cpt_simulate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_simulate.md),
[`signal_blocks()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_blocks.md),
[`signal_mix()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_mix.md),
[`signal_stairs()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_stairs.md),
[`signal_teeth()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_teeth.md)

## Examples

``` r
x <- signal_fms(seed = 2026)
cp <- cpt_detect(x$value, method = "pelt")$changepoints$cp
#> Warning: `pelt` is scale-sensitive for a change in mean (its cost assumes unit noise), and this series' noise standard deviation is about 0.48. On data ten times larger it over-segments badly; on data ten times smaller it finds nothing. Standardise the series first (e.g. `x / 0.48`), or use `change_in = "meanvar"`, which estimates the noise per segment.
# the smallest jumps (0.5, against noise sd 0.5) are the ones missed
cpt_metrics(cp, attr(x, "true_changepoints"), n = nrow(x))$covering
#> [1] 0.8674641
```
