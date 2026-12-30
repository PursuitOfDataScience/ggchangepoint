# Mix test signal

This package's own signal mixes constant stretches with linear ramps.
The published `mix` is different: piecewise constant, with levels that
shrink as the segments grow, from two short tall ones to two long faint
ones, so every change is about equally hard to see.

## Usage

``` r
signal_mix(n = 2000, seed = NULL, version = c("package", "published"))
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
  length is fixed at 560 and whose noise has standard deviation 4. Use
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
[`signal_fms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_fms.md),
[`signal_stairs()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_stairs.md),
[`signal_teeth()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_teeth.md)

## Examples

``` r
x <- signal_mix(seed = 2026)
attr(x, "true_changepoints")
#> [1]  300  700  900 1300 1600
# the linear ramps are not level shifts, so a mean-change detector puts
# changepoints inside them rather than at the segment joins
cpt_detect(x$value, method = "pelt")$changepoints$cp
#> Warning: `pelt` is scale-sensitive for a change in mean (its cost assumes unit noise), and this series' noise standard deviation is about 0.48. On data ten times larger it over-segments badly; on data ten times smaller it finds nothing. Standardise the series first (e.g. `x / 0.48`), or use `change_in = "meanvar"`, which estimates the noise per segment.
#> [1]  406  569 1012 1138 1257 1705 1893
```
