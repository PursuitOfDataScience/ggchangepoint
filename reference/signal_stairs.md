# Stairs test signal

A monotonically stepping signal (staircase): ten steps here, fifteen in
the published `stairs10`.

## Usage

``` r
signal_stairs(n = 2000, seed = NULL, version = c("package", "published"))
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
  or `"published"` for the one in Appendix B of Fryzlewicz (2014)
  (`stairs10`), whose length is fixed at 150 and whose noise has
  standard deviation 0.3. Use the published one to compare with numbers
  in the literature.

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
[`signal_mix()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_mix.md),
[`signal_teeth()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/signal_teeth.md)

## Examples

``` r
x <- signal_stairs(n = 500, seed = 2026)
attr(x, "true_changepoints")   # ten steps, so nine changes
#> [1]  50 100 150 200 250 300 350 400 450
cpt_detect(x$value, method = "pelt")$changepoints$cp
#> [1]  50 100 150 200 250 300 350 400 450
```
