# Autoplot a ggcpt object

Renders a changepoint detection result as a ggplot. The raw series is
drawn as a line (with optional points), changepoints are shown as
vertical lines, and (optionally) fitted segment levels, the engine's
fitted signal, and changepoint-location confidence intervals are
overlaid. Multivariate results (from `ecp`, `inspect`, `geomcp`, ...)
are drawn as faceted small-multiples with shared changepoint rules, or
as a heatmap when there are more than 24 coordinates.

## Usage

``` r
# S3 method for class 'ggcpt'
autoplot(
  object,
  show_segments = FALSE,
  show_ci = FALSE,
  show_fit = FALSE,
  show_regions = NULL,
  cptline_alpha = 1,
  cptline_color = "blue",
  cptline_type = "solid",
  cptline_linewidth = 0.5,
  show_points = NULL,
  show_line = TRUE,
  index = NULL,
  labels = NULL,
  type = c("series", "statistic", "path", "scale_space", "diagnostics", "counterfactual",
    "attribution", "distance", "heatmap"),
  ...
)
```

## Arguments

- object:

  A `ggcpt` object.

- show_segments:

  Logical. Whether to draw the fitted segment means. Defaults to
  `FALSE`.

- show_ci:

  Logical. Whether to draw confidence intervals for changepoint
  locations, when the engine provides them (columns
  `ci_lower`/`ci_upper` on the changepoints tibble, supplied by the
  engines
  [`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
  marks in its `ci` column: `smuce`, `hsmuce`, `strucchange`,
  `segmented`, `mcp`, `bfast` and `taylor`). `nsp` is marked there as
  well but is not drawn by this argument: it reports
  `region_start`/`region_end` rather than an interval around an
  estimate, which `show_regions` draws. Drawn as horizontal whiskers
  near the bottom of the panel. Defaults to `FALSE`.

- show_fit:

  Logical. Whether to draw the engine's fitted signal (the `fitted`
  column of `$data`, provided by the engines
  [`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
  marks in its `fitted` column: `smuce`, `hsmuce`, `cpop`, `bcp`,
  `bocpd` (a causal running mean), `beast`, `decafs`, `segmented`,
  `envcpt`, `mcp`, `bfast` and `gfpop`, plus every formula fit).
  Defaults to `FALSE`.

- show_regions:

  Logical. Whether to draw the `regions` slot: the significance regions
  of
  [`nsp_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/nsp_wrapper.md)
  (each band contains at least one changepoint at the stated global
  level; it is not a confidence interval around a point estimate) or the
  anomalies of
  [`capa_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/capa_wrapper.md)
  (collective anomalies shaded, point anomalies ringed; for a
  multivariate result, on the coordinates they affect). Defaults to
  `TRUE` when the result carries regions, and is ignored otherwise.

- cptline_alpha:

  Alpha for changepoint lines. Defaults to `1`.

- cptline_color:

  Color for changepoint lines. Defaults to `"blue"`.

- cptline_type:

  Linetype for changepoint lines. Defaults to `"solid"`.

- cptline_linewidth:

  Linewidth for changepoint lines. Defaults to `0.5`.

- show_points:

  Logical. Whether to draw data points. Defaults to `TRUE` for a single
  series of up to 500 observations, and to `FALSE` for a longer or a
  multivariate one.

- show_line:

  Logical. Whether to draw the line. Defaults to `TRUE`.

- index:

  Optional vector of x-axis values (e.g. dates) of the same length as
  the series. Defaults to the time index carried by the result (see the
  `index` argument of
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)),
  and to the observation position when there is none.

- labels:

  Optional
  [`cpt_labels()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_labels.md)
  tibble. When supplied, the labelled regions are shaded behind the
  series and coloured by the outcome
  [`cpt_label_error()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_label_error.md)
  gives them (correct, false positive, false negative), so scoring a
  segmentation against expert labels becomes a picture rather than a
  table. Not drawn for a multivariate result, which warns instead.

- type:

  Which view to draw. `"series"` (default) is the series with its
  changepoints; `"heatmap"` is a multivariate result with one row per
  coordinate, each in its own noise standard deviations from its median,
  and is what a result of more than 24 coordinates draws unless
  `type = "series"` is asked for; `"statistic"` and `"path"` delegate to
  [`ggcpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md)
  and
  [`ggcpt_solution_path()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_solution_path.md),
  which error with the list of supporting engines when this one does not
  expose the internals. `"scale_space"` delegates to
  [`ggcpt_scale_space()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scale_space.md),
  which needs nothing from the engine: it sweeps a multiscale detector
  over the same series, so it draws for any result. `"diagnostics"` is
  the residual check of the fit in four panels: the residuals with the
  segment boundaries (structure left behind), their autocorrelation per
  segment (the independence most engines assume), a normal Q-Q plot per
  segment (the Gaussian cost) and the spread of each segment (a constant
  variance);
  [`cpt_gof()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gof.md)
  gives the same checks as numbers. For a multivariate result it draws
  one coordinate, the first unless `coordinate` names another.
  `"counterfactual"` draws the series against the segment before each
  change carried forward
  ([`cpt_counterfactual()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_counterfactual.md)),
  `"attribution"` the coordinates certified to have changed at each
  changepoint of a multivariate result
  ([`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md)),
  and `"distance"` the matrix of distances between observations with the
  segments outlined: the distances a
  [`kernel_wrapper()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/kernel_wrapper.md)
  fit was given, and Euclidean ones for any other result. A segment that
  holds together is a pale square on the diagonal, and a pale rectangle
  off it joins two segments that are alike.

- ...:

  Unknown arguments are ignored with a warning, except when `type` is
  not `"series"`, in which case they are passed to the delegate.

## Value

A ggplot object.

## See also

[`ggcpt_plot_methods`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_plot_methods.md)
for the base [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
methods that delegate here, and
[`theme_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/theme_ggcpt.md)
and
[`geom_changepoint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_changepoint.md)
for restyling and re-assembling the layers by hand.

## Examples

``` r
set.seed(2026)
fit <- cpt_detect(c(rnorm(60), rnorm(60, 3), rnorm(60)), method = "pelt")
ggplot2::autoplot(fit)

ggplot2::autoplot(fit, type = "diagnostics")


# a dated series draws its dates
dated <- cpt_detect(Nile, method = "pelt", change_in = "meanvar")
ggplot2::autoplot(dated)
```
