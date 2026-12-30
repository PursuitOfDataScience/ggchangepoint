# Match detected changepoints to known events

Joins a table of real-world events to a detection result and reports
every outcome: changepoints an event explains, changepoints no event
explains, events no changepoint found, and events that lie outside the
series. Matching reuses the same rule as
[`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md):
one event to one changepoint, as many pairs within `tolerance` as
possible, and of those the closest. When two events are equally close,
the one just after the changepoint is taken, because `cp` is the last
observation *before* the change.

## Usage

``` r
cpt_annotate_events(
  object,
  events,
  location = NULL,
  label = NULL,
  tolerance = 5
)

# S3 method for class 'ggcpt_events'
print(x, ...)

# S3 method for class 'ggcpt_events'
tidy(x, ...)

# S3 method for class 'ggcpt_events'
autoplot(object, repel = NULL, ...)
```

## Arguments

- object:

  A `ggcpt_events` object (for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)).

- events:

  A data frame of events with a location column and a label column. The
  location may be on the position scale or, when the result carries a
  time index, on the index scale (dates, say); which one is detected
  automatically from the column's type. A `Date` column is accepted for
  a `POSIXct` index and the other way round (a date is the start of that
  day in the index's time zone); dates for a result without a time index
  are an error. An event whose location cannot be read at all (a missing
  value, text that is not a number, or a date string against a `Date`
  index) is left out of every outcome, with a warning that names it.

- location:

  Name of the location column. Defaults to the first column whose type
  matches the result's index, else the first date or time column, else
  the first numeric one.

- label:

  Name of the label column. Defaults to the first character or factor
  column.

- tolerance:

  Matching window in positions. Defaults to `5`.

- x:

  A `ggcpt_events` object.

- ...:

  Ignored.

- repel:

  Use ggrepel for the event labels? Defaults to `TRUE` when it is
  installed.

## Value

A `ggcpt_events` object: a list with

- `matched`:

  one row per matched pair: `cp`, `event`, `event_value` (the event's
  own location, on the index scale when it was given as one),
  `event_position` (that location as a position in the series) and
  `distance`.

- `unexplained`:

  detected changepoints with no event (`cp`).

- `undetected`:

  events with no changepoint (`event`, `event_value`, `event_position`).

- `outside`:

  events before the first observation, or a full step or more after the
  last, in the same columns with `event_position` `NA`. They are neither
  detected nor missed: the series has nothing to say about them.

`matched` and `unexplained` carry `cp_index`, the changepoint on the
original scale, when (and only when) the result carries a time index, so
`"cp_index" %in% names(x)` is the test for it.

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) flattens
those slots into **one** table with a `status` column and one row per
pair, unexplained changepoint and unmatched event. The values are
`"matched"` (a pair: both `cp` and `event` filled, with `distance`),
`"unexplained_changepoint"` (a changepoint with no event: `cp` filled,
`event` and `distance` `NA`), `"undetected_event"` (an event with no
changepoint: `event` and `position` filled, `cp` and `distance` `NA`)
and `"event_outside_series"` (`position` `NA` as well). The event's own
location is in `event_value`, and `cp_index` is there whenever the
result has an index.

**Filter on `status`, not on `is.na(cp)`.** An
`"unexplained_changepoint"` row has a non-missing `cp`, so
`subset(tidy(x), !is.na(cp))` returns the matched pairs *and* the
unexplained changepoints, which is the natural mistake to make, and it
silently overstates how many changepoints an event explains. With
[`print()`](https://rdrr.io/r/base/print.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

## See also

[`geom_cpt_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_event.md),
[`cpt_report()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_report.md).

## Examples

``` r
set.seed(2026)
x <- c(rnorm(60), rnorm(60, 4))
dates <- as.Date("2020-01-01") + 0:119
fit <- cpt_detect(x, method = "pelt", index = dates)
events <- data.frame(when = as.Date(c("2020-03-01", "2020-04-15")),
                     what = c("policy change", "supply shock"))
cpt_annotate_events(fit, events)
#> ggcpt_events (tolerance 5 position(s))
#>   Changepoints explained by an event: 1
#>   Changepoints with no event:         0
#>   Events with no changepoint:         1
#> 
#> Matched:
#> # A tibble: 1 × 6
#>      cp cp_index   event         event_value event_position distance
#>   <int> <date>     <chr>         <date>               <int>    <int>
#> 1    60 2020-02-29 policy change 2020-03-01              61        1
#> 
#> Events the detector did not find:
#> # A tibble: 1 × 3
#>   event        event_value event_position
#>   <chr>        <date>               <int>
#> 1 supply shock 2020-04-15             106
```
