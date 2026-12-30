# Stability, Deprecation and the Contract

Code that calls this package, and results saved from it, should keep
working. This page says what that promise covers, how anything in it is
changed, and what happens when an engine the package wraps disappears.

## What is stable

| Part | The promise |
|:---|:---|
| Exported functions and their arguments | Not removed or renamed without the deprecation cycle below |
| The `ggcpt` result | Slots and columns are only ever added; `changepoints$cp` is always the last observation before the change (`cp_convention = "left"`) |
| Condition classes and their fields | Branch on `ggchangepoint_unsupported`, not on the wording. Messages may be reworded in any release; classes and the fields listed in `?ggchangepoint-conditions` may not |
| The JSON schema | [`as_json()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_json.md) writes schema 1.x. Fields are only added within 1.x; removing or renaming one makes it 2.0, and [`cpt_import()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_export.md) refuses a major version it does not know |
| A saved result | A `ggcpt` is a list of plain data: [`readRDS()`](https://rdrr.io/r/base/readRDS.html) reads it in any R session, with no packages installed. Only `$fit`, the engine’s own object, needs the engine |

A caller that uses the classes, not the words:

``` r

res <- tryCatch(cpt_detect(rnorm(50), method = "wbs", family = "poisson"),
                ggchangepoint_unsupported = function(e) e)
class(res)[1:3]
#> [1] "ggchangepoint_unsupported" "ggchangepoint_error"      
#> [3] "error"
res$supported
#> [1] "gaussian"
```

## What is not

- **Printed output, plot styling and message wording.** They are for
  people and get better.
- **`$fit`.** Its structure belongs to the engine and changes when the
  engine does.
- **Numbers that depend on an engine’s version.** Every result records
  the versions that made it (`fit$versions`),
  [`print()`](https://rdrr.io/r/base/print.html) notes when the
  installed engine has moved on, and
  [`cpt_verify()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_verify.md)
  re-runs a saved result and reports what changed.
- **The measurement tables** (`cpt_runtimes`, `cpt_null_sizes`, …).
  Their columns are stable; their values are re-measured each release,
  which is the point of them.
- **Anything reached with `:::`.**

## How something changes

1.  **A default that changes results** is announced in NEWS under
    “Changes to results”, with the old behaviour one argument away.
    0.9.0 has two of the kind: a monitor learns its new level from 50
    observations after an alarm instead of 20 (`relearn = 20` restores
    that), and the CUSUM tests of
    [`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md)
    and
    [`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md)
    scale by the long-run standard deviation (`variance = "segment"`
    assumes independence, as before). NEWS also lists every result that
    changed because the old one was wrong.
2.  **A deprecated function or argument** warns once per session
    (through `lifecycle`) for at least two minor releases, then errors
    for one, then goes. NEWS lists it under “Deprecated” with its
    replacement.
3.  **A breaking change** is made only in a minor release before 1.0,
    and only in a major one after it, listed under “Breaking changes”
    with the reason.

## When an engine leaves CRAN

Thirty-odd engines are in `Suggests`, and CRAN archives packages as a
matter of routine. When one goes:

- the method stays in
  [`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md)
  and its wrapper and tests stay in the package, so it keeps working
  wherever the engine is installed;
- the package website serves the engine’s last CRAN release as a
  CRAN-like repository,
  <https://pursuitofdatascience.github.io/ggchangepoint/repo/>, declared
  in DESCRIPTION’s `Additional_repositories`, so an archived engine
  stays installable even when it has no other home;
- [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  and
  [`cpt_install_engines()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_install_engines.md)
  say where the engine can be installed from (`fpop` and `ocp`, archived
  in September and October 2026, from the website) and
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
  names the installed methods that detect the same kind of change;
- a scheduled check (the all-engines workflow) compares every declared
  dependency with the live CRAN index each week, so an archival is found
  by the check, not by a user;
- the same run repeats a fixed set of fits and compares them with
  recorded answers, so an engine that answers differently after an
  update is found too.

An engine that is installed but will not load, usually because a package
it depends on changed underneath it, is reported as that, with the load
error, rather than as missing.

## Versioned results

``` r

fit <- cpt_detect(Nile, method = "strucchange")
str(fit$versions)
#> List of 5
#>  $ engine        : chr "strucchange"
#>  $ engine_version: chr "1.6-0"
#>  $ ggchangepoint : chr "0.9.0"
#>  $ r             : chr "4.6.2"
#>  $ created       : chr "2026-12-30T10:26:06+0000"
```

`glance(fit)` carries the engine version as a column, so a table of
results made across a year of package updates says which engine made
which row.
