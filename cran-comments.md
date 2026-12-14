## Submission

This is a minor-version update (0.7.0 -> 0.8.0) of an existing CRAN package.

0.8.0 adds two things a single segmentation cannot express. For a panel of
related series, `cpt_panel()` finds the changes the series share from all
of them at once (an exact penalised search on each series' normal scores)
and tests, series by series, which of them moved, with the false discovery
rate controlled across the series. For a series that changes and comes
back, `cpt_regimes()` groups the segments of a segmentation into recurring
regimes, and `cpt_from_states()` turns a hidden Markov model's decoded
states into the same result class. Two engines join the dispatcher:
'gfpop' (back on CRAN since September 2026) and 'changepointGA'. The
panel's statistical promises were measured before release, and two of
them ship in the `cpt_calibration` data set.

The NOTE that CRAN's r-devel-linux-x86_64-debian-clang check gives for
0.7.0, "Additional repositories with no packages:
https://R-Forge.R-project.org", is addressed: R-Forge is no longer listed.
It was there for 'fpop', which CRAN archived in September 2026 at its
maintainer's request; the one remaining repository in
`Additional_repositories` is a CRAN-like repository on the package website
that serves the last CRAN release of both suggested engines CRAN no longer
has ('fpop' and 'ocp'), so both stay installable, and every use of either
is conditional on `requireNamespace()`.

Three packages join `Suggests`, all on CRAN: 'gfpop', 'changepointGA' and
'depmixS4'. Every use is guarded, and the tests and examples that need
them skip without them.

**Changes to results** are listed first in NEWS.md: `cpt_detect(method =
"gfpop")` now runs (it was listed as planned), and the advice for
installing 'fpop' points at the package website instead of R-Forge. Every
argument of 0.5.0, 0.6.0 and 0.7.0 keeps its name and position, which a
test checks against fixtures of all three.

One engine route uses a function its package documents as deprecated:
'stepR' fits Poisson and binomial SMUCE only through `smuceR()`, which
'stepR' describes as deprecated but working. The wrapper checks for the
function and, if it is ever removed, refuses with a classed error that
names the other methods fitting the same family.

## Test environments

* local: R 4.4.1 on Rocky/RHEL 8 (x86_64), `R CMD check --as-cran`, with
  every suggested engine installed except 'mcp' and 'rjags' (JAGS is not
  available there)
* local: R 4.6.0 on Rocky/RHEL 8 (x86_64), `R CMD check --as-cran`, against
  a library holding the Imports and none of the Suggests
* GitHub Actions: Linux (R release and devel), macOS and Windows (R
  release), with the suggested engines

## R CMD check results

* R 4.6.0, no Suggests: Status OK (0 errors, 0 warnings, 0 notes).
* R 4.4.1: 0 errors, 1 warning, 1 note, both about the local machine:
  * WARNING: `qpdf` is not installed on this machine, so the PDF
    size-reduction check cannot run.
  * NOTE: 'mcp' and 'rjags' are suggested but not available here, because
    both need JAGS. Both are on CRAN; every use is guarded with
    `requireNamespace()`, and the local run uses
    `_R_CHECK_FORCE_SUGGESTS_=false`.

The installed size, which earlier releases reported as a note on this
machine, passed: the material new in this release is mostly on the package
website, as pkgdown articles excluded from the build, and the vignettes'
figures are rendered at `dpi = 72`.

The incoming-feasibility check may add a "days since last update" note:
0.7.0 was published on 5 November 2026.

The test suite runs in 41 seconds under CRAN conditions (25 on R 4.6.0);
tests that take longer than a fraction of a second, and every test that
runs 'stepR', skip on CRAN and run on every CI push. The whole suite with
every engine installed and `NOT_CRAN=true` reports 8,898 passing
expectations and no failures.

## Suggested methods and their references

The detection methods themselves are not implemented here, apart from the
monitors in `cpt_monitor()` that the package implements and labels as its
own (the e-detector, the CUSUM and the EWMA), the inference procedures
ARM attribution (Peng et al. 2026, arXiv:2608.01691) and conformal
changepoint localisation (Hore and Ramdas 2026, arXiv:2602.06267), and,
new in this release, the pooled panel search in `cpt_panel()` (optimal
partitioning with PELT pruning, Killick, Fearnhead and Eckley 2012,
<doi:10.1080/01621459.2012.737745>, on normal scores, with a penalty from
the chi-square tail bound of Laurent and Massart 2000,
<doi:10.1214/aos/1015957395>) and the grouping of segments into regimes in
`cpt_regimes()`, each computed in base R. Every other method comes from
the package named beside it, and this package supplies the interface.
Every reference is on the help page of the function that uses it, via
Rdpack and inst/REFERENCES.bib, and `cpt_cite()` returns the citation for
any result. A test asserts that every method `cpt_methods()` reports as
available has a `cpt_cite()` entry, and another asserts that every
`\insertRef` key in R/ resolves in inst/REFERENCES.bib and agrees with the
vignette bibliography.

## Reverse dependencies

There are no reverse dependencies.
