## Submission

This is a minor-version update (0.8.0 -> 0.9.0) of an existing CRAN package.

0.9.0 is mostly corrections. The code of 0.8.0 was read line by line, every
number the package prints was measured again, and what did not hold was
fixed: tests that rejected far too often on heavy-tailed or autocorrelated
data, tools that re-ran a fit without the arguments it was made with, and
monitors whose false-alarm rate assumed more history than they had. NEWS.md
lists every change to a result first, with the old number and the reason.

New are a penalty calibrated to the noise of the user's own series
(`cpt_calibrate()`), a distribution-free lower bound on the number of
changes (`cpt_count_bound()`), monitors that need no baseline, confidence
sets for when the change behind an alarm began, and three methods: `kernel`
(implemented here), `wcm` ('breakfast', already suggested) and `sbs`
('hdbinseg').

One package joins `Suggests`: 'hdbinseg', which is on CRAN and requires
R >= 4.5. Every use is guarded, and the tests and examples that need it skip
without it, so the package still installs and checks on R 4.0.0 and later.

Two suggested engines are archived on CRAN ('fpop' and 'ocp'). As before,
`Additional_repositories` points at a CRAN-like repository on the package
website that serves the last CRAN release of both, and every use of either
is conditional on `requireNamespace()`.

No exported function or argument was removed or renamed. Every argument of
0.5.0 to 0.8.0 keeps its name and position, which a test checks against
fixtures of all four.

One engine route uses a function its package documents as deprecated:
'stepR' fits Poisson and binomial SMUCE only through `smuceR()`, which
'stepR' describes as deprecated but working. The wrapper checks for the
function and, if it is ever removed, refuses with a classed error that
names the other methods fitting the same family.

## Test environments

* local: R 4.4.1 on Rocky/RHEL 8 (x86_64), `R CMD check --as-cran`, with
  every suggested engine installed except 'mcp' and 'rjags' (JAGS is not
  available there); 'hdbinseg' was built from source with its R version
  requirement lowered
* local: R 4.4.1 again with `_R_CHECK_DEPENDS_ONLY_=true`, which hides every
  suggested package
* local: R 4.6.0 on Rocky/RHEL 8 (x86_64), `R CMD check --as-cran`, against
  a library holding the Imports, what the check itself needs, and of the
  suggested engines only 'hdbinseg'
* GitHub Actions: Linux (R devel, release and oldrel), macOS and Windows (R
  release), with the suggested engines

## R CMD check results

* R 4.6.0: Status OK (0 errors, 0 warnings, 0 notes).
* R 4.4.1: 0 errors, 1 warning, 3 notes:
  * WARNING: `qpdf` is not installed on this machine, so the PDF
    size-reduction check cannot run.
  * NOTE: 'fpop' and 'ocp' are suggested and not in a mainstream repository;
    both are found in the `Additional_repositories` (see above).
  * NOTE: 'mcp' and 'rjags' are suggested but not available here, because
    both need JAGS. Both are on CRAN; every use is guarded with
    `requireNamespace()`, and the local run uses
    `_R_CHECK_FORCE_SUGGESTS_=false`.
  * NOTE: the installed size is 7.3 Mb, 4.2 Mb of it the HTML vignettes,
    whose figures are rendered at `dpi = 72`. R 4.6.0 reports the same as
    information.
* R 4.4.1 without the Suggests: the same warning and the last two notes.

The HTML and the mathematics of the help pages were validated in these runs
(HTML Tidy 5.9.14, KaTeX).

The incoming-feasibility check may add a "days since last update" note:
0.8.0 was published on 14 December 2026.

The test suite runs in 32 seconds under CRAN conditions (40 on R 4.6.0). Tests
that take longer than a fraction of a second skip on CRAN and run on every CI
push. The whole suite with every engine but 'mcp' installed and
`NOT_CRAN=true` reports 10,678 passing expectations and no failures.

## Suggested methods and their references

Most detection methods come from the package named beside them, and this
package supplies the interface. Implemented here, in base R, are: the
monitors `cpt_monitor()` labels as its own (the e-detector, the CUSUM, the
EWMA and, new, FOCuS: Romano et al. 2023, Journal of Machine Learning
Research 24(81)), with self-starting standardisation (Hawkins 1987,
<doi:10.2307/2348827>); ARM attribution (Peng et al. 2026,
arXiv:2608.01691); conformal localisation (Hore and Ramdas 2026,
arXiv:2602.06267) and its rank score (Peng et al. 2026, arXiv:2608.08424);
the pooled panel search and the grouping into regimes; and, new, the kernel
segmentation (Arlot, Celisse and Harchaoui 2019, Journal of Machine Learning
Research 20(162)), the bound on the number of changes (Hore and Ramdas 2026,
arXiv:2609.08234), the self-normalised test (Shao and Zhang 2010,
<doi:10.1198/jasa.2010.tm10103>) and the start of the change behind an alarm
(Saha and Ramdas 2026, arXiv:2606.01256). Every reference is on the help page
of the function that uses it, via Rdpack and inst/REFERENCES.bib, and
`cpt_cite()` returns the citation for any result. All entries were compared
with Crossref and arXiv for this release; four that named papers that do not
exist, and two with a wrong DOI, are corrected.

## Reverse dependencies

There are no reverse dependencies.
