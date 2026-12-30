# `ggchangepoint` package

Unified tidy changepoint detection with `ggplot2` visualisation.

## Details

`ggchangepoint` provides a consistent S3 result class (`ggcpt`) for
changepoint detection results, `broom`-style methods
([`tidy()`](https://generics.r-lib.org/reference/tidy.html),
[`glance()`](https://generics.r-lib.org/reference/glance.html),
[`augment()`](https://generics.r-lib.org/reference/augment.html)),
`ggplot2` integration via
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
and composable geoms
([`geom_changepoint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_changepoint.md),
[`geom_cpt_segment()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_segment.md),
[`geom_cpt_ci()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_ci.md),
[`geom_cpt_region()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_region.md),
[`geom_cpt_label()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_label.md),
[`geom_cpt_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/geom_cpt_event.md),
[`stat_changepoint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/stat_changepoint.md)),
and a unified dispatcher
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
that reaches 56 methods.

**Detection engines.**
[`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md)
dispatches to the methods in
[`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md),
across ten families:

- **Penalised/optimal:** PELT, BinSeg, SegNeigh, AMOC (changepoint);
  FPOP (fpop); fast binary segmentation (binsegRcpp); the CROPS penalty
  path
  ([`cpt_crops()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_crops.md));
  fastcpd (fastcpd, incl. AR/ARMA/GARCH); change-in-slope via CPOP
  (cpop); graph-constrained and robust optimal partitioning (gfpop).

- **Multiscale/search:** WBS (wbs), WBS2 and TGUH (breakfast), NOT
  (not), MOSUM incl. multiscale (mosum), Isolate-Detect (IDetect),
  SMUCE/HSMUCE with confidence intervals (stepR), WBS for nonstationary
  series (wbsts), genetic search under AR or ARMA errors
  (changepointGA), wild contrast maximisation under autocorrelation
  (`wcm`, breakfast).

- **Inference:** Narrowest Significance Pursuit (nsp), which returns
  intervals rather than points.

- **Nonparametric/kernel:** NP (changepoint.np), E-Divisive/E-Agglo
  (ecp), kernel running statistics (kcpRS), NP-MOJO (CptNonPar),
  sequential CPM (cpm), self-normalisation (SNSeg), depth ranks
  (KWCChangepoint), and kernel or energy segmentation of anything with a
  distance (`kernel`, implemented here).

- **Bayesian:** Barry-Hartigan posterior (bcp), online BOCPD (ocp),
  BEAST model averaging (Rbeast), formula-based regression with
  changepoints (mcp).

- **High-dimensional:** sparse projection (InspectChangepoint), online
  ocd (ocd), geometric mapping (changepoint.geo), sparsity-adaptive ESAC
  and Pilliat (HDCD), sparsified binary segmentation for the mean and
  the covariance (hdbinseg), and covariance, network, VAR and
  high-dimensional-regression changes (changepoints).

- **Functional and network:** functional mean and covariance (fChange),
  NMF-based network structure (fabisearch).

- **Regression, trend and season:** Bai-Perron breaks with CIs
  (strucchange), broken-line regression (segmented),
  changepoints-vs-autocorrelation model selection (EnvCpt), drift+AR
  robust detection (DeCAFS), BFAST season-and-trend breaks (bfast).

- **Classical single-change tests:** Pettitt, Buishand and SNHT (trend),
  Taylor's analyzer (ChangePointTaylor).

- **Epidemic changes and anomalies:** collective and point anomalies
  against a baseline, for one series or many (anomaly's CAPA).

**What surrounds the detectors.** Every detector returns a `ggcpt`
object with a stable `tibble(cp, cp_value)` contract, optionally
carrying a time index, engine confidence intervals, a fitted signal,
significance regions and diagnostics. Around that:

- **What to fit:**
  [`cpt_families()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_families.md)
  (Poisson, binomial, exponential and other costs), a formula for a
  regression break (`cpt_detect(y ~ x, data)`), and
  [`cpt_segment_models()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_segment_models.md)
  and [`predict()`](https://rdrr.io/r/stats/predict.html) for a model
  per regime.

- **How big, when, and whether at all:**
  [`cpt_effect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_effect.md),
  [`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md)
  (a date fixed in advance),
  [`cpt_attribute_event()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute_event.md),
  [`cpt_test_null()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_null.md),
  [`cpt_null_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_null_power.md).

- **Should I believe it:**
  [`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md),
  [`cpt_gof()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gof.md),
  [`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md),
  [`cpt_verify()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_verify.md).

- **Inference:**
  [`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
  (five provenances, one contract, including distribution-free conformal
  sets) and
  [`cpt_confint_coverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint_coverage.md),
  [`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md),
  [`cpt_regions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regions.md),
  [`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md)
  (which coordinates changed),
  [`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md)
  (which of many series changed).

- **Panels and regimes:**
  [`cpt_panel()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_panel.md)
  (changes shared across many series, found from all of them at once,
  and which series carry each),
  [`cpt_regimes()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_regimes.md)
  (which segments are the same state, returned to),
  [`cpt_from_states()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_from_states.md)
  (a hidden Markov model's states as a result).

- **What would have happened, and how:**
  [`cpt_counterfactual()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_counterfactual.md),
  [`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md).

- **Choosing K:**
  [`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md)
  (a penalty for the noise in this series),
  [`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md)
  (how many changes are certain),
  [`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md)
  (BIC, Zhang-Siegmund mBIC, AIC, CROPS elbow, cross-validation,
  stability),
  [`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md),
  [`cpt_crops()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_crops.md),
  [`cpt_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_penalty.md).

- **Diagnostics:**
  [`cpt_influence()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_influence.md),
  [`cpt_leverage()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_leverage.md),
  [`cpt_sensitivity()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_sensitivity.md),
  [`cpt_stability()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_stability.md),
  [`cpt_statistic()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_statistic.md),
  [`cpt_solution_path()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_solution_path.md),
  [`cpt_scale_space()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scale_space.md).

- **Supervised detection:**
  [`cpt_labels()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_labels.md),
  [`cpt_label_error()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_label_error.md),
  [`cpt_label_error_curve()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_label_error_curve.md),
  [`cpt_learn_penalty()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_learn_penalty.md).

- **Choosing a method:**
  [`cpt_recommend()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_recommend.md),
  [`cpt_consensus()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_consensus.md),
  [`ggcpt_compare()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_compare.md).

- **Evaluation:**
  [`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md),
  [`cpt_metrics_annotated()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics_annotated.md),
  [`cpt_benchmark()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_benchmark.md),
  [`cpt_datasets()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_datasets.md),
  [`cpt_load_tcpd()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_load_tcpd.md).

- **Streaming:**
  [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md)
  (e-detector, CUSUM and EWMA control charts, FOCuS for shifts of any
  size, cpm, ocd; with or without a baseline),
  [`cpt_update()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_update.md),
  [`alarms()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/alarms.md),
  [`cpt_replay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_replay.md),
  [`cpt_delay()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_delay.md),
  and
  [`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md)
  for when the change behind an alarm began.

- **Study design:**
  [`cpt_simulate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_simulate.md),
  [`cpt_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_power.md),
  [`cpt_min_detectable()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_min_detectable.md),
  [`cpt_scenarios()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_scenarios.md).

- **Communication:**
  [`cpt_annotate_events()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_annotate_events.md),
  [`cpt_report()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_report.md),
  [`cpt_gt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_gt.md),
  [`ggcpt_interactive()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_interactive.md),
  [`cpt_cite()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_cite.md).

- **Extension:**
  [`as_ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_ggcpt.md)
  and
  [`cpt_register_method()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_register_method.md)
  bring detectors this package does not and cannot depend on into the
  same grammar.

- **Leaving R:**
  [`as_json()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/as_json.md),
  [`cpt_export()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_export.md),
  [`cpt_import()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_export.md).

- **Measurements:** `cpt_runtimes`, `cpt_invariances`,
  `cpt_noise_benchmark`, `cpt_data_types`, `cpt_null_sizes`,
  `cpt_calibration`.

Every condition the package raises is classed; see
[ggchangepoint-conditions](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggchangepoint-conditions.md).

## See also

The entry points, by group:

- **Detect:**
  [`cpt_detect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_detect.md),
  [`cpt_methods()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_methods.md),
  [`cpt_families()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_families.md),
  [`cpt_register_method()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_register_method.md).

- **After detection:**
  [`cpt_effect()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_effect.md),
  [`cpt_test_at()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test_at.md),
  [`cpt_assumptions()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_assumptions.md),
  [`cpt_robustness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_robustness.md).

- **Visualise:**
  [`autoplot.ggcpt()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/autoplot.ggcpt.md),
  [`ggcptplot()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcptplot.md),
  [`ggcpt_compare()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/ggcpt_compare.md).

- **Inference and selection:**
  [`cpt_confint()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_confint.md),
  [`cpt_test()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_test.md),
  [`cpt_attribute()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_attribute.md),
  [`cpt_screen()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_screen.md),
  [`cpt_select()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_select.md),
  [`cpt_calibrate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_calibrate.md),
  [`cpt_count_bound()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_count_bound.md),
  [`cpt_k_weights()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_k_weights.md).

- **What if:**
  [`cpt_counterfactual()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_counterfactual.md),
  [`cpt_abruptness()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_abruptness.md).

- **Choosing and combining methods:**
  [`cpt_consensus()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_consensus.md),
  [`cpt_recommend()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_recommend.md),
  [`cpt_benchmark()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_benchmark.md).

- **Evaluation:**
  [`cpt_metrics()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_metrics.md).

- **Streaming:**
  [`cpt_monitor()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_monitor.md).

- **Study design:**
  [`cpt_simulate()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_simulate.md),
  [`cpt_power()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_power.md).

- **Communication:**
  [`cpt_report()`](https://pursuitofdatascience.github.io/ggchangepoint/reference/cpt_report.md).

Useful links:

- <https://pursuitofdatascience.github.io/ggchangepoint/>

- Report bugs at
  <https://github.com/PursuitOfDataScience/ggchangepoint/issues>

## Author

**Maintainer**: Youzhi Yu <yuyouzhi666@icloud.com>
