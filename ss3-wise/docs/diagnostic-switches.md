# Shared diagnostic switches

`ss3-wise/workflows/R/diagnostic_config.R` defines one configuration used by the HTML report,
editable Word report, and linear assessment presentation renderers.

```r
source("ss3-wise/workflows/R/diagnostic_config.R")
standard <- ss3_diagnostic_config("standard")
extended <- ss3_diagnostic_config("extended")
custom <- ss3_diagnostic_config("custom", list(
  runs_tests = FALSE,
  osa_statistical_tests = FALSE,
  retrospective_analysis = FALSE,
  diagnostic_coverage = TRUE
))
```

The standard and extended presets currently select the same validated diagnostic content. Their
switches default to `TRUE` to preserve approved Phase 7 output. `diagnostic_coverage` defaults to
`FALSE`, so no new visible coverage section is added to the approved layout. An explicitly
supplied set of overrides produces the `custom` preset.

| Switch | Controlled module |
|---|---|
| `convergence` | Saved convergence summaries |
| `index_residuals` | Abundance-index residual panels |
| `composition_residuals` | Pearson and related composition residual panels |
| `runs_tests` | Saved runs tests and their report/presentation tables and plots |
| `osa_residuals` | OSA bubble and Q-Q residual plots |
| `osa_statistical_tests` | OSA Anderson–Darling results and plot test overlays |
| `retrospective_analysis` | Saved retrospective trajectories and Mohn's rho |
| `hindcast_mase` | Saved hindcast and MASE results |
| `process_error_residuals` | Validated process-deviation screen and figures |
| `recruitment_deviations` | Saved recruitment-deviation diagnostic displays |
| `parameter_correlations_uncertainty` | Saved covariance, correlation, and uncertainty content |
| `parameter_estimates` | Saved parameter-estimate displays |
| `likelihood_components` | Saved likelihood component displays |
| `francis_composition_weights` | Validated Francis composition-weight results |
| `other_advanced_diagnostics` | Remaining validated scored diagnostic rows |
| `diagnostic_coverage` | Optional configured-module availability table |
| `scorecard` | Established saved scorecard display |

The existing scorecard rows are filtered before the existing display helper calculates PASS and
FAIL percentages. Only selected rows with `screen_pass` or `screen_fail` contribute to the
percentages; unavailable, unscored, and calculation-error rows remain excluded. No diagnostic
function, method, threshold, or scoring definition is changed.

## Reference-point basis

`reference_point_trajectories` continues to control whether the reference-point table and plots
are included. The separate `reference_point_basis` setting selects the native `ss3diags2` basis:

```r
target <- ss3_diagnostic_config("standard", reference_point_basis = "assessment_target")
msy <- ss3_diagnostic_config("standard", reference_point_basis = "MSY")
dynamic_b0 <- ss3_diagnostic_config("standard", reference_point_basis = "dynamic_B0")
```

The default is `assessment_target`. Natural-language requests handled by
`ss3_diagnostic_config_from_request()` recognize assessment-target, MSY, and dynamic-B0 wording.
The rendering path passes `Fref = "Btgt"` or `Fref = "MSY"` to `ss3diags2::ss3stk()` for those
choices. Dynamic B0 uses `dynB0` set to the last three fitted assessment years; the installed
`ss3diags2` function averages its saved dynamic-B0 values over that period. `ss3diags2::ss3plot_trj()` and
`ss3diags2::ss3plot_kobe()` render the selected stock object. The package's labels, saved
assessment definitions, and any MSY proxy relationships remain explicit. If the requested basis
cannot be resolved, the renderer records it as unavailable and does not fall back to another
basis.

Each rendering writes `diagnostic-configuration.csv`, `reference-point-configuration.csv`, and
`diagnostic-module-coverage.csv` beside the output. The reference-point configuration records the
requested basis, native function arguments, resolved biomass and fishing references, package
version, and availability. Module status is one of `disabled`, `available`, `unavailable`,
`not_applicable`, or `calculation_error`; `component_statuses` retains saved component states when
a module is disabled. The render manifest records the preset, switch vector, selected reference
basis, and coverage/configuration paths. Historical validation matrices remain in the private development archive.

## Experimental regulated dynamic reference points

The analyst-configurable settings are `reference_points$regulated_dynamic_enabled`,
`regulated_biology_window_years`, `regulated_recruitment_window_years`,
`regulated_recruitment_estimator`, `regulated_dynamic_B0_years`, and
`regulated_biomass_target_fraction`. Defaults are 5 years, 15 years, `Lognormal bias-corrected
mean`, 3 terminal fitted years, and 0.30. These settings do not replace the selected native
reference-point basis or any forecast reference. The renderer displays regulated values only
from a validated saved artifact whose configuration matches the selected settings; rendering
does not calculate the experimental counterfactual. Reported F and apical F are kept separate.
Experimental reference-point uncertainty is not propagated, and historical assessment
uncertainty is conditional on the experimental reference values.
