# Reference-point configuration and native diagnostic tables

The shared defaults are defined in `workflows/R/diagnostic_config.R` by
`ss3_workflow_options()`. The presentation and report views use
`workflows/R/standard_reporting_tables.R`.

| Setting | Standard default |
|---|---|
| Biological averaging | 5 years |
| Recruitment productivity | 15 years |
| Terminal dynamic B0 averaging | 3 years |
| Minimum regime persistence | 5 years |
| STARS cut-off length | 10 years |
| STARS significance | 0.10 |
| Recruitment estimator | Lognormal bias-corrected mean |
| Regulated biomass target | 30% of B0 |
| Regime-based window changes | Analyst approval required |

These settings are configurable. The table distinguishes defaults, configured
values and recorded applied values. The reporting configuration accepts
`configuration_applied`, `configuration_calendar` and `explicit_settings`
under `reporting`. Saved regulated reference settings are used when available.
Unrecorded applied values are identified as such. A fixed biological schedule
does not require a biological averaging window.

The historical Phase 11B prototype used six years for its persistence gate.
The Phase 11C targeted screen used five supported consecutive years. The saved
Phase 11B ledger and experimental outputs retain their original settings. The
five-year shared default does not change those results.

The estimated-parameter and correlated-pair views call
`r4ss::SS_makeHTMLdiagnostictable()` on the saved parsed assessment. The native
function supplies fields, sorting and warning colours. Its default gradient
threshold is 0.001 and its correlation threshold is 0.95 in absolute value.
Correlation tables require saved covariance information. The ss3diags2
diagnostic scorecard remains separate.
