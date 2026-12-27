# Advanced SS3 diagnostic guidance

## Saved assessment and retrospective inputs

- Read saved reports with `r4ss::SS_output()` and preserve its messages and warnings.
- Before any peel-based statistic, verify every expected report's SS3 version, full-model period,
  `Retro_year`, annual `TIME` coverage, and required parsed tables. Missing reports, incompatible
  outputs, read errors, and incomplete time series are distinct states.
- Use only saved peels for retrospective and hindcast diagnostics. Do not call `r4ss::retro()` or
  execute SS3 as an automatic repair.

## Package functions and definitions

- Use `ss3diags2::ss3_indices()`, `ss3_lencomp()`, `ss3_resid()`, `ss3_iresid()`,
  `ss3_runs()`, `ss3_retro()`, `ss3_mohn()`, `ss3_hindcast()`, and native `ss3plot_*()` functions
  when the installed API has been verified for the saved model layout.
- Use `r4ss::SSplotComps()` for marginal age-composition fits where appropriate. Preserve the
  original observed/expected definitions and show excluded or unsupported fleet/quantity groups.
- Keep Pearson residuals separate from one-step-ahead (OSA) residuals. Record the OSA seed,
  simulation count, alpha, minimum expected count and sample-size convention used.
- Report ordinary MASE and adjusted MASE as separate quantities. For the validated comparative
  workflow, adjusted MASE uses `MAE.base.adj = 0.1`; its `< 1` screen is not an acceptance rule.
- Preserve the definition and peel set behind each Mohn's rho. `rho` uses peel terminal estimates;
  `fcrho` uses the saved forecast from each peel. Record the included negative peels and report
  individual peels as well as a combined result. Use each peel's native `FLStockR` reference
  points through `ss3diags2::ss3_mohn()`; do not replace them with full-assessment values. If an
  associated equilibrium reference-point set is zero or invalid, mark only the affected relative
  diagnostics unavailable, explain the native values, and retain absolute SSB and F results.
- Keep aggregate `F=Z-M`, fleet-specific F, and configured Fbar distinct. Keep ratios to an
  assessment target (for example `B/Btgt`) separate from MSY ratios. Use the exact labels and
  basis in the saved assessment metadata.

## Result states and reporting boundary

- Use `unavailable` when required observations or outputs are absent.
- Use `calculation_error` when a diagnostic function errors on available inputs; retain the error
  text and do not call it a scientific failure.
- Use `screen_pass` or `screen_fail` only for an explicitly configured diagnostic screen, with
  its threshold and source shown. A scorecard is a technical screening output, not scientific
  assessment acceptance, model ranking, or an automatic decision.
- Keep missing information, failed screens, and errors visible in machine-readable outputs.
- Record sample sizes, units, exclusions, assumptions, package versions, source revisions, random
  seeds, iteration/simulation counts, and the exact saved assessment and peel identities.
- Multimodel workflows must accept arbitrary model counts and must not hard-code stock/model
  names, fleets, years, paths, or biological categories in generic code. Present cross-model
  comparability fields as technical attributes; do not infer scientific equivalence from matching
  labels or configuration values.
- Keep OSA Anderson–Darling results available independently of a scorecard. Report unavailable
  tests separately from errors and failed screens.

## Scope boundary

Saved forecast settings, biological reference points, and saved forecasts can be read when needed
for technical diagnostic reporting. Do not generate forecasts, choose catch options, apply harvest
control rules, or produce advice under the current roadmap; Phase 6 requires further explicit
authorization. Current reports validate framework behavior only and exclude scientific assessment
evaluation or stock-status conclusions.
