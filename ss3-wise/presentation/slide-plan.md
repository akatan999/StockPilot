# Generic single-assessment presentation modes

## Standard (default)

The standard mode is a complete final single-model assessment presentation for working-group
use. All sections are generated from the selected saved assessment and applicable validated
diagnostic outputs.

1. Assessment title, stock identity, geography and assessment metadata when recorded.
2. Stock Synthesis introduction and population, observation, statistical, and conceptual forecast
   sub-models.
3. Population configuration and biological assumptions. Use native ss3diags2 biological plots
   first; use r4ss for unsupported biology panels or where it better represents saved values.
   Include supported growth, variability, natural mortality, weight, maturity, fecundity,
   spawning output, recruitment, time-varying biology, population structure and selectivity.
4. Data availability and input overview.
5. Catch, abundance-index and age/length-composition observations and model fits.
6. Configuration and selectivity summaries.
7. Convergence, parameter-estimation and full established screening scorecard summaries.
8. Pearson and OSA residual figures, OSA Anderson–Darling tests, and runs-test results/plots.
9. Hindcast plots and ordinary/adjusted MASE summaries when saved outputs support them.
10. Retrospective trajectories and Mohn's rho when saved peel outputs are available.
11. Population trajectories and available uncertainty.
12. References, software provenance, saved-output limitations and reproducibility information.

Unavailable components receive an explicit status; missingness is not a failure screen. No stock-
specific assumptions, interpretation, status evaluation, ensemble, forecast, or advice is added.

## Extended

Extended is a strict superset of standard and reuses the same saved bundle, figures, native
package functions, diagnostic definitions and screening thresholds. It adds validated process-
error residuals, detailed recruitment deviations, advanced time-varying biology/process
diagnostics, parameter bounds/uncertainty/correlation/identifiability detail when present,
likelihood and estimation detail, Francis composition-weight screens, and additional
fleet/composition panels supported by the existing single-model workflow.

The extended-only modules are controlled by the Quarto `extended` profile. The generic default
renderer selects `standard`.
