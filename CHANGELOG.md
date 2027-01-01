# StockPilot changelog

## v1.0.1

- Bundles verified assessment-area polygons for CBH, Pandalus and ICCAT Yellowfin. Other stocks use the configured local Global SS3 Database. Missing geography produces a non-blocking reason in the console and execution log.
- Restores Topics and subtopic navigation, Escape handling, the approved SS3 architecture figure and animation layout, and both saved Pandalus sex-transition figures. Presentation checks cover actual embedded images and feature applicability.
- Reconciles native historical and no-fishing spawning output by area and growth pattern before calling the existing ss3diags2 fishing-impact calculation. Preserves native F definitions, the eight-scenario grid and the negligible-fishing convention. Reports signed discrepancies and native forecast constraints explicitly.
- Keeps forecast aliases, unit arguments and interval settings in the saved-result report renderer. Reports unavailable sex-transition onset metadata explicitly.
- Records projected Kobe classifications from paired draws with an explicit fixed-reference fallback. Strengthens fitted-parameter and parallel checkpoint verification and supports saved-only stochastic reporting recovery.
- Uses DPS GSA 17–20 as an internal regression case. The three public examples remain CBH, Pandalus and Yellowfin. The definitive CBH example includes five retrospective peels, eight scenarios, 1,000 draws per scenario, a 75,236-tonne 2025 bridge, and native MSY references.

## v1.0

- Provides a single portable master launcher, a commented configuration template, modular Full, Standard and Custom presentations, and HTML and editable Word technical reports.
- Preserves SS3 fitted-parameter replay, native apical fleet–season controls, separate reported annual F, and identical point and covariance inputs. The nominal zero scenario uses absolute apical F = 0.001 by default. Reference calculations continue to use exact zero.
- Includes saved CBH, corrected Pandalus and YFT examples. The specific limits of regulated reference points in complex Pandalus are documented. Current forecasts propagate joint uncertainty from the fitted SS3 covariance. They do not sample additional future recruitment process or catch implementation errors.
- No new assessment estimation or scientific simulation was required for release assembly. Independent dependency installation, numerical reproduction and owner visual acceptance are complete. See the [v1.0 release notes](RELEASE_NOTES.md) and [acceptance record](RELEASE_ACCEPTANCE.md).

## Planned for v1.1

1. Ensemble assessments, prioritising existing ss3diags2 functionality through minimal adapters.
2. Regulated Dynamic B0 and matched F30 for complex SS3 assessments.
3. Extended stochastic forecast uncertainty.
4. Risk-based catch advice.

# Changelog

## 1.0.0-rc

Phase 17C connects the fresh and saved launchers to the approved modular builder.
It checks input staging and reporting assets before model execution, validates
reused linear sources, and preserves process-screen tables alongside reference
figures. The three portable examples demonstrate saved results. CBH uses the
2025 Run1 fit and its own forecasts. Scientific algorithms remain frozen.

Phase 17B prepares an isolated source export, installation and user documentation, and retrieval guides for three assessment examples. Scientific code is carried forward from the accepted Phase 16C implementation.

