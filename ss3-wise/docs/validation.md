# Prototype validation

Run the synthetic checks from the project root after making the required packages available in
the current R session. Any assessment-specific integration check belongs outside this pack in
private project configuration.

The v0.1 synthetic checks cover report-header parsing, missing fields, input-only discovery, file
inventory ordering, and SHA-256 shape. Advanced synthetic checks cover expected and missing
retrospectives, wrong peel years, version mismatches, incomplete annual series, and distinct
unavailable/calculation-error states.

Assessment-specific integration checks must verify installed versions and dependencies, check
frozen source hashes before and after analysis, compare saved report fields, and compare
`ss3diags2`/FLCore trajectory output to `r4ss` annual time-series fields at the documented
tolerance. For advanced diagnostics, verify peel identity/version/year coverage, stochastic
reproducibility under recorded seeds, package-function outputs against the saved report fields,
and the distinction between ordinary and adjusted MASE and between `rho` and `fcrho`.

The validation runner should read the assessment and write only under a private project
directory. It must not invoke SS3 or modify the assessment. Missing diagnostics must be
reported as unavailable; calculation errors and failed screens must remain separately labelled.

For multimodel checks, use synthetic sets with different arbitrary model counts and saved peel
labels. Verify metadata and configuration exports, parameter alignment status, ordinary and
adjusted hindcast values, OSA Anderson-Darling output independent of scorecards, deterministic
seeded tests, native comparative plots, and before/after hashes for every selected source file.
Compare at least one model's results to an independently validated single-model table. These
checks validate framework behavior on the fixture; they do not scientifically validate any
assessment, evaluate model quality, or support stock-status conclusions.

## Cross-stock saved-output regression

Historical cross-stock validation records remain in the private development archive. Use the
synthetic tests in `tests/` for lightweight checks. Keep source identity, source revision,
source/staged hashes and private configuration with the assessment provenance.

Cross-stock regression must preserve explicit `unavailable` and `calculation_error` states. In
particular, r4ss outputs may retain composition fit tables while lacking raw age observations;
this can support some saved fit summaries but does not support raw-data residual calculations.
Accept both `ss3.log` and `ss.log` as saved logs. Use heterogeneous-column-safe row binding for
tables from different SS3 versions. A starter version header differing from the saved Report.sso
header is a provenance issue, not a standalone exclusion rule when saved-output parsing succeeds.

## Consolidated single-assessment workflow

Load `workflows/R/load_workflows.R` from the project root and call `ss3_load_workflows()`, then
`ss3_review_assessment(assessment_dir, output_dir, assessment_id)`. The directory may come from
a local database checkout or any accessible local assessment folder. Keep selected paths and
labels in private configuration. The output must be outside the source folder. The integration
runner checks report parsing, input discovery, diagnostic availability, reproducible HTML and
machine tables, source hashes before/after, and numerical parity with accepted Phase 4C fixtures.
When a saved report is absent or unreadable, input inventory and readable input metadata remain
available while saved-output diagnostics are labelled unavailable. No SS3 execution or new
retrospective generation is part of this workflow.
