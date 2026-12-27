# Reproduce a StockPilot run

1. Retain the source export and its SHA-256 manifest. Record the R version, package versions and revisions, Quarto version, and any executable version used.
2. Record the assessment ID, numerical units, source revision and hashes of the starter, data, control and forecast files. Keep the saved fit, covariance information and diagnostics with their originating inputs.
3. Use a fresh output directory and retain the resolved configuration. Run the saved-output quick-start with the same model inputs and software. Supply matching saved retrospective, reference-point, process-error and forecast artifacts when comparing them.
4. For presentation tests, use equivalent authorized assets, presentation mode, diagnostic preset, custom selectors, figures and numerical tables. Compare ordered slide identities and the scientific values. Where source hashes change, compare the actual figures and table inputs.
5. Run the synthetic tests from the root. The private stock fixtures are required for historical checksum and numerical integration tests. The unavailable historical fixture remains not executed. The three release examples retain separately verified saved data and manifests.

```sh
Rscript --vanilla install/check.R all
Rscript --vanilla ss3-wise/tests/test_phase12b.R
Rscript --vanilla ss3-wise/tests/test_review.R
Rscript --vanilla ss3-wise/tests/test_standard_content_catalogue.R
Rscript --vanilla ss3-wise/tests/test_forecast_cache_provenance.R
```

Use the [generated configuration defaults](configuration-defaults.csv) and [source option index](configuration-sources.csv) alongside the methodology notes under `ss3-wise/docs/`. The source index points to individual option reads. Review the referenced code before changing a setting whose meaning depends on its module.
