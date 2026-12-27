# Assessment report integration

The report template consumes one `assessment-review-data.rds` produced by the validated
ss3-wise saved-assessment workflow. The template does not discover or read an assessment
directory, recalculate diagnostic tables, execute Stock Synthesis, or produce scientific
interpretation. Plots are rendered from the saved model object already retained in the
validated bundle, using the existing r4ss and ss3diags2 plotting functions.

`assessment-report.qmd` follows the wise-writing conventions for a reproducible Quarto
document, including explicit scope, captions, missing-output reporting, software provenance,
and an AI-use disclosure. It creates self-contained HTML and editable Word outputs. A group
or institutional Word reference document is intentionally not selected because none was
provided for this technical report.

The renderer is reusable for any validated single-assessment bundle:

```r
source("ss3-wise/writing/render_assessment_report.R")
ss3_render_assessment_report(
  data_file = "path/to/assessment-review-data.rds",
  output_dir = "path/to/report-output",
  assessment_label = "Stock name and assessment identifier",
  quarto_bin = Sys.getenv("QUARTO_PATH")
)
```

The renderer records MD5 checksums for its input bundle and generated files, output sizes,
format-specific elapsed times, and the R,
Quarto, and R interface versions in `phase7a-render-manifest.csv`. Machine-specific executable
and library paths belong in private project configuration, not this generic workflow.

## Complete single-model technical report

`complete-assessment-report.qmd` is the expanded technical report mode. It preserves the concise
report source and adds model-driven biological fields, native composition and selectivity plots,
OSA test coloring, runs tests, Francis weights, process-deviation screens, and time-varying
deviation plots from the saved model object. It follows the validated single-model workflow's
settings: 1,000 process draws, seed 1 for reproducibility, and STARS disabled. It does not import
MSE assumptions, run SS3, or infer missing biological assumptions. Missing components are stated
as unavailable/not applicable. The report exports its additional tables beside the generated
report when `output_dir` is provided.

Render the HTML and editable Word outputs from one validated bundle:

```r
source("ss3-wise/writing/render_complete_assessment_report.R")
ss3_render_complete_assessment_report(
  data_file = "path/to/assessment-review-data.rds",
  output_dir = "path/to/private/report-output",
  assessment_label = "Assessment label",
  quarto_bin = Sys.getenv("QUARTO_PATH")
)
```

The renderer requires the already installed `quarto` and `flextable` R packages. It does not
install dependencies and verifies the input bundle checksum before and after rendering.

An optional `scorecard_file` may be supplied by a private configuration. It must contain
`diagnostic`, `value`, `threshold`, and `status` columns. The file is checksummed in the
render manifest; no stock-specific paths or criteria belong in this generic renderer.
The HTML report includes the technical detail sections and machine-readable exports. Word
reports prioritize the main assessment summary; the accompanying HTML and CSV files retain
the full diagnostic archive. Scorecard statuses preserve the validated PASS/FAIL/unavailable,
unscored, and calculation-error distinctions, using green, red, and neutral gray cells.
Biological option descriptions are shared with the presentation through the generic
`workflows/R/biology_descriptions.R` map; unresolved option codes remain explicitly untranslated.
The complete report's default assessment narrative contains every applicable validated core
diagnostic; advanced outputs remain available in the expanded sections and machine-readable
archive. All report figures follow the permanent ss3diags2-first plotting hierarchy; r4ss is
used where ss3diags2 lacks an adequate plot or cannot correctly represent saved values. The
function-by-function support inventory is in `../docs/plotting-function-inventory.md`. The
workflow does not require converting assessments to FLR objects.
