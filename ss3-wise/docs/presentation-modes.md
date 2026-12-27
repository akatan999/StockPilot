# Presentation modes

## Quarto CLI discovery

The shared renderer resolves the Quarto CLI from an explicit `presentation$quarto_bin`
setting (or `STOCKPILOT_QUARTO_BIN`), `QUARTO_PATH`, system `PATH`, then the installed R
`quarto` package. The selected executable is checked with `--version` before rendering.
Configure an explicit executable only when the automatic sources do not expose Quarto;
do not place machine-specific installation paths in the shared code.

StockPilot has one scientific engine and one canonical hierarchical slide catalogue.
Presentation content selection does not alter model fitting, diagnostics, reference-point
calculations, forecast calculations, or the analytical bundle.

## Modes

- **Full** retains every applicable slide produced by the saved-data workflow. It is the
  reference mode and has no slide-count limit.
- **Standard** uses `ss3-wise/presentation/slide-catalogue.csv` and includes a concise
  overview, principal fits and trajectories, applicable spatial results, core diagnostics,
  reference-point context, and forecast summaries. It consolidates detailed repeated output
  by excluding lower-priority fleets, parameters, and technical panels. Exclusions remain
  listed in `presentation-mode-selection.csv`.
- **Custom** selects slides by topic, family, exact slide ID, fleet text, or area text. The
  exact selected and excluded content is recorded in the same selection manifest. Required
  dependencies from the catalogue are added automatically; a dependency that is unavailable
  is an error. The title is always included.

The existing diagnostic preset (`presentation_mode = "standard"` or `"extended"`) remains a
separate control. It selects diagnostic detail and must not be used as a synonym for
`content_mode`.

## Custom selection configuration

```r
presentation <- list(
  content_mode = "custom",
  # Reuse an existing Full linear source to avoid regenerating figures.
  linear_output_path = "path/to/Full_linear_assessment_presentation.html",
  hierarchical_output_path = "path/to/custom-presentation.html",
  custom_selection = list(
    topics = c("Results", "Reference points", "Diagnostics"),
    families = c("main-results", "reference-definitions", "diagnostic-core"),
    slide_ids = character(),
    fleets = character(),
    areas = character(),
    exclude_slide_ids = character(),
    exclude_families = character(),
    exclude_topics = character(),
    exclude_fleets = character(),
    exclude_areas = character()
  )
)
```

Selectors are additive. Exclusions take precedence. Exact slide IDs and family IDs are
case-sensitive; topic names are case-insensitive and accept the display label or topic key.
Fleet and area selectors match the corresponding text in slide titles or IDs. If a family
contains multiple fleet or area outputs, inspect the generated selection manifest to confirm
which records were selected. The pipeline does not infer a model dimension from a stock name.

## Shared use through the operational entry point

```r
source("ss3-wise/workflows/R/run_stockpilot.R")
stockpilot_run(
  assessment_dir = "path/to/saved-assessment",
  output_dir = "path/to/stockpilot-output",
  stock_name = "Assessment stock name",
  modules = "presentation",
  bundle_file = "path/to/validated-assessment-review-data.rds",
  diagnostic_output_dir = "path/to/saved-diagnostics",
  config = list(presentation = presentation)
)
```

For Standard or Custom from an existing Full source, pass that Full linear HTML path in
`linear_output_path`; the shared entry point reuses its scientific figures and only applies
the canonical mode selection and hierarchical assembly. Without an existing Full source the
entry point first renders the available saved-data presentation source, so no scientific
simulation is started by presentation-mode selection.

Mode-specific presentation caches fingerprint the content mode, custom selection, catalogue,
relevant source artifacts, renderer code, and presentation settings. A content or catalogue
change invalidates the dependent assembled deck. The Full source remains the scientific
content reference.

## Standard catalogue policy

`slide-catalogue.csv` documents each stable slide family, topic, purpose, Standard inclusion
and priority, source requirements, dependencies, and model dimensions. Full mode does not
filter by this catalogue. Standard is a flexible working-group view, not a limit on scientific
content. Lower-priority applicable content remains available in Full mode and its Standard
exclusion is explicitly recorded. An unknown source slide must match the final documented
`technical-detail` catch-all family, so it remains visible in Full and has an explicit
exclusion record in Standard unless the catalogue is revised.
