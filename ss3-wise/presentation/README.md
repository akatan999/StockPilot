# Native assessment presentations

`assessment-presentation.qmd` is the generic single-assessment RevealJS deck. It follows
the upstream wise-presentations theme, layouts, navigation, notes, and slide-number
conventions. Figures and values come from one validated saved-output bundle; optional
diagnostic tables exported by the complete Phase 7A report can be supplied for process
and time-varying-deviation summaries.

Assessment names, labels, bundle paths, and output directories belong in private project
configuration. The template discovers biological structure and diagnostic availability
from the selected bundle and reports missing components explicitly. It does not contain
stock-specific assumptions, fleet names, years, paths, or configurations.

Render one deck:

```r
source("ss3-wise/presentation/render_assessment_presentation.R")
ss3_render_assessment_presentation(
  data_file = "path/to/assessment-review-data.rds",
  output_dir = "path/to/private/presentation-output",
  assessment_label = "Assessment label",
  diagnostic_output_dir = "path/to/complete-report-exports",
  quarto_bin = Sys.getenv("QUARTO_PATH")
)
```

The renderer records source and output checksums and software versions, and verifies that
the analytical bundle is unchanged. It does not execute SS3 or recalculate diagnostic
tables. The default `"standard"` mode is a complete final single-model assessment presentation
for working-group use. It includes the SS3 architecture introduction and every applicable
validated core diagnostic: model fits, detailed Pearson/OSA residual figures, OSA
Anderson–Darling screens, runs tests, hindcast and MASE, retrospectives and Mohn's rho,
population trajectories and uncertainty, and the established scorecard. The `"extended"` mode
is a strict superset. It adds process-error and time-varying diagnostics, detailed recruitment
deviations, likelihood and parameter-estimation detail, and additional parameter
uncertainty/correlation or fleet/composition panels when saved outputs support them, plus the
established Francis composition-weight screen. Both modes
use the same validated analysis bundle; missing diagnostics are stated as unavailable and are
not treated as failures. Assessment documents follow the same complete-core versus advanced-
detail organization while preserving all machine-readable results in the technical archive.
An optional `scorecard_file` may point
to a reviewed, four-column scorecard (`diagnostic`, `value`, `threshold`, `status`) outside
the generic pack; it is checksummed in the render manifest. PowerPoint export is not part
of this prototype.

The architecture module uses an original, generic SVG based on the official
[Stock Synthesis User Manual](https://nmfs-ost.github.io/ss3-doc/SS330_User_Manual_release.html).
The supplied architecture illustrations and animations are included in `assets/architecture/`
for local review. Redistribution rights remain unconfirmed; see `ASSET_RIGHTS.md`.
Biological figures follow the permanent hierarchy: installed native ss3diags2 plots first,
native r4ss plots only where ss3diags2 has no suitable equivalent or cannot correctly represent
the saved values. The supported functions and gaps are inventoried in
`../docs/plotting-function-inventory.md`. No SS3-to-FLR conversion is required. Biological
option labels are centralized in `workflows/R/biology_descriptions.R`. The map
is deliberately limited to documented SS3 3.30 option labels, and leaves natural-mortality
and stock–recruit codes untranslated where a version-specific mapping has not been verified.

See `UPSTREAM.md` for source revision, licensing, reused capabilities, and excluded assets.
