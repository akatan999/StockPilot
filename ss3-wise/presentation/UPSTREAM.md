# wise-presentations reuse record

The presentation template follows the public upstream project
[DeepWaterIMR/wise-presentations](https://github.com/DeepWaterIMR/wise-presentations),
reviewed at commit `c6fd2d14fc04ae8e1fa03171a983d9f193ea131d` (reported release 0.3.2).
The upstream repository provides the RevealJS template approach, slide layouts,
navigation conventions, theme, Quarto rendering workflow, and capture/review tools.

The repository-authored template and code are MIT-licensed. The corresponding license
text is preserved in `UPSTREAM_LICENSE.txt`. The upstream notice identifies the Institute
of Marine Research logo as separately protected and the bundled hand-drawn font as having
unclear provenance. Neither asset is included here. No claim is made that excluded assets
are MIT-licensed.

This pack reuses the upstream theme (`assets/theme.scss`), layout definitions
(`slide-layouts.yml`), RevealJS navigation and slide-number behavior, and document
organization conventions. SS3-specific content generation, saved-bundle access,
availability handling, provenance checks, and technical diagnostic slides are specific
to ss3-wise. Generic writing capability remains in wise-writing and is not duplicated here.

The rendered deck is a self-contained HTML file. The upstream review workflow recommends
rendering and capturing slides for visual inspection. PowerPoint export is outside the
current prototype.
