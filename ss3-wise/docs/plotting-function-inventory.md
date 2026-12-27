# Verified SS3 plotting-function inventory

## Permanent selection rule

Scientific correctness and preservation of the saved model structure take precedence over package
preference. Use suitable native **ss3diags2** functions by default, and native **r4ss** wherever
ss3diags2 cannot faithfully represent the saved structure, values, temporal resolution, or
observation–prediction pairings. For index fits, use `r4ss::SSplotIndices()` whenever the saved
assessment has multiple areas or seasons; retain `ss3diags2::ss3plot_indices()` as the default for
single-area, single-season assessments. Keep separate fleet/area index series distinct, preserve
season-specific saved times and predictions, and do not split indices that the model defines as
aggregated. Other validated plotters remain limited to existing uses; discuss custom plotting with
the project owner first. This rule applies to every compatible assessment and carries into
StockPilot.

Package versions inspected on 2026-12-09: `ss3diags2` 0.1.0.9000 (recorded Git SHA
`fc23aed6e2c258844bc639c6591c8fced0b4ba5f`) and `r4ss` 1.56.0 (recorded Git SHA
`38e6a150546abedc81f66848a3474bdfcbbf5121`). No packages were installed or updated.

## Plot map

| Plot type | Default native function | Fallback / support note |
|---|---|---|
| Population trajectory (SSB, recruitment, catch, F) | `ss3diags2::ss3plot_trj` | Unavailable quantities or uncertainty remain unavailable when not in saved output. |
| Population numbers by age or length; seasonal and sex/area views | `r4ss::SSplotNumbers` | No equivalent ss3diags2 plotter was found in the installed version. |
| Natural mortality by age | `r4ss::SSplotBiology` (subplot 21) | ss3diags2 does not provide an age-specific M plot. |
| Natural mortality and other time-varying deviations | `ss3diags2::ss3_tvdevs` + `ss3diags2::ss3plot_tvdevs` | Uses series returned from saved report fields; no absent years or series are filled. |
| Ageing error / imprecision | `r4ss::SSplotNumbers` (age-error subplots) | No corresponding ss3diags2 plotter was found. |
| Growth and growth variability | `ss3diags2::ss3plot_growth` | Native r4ss biology panels can be retained as archive alternatives or used if this plot cannot be built. |
| Weight-at-age, length–weight, maturity, fecundity, spawning output | `r4ss::SSplotBiology` | No dedicated ss3diags2 plotters for these quantities were found. Use only panels supported by saved configuration/output. |
| Stock–recruit relationship and deviations | `ss3diags2::ss3plot_sr` (`type="sr"` / `"devs"`) | r4ss `SSplotSpawnrecruit` remains an archive alternative/fallback. |
| Recruitment deviations / time series | `ss3diags2::ss3plot_tvdevs` from `ss3diags2::ss3_tvdevs` | `ss3diags2::ss3plot_sr(type="devs")` covers deviations around the SR relationship. r4ss `SSplotRecdevs` is available as fallback or archive alternative where its uncertainty panels add a distinct supported view. |
| Fleet selectivity | `ss3diags2::ss3_sel` + `ss3diags2::ss3plot_sel` | If the extractor cannot read the saved selectivity table, use `r4ss::SSplotSelex`. |
| Data availability / coverage | `ss3diags2::ss3plot_data` | Pass only nonempty data types; omit unavailable types. Use `r4ss::SSplotData` if the native plot cannot be formed. |
| Abundance-index fits | `ss3diags2::ss3plot_indices` for single-area, single-season assessments; `r4ss::SSplotIndices` for multi-area or multi-season assessments | The r4ss plot preserves saved `YrSeas` times and fleet-level observation/prediction rows; the workflow partitions only distinct saved fleet–area combinations and labels them. Do not synthesize missing predictions or split a model-defined aggregate index. |
| Age and length composition fits | `ss3diags2::ss3plot_comps` | Use `r4ss::SSplotComps` if the ss3diags2 extractor or plotter does not support the saved composition structure. |
| Age–length key | `r4ss::SSplotAgeMatrix` | No equivalent dedicated ss3diags2 plotter was found. |
| Conditional age-at-length diagnostics | `ss3diags2::ss3plot_caal` | Requires conditional composition residual rows from `ss3diags2::ss3_resid(..., quant="con", long=TRUE)`. Missing conditional data are reported unavailable. |
| Catch observed-versus-expected fit | `r4ss::SSplotCatch` | `ss3diags2::ss3plot_catch` displays catch coverage/series, not the same saved observed-versus-expected fit. |
| Pearson/OSA residuals, runs, hindcasts, retrospectives, process deviations | Existing validated `ss3diags2` plotters | See `workflows/R/diagnostics.R` and the complete report; definitions and scorecard remain unchanged. |

An unavailable plot is not a failed diagnostic. No stock-specific years, fleet names, model
assumptions, or thresholds belong in this inventory or the generic pack.

## Verified temporal and spatial behavior

In the installed ss3diags2 version, `ss3plot_indices()` defaults to `time = FALSE`, so records
from multiple seasons can share a calendar-year x position. Its fit join includes name, quantity,
year, unit, season, and area, but the default plot does not display the within-year timing. The
native r4ss `SSplotIndices()` uses `YrSeas = Yr + (Seas - 0.5) / nseasons`, colors seasonal
observations, and draws observed and expected values from the same saved fleet rows. For
multi-area inputs, the workflow gives the native plotter a read-only in-memory subset for each
saved fleet–area group so independent areas cannot be connected. A genuinely aggregate model
index remains within its saved fleet and area grouping.

The saved `ss3diags2::ss3_iresid()` calculation retains season in the residual grouping, but its
current extractor sets area to `unique` rather than carrying an area key. `ss3plot_jres()` computes
RMSE from the returned residual values using the package's existing rule, including its exclusion
of residuals whose absolute value exceeds 3. Its display x coordinate is calendar year plus an
offset by index name, so seasonal residual points in the same index-year can occupy the same x
position. This is a display-resolution limitation; the saved YFT paired rows and RMSE calculation
remain intact. The available references assign each index fleet to one area, so no same-fleet,
multi-area residual case was available to validate.

In the installed ss3diags2 version, `ss3plot_catch()` and `ss3plot_comps()` use `.bydims(by)` and
then `.collapse()`. With their default `by = NULL`, the plotted summaries pool available area and
season dimensions. For Pandalus, the parsed catch summary has 1,320 distinct name/year/unit/season/
area keys before this default collapse and 330 after it; the length-composition summary goes from
862 to 273 such keys. Composition fit data are joined on area and season before their collapse,
but the default plot does not display those dimensions separately. This is a confirmed limitation
for users who need area- or season-specific catch/composition displays. It was documented rather
than changed during the targeted index-fit iteration.

The installed `ss3plot_sel()` panels are keyed by fleet and time/block, and the available
multi-area Pandalus model represents its selectivity fleets separately; no aggregation defect was
confirmed in these references. `ss3plot_trj()` detects a stock-plus-area trajectory list and
draws area series separately. CBH, Pandalus, and Yellowfin provide one single-area/single-season,
one two-area/four-season, and one single-area/four-season model respectively; no fixture with the
same fleet assigned to multiple areas was available for empirical validation.
