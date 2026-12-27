# Spatial results

StockPilot adds a Spatial results topic only when the parsed saved SS3 assessment has more than one spatial area and the required area-resolved quantities are available. Spatial area, season, sex, growth pattern, fleet and length or age categories remain distinct model dimensions.

## Supported descriptive quantities

The current shared module reuses `ss3diags2::ss3_byarea()` and `ss3diags2::ss3plot_byarea()` for area-resolved spawning biomass, total biomass and recruitment. It cross-checks the seasonally aggregated results against the saved stock-level annual SS3 series before creating stacked or line plots. Recruitment display conversion follows the unit resolver and is checked against the native output; the analytical CSVs retain native values.

Where the native saved time series supports it, dead catch biomass is displayed separately from retained catch or landings. The module also displays the model's recruitment allocation schedule by area, summed over sex and growth-pattern categories. This schedule is not realized recruitment and is not a movement estimate. Area contributions are proportions of the matching stock-level quantities.

Figures use stable area identifiers unless reliable assessment metadata supplies area names. The module records each component's availability and reason in machine-readable status files. No area reference points, status classifications, Kobe plots or forecasts are inferred.

## Limits

Area-specific F is omitted unless its native calculation, dimensions and biological definition can be validated. The installed `ss3diags2::ss3_partialF()` pathway in the DPS pilot did not preserve the area dimension, so no area F figure was made. Existing population numbers-by-age and numbers-by-length plots are retained in their population section; additional area aggregation is withheld when its scaling does not reconcile with native stock totals. Movement is shown only when saved movement rates or matrices are available. Area-specific uncertainty is not manufactured; point estimates are identified as such when area covariance has not been propagated.

## Validation rule

The annual sum over areas must reconcile with the matching native stock-level annual quantity within the configured relative tolerance before the corresponding area plot is emitted. Reconciliation is performed on like quantities, years and units. A failed or unsupported extraction is recorded as unavailable or as a calculation error; it is not replaced with an assumed value.
