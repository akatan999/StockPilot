# StockPilot standard reporting units

StockPilot uses one shared unit resolver, `workflows/R/units.R`, for assessment
presentations and reports. The native SS3 quantities, scales, and units in the analytical
bundle remain unchanged. The resolver applies display labels and documented display
conversions and writes a `unit-provenance.csv` beside rendered outputs.

| Quantity | Default display unit |
|---|---|
| Individual weight and weight-at-age | kg |
| Length and length-at-age | cm |
| Catch, landings, and discards | tonnes |
| Spawning, total, and exploitable biomass; biomass reference points | tonnes |
| Recruitment and population numbers-at-age | thousands of individuals |
| Annual fishing and natural mortality | yr^-1 |
| Age | years |
| Maturity, selectivity, exploitation rate, and SPR | proportion |
| Relative biomass and fishing mortality | dimensionless ratio |
| Risk probability | percent |

## Resolution and conversion

The resolver starts with these defaults, then considers saved assessment-unit metadata,
SS3 structure, and explicit analyst overrides. Override specifications may provide a
display `unit`, a `native_unit`, a numeric `factor`, and a `source`. When `native_unit` and
`unit` are supplied without a factor, only documented conversions in the resolver are
accepted; an unknown conversion stops with an error. A bare unit-label override changes
the label only and leaves values unchanged. It should therefore be used only when the
stored values already use that scale.

SS3 derived quantities `Recr_unfished` and related `Recr_*` values are individual-fish
counts and are divided by 1,000 for display in thousands. The saved derived quantities are
not changed. Quantities beginning `annF_` are labeled yr^-1 because the SS3 field names
identify annual F quantities. `Dead_Catch_*` and `Ret_Catch_*` use the resolved catch unit.
`SPR_*` and biomass ratios remain proportions/ratios. If `SpawnOutputUnits` is `numbers`,
the output is labeled as numbers and is not described as biomass. For catch-unit codes,
only catch-producing fish fleets are considered; survey-unit codes do not determine the
aggregate catch unit. Biomass/numbers codes identify quantity type, not by themselves a
physical multiplier such as tonnes versus kilograms. The standard scale is used only when
assessment metadata does not contradict it; any non-identity conversion requires a
documented source scale.

Store assessment-specific unit evidence and overrides with the private assessment configuration.
Use the saved spawning-output and catch-unit fields where available, and document conversions.

No SS3, retrospective, reference-point, or forecast calculations are part of unit display
resolution. Rendered values that require conversion are converted only in the presentation
or report layer; the validated analysis bundle and source assessment files remain
unchanged.
