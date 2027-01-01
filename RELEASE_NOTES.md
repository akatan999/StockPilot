# StockPilot release notes

## v1.0.1

The three public examples use verified bundled assessment polygons and the bundled coastline. Saved presentations and reports for these examples can be generated without access to the private Global SS3 Database. For other assessments, the verified map is included when available. If geography cannot be resolved, StockPilot logs the reason and omits the map and its navigation entry.

The definitive CBH production bundle includes five retrospective peels, eight scenarios, 1,000 draws per scenario, native MSY references, a 75,236-tonne bridge in 2025, and F-controlled years 2026–2027. Nominal zero uses absolute native apical F = 0.001. Pandalus retains its accepted forecasts and sex-transition figures. Stochastic forecasts were not generated for the saved Yellowfin example. DPS remains an internal regression case.

This release reconciles the native spawning biomass blocks for multi-area fishing impact, preserves the distinction between native apical and reported F, and reports paired reference-point treatment and fixed fallback in Kobe outputs. It validates fitted parameter provenance and saved parallel forecast stages and restores architecture scaling, navigation, and applicable biology figures. The forecast preserves the existing joint covariance method. Future recruitment innovations and catch implementation error are outside its scope.

## v1.0

**Prof. Massimiliano Cardinale**

StockPilot connects Stock Synthesis assessments to diagnostics, stochastic management forecasts, modular assessment presentations and technical reports. The v1.0 release includes the public master launcher, a commented configuration template, Windows installation instructions and three portable saved examples.

- Fresh and saved assessment workflows support native diagnostics, optional retrospective peels, stock-area mapping, reference points and fishing impact where supported.
- The public management forecast is stochastic. Native apical F controls are distinct from reported annual F. The nominal zero scenario uses absolute apical F = 0.001 by default; exact zero remains available and is retained for unfished biological reference calculations.
- Full, Standard and Custom presentations are modular. Reports are available in HTML and editable Word.
- Independent owner acceptance completed in RStudio from an empty R library. The corrected Pandalus example reproduced all 8,000 paths and 24,000 forecast draw-years, the 4,557-tonne bridge, all 24 annual F comparisons and the displayed Kobe probabilities. No new SS3 calculations were needed for this reproduction.

## Known limitations

- Windows was tested. Other platforms have yet to undergo independent acceptance.
- The regulated Dynamic B0 and matched F30 reconstruction is unavailable for complex models such as Pandalus with multiple settlement areas, time-varying spatial recruitment allocation and sex transition. Native reference points and applicable fishing-impact analyses remain available.
- Forecasts propagate joint uncertainty from the fitted SS3 covariance. They do not add independent future recruitment innovations or catch implementation error. Generic risk thresholds are not official stock-specific management limits.
- The YFT example has no saved retrospective or stochastic forecast output. The historical regression fixture remained unavailable and was not executed.
- Fresh estimation requires authorised assessment inputs and a compatible external SS3 executable. Stock-area mapping requires access to the matching polygon from the local database.

## v1.1 roadmap

1. Ensemble assessments, prioritising existing ss3diags2 functionality through minimal adapters.
2. Regulated Dynamic B0 and matched F30 for complex SS3 models.
3. Extended stochastic forecast uncertainty.
4. Risk-based catch advice.

See the [installation guide](docs/installation-guide.html), [user manual](docs/user-manual.html), [release acceptance](RELEASE_ACCEPTANCE.md) and [rights and attribution](ASSET_RIGHTS.md).
