# StockPilot v1.0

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
