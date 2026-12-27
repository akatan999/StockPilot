# StockPilot configuration

Copy and edit [StockPilot_user_config.R](StockPilot_user_config.R). Source the single master launcher, `StockPilot.R`, from your installation. Explicit paths can point outside the installation. Relative configuration paths refer to the configuration file's folder.

- **Fresh.** Supply the original SS3 input directory, compatible SS3 executable, and new or empty destination. Keep the review module. Choose the peels, workers and other modules in the template. The state log and staged fit go to `launcher.log` and `assessment/`; analysis and reports go to `stockpilot/`.
- **Saved.** Use `mode = "saved"` and `retro_peels = 0L`. To render from a compatible bundle select `c("presentation", "report")` and point to the existing stochastic forecast output when available. Choose `forecasts` only for requested new stochastic runs. Saved reporting does not require the executable.
- **Map.** Set `geography = list(stock_code = "...", database_root = "...")` to resolve the exact polygon in an authorised local SS3 Worldwide Database checkout. The bundled Natural Earth coastline is the default. Use `stock_code = NULL` for the optional unambiguous automatic lookup.
- **Presentation and reports.** Choose Full, Standard or Custom. Custom uses the template's documented selectors or selector CSV. Technical reports support HTML and editable Word.
- **Forecast.** The 0–1.4 grid is expressed relative to the selected F reference except for the nominal multiplier-zero case, which defaults to absolute apical F = 0.001. Set `zero_F_epsilon = 0` for an explicitly exact-zero management run. Biological unfished calculations use exact zero. Biomass risk thresholds and Kobe denominators have separate settings.

The files `run-full.R`, `run-saved.R` and the internal deterministic forecast runner are developer entry points. The public management forecast is stochastic and the public presentation is modular.
