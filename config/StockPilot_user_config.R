# StockPilot user configuration. Edit this list, then source StockPilot.R.
# Set stockpilot_config_file to this file before sourcing. Relative paths use this file's directory.
list(
  # 1. Stock identification -------------------------------------------------
  stock_name = "My stock", # Display label; use any nonempty name, e.g. "Central Baltic herring".
  # Set or clear geography$stock_code below independently when changing stock.

  # 2. Installation and executable paths -----------------------------------
  ss3_executable = NULL,
  # Required for fresh estimation or new forecasts. Use the compatible build;
  # e.g. "C:/SS3/ss3_win.exe". Saved reporting alone does not run SS3.

  # 3. Assessment input and output directories -------------------------------
  assessment_dir = NULL,
  # No default. For a new stock, point at its starter, named data and control
  # files, forecast.ss and any model-required extras; e.g. "C:/MyStock/inputs".
  # For saved mode, point at the matching fitted assessment directory.
  output_dir = NULL,
  # No default here. Use a short writable path outside the inputs, e.g.
  # "C:/MyStock/run-01". Fresh mode requires a new or empty directory.

  # 4. Fresh versus saved execution -----------------------------------------
  mode = "fresh", # Template default. "saved" reuses fitted outputs without estimating.
  bundle_file = NULL, # Default NULL. In saved mode use a compatible assessment-review-data.rds
  # e.g. "C:/MyStock/run-01/stockpilot/assessment-review-data.rds".
  diagnostic_output_dir = NULL, # Default NULL. Attach matching saved diagnostics in saved mode,
  # e.g. "C:/MyStock/run-01/stockpilot/process-error". Both fields stay NULL in fresh mode.
  # For reporting only: use "saved", retro_peels = 0L, and modules = c("presentation", "report").
  # Attach the saved bundle and compatible ancillary results. Omit "forecasts" to avoid new runs.

  # 5. Retrospective analysis ------------------------------------------------
  retro_peels = 5L, # Default 5. Nonnegative integer; e.g. 3L, or 0L to skip. Use 0L in saved mode.
  retro_workers = 1L, # Default 1. Positive integer; e.g. 2L. Workers serve the new peels
  # here: retro0 reuses the fitted baseline. Parallel fits use additional CPU and RAM.

  # 6. Analytical module selection -----------------------------------------
  # Fresh default is all seven. Keep "review" for a fresh fit. Remove optional names to skip them.
  # "review" builds the analytical bundle and evaluates applicable biology and diagnostics.
  # "process_error" adds process-error and regime diagnostics.
  # "reference_points" calculates native Dynamic B0 and attempts regulated B0 and matched F30.
  # "fishing_impact" adds fishing-impact analysis; "forecasts" executes new forecasts.
  # "presentation" builds the deck; "report" builds the complete technical report.
  # Example: c("review", "presentation") runs a fresh review and deck without the forecast module.
  modules = c("review", "process_error", "reference_points", "fishing_impact",
    "forecasts", "presentation", "report"),

  stockpilot_config = list(
    quarto_bin = NULL,
    # Default NULL discovers Quarto from the environment, PATH or R. Set this
    # to the installed executable when discovery fails; both reporting modules use it.
    forecast_output_dir = NULL, # Default NULL. In reporting-only saved mode, attach the
    # matching stochastic folder, e.g. "C:/MyStock/run-01/stockpilot/forecasts/stochastic".
    # Leave NULL in fresh mode or when "forecasts" is selected.
    regulated_reference_point_file = NULL, # Default NULL. Saved mode can attach a
    # compatible regulated-dynamic-reference-artifact.rds. Fresh mode calculates its own.

    # 7. Geographical mapping -----------------------------------------------
    # The CBH, Pandalus and YFT polygons and the coastline are bundled.
    # Other stock polygons require an authorised local copy of the private database.
    # https://github.com/akatan999/SS-worldwide-database
    # Set database_root below or set the STOCKPILOT_SS3_DATABASE environment variable.
    # An unavailable map and its menu entry are omitted. Other modules are independent of geography.
    # The console and execution log distinguish an inaccessible database from a polygon problem.
    geography = NULL,
    # Example replacement: geography = list(stock_code = NULL,
      # Explicit example "her.27.25-2932": selects <database_root>/<code>/shapefiles/<code>.zip
      # by exact stock code. An invalid or ambiguous code is reported and the map is omitted.
    #   database_root = "C:/path/to/SS-worldwide-database",
      # No default. Use your local database checkout, e.g. "D:/Data/SS-worldwide-database".
    #   coastline_file = NULL,
      # NULL uses the bundled coastline. Optionally supply a compatible file, e.g. "D:/GIS/coastline.gpkg".
    #   coastline_layer = "ne_10m_coastline"), # Default layer is "ne_10m_coastline"; match your override file.

    # 8. Regulated biological reference points -----------------------------
    # With "reference_points" enabled, these settings define the experimental benchmark.
    # Window values are positive whole years and require enough compatible historical data.
    regulated_reference_options = list(
      biology_window_years = 5L, # Default 5; e.g. 7L uses a longer biological averaging window.
      recruitment_window_years = 15L, # Default 15; e.g. 20L changes the historical recruitment window.
      dynamic_B0_years = 3L, # Default 3; e.g. 5L averages more terminal regulated B0 years.
      target_fraction = 0.30, # Default 0.30; fraction between 0 and 1, e.g. 0.40.
      # Changing the fraction changes the matched benchmark; the value below is the only supported estimator.
      estimator = "Lognormal bias-corrected mean"
    ),
    forecast_options = list(
      # 9. Forecast reference-point selection ------------------------------
      reference_point_basis = "MSY", # Default; also "TARGET", "SPR", "REGULATED_F30".
      # SS3 executes apical F. Assessment summaries and relative plots use the resolved reported F scale.
      ssb_reference_point_basis = "MSY", # Default; also "TARGET", "SPR", "REGULATED_B30".
      # Regulated selections require a compatible artifact from the fitted assessment.
      # Their reference uncertainty is held fixed across draws; it is not propagated.
      biomass_threshold_basis = "equilibrium_B0", # Default; also "dynamic_B0",
      # "regulated_dynamic_B0", or "explicit". Risk thresholds are separate from Kobe denominators.
      blim_fraction = 0.15, # Default fraction of B0; positive, e.g. 0.20. Unused with "explicit".
      btarget_fraction = 0.30, # Default fraction of B0; positive, e.g. 0.40. Unused with "explicit".
      dynamic_B0_years = 3L, # Default 3. Positive whole years, e.g. 5L, for "dynamic_B0" risk.
      explicit_Blim = NULL, # Default NULL. Under "explicit", supply positive Blim in native SSB units,
      explicit_Btarget = NULL, # and positive Btarget in the same units; e.g. 50000 and 100000 if tonnes.

      # 10. Stochastic forecast settings -----------------------------------
      multipliers = seq(0, 1.4, by = 0.2), # Default F/reference grid; use distinct nonnegative
      # values with one-decimal scenario keys and include 1.0; e.g. c(0, 0.6, 1.0, 1.4).
      zero_F_epsilon = 0.001, # Default absolute native apical F for multiplier 0, after the bridge.
      # One finite, nonnegative number, e.g. 0 for exact zero or 0.0005 for negligible fishing.
      # Allocated once across fleets and seasons. Does not affect biological reference points.
      stochastic_simulations = 1000L, # Default 1000 per scenario; integer >= 2. E.g. 200L for a test.
      stochastic_seed = 20261211L, # Default seed. E.g. 123L gives reproducible alternative draws.
      stochastic_common_random_numbers = TRUE, # Default and supported shared-seed workflow.
      # The same seed is passed to the native sampler per scenario. Independent seeds are unavailable.
      forecast_horizon = 3L, # Default 3 calendar years including the bridge; e.g. 5L.
      # Reporting needs a bridge and two F-controlled years. Extensions must pass fitted-parameter
      # and covariance verification and may require identifiable forecast recruitment parameters.
      forecast_workers = 2L, # Default 2. Positive integer; e.g. 1L for sequential covariance runs.
      # Workers are capped by the number of uncached scenarios. Point runs remain sequential.

      # 11. Intermediate-year catch and fleet allocation -------------------
      intermediate_catch_tonnes = NULL, # Default NULL carries terminal catch by fleet and season.
      # A finite nonnegative number, e.g. 100000, sets total tonnes using terminal catch proportions.
      # Requires biomass catches on the native tonne scale. Requested catch may differ from realised catch.
      forecast_fleet_F_shares = NULL # Default NULL keeps terminal apical F proportions.
      # Alternatively use named annual shares, e.g. c("1" = 0.6, "2" = 0.4) for a two-fleet fit.
      # Include all represented fishing fleet IDs, nonnegative shares summing to one.
      # Seasonal proportions within fleets are retained. The bridge catch allocation is independent.
    ),

    # 12. Presentation content selection ------------------------------------
    presentation = list(
      content_mode = "full", # Default all applicable slides. "standard" uses the catalogue.
      # "custom" requires custom_selection below or the supported custom_selection_path CSV.
      custom_selection = NULL # Default NULL. Example: list(topics = c("Diagnostics", "Forecasts"),
      # families = "population-biology", slide_ids = "stock-distribution").
      # Selectors: topics, families, slide_ids, fleets, areas. Exclusions: exclude_topics,
      # exclude_families, exclude_slide_ids, exclude_fleets, exclude_areas.
      # Topics match source labels: e.g. "Residuals" and "Retrospectives" are grouped under Diagnostics
      # after selection. See the saved presentation-mode-selection.csv for actual IDs, or the slide
      # catalogue for families. Fleet and area selectors match text in slide titles/IDs.
      # Title, identity and required catalogue dependencies remain. If using a CSV instead, set
      # custom_selection_path to a file with selector_type and selector_value columns.
    ),

    # 13. Technical report generation --------------------------------------
    report = list(formats = c("html", "docx"))
    # Default both formats. Use "html" for HTML only or "docx" for editable Word only.
    # Applies only when "report" is present in modules; compatible forecast outputs attach when supplied.
  )
)

