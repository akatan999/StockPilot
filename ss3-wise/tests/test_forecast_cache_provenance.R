source("ss3-wise/forecast/R/forecast_cache_provenance.R")
source("ss3-wise/forecast/R/forecast_scenarios.R")

base <- list(schema = "stockpilot-forecast-cache-v1",
  assessment = list(path = "assessment-A", files = c(starter = "a", report = "b")),
  parameter_file_hash = "par-a", scenario = list(multiplier = 1, label = "F x 1"),
  intermediate_catch_hash = "catch-a", fleet_allocation_hash = "fleet-a",
  reference = list(basis = list(fishing = "MSY", biomass = "30% B0"), values = list(F = 0.2, B = 100)),
  forecast_years = 2027:2029,
  settings = list(simulations = 1000L, seed = 123L, common_random_numbers = TRUE),
  forecast_input_hashes = list(deterministic = "input-a", calibrated = "input-b"))
stopifnot(isTRUE(forecast_cache_provenance_compare(base, base)$compatible))
fields <- c("assessment", "parameter_file_hash", "scenario", "intermediate_catch_hash",
  "fleet_allocation_hash", "reference", "forecast_years", "settings", "forecast_input_hashes")
for (field in fields) {
  changed <- base
  changed[[field]] <- paste0("changed-", field)
  result <- forecast_cache_provenance_compare(base, changed)
  stopifnot(!result$compatible, field %in% result$mismatches)
}
missing <- base; missing$settings <- NULL
stopifnot(!forecast_cache_provenance_compare(base, missing)$compatible)
zero_change <- forecast_percent_change_checked(c(0, 5), c(0, 0))
stopifnot(all(is.na(zero_change$value)), all(zero_change$status == "undefined: zero denominator"))
defined_change <- forecast_percent_change_checked(0, 10)
stopifnot(defined_change$value == -100, defined_change$status == "defined")
stopifnot(grepl("zero-catch", forecast_fleet_allocation_status(c(0, 0), 0), fixed = TRUE))
stopifnot(grepl("allocation unavailable", forecast_fleet_allocation_status(numeric(), 5), fixed = TRUE))
stopifnot(grepl("zero-catch", forecast_fleet_allocation_status(numeric(), 0), fixed = TRUE))
zero_table <- forecast_working_group_table(
  data.frame(scenario = "0.0", scenario_label = "F x 0", multiplier = 0,
    requested_reported_F = 0, realized_reported_F_advice = 0,
    intermediate_year = 2016L, advice_year = 2017L, subsequent_year = 2018L,
    catch_intermediate = 0, catch_advice = 0, SSB_advice = 0, SSB_subsequent = 0),
  data.frame(Basis = "F x 0", SSB_change = NA_real_), reference_SSB = 100,
  reference_SSB_label = "Btarget", catch_units = "tonnes", ssb_units = "tonnes", f_units = "yr^-1",
  intermediate_year = 2016L, advice_year = 2017L, subsequent_year = 2018L)
stopifnot(grepl("zero denominator", zero_table[["Catch change status"]], fixed = TRUE),
  grepl("zero denominator", zero_table[["SSB change status"]], fixed = TRUE),
  "Reported F 2017 (yr^-1)" %in% names(zero_table),
  "Catch change 2016 to 2017 (%)" %in% names(zero_table),
  "SSB change 2017 to 2018 (%)" %in% names(zero_table))
year_plot <- forecast_scenario_comparison_figures(
  scenario_table = data.frame(scenario = "0.0", scenario_label = "F x 0",
    multiplier = 0, realized_reported_F_advice = 0, catch_intermediate = 0,
    catch_advice = 0, SSB_advice = 0, SSB_subsequent = 0),
  reference_F = 0.2, f_reference_label = "FMSY", f_units = "yr^-1",
  catch_units = "tonnes", ssb_units = "tonnes", intermediate_F = 0,
  intermediate_catch = 0, intermediate_SSB = 100, intermediate_year = 2016L,
  advice_year = 2017L, subsequent_year = 2018L)
stopifnot(identical(year_plot$catch_vs_F$labels$y, "Catch 2017 (tonnes)"),
  identical(year_plot$subsequent_SSB_vs_F$labels$y, "SSB 2018 (tonnes)"),
  grepl("2016 fixed-catch", year_plot$catch_vs_F$labels$subtitle, fixed = TRUE),
  grepl("Scenario F is applied in 2017", year_plot$subsequent_SSB_vs_F$labels$subtitle, fixed = TRUE),
  grepl("2018 SSB", year_plot$subsequent_SSB_vs_F$labels$subtitle, fixed = TRUE))
annual_fallback <- forecast_annual_series(list(
  annual_time_series = FALSE,
  sprseries = data.frame(Yr = c(2021L, 2022L, 2022L), Era = c("TIME", "TIME", "FORE"),
    F_std = c(0.2, 0.21, 0.3), SSB = c(100, 95, 92))))
stopifnot(is.data.frame(annual_fallback), identical(annual_fallback$year, c(2021L, 2022L, 2022L)),
  identical(forecast_parameter_filename("C:/model/ss3_win.exe"), "ss3.par"),
  identical(forecast_parameter_filename("C:/model/ss_win.exe"), "ss.par"),
  identical(forecast_parameter_filename("C:/model/ss.exe"), "ss.par"))
snapshot_dir <- tempfile("forecast-snapshot-"); dir.create(snapshot_dir)
writeLines("#V3.30.20.00; generated", file.path(snapshot_dir, "starter.ss"))
writeLines("#V3.30.20.00; generated", file.path(snapshot_dir, "starter.ss_new"))
writeLines("#V3.30.20.00; generated", file.path(snapshot_dir, "control.ss_new"))
writeLines("#V3.30.20.00; generated", file.path(snapshot_dir, "Report.sso"))
effective <- forecast_effective_starter(snapshot_dir)
stopifnot(basename(effective$path) == "starter.ss",
  identical(effective$kind, "original starter.ss"))
fallback_dir <- file.path(snapshot_dir, "generated-only")
dir.create(fallback_dir)
fallback_files <- c("starter.ss_new", "control.ss_new", "Report.sso")
stopifnot(all(file.copy(file.path(snapshot_dir, fallback_files), fallback_dir)))
fallback <- forecast_effective_starter(fallback_dir)
stopifnot(basename(fallback$path) == "starter.ss_new",
  identical(fallback$ss3_version, "V3.30.20.00"))
writeLines("#V3.30.25.01; mismatched", file.path(fallback_dir, "control.ss_new"))
mismatch <- tryCatch(forecast_effective_starter(fallback_dir), error = function(e) conditionMessage(e))
stopifnot(is.character(mismatch), grepl("do not identify one matching SS3 version", mismatch, fixed = TRUE))
writeLines(c("4 #_Nforecastyrs", "0 # marker"), file.path(snapshot_dir, "forecast.ss_new"))
horizon <- forecast_parameter_schema_horizon(snapshot_dir, 3L)
stopifnot(horizon$requested_horizon == 3L, horizon$saved_parameter_schema_horizon == 4L,
  horizon$model_horizon == 4L, horizon$source == "forecast.ss_new")
longer <- forecast_parameter_schema_horizon(snapshot_dir, 6L)
stopifnot(longer$model_horizon == 6L)
par_path <- file.path(snapshot_dir, "fitted.par")
rep_path <- file.path(snapshot_dir, "saved-report.sso")
writeLines("# Number of parameters = 17 Objective function value = 123.456789 Maximum gradient component = 0.0001", par_path)
writeLines("LIKELIHOOD report:2 123.45\nNumber_of_parameters: 31", rep_path)
par_check <- forecast_validate_parameter_provenance(par_path, rep_path)
stopifnot(par_check$parameter_count == 17L, par_check$report_total_parameter_rows == 31L,
  is.na(par_check$report_active_parameter_count),
  abs(par_check$absolute_objective_difference - 0.006789) < 1e-8)
writeLines("# Number of parameters = 17 Objective function value = 150.0 Maximum gradient component = 0.0001", par_path)
stale_par <- tryCatch(forecast_validate_parameter_provenance(par_path, rep_path),
  error = function(e) conditionMessage(e))
stopifnot(is.character(stale_par), grepl("does not match the saved assessment report", stale_par, fixed = TRUE))
seasonal_saved <- list(timeseries = data.frame(Yr = c(2020L, 2020L), Era = c("TIME", "TIME"),
  Area = c(1L, 1L), Seas = c(1L, 2L), SpawnBio = c(100, 100), Bio_all = c(200, 190),
  Recruit_0 = c(10, NA), `F:_1` = c(0.1, 0.2), `dead(B):_1` = c(20, 30), check.names = FALSE))
seasonal_candidate <- seasonal_saved
seasonal_candidate$timeseries$`F:_1`[2L] <- 0.21
series <- forecast_validation_series(seasonal_saved)
stopifnot(nrow(series) == 2L, all(c("area", "season", "total_biomass", "total_dead_catch") %in% names(series)))
season_check <- forecast_compare_saved_history(seasonal_saved, seasonal_candidate, 2020L, tolerance = 0.1)
stopifnot(nrow(season_check) == 12L, any(season_check$quantity == "fleet_F_1" & season_check$season == 2L & season_check$relative_difference > 0))
paired_na_saved <- list(timeseries = data.frame(Yr = c(2020L, 2020L), Era = c("TIME", "TIME"),
  Area = c(1L, 1L), Seas = c(1L, 2L), SpawnBio = c(100, NA), Bio_all = c(200, NA),
  Recruit_0 = c(10, NA), `F:_1` = c(0.1, NA), `dead(B):_1` = c(20, NA), check.names = FALSE))
paired_na_candidate <- paired_na_saved
paired_na_check <- forecast_compare_saved_history(paired_na_saved, paired_na_candidate, 2020L, tolerance = 0)
stopifnot(forecast_reproduction_within_tolerance(paired_na_check, 0),
  any(paired_na_check$comparison_status == "both_missing"))
missing_side <- paired_na_candidate
missing_side$timeseries$`F:_1`[2L] <- 0.02
missing_side_check <- tryCatch(forecast_compare_saved_history(paired_na_saved, missing_side, 2020L, tolerance = 1), error = function(e) NULL)
stopifnot(is.null(missing_side_check))
bad_numeric <- paired_na_candidate
bad_numeric$timeseries$SpawnBio[1L] <- 99
bad_numeric_check <- data.frame(relative_difference = c(0, 0.01, NA_real_))
stopifnot(!forecast_reproduction_within_tolerance(bad_numeric_check, 0.001))
bad_key <- seasonal_candidate; bad_key$timeseries$Seas[2L] <- 3L
bad_dimension <- tryCatch(forecast_compare_saved_history(seasonal_saved, bad_key, 2020L, tolerance = 1),
  error = function(e) conditionMessage(e))
stopifnot(is.character(bad_dimension), grepl("dimensions do not match", bad_dimension, fixed = TRUE))
fatage_saved <- list(fatage = data.frame(Area = c(1L, 1L), Fleet = c(1L, 1L),
  Sex = c(1L, 2L), Morph = 1L, Yr = c(2020L, 2020L), Seas = 1L,
  `1` = c(0.1, 0.2), `2` = c(0.15, 0.25), check.names = FALSE))
fatage_candidate <- fatage_saved
fatage_candidate$fatage$`2`[2L] <- 0.251
fatage_check <- forecast_compare_saved_f_at_age(fatage_saved, fatage_candidate, 2020L, 0.01)
stopifnot(nrow(fatage_check) == 4L, any(fatage_check$Sex == 2L & fatage_check$age == 2L & fatage_check$relative_difference > 0))
bad_fatage_dim <- fatage_candidate; bad_fatage_dim$fatage$Sex[2L] <- 1L
bad_fatage_keys <- tryCatch(forecast_compare_saved_f_at_age(fatage_saved, bad_fatage_dim, 2020L, 1),
  error = function(e) conditionMessage(e))
stopifnot(is.character(bad_fatage_keys), grepl("duplicate spatial/biological keys", bad_fatage_keys, fixed = TRUE))
parsed_scalar <- forecast_input_scalar(c("2023 #_FirstYear_for_caps_and_allocations", "0 #_stddev_of_log_catch_ratio"),
  "FirstYear_for_caps_and_allocations")
parsed_error <- forecast_input_scalar(c("2023 #_FirstYear_for_caps_and_allocations", "0 #_stddev_of_log_catch_ratio"),
  "stddev_of_log_catch_ratio")
stopifnot(parsed_scalar == "2023", parsed_error == "0")
unlink(snapshot_dir, recursive = TRUE)
cat("PASS: cache provenance, effective SS3 snapshot selection, parameter-schema horizon, fitted-parameter/report objective matching, dimension-preserving historical and F-at-age checks, annual series fallback, executable-specific parameter filenames, zero-denominator flags and zero-catch validity.\n")
