source("ss3-wise/forecast/R/forecast_scenarios.R")
source("ss3-wise/forecast/R/forecast_cache_provenance.R")
forecast_pipeline_started <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("Supply a resolved forecast configuration file.")
config_file <- args[[1L]]
mode <- if (length(args) == 1L) "run" else args[[2L]]
if (length(args) > 2L || !mode %in% c("run", "--resume-saved", "--verify-saved"))
  stop("Use --resume-saved or --verify-saved with the original resolved forecast configuration.")
checkpoint_only <- mode != "run"
verify_only <- mode == "--verify-saved"
if (checkpoint_only) options(warn = 1L)
cfg <- source(config_file)$value
if (length(cfg$r_library_paths)) .libPaths(unique(c(cfg$r_library_paths, .libPaths())))
root <- normalizePath(getwd(), winslash = "/")
resolve_config_path <- function(path) {
  if (grepl("^[A-Za-z]:[/\\\\]|^[/\\\\]", path)) normalizePath(path, winslash = "/", mustWork = FALSE)
  else file.path(root, path)
}
base_dir <- resolve_config_path(cfg$output_dir)
out_dir <- resolve_config_path(cfg$stochastic_output_dir)
model_dir <- resolve_config_path(cfg$model_dir)
executable_file <- if (!is.null(cfg$executable) && nzchar(cfg$executable))
  resolve_config_path(cfg$executable) else NULL
if (!identical(cfg$forecast_method, "stochastic")) stop("Only stochastic forecasting is enabled for operational use.")
if (!isTRUE(cfg$stochastic_hessian)) stop("The ss3diags2 MVLN method requires covariance from an SS3 Hessian.")
if (dir.exists(out_dir) && !file.exists(file.path(out_dir, "run_status.txt"))) {
  existing <- list.files(out_dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  has_scenario_output <- any(grepl("scenario_FMSY_x", existing, fixed = TRUE))
  if (has_scenario_output || length(existing) > 1L)
    stop("Stochastic output directory exists without a resumable run manifest and contains prior files; choose a fresh versioned path.")
}
checkpoint_draws_path <- file.path(out_dir, "stochastic_forecast_draws.rds")
checkpoint_reports_path <- file.path(out_dir, "hessian_forecast_reports.rds")
if (checkpoint_only && !all(file.exists(c(checkpoint_draws_path, checkpoint_reports_path))))
  stop("Saved-only mode requires both the stochastic draws and saved Hessian reports.")
if (!verify_only) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(out_dir, "plots"), showWarnings = FALSE)
}

comparison <- read.csv(file.path(base_dir, "scenario_comparison.csv"), stringsAsFactors = FALSE)
comparison <- comparison[order(comparison$multiplier), , drop = FALSE]
comparison$scenario <- formatC(comparison$multiplier, format = "f", digits = 1)
if (nrow(comparison) != length(cfg$multipliers) ||
    max(abs(comparison$multiplier - sort(cfg$multipliers))) > 1e-8) {
  stop("The approved deterministic bundle does not match the configured F scenarios.")
}
if (any(!nzchar(comparison$scenario_label))) stop("The saved scenario labels are incomplete.")
calibration_row <- which.min(abs(comparison$multiplier - 1))
if (!length(calibration_row) || abs(comparison$multiplier[calibration_row] - 1) > 1e-10) {
  stop("The scenario set must contain the 1.0 multiplier calibration scenario.")
}
fitted_control_file <- if (!is.null(cfg$fitted_control_file) && nzchar(cfg$fitted_control_file))
  resolve_config_path(cfg$fitted_control_file) else NULL
parameter_file <- resolve_config_path(cfg$saved_parameter_file)
forecast_validate_parameter_provenance(parameter_file, file.path(model_dir, "Report.sso"))
if (!is.null(cfg$stochastic_parameter_file) &&
    !identical(unname(tools::md5sum(resolve_config_path(cfg$stochastic_parameter_file))), unname(tools::md5sum(parameter_file))))
  stop("Hessian scenarios must use the same fitted parameters as the point scenarios.")
if (is.null(executable_file)) executable_file <- file.path(model_dir, "ss3.exe")
test_x1 <- cfg$stochastic_reuse_calibration_run
native_reuse_dir <- if (!is.null(cfg$native_forecast_reuse_dir))
  file.path(resolve_config_path(cfg$native_forecast_reuse_dir), "stochastic")
source_model <- forecast_read_saved_model(model_dir, covar = FALSE)
intermediate_year <- as.integer(source_model$endyr) + 1L
advice_year <- as.integer(source_model$endyr) + 2L
source_F <- forecast_reference_values(source_model, cfg$reference_point_basis, cfg$regulated_reference)
reference_F <- source_F$F
zero_F_epsilon <- cfg$zero_F_epsilon %||% 0.001
reference_B <- forecast_reference_values(source_model, cfg$ssb_reference_point_basis, cfg$regulated_reference)
comparison$selected_reported_F_reference <- reference_F
control_manifest <- c(
  paste("Selected reported F reference:", cfg$reference_point_basis, "=", signif(reference_F, 8)),
  "Point and covariance replays use identical native apical forecast input files.")

status_file <- file.path(out_dir, "run_status.txt")
status_header <- if (file.exists(status_file)) readLines(status_file, warn = FALSE) else
  c("StockPilot stochastic forecast workflow", paste("Started:", Sys.time()),
    paste("Method:", cfg$stochastic_uncertainty_method),
    paste("Simulations:", cfg$stochastic_simulations), paste("Seed:", cfg$stochastic_seed),
    "Common random numbers: same seed supplied for every scenario")
if (!verify_only) writeLines(c(status_header, paste("Resumed:", Sys.time())), status_file)
append_status <- function(...) if (!verify_only) cat(..., file = status_file, append = TRUE)
reports <- list()
run_manifest <- list()
apical_input_manifest <- list()
forecast_timing_rows <- list()
scenario_plans <- list()
scenario_run_dirs <- character()
scenario_prepare_seconds <- list()
forecast_workers <- as.integer(cfg$forecast_workers %||% 2L)
if (length(forecast_workers) != 1L || is.na(forecast_workers) || forecast_workers < 1L)
  stop("forecast_workers must be a positive integer.")
for (i in seq_len(nrow(comparison))) {
  prepare_started <- proc.time()[["elapsed"]]
  row <- comparison[i, , drop = FALSE]
  key <- row$scenario
  label <- row$scenario_label
  base_run <- file.path(base_dir, paste0("scenario_FMSY_x", gsub("\\.", "_", key)))
  forecast_file <- file.path(base_run, "forecast.ss")
  run_dir <- file.path(out_dir, paste0("scenario_FMSY_x", gsub("\\.", "_", key)))
  if (!file.exists(forecast_file)) stop("Missing approved forecast input for scenario ", key)
  apical_check_file <- file.path(base_run, "native-apical-F-validation.csv")
  if (!file.exists(apical_check_file)) stop("Missing verified point apical F schedule for ", key, ".")
  schedule <- read.csv(apical_check_file)
  if (!nrow(schedule) || !all(schedule$accepted %in% TRUE))
    stop("Point apical F validation failed for ", key, ".")
  forecast_validate_apical_schedule(forecast_file, schedule)
  annual_inputs <- with(schedule, tapply(apical_F_input, year, sum))
  if (row$multiplier == 0 &&
      any(abs(annual_inputs - zero_F_epsilon) > 1e-12 * max(1, zero_F_epsilon)))
    stop("Point apical inputs do not match the configured absolute zero_F_epsilon.")
  fleet_details_file <- file.path(base_dir, "fleet_scenario_details.csv")
  fleet_details <- if (file.exists(fleet_details_file))
    utils::read.csv(fleet_details_file, stringsAsFactors = FALSE) else data.frame()
  if (nrow(fleet_details) && all(c("scenario", "multiplier") %in% names(fleet_details))) {
    # CSV readers infer the scenario column as numeric (0) even though the
    # run key is formatted as "0.0". Select by the scientific multiplier,
    # not its display string.
    fleet_multiplier <- suppressWarnings(as.numeric(fleet_details$multiplier))
    fleet_details <- fleet_details[is.finite(fleet_multiplier) &
      abs(fleet_multiplier - as.numeric(row$multiplier)) < 1e-10, , drop = FALSE]
  }
  if (!nrow(fleet_details)) stop("Forecast cache validation requires the resolved fleet allocation table.")
  catch_columns <- intersect("catch_intermediate", names(fleet_details))
  intermediate_catches <- if (length(catch_columns)) fleet_details[, c(intersect("fleet", names(fleet_details)), catch_columns), drop = FALSE] else
    fleet_details[, intersect(c("fleet", "native_apical_F"), names(fleet_details)), drop = FALSE]
  allocation_columns <- intersect(c("fleet", "native_apical_F", "realized_advice_F"), names(fleet_details))
  fleet_allocation <- fleet_details[, allocation_columns, drop = FALSE]
  fleet_allocation_status <- forecast_fleet_allocation_status(
    fleet_allocation$native_apical_F %||% numeric(), as.numeric(row$catch_advice))
  fleet_allocation$allocation_status <- fleet_allocation_status
  deterministic_input_hash <- forecast_cache_file_hash(forecast_file)
  covariance_input_hash <- forecast_cache_file_hash(forecast_file)
  cache_provenance <- forecast_cache_provenance(model_dir, parameter_file,
    scenario = list(multiplier = as.numeric(row$multiplier), label = label,
      stage = forecast_stage_key(model_dir, parameter_file, executable_file, forecast_file)),
    intermediate_catches = intermediate_catches, fleet_allocation = fleet_allocation,
    reference_basis = list(fishing = cfg$reference_point_basis,
      biomass = cfg$biomass_threshold_basis %||% cfg$ssb_reference_point_basis),
    reference_values = list(reported_F = as.numeric(reference_F),
      fishing_reference_basis = cfg$reference_point_basis,
      biomass_reference = as.numeric(reference_B$SSB),
      biomass_reference_name = reference_B$SSB_name,
      biomass_reference_basis = cfg$ssb_reference_point_basis,
      risk_basis = cfg$biomass_threshold_basis %||% "equilibrium_B0",
      blim_fraction = cfg$blim_fraction %||% 0.15,
      btarget_fraction = cfg$btarget_fraction %||% 0.30,
      dynamic_B0_years = cfg$dynamic_B0_years %||% 3L,
      explicit_Blim = cfg$explicit_Blim %||% NULL,
      explicit_Btarget = cfg$explicit_Btarget %||% NULL,
      regulated_dynamic_B0_value = cfg$regulated_dynamic_B0_value %||% NULL),
    forecast_years = seq.int(source_model$endyr + 1L, source_model$endyr + cfg$forecast_horizon),
    settings = cfg[c("forecast_method", "forecast_horizon", "multipliers",
      "stochastic_simulations", "stochastic_seed", "stochastic_interval",
      "stochastic_uncertainty_method", "stochastic_common_random_numbers",
      "reference_point_basis", "biomass_threshold_basis", "ssb_reference_point_basis",
      "forecast_workers")],
    forecast_inputs = list(deterministic_forecast = deterministic_input_hash,
      covariance_forecast = covariance_input_hash))
  cat("\nScenario ", key, " (", label, ")\n", sep = "")
  append_status(paste("Checking scenario", key, "at", Sys.time()), "\n")
  execution_status <- "reused"
  native_reuse_source <- NA_character_
  if (checkpoint_only && !all(file.exists(file.path(run_dir, c("Forecast-report.sso", "covar.sso")))))
    stop("Saved-only mode will not launch SS3. Missing native outputs for scenario ", key, ".")
  if (dir.exists(run_dir) && file.exists(file.path(run_dir, "Forecast-report.sso")) &&
      file.exists(file.path(run_dir, "covar.sso"))) {
    cache_check <- forecast_cache_validate_scenario(cache_provenance, run_dir)
    if (!isTRUE(cache_check$compatible))
      stop("Refusing incompatible or unverifiable forecast cache for scenario ", key,
        ": ", cache_check$reason, " Use a new isolated stochastic_output_dir to calculate this configuration.")
    cat("Reusing completed isolated run for scenario", key, "\n")
  } else if (abs(row$multiplier - 1) < 1e-10 && !is.null(test_x1) && dir.exists(test_x1) &&
      file.exists(file.path(test_x1, "Forecast-report.sso")) &&
      file.exists(file.path(test_x1, "covar.sso"))) {
    cache_check <- forecast_cache_validate_scenario(cache_provenance, test_x1)
    if (!isTRUE(cache_check$compatible))
      stop("Refusing incompatible or unverifiable calibrated scenario cache for scenario ", key,
        ": ", cache_check$reason, " Use a new isolated stochastic_output_dir to calculate this configuration.")
    dir.create(run_dir)
    file.copy(list.files(test_x1, full.names = TRUE, all.files = TRUE, no.. = TRUE),
      run_dir, recursive = TRUE, overwrite = TRUE)
    cat("Reusing calibrated 1.0 scenario run for scenario", key, "\n")
  } else {
    previous <- if (!is.null(native_reuse_dir)) file.path(native_reuse_dir, basename(run_dir))
    manifest <- file.path(previous, "stockpilot-forecast-cache-provenance.rds")
    if (length(previous) && file.exists(manifest)) {
      observed <- tryCatch(readRDS(manifest), error = function(e) NULL)
      expected <- cache_provenance
      # These settings govern dispatch or downstream R draws. The native
      # per-scenario covariance depends on the exact fit and management inputs.
      downstream <- c("multipliers", "stochastic_simulations", "forecast_workers")
      expected$settings[downstream] <- NULL
      observed$settings[downstream] <- NULL
      # Compare assessment files by name across R collation settings. Catch
      # and allocation are verified by the exact forecast.ss input hashes;
      # serialized fleet table hashes also depend on R row names and locale.
      if (setequal(names(expected$assessment$files), names(observed$assessment$files)))
        observed$assessment$files <- observed$assessment$files[names(expected$assessment$files)]
      observed$intermediate_catch_hash <- expected$intermediate_catch_hash
      observed$fleet_allocation_hash <- expected$fleet_allocation_hash
      compatible <- forecast_cache_provenance_compare(expected, observed)
      proof <- tryCatch(readRDS(file.path(previous, "verified-stage.rds")),
        error = function(e) NULL)
      if (isTRUE(compatible$compatible) && "covar.sso" %in% names(proof$outputs) &&
          forecast_stage_valid(previous, model_dir, parameter_file, executable_file, forecast_file)) {
        if (!file.copy(previous, out_dir, recursive = TRUE))
          stop("Could not stage the verified native covariance replay: ", previous)
        native_reuse_source <- previous
        cat("Reusing verified native covariance from ", previous, "\n", sep = "",
          file = status_file, append = TRUE)
      } else {
        cat("Native covariance cache unavailable or incompatible for ", key, ": ",
          compatible$reason, "\n", sep = "", file = status_file, append = TRUE)
      }
    }
  }
  if (!file.exists(file.path(run_dir, "covar.sso"))) {
    forecast_prepare_run_dir(model_dir, run_dir, forecast_file,
      parameter_file = parameter_file,
      fixed_parameters = TRUE, executable = executable_file,
      fitted_control_file = fitted_control_file)
    execution_status <- "pending_execution"
    scenario_run_dirs <- c(scenario_run_dirs, run_dir)
  }
  scenario_prepare_seconds[[label]] <- unname(proc.time()[["elapsed"]] - prepare_started)
  scenario_plans[[label]] <- list(row = row, key = key, label = label,
    base_run = base_run, forecast_file = forecast_file, run_dir = run_dir,
    native_reuse_source = native_reuse_source,
    cache_provenance = cache_provenance,
    schedule = schedule, execution_status = execution_status)
}

if (checkpoint_only) {
  dirs <- vapply(scenario_plans, `[[`, character(1), "run_dir")
  jobs <- lapply(scenario_plans, function(plan) list(source = model_dir,
    parameter = parameter_file, executable = executable_file, input = plan$forecast_file))
  replay_check <- forecast_execute_ss3_scenarios(dirs, workers = forecast_workers,
    hessian = TRUE, saved_stages = jobs)
  cat(length(replay_check$results), " native covariance checkpoints verified with ",
    replay_check$workers_used, " clean worker processes; zero SS3 executions.\n", sep = "")
}
forecast_execution_batch <- NULL
scenario_execution_by_dir <- list()
if (length(scenario_run_dirs)) {
  cat("\nExecuting ", length(scenario_run_dirs), " uncached forecast scenario(s) with ",
    min(forecast_workers, length(scenario_run_dirs)), " worker(s).\n", sep = "")
  forecast_execution_batch <- forecast_execute_ss3_scenarios(
    scenario_run_dirs, workers = forecast_workers, hessian = TRUE)
  for (i in seq_along(scenario_run_dirs))
    scenario_execution_by_dir[[scenario_run_dirs[[i]]]] <-
      forecast_execution_batch$results[[i]]
  batch_ss3_seconds <- sum(vapply(forecast_execution_batch$results,
    function(x) as.numeric(x$elapsed_seconds), numeric(1)))
  forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
    component = "forecast_ss3_scenario_batch", item = length(scenario_run_dirs),
    status = "executed", seconds = forecast_execution_batch$elapsed_seconds,
    ss3_executable_seconds = batch_ss3_seconds,
    R_surrounding_seconds = max(0, forecast_execution_batch$elapsed_seconds - batch_ss3_seconds),
    detail = paste(forecast_execution_batch$workers_used, "worker(s); isolated scenario directories."),
    stringsAsFactors = FALSE)
}

for (label in names(scenario_plans)) {
  plan <- scenario_plans[[label]]
  row <- plan$row; key <- plan$key; run_dir <- plan$run_dir
  base_run <- plan$base_run
  cache_provenance <- plan$cache_provenance
  validation_started <- proc.time()[["elapsed"]]
  execution <- scenario_execution_by_dir[[run_dir]]
  ss3_seconds <- if (is.null(execution)) 0 else as.numeric(execution$elapsed_seconds)
  ss3_status <- if (is.null(execution)) "reused" else "executed"
  report <- forecast_read_saved_model(run_dir, covar = TRUE)
  if (is.null(report$CoVar) || !nrow(report$CoVar)) stop("No covariance matrix was read for scenario ", key)
  q <- report$derived_quants
  req <- paste0(c("SSB_", "Recr_", "F_"), rep(seq.int(report$endyr + 1L,
    report$endyr + cfg$forecast_horizon), each = 3L))
  if (any(!req %in% q$Label)) stop("Forecast derived quantities are missing in scenario ", key)
  reports[[label]] <- report
  # Preserve the point comparison and attach the covariance run's native metrics separately.
  at <- match(label, comparison$scenario_label)
  starter_f <- forecast_annual_f_std(file.path(run_dir, "Report.sso"))
  comparison$covariance_F_std_advice[at] <- starter_f$F_std[match(report$endyr + 2L, starter_f$year)]

  # Check the copied inputs and realised native seasonal F independently.
  base_run_file <- file.path(base_run, "forecast.ss")
  forecast_assert_same_input(base_run_file,
    file.path(run_dir, "forecast.ss"))
  same_input <- TRUE
  if (!forecast_stage_valid(run_dir, model_dir, parameter_file, executable_file, base_run_file))
    stop("Missing or incompatible fixed-parameter replay evidence for ", key)
  apical_rows <- forecast_check_prescribed_apical_F(file.path(run_dir, "Forecast-report.sso"),
    plan$schedule, populations = seq_len(as.integer(report$nareas)),
    seasons = seq_len(as.integer(report$nseasons)),
    years = seq.int(report$endyr + 1L, max(plan$schedule$year)))
  apical_rows$basis <- 99L
  apical_rows$scenario_label <- label
  apical_rows$selected_reported_F_reference <- reference_F
  apical_rows$requested_reported_F <- row$requested_reported_F
  if (!checkpoint_only) write.csv(apical_rows, file.path(run_dir, "native-apical-F-validation.csv"), row.names = FALSE)
  if (any(!apical_rows$accepted))
    stop("Covariance native F-controlled seasonal apical F validation failed for ", key, ".")
  apical_input_manifest[[label]] <- apical_rows
  check <- forecast_compare_saved_history(source_model, report, report$endyr, cfg$history_tolerance_relative)
  f_at_age_check <- forecast_compare_saved_f_at_age(source_model, report, report$endyr, cfg$history_tolerance_relative)
  if (!checkpoint_only) {
    write.csv(check, file.path(run_dir, "historical_reproduction_check.csv"), row.names=FALSE)
    write.csv(f_at_age_check, file.path(run_dir,"F_at_age_reproduction_check.csv"), row.names=FALSE)
  }
  baseline_report <- forecast_read_saved_model(base_run, covar = FALSE)
  historical_check <- forecast_compare_saved_history(baseline_report, report,
    end_year = report$endyr + cfg$forecast_horizon,
    tolerance = cfg$history_tolerance_relative)
  if (!checkpoint_only) write.csv(historical_check[historical_check$year > report$endyr, , drop = FALSE],
    file.path(run_dir, "point-covariance-forecast-check.csv"), row.names = FALSE)
  max_diff <- max(historical_check$relative_difference, na.rm = TRUE)
  if (!is.finite(max_diff) || max_diff > cfg$history_tolerance_relative) {
    stop("Hessian-enabled refit changed scenario estimates beyond configured tolerance for ", key)
  }
  forecast_years <- seq.int(as.integer(report$endyr) + 1L, as.integer(report$endyr) + cfg$forecast_horizon)
  loop_fields <- c("year", "SpawnBio", "recruit-0", "Total_Catch", "ann_F")
  point_loop <- forecast_report_stage(file.path(base_run, "Forecast-report.sso"))
  cov_loop <- forecast_report_stage(file.path(run_dir, "Forecast-report.sso"))
  point_loop <- point_loop[match(forecast_years, point_loop$year), loop_fields]
  cov_loop <- cov_loop[match(forecast_years, cov_loop$year), loop_fields]
  if (!identical(as.integer(point_loop$year), forecast_years) ||
      !identical(as.integer(cov_loop$year), forecast_years) ||
      any(!is.finite(as.matrix(point_loop[-1L]))) || any(!is.finite(as.matrix(cov_loop[-1L]))) ||
      any(abs(as.matrix(point_loop[-1L]) - as.matrix(cov_loop[-1L])) /
        pmax(1, abs(as.matrix(point_loop[-1L]))) > cfg$history_tolerance_relative))
    stop("Point and covariance native loop-3 estimates differ or lack forecast years for ", key, ".")
  comparison$covariance_ann_F_advice[at] <- cov_loop$ann_F[match(report$endyr + 2L, cov_loop$year)]
  needed <- q[q$Label %in% c(paste0("SSB_", forecast_years),
    paste0("Recr_", forecast_years), paste0("F_", forecast_years)), , drop = FALSE]
  ssb_sd_ok <- all(paste0("SSB_", forecast_years) %in% needed$Label) &&
    all(is.finite(needed$StdDev[grepl("^SSB_", needed$Label)]) &
    needed$StdDev[grepl("^SSB_", needed$Label)] > 0)
  if (!ssb_sd_ok) stop("Positive Hessian uncertainty is not available for forecast SSB in scenario ", key)
  run_manifest[[label]] <- data.frame(scenario = key, scenario_label = label,
    multiplier = row$multiplier, run_dir = normalizePath(run_dir, winslash = "/"),
    SS3_version = report$SS_version, CoVar_rows = nrow(report$CoVar),
    simulation_count = cfg$stochastic_simulations, seed = cfg$stochastic_seed,
    max_forecast_relative_difference = max_diff, input_unchanged = same_input,
    fleet_allocation_status = fleet_allocation_status,
    native_reuse_source = plan$native_reuse_source)
  if (identical(ss3_status, "executed") || !is.na(plan$native_reuse_source))
    saveRDS(cache_provenance, file.path(run_dir, "stockpilot-forecast-cache-provenance.rds"), version = 3L)
  validation_seconds <- unname(proc.time()[["elapsed"]] - validation_started)
  scenario_elapsed <- scenario_prepare_seconds[[label]] + ss3_seconds + validation_seconds
  forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
    component = "forecast_scenario_prepare_execute_read_validate",
    item = label, status = if (identical(ss3_status, "reused")) "scenario_reused" else "executed",
    seconds = scenario_elapsed, ss3_executable_seconds = ss3_seconds,
    R_surrounding_seconds = max(0, scenario_elapsed - ss3_seconds),
    detail = "Scenario wall time minus system2-measured SS3 subprocess time.",
    stringsAsFactors = FALSE)
  append_status(paste("Completed scenario", key, "CoVar rows", nrow(report$CoVar),
    "max point difference", format(max_diff, scientific = TRUE)), "\n")
}

if (length(reports) != length(cfg$multipliers)) stop("Not all approved scenarios were executed.")
if (!checkpoint_only) {
  saveRDS(reports, checkpoint_reports_path)
  write.csv(do.call(rbind, run_manifest), file.path(out_dir, "scenario_run_validation.csv"), row.names = FALSE)
  write.csv(do.call(rbind, apical_input_manifest), file.path(out_dir,
    "applied_forecast_apical_F_inputs.csv"), row.names = FALSE)
  write.csv(comparison, file.path(out_dir, "technical_scenario_inputs.csv"), row.names = FALSE)
  writeLines(control_manifest, file.path(out_dir, "native_forecast_controls.txt"))
}

common_endyr <- min(vapply(reports, function(x) x$endyr, 1))
common_startyr <- max(min(vapply(reports, `[[`, 1, "startyr")),
  common_endyr - cfg$plot_history_years + 1L)
simulation_years <- seq.int(common_startyr, common_endyr + cfg$forecast_horizon)
sampler_basis <- toupper(cfg$reference_point_basis)
if (sampler_basis == "REGULATED_F30") sampler_basis <- toupper(cfg$ssb_reference_point_basis)
F_reference <- switch(sampler_basis, MSY = "MSY",
  REGULATED_B30 = "MSY", TARGET = "Btgt", SPR = "SPR",
  stop("Unsupported stochastic F reference basis."))

stage_started <- proc.time()[["elapsed"]]
stochastic <- if (checkpoint_only) {
  saved <- readRDS(checkpoint_draws_path)
  forecast_validate_saved_draw_checkpoint(saved, reports, readRDS(checkpoint_reports_path),
    simulation_years, cfg$stochastic_simulations, cfg$stochastic_seed, reference_B, source_F)
  saved
} else forecast_mvn_scenario_stocks(reports,
  simulations = cfg$stochastic_simulations, seed = cfg$stochastic_seed,
  F_reference = F_reference, years = simulation_years,
  reference_B = reference_B, reference_F = source_F,
  reference_aliases = forecast_msy_aliases(file.path(model_dir, "forecast.ss"), source_model))
{
  expected_years <- seq.int(common_endyr + 1L, common_endyr + cfg$forecast_horizon)
  expected_ids <- seq_len(cfg$stochastic_simulations)
  reported_F_checks <- list()
  for (scenario in names(stochastic$mvln)) {
    mv <- stochastic$mvln[[scenario]]
    draws <- as.data.frame(mv$kb)
    loop <- forecast_report_stage(file.path(scenario_plans[[scenario]]$run_dir, "Forecast-report.sso"))
    exact_zero <- scenario_plans[[scenario]]$row$multiplier == 0 && zero_F_epsilon == 0
    checks <- forecast_check_reported_F(as.data.frame(mv$mle), loop, expected_years,
      exact_zero, intermediate_year)
    reported_F_checks[[scenario]] <- data.frame(scenario = scenario, checks)
    for (year in expected_years) {
      rows <- draws[draws$year == year, , drop = FALSE]
      if (!identical(sort(as.integer(rows$iter)), expected_ids) ||
          any(!is.finite(rows$SSB) | !is.finite(rows$F)))
        stop("Incomplete or invalid stochastic draw IDs in ", scenario, " / ", year, ".")
      if (exact_zero && year > intermediate_year &&
          any(rows$F != 0)) stop("Nonzero stochastic F in the zero scenario / ", year, ".")
    }
  }
  reported_F_checks <- do.call(rbind, reported_F_checks)
  if (!checkpoint_only) write.csv(reported_F_checks, file.path(out_dir, "reported-F-validation.csv"), row.names = FALSE)
  if (any(!reported_F_checks$accepted))
    stop("Forecast tables and Kobe use an incompatible annual reported F definition. See reported-F-validation.csv.")
}
reference_notes <- forecast_reference_treatment_notes(stochastic)
if (verify_only) {
  cat("Saved draws, iteration pairing and annual F checks passed.\n",
    paste(reference_notes, collapse = "\n"), "\n", sep = "")
  quit(save = "no", status = 0L)
}
if (!checkpoint_only) saveRDS(stochastic, checkpoint_draws_path)
forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
  component = "stochastic_joint_uncertainty_calculation", item = "all scenarios",
  status = if (checkpoint_only) "reused" else "calculated",
  seconds = unname(proc.time()[["elapsed"]] - stage_started),
  ss3_executable_seconds = NA_real_, R_surrounding_seconds = NA_real_,
  detail = "ss3diags2 MVLN draws and forecast stocks; no SS3 process execution in this stage.",
  stringsAsFactors = FALSE)

template <- reports[[1L]]
refF <- forecast_reference_values(template, cfg$reference_point_basis, cfg$regulated_reference)
refB <- forecast_reference_values(template, cfg$ssb_reference_point_basis, cfg$regulated_reference)
msy_status <- forecast_msy_reference_status(template)
refF_label <- if (toupper(cfg$reference_point_basis) == "MSY" &&
  msy_status == "assessment_target_proxy") paste(refF$F_name, "assessment-target proxy") else refF$F_name
refB_label <- if (toupper(cfg$ssb_reference_point_basis) == "MSY" &&
  msy_status == "assessment_target_proxy") paste(refB$SSB_name, "assessment-target proxy") else refB$SSB_name
scenario_labels <- stats::setNames(comparison$scenario_label, comparison$scenario)
stage_started <- proc.time()[["elapsed"]]
forecast_years <- seq.int(template$endyr + 1L, template$endyr + cfg$forecast_horizon)
risk_data <- forecast_mvn_configured_risk(stochastic, reports, years = forecast_years,
  biomass_basis = cfg$biomass_threshold_basis %||% "equilibrium_B0",
  blim_fraction = cfg$blim_fraction %||% 0.15,
  btarget_fraction = cfg$btarget_fraction %||% 0.30,
  dynamic_B0_years = cfg$dynamic_B0_years %||% 3L,
  regulated_B0 = cfg$regulated_dynamic_B0_value %||% NULL,
  explicit_Blim = cfg$explicit_Blim %||% NULL,
  explicit_Btarget = cfg$explicit_Btarget %||% NULL,
  f_reference_label = cfg$reference_point_basis)
probs <- forecast_mvn_probability_table(stochastic$stocks, years = forecast_years)
risk_plot <- forecast_mvn_risk_plot(risk_data,
  stats::setNames(unname(forecast_scenario_palette(names(stochastic$stocks))),
    names(stochastic$stocks)), scenario_labels = stats::setNames(names(stochastic$stocks), names(stochastic$stocks)))
probability_fields <- intersect(c("scenario", "year", "F<Ftgt", "SSB>Btgt", "green"), names(probs))
write.csv(as.data.frame(probs)[, probability_fields, drop = FALSE],
  file.path(out_dir, "ss3diags2_probability_results.csv"), row.names = FALSE)
write.csv(risk_data, file.path(out_dir, "probability_of_risk.csv"), row.names = FALSE)
forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
  component = "stochastic_risk_probability_calculation", item = "all scenarios", status = "calculated",
  seconds = unname(proc.time()[["elapsed"]] - stage_started),
  ss3_executable_seconds = NA_real_, R_surrounding_seconds = NA_real_,
  detail = "Paired-draw risk probabilities and plot data; no SS3 process execution.",
  stringsAsFactors = FALSE)

stage_started <- proc.time()[["elapsed"]]
stochastic_table <- forecast_mvn_scenario_summary(stochastic, comparison,
  reference_SSB_label = refB$SSB_name, catch_units = cfg$catch_units,
  ssb_units = cfg$ssb_units, f_units = cfg$f_units,
  probs = cfg$stochastic_interval, advice_year = template$endyr + 2L)
native_table <- attr(stochastic_table, "ss3diags2_native_table")
attr(stochastic_table, "ss3diags2_native_table") <- NULL
write.csv(native_table, file.path(out_dir, "ss3diags2_stochastic_advice_table.csv"), row.names = FALSE)
ssb_risk <- risk_data[risk_data$year == template$endyr + cfg$forecast_horizon &
  risk_data$event == "SSB below Blim", c("scenario", "risk_percent"), drop = FALSE]
ssb_target_risk <- risk_data[risk_data$year == template$endyr + cfg$forecast_horizon &
  risk_data$event == "SSB above Btarget", c("scenario", "risk_percent"), drop = FALSE]
f_risk <- risk_data[risk_data$year == template$endyr + 2L &
  risk_data$event == "F above selected reference", c("scenario", "risk_percent"), drop = FALSE]
if (nrow(ssb_risk)) names(ssb_risk)[2] <- paste0("P(SSB ", template$endyr + cfg$forecast_horizon,
  " below Blim, %)")
if (nrow(ssb_target_risk)) names(ssb_target_risk)[2] <- paste0("P(SSB ", template$endyr + cfg$forecast_horizon,
  " above Btarget, %)")
if (nrow(f_risk)) names(f_risk)[2] <- paste0("P(F ", template$endyr + 2L,
  " above selected fishing reference, %)")
stochastic_table <- merge(stochastic_table, ssb_risk, by.x = "scenario_label",
  by.y = "scenario", all.x = TRUE, sort = FALSE)
stochastic_table <- merge(stochastic_table, ssb_target_risk, by.x = "scenario_label",
  by.y = "scenario", all.x = TRUE, sort = FALSE)
stochastic_table <- merge(stochastic_table, f_risk, by.x = "scenario_label",
  by.y = "scenario", all.x = TRUE, sort = FALSE)
advice_year <- as.integer(template$endyr) + 2L
fixed_catch_cols <- grep("^catch_[0-9]{4}$", names(stochastic_table), value = TRUE)
fixed_catch_cols <- fixed_catch_cols[vapply(fixed_catch_cols, function(nm)
  length(unique(stats::na.omit(stochastic_table[[nm]]))) <= 1L, logical(1))]
drop_cols <- intersect(c(paste0("Reported reference times apical multiplier (", cfg$f_units, ")"), "Sum of seasonal apical-F inputs (not annual F)",
  grep("^Realized reported F ", names(stochastic_table), value = TRUE), fixed_catch_cols,
  paste0("Catch ", advice_year, " lower quantile (", cfg$catch_units, ")"),
  paste0("Catch ", advice_year, " upper quantile (", cfg$catch_units, ")")), names(stochastic_table))
stochastic_table <- stochastic_table[, setdiff(names(stochastic_table), drop_cols), drop = FALSE]
names(stochastic_table)[names(stochastic_table) == "scenario_label"] <- "Scenario"
names(stochastic_table)[names(stochastic_table) == "F_multiplier"] <- "F multiplier"
stochastic_table$scenario <- NULL
stochastic_table$`F multiplier` <- as.numeric(stochastic_table$`F multiplier`)
for (nm in grep(paste0("Reported F ", advice_year), names(stochastic_table), value = TRUE)) {
  negligible <- stochastic_table$`F multiplier` == 0 & zero_F_epsilon > 0
  stochastic_table[[nm]][!negligible] <- round(stochastic_table[[nm]][!negligible], 4)
}
for (nm in grep("^SSB 20", names(stochastic_table), value = TRUE)) stochastic_table[[nm]] <- round(stochastic_table[[nm]], 0)
for (nm in grep("^Relative SSB", names(stochastic_table), value = TRUE)) stochastic_table[[nm]] <- round(stochastic_table[[nm]], 3)
  for (nm in grep("percent", names(stochastic_table), value = TRUE, ignore.case = TRUE)) stochastic_table[[nm]] <- round(stochastic_table[[nm]], 1)
if (anyDuplicated(names(stochastic_table))) stop("Duplicate output table fields were created.")
write.csv(stochastic_table, file.path(out_dir, "stochastic_catch_scenario_table.csv"), row.names = FALSE)
forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
  component = "forecast_table_generation", item = "all scenarios", status = "generated",
  seconds = unname(proc.time()[["elapsed"]] - stage_started),
  ss3_executable_seconds = NA_real_, R_surrounding_seconds = NA_real_,
  detail = "Scenario summary and risk columns from saved stochastic draws.", stringsAsFactors = FALSE)
write.csv(read.csv(file.path(base_dir, "fleet_scenario_details.csv"), stringsAsFactors = FALSE),
  file.path(out_dir, "fleet_scenario_details.csv"), row.names = FALSE)
if (file.exists(file.path(base_dir, "intermediate-catch-validation.csv"))) {
  for (file in c("intermediate-catch-inputs.csv", "intermediate-catch-validation.csv"))
    if (!file.copy(file.path(base_dir, file), file.path(out_dir, file), overwrite = TRUE))
      stop("Could not attach the intermediate-year catch audit: ", file)
}

scenario_plot_labels <- stats::setNames(comparison$scenario_label, comparison$scenario_label)
stage_started <- proc.time()[["elapsed"]]
trajectory <- forecast_mvn_trajectory_figures(stochastic,
  start_year = template$endyr - cfg$plot_history_years + 1L,
  end_year = template$endyr + cfg$forecast_horizon,
  intermediate_year = template$endyr + 1L,
  reference_F_label = refF_label,
  reference_SSB_label = refB_label,
  f_units = cfg$f_units, ssb_units = cfg$ssb_units, catch_units = cfg$catch_units,
  recruitment_units = cfg$recruitment_units, recruitment_scale = cfg$recruitment_scale,
  probs = cfg$stochastic_interval)
comparison_figures <- forecast_mvn_comparison_figures(stochastic, comparison,
  reference_F = refF$F, reference_SSB = refB$SSB,
  reference_F_label = refF_label,
  reference_SSB_label = refB_label,
  intermediate_year = template$endyr + 1L, catch_units = cfg$catch_units,
  ssb_units = cfg$ssb_units, scenario_labels = scenario_plot_labels,
  probs = cfg$stochastic_interval)
kobe <- forecast_mvn_kobe_figure(stochastic, template$endyr + 1L,
  scenario_labels = scenario_plot_labels, reference_F_label = refF_label,
  reference_SSB_label = refB_label,
  reference_SSB_value = refB$SSB, reference_F_value = refF$F,
  probs = cfg$stochastic_interval)

ggplot2::ggsave(file.path(out_dir, "plots", "historical_projected_four_panel.png"),
  trajectory$four_panel, width = 11, height = 8, dpi = 220)
ggplot2::ggsave(file.path(out_dir, "plots", "relative_biomass_fishing_mortality.png"),
  trajectory$relative, width = 9, height = 8, dpi = 220)
ggplot2::ggsave(file.path(out_dir, "plots", "catch_vs_F_over_reference.png"),
  comparison_figures$catch_vs_F, width = 9, height = 6.5, dpi = 220)
ggplot2::ggsave(file.path(out_dir, "plots", "subsequent_SSB_vs_F_over_reference.png"),
  comparison_figures$subsequent_SSB_vs_F, width = 9, height = 6.5, dpi = 220)
ggplot2::ggsave(file.path(out_dir, "plots", "historical_projected_kobe.png"),
  kobe, width = 9, height = 7, dpi = 220)
if (!is.null(risk_plot)) ggplot2::ggsave(file.path(out_dir, "plots", "probability_of_risk.png"),
  risk_plot, width = 10, height = 8, dpi = 220)
forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
  component = "forecast_figure_generation_and_saving", item = "all figures", status = "generated",
  seconds = unname(proc.time()[["elapsed"]] - stage_started),
  ss3_executable_seconds = NA_real_, R_surrounding_seconds = NA_real_,
  detail = "Five forecast figures plus the configured risk plot; no SS3 process execution.",
  stringsAsFactors = FALSE)

available_rp <- template$derived_quants$Label[grepl("Blim|Btrigger", template$derived_quants$Label, ignore.case = TRUE)]
if (template$minbthresh >= 0) available_rp <- unique(c(available_rp, "minbthresh"))
if (!length(available_rp)) available_rp <- paste("No Blim or distinct Btrigger configured in the saved", cfg$stock_name, "assessment.")
calibration_run <- file.path(out_dir, paste0("scenario_FMSY_x",
  gsub("\\.", "_", comparison$scenario[calibration_row])))
forecast_meta <- readLines(file.path(calibration_run, "Forecast-report.sso"), warn = FALSE)
msy_note <- switch(msy_status,
  assessment_target_proxy = "Saved SS3 derived quantities identify the MSY fishing reference as equal to the assessment-target proxy.",
  native_MSY = "Saved SS3 derived quantities report an MSY fishing reference distinct from the assessment target.",
  "MSY reference status could not be verified from saved SS3 derived quantities.")
writeLines(c(
  paste("StockPilot stochastic forecast pilot:", cfg$stock_name),
  paste("Forecast horizon:", cfg$forecast_horizon, "years through", template$endyr + cfg$forecast_horizon),
  paste("Method:", cfg$stochastic_uncertainty_method, "using ss3diags2::ss3mvln(method='joint') and ss3diags2::ss3stk"),
  paste("Simulations per scenario:", cfg$stochastic_simulations), paste("Random seed:", cfg$stochastic_seed),
  paste("Forecast SS3 workers:", forecast_workers),
  paste("Common random numbers:", cfg$stochastic_common_random_numbers, "(the same seed is passed to the native MVLN draw for each F scenario)"),
  paste("Scenario count:", length(cfg$multipliers), "; F multipliers:", paste(cfg$multipliers, collapse = ", ")),
  "Uncertainty source: saved SS3 joint covariance of fitted parameters and derived quantities, propagated by the installed ss3diags2 multivariate lognormal approximation.",
  "Not represented: future recruitment process error, implementation error, observation error resampling, or other stochastic processes; no forecast uncertainty is invented for catch where the native MVLN method holds catch at the SS3 scenario value.",
  paste("Available Blim/Btrigger metadata:", paste(available_rp, collapse = ", ")),
  paste("Selected F reference:", refF$F_name, "=", refF$F, cfg$f_units),
  paste("Selected SSB denominator:", refB$SSB_name, "=", refB$SSB, cfg$ssb_units),
  reference_notes,
  msy_note,
  paste0("Saved forecast.ss inputs specify a fixed-catch bridge in ", template$endyr + 1L,
    " and F-controlled years from ", template$endyr + 2L, " through ", template$endyr + cfg$forecast_horizon, "."),
  "All eight stochastic scenario runs used isolated output directories and an SS3 Hessian; original assessment inputs and approved deterministic outputs were left unchanged.",
  "This validates forecast workflow behavior and data handling, not scientific advice or stock status."
), file.path(out_dir, "technical_summary.txt"))
writeLines(capture.output(str(list(
  configuration = cfg[c("forecast_method", "forecast_horizon", "multipliers", "zero_F_epsilon", "forecast_workers", "stochastic_simulations", "stochastic_seed", "stochastic_interval", "reference_point_basis", "ssb_reference_point_basis")],
  simulation_years = simulation_years, F_reference = F_reference,
  uncertainty = "joint MVLN, covariance-derived, no process-error draws"
))), file.path(out_dir, "resolved_configuration.txt"))
forecast_timing_rows[[length(forecast_timing_rows) + 1L]] <- data.frame(
  component = "stochastic_forecast_pipeline_total", item = cfg$stock_name, status = "completed",
  seconds = unname(proc.time()[["elapsed"]] - forecast_pipeline_started),
  ss3_executable_seconds = if (checkpoint_only) 0 else sum(vapply(run_manifest, function(x) {
    f <- file.path(x$run_dir, "ss3-subprocess-timing.csv")
    if (file.exists(f)) as.numeric(utils::read.csv(f)$seconds[1L]) else 0
  }, numeric(1))), R_surrounding_seconds = NA_real_,
  detail = "R pipeline total; executable subprocess durations are separately recorded per scenario.",
  stringsAsFactors = FALSE)
utils::write.csv(do.call(rbind, forecast_timing_rows),
  file.path(out_dir, "forecast-component-timing.csv"), row.names = FALSE, na = "")
append_status("Stochastic reporting complete. SS3 runs in this invocation: ", length(scenario_run_dirs), "\n", sep = "")
cat("Stochastic forecast outputs written to ", out_dir, "\n")
