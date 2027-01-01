source("ss3-wise/forecast/R/forecast_scenarios.R")
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("Supply a resolved forecast configuration file.")
config_file <- args[[1L]]
cfg <- source(config_file)$value
if (length(cfg$r_library_paths)) .libPaths(unique(c(cfg$r_library_paths, .libPaths())))
root <- normalizePath(getwd(), winslash = "/")
resolve_config_path <- function(path) {
  if (grepl("^[A-Za-z]:[/\\\\]|^[/\\\\]", path)) normalizePath(path, winslash = "/", mustWork = FALSE)
  else file.path(root, path)
}
model_dir <- resolve_config_path(cfg$model_dir)
out_dir <- resolve_config_path(cfg$output_dir)
saved_parameter_file <- if (!is.null(cfg$saved_parameter_file)) resolve_config_path(cfg$saved_parameter_file) else NULL
if (!is.null(saved_parameter_file) && !file.exists(saved_parameter_file)) stop("Configured saved parameter file is missing.")
fitted_control_file <- if (!is.null(cfg$fitted_control_file)) resolve_config_path(cfg$fitted_control_file) else NULL
if (!is.null(fitted_control_file) && !file.exists(fitted_control_file)) stop("Configured fitted control file is missing.")
dir.create(out_dir, recursive = TRUE)

saved <- forecast_read_saved_model(model_dir)
parameter_provenance <- NULL
if (!is.null(saved_parameter_file)) {
  parameter_provenance <- forecast_validate_parameter_provenance(
    saved_parameter_file, file.path(model_dir, "Report.sso"))
  utils::write.csv(as.data.frame(parameter_provenance, stringsAsFactors = FALSE),
    file.path(out_dir, "fitted-parameter-provenance-check.csv"), row.names = FALSE)
}
time <- forecast_annual_series(saved)
history <- time[time$Era == "TIME", , drop = FALSE]
if (!nrow(history)) stop("Saved model has no historical annual time series.")
year_col <- if ("year" %in% names(history)) "year" else "Yr"
endyr <- max(history[[year_col]], na.rm = TRUE)
history$year <- as.integer(history[[year_col]])
starter_resolution <- forecast_effective_starter(model_dir)
forecast_horizon_resolution <- forecast_parameter_schema_horizon(model_dir, cfg$forecast_horizon)
ref <- forecast_reference_values(saved, cfg$reference_point_basis, cfg$regulated_reference)
ssb_ref <- forecast_reference_values(saved, cfg$ssb_reference_point_basis, cfg$regulated_reference)
report_ages <- forecast_extract_reported_F_ages(starter_resolution$path)
f_method <- forecast_native_f_method(file.path(model_dir, 'Report.sso'))
zero_F_epsilon <- cfg$zero_F_epsilon %||% 0.001
allocation <- forecast_terminal_fleet_allocation(saved, endyr, report_ages)
catch_rows <- forecast_terminal_catches(saved, endyr, cfg$intermediate_catch_tonnes, tonnes_per_native = 1)
utils::write.csv(data.frame(year = endyr + 1L, catch_rows),
  file.path(out_dir, "intermediate-catch-inputs.csv"), row.names = FALSE)

if (is.null(saved_parameter_file)) stop("A fitted parameter file is mandatory.")
explicit_apical <- !is.null(ref$apical_F) || !is.null(cfg$forecast_fleet_F_shares)
native_pattern <- if (!explicit_apical)
  forecast_native_pattern(model_dir, cfg$reference_point_basis, ref$F, endyr, allocation)
native_reference_F <- if (is.null(native_pattern))
  ref$apical_F %||% forecast_native_reference_multiplier(model_dir, cfg$reference_point_basis)
if (!is.null(cfg$forecast_fleet_F_shares))
  allocation <- forecast_allocate_fleet_F(allocation, cfg$forecast_fleet_F_shares, f_method)
stage_exe <- if (!is.null(cfg$executable)) resolve_config_path(cfg$executable) else file.path(model_dir, "ss3.exe")
input_dir <- file.path(out_dir, "forecast_inputs")
dir.create(input_dir, showWarnings = FALSE)
# Preserve the verified SS3 input bytes when only the r4ss write timestamp differs.
input_lines <- function(path) grep("^#C file write time:", readLines(path, warn = FALSE),
  value = TRUE, invert = TRUE)
scenario_inputs <- lapply(seq_along(cfg$multipliers), function(i) {
  m <- cfg$multipliers[i]
  file <- file.path(input_dir, paste0("forecast_", format(m, trim = TRUE, scientific = FALSE), ".ss"))
  x <- forecast_build_input(saved, model_dir, file, endyr, m, ref$F, allocation, catch_rows,
                            forecast_horizon = forecast_horizon_resolution$model_horizon, native_pattern = native_pattern,
                            native_reference_F = native_reference_F,
                            f_method = f_method, zero_F_epsilon = zero_F_epsilon)
  forecast_validate_apical_schedule(file, x$apical_schedule)
  {
    bridge <- forecast_extract_apical_F_inputs(file, input_basis = 2L)
    at <- match(paste(catch_rows$Fleet, catch_rows$Seas), paste(bridge$fleet, bridge$season))
    if (nrow(bridge) != nrow(catch_rows) || anyNA(at) || any(bridge$year != endyr + 1L) ||
        !isTRUE(all.equal(bridge$apical_F_input[at], catch_rows$Obs, tolerance = 1e-10)) ||
        abs(sum(bridge$apical_F_input) - sum(catch_rows$Obs)) >
          1e-10 * max(1, sum(catch_rows$Obs)))
      stop("Written intermediate-year catch rows do not match the requested total and allocation.")
  }
  if (m == 1 && !is.null(cfg$deterministic_reuse_reference_run)) {
    previous <- resolve_config_path(cfg$deterministic_reuse_reference_run)
    previous_file <- file.path(previous, "forecast.ss")
    if (!file.exists(previous_file) || !identical(input_lines(file), input_lines(previous_file)) ||
        !forecast_stage_valid(previous, model_dir, saved_parameter_file, stage_exe, previous_file))
      stop("The requested reference point replay cache does not match the saved fit and forecast inputs.")
    if (!file.copy(previous_file, file, overwrite = TRUE))
      stop("Could not preserve the verified reference forecast input bytes.")
    target <- file.path(out_dir, "scenario_FMSY_x1_0")
    if (!dir.exists(target) && !file.copy(previous, out_dir, recursive = TRUE))
      stop("Could not stage the verified reference point replay cache.")
  } else if (!is.null(cfg$native_forecast_reuse_dir)) {
    scenario_dir <- paste0("scenario_FMSY_x", sub("\\.", "_", formatC(m, digits = 1L, format = "f")))
    previous <- file.path(resolve_config_path(cfg$native_forecast_reuse_dir), "deterministic", scenario_dir)
    previous_file <- file.path(previous, "forecast.ss")
    target <- file.path(out_dir, scenario_dir)
    if (!dir.exists(target) && file.exists(previous_file)) {
      if (identical(input_lines(file), input_lines(previous_file)) &&
          forecast_stage_valid(previous, model_dir, saved_parameter_file, stage_exe, previous_file)) {
        if (!file.copy(previous, out_dir, recursive = TRUE) ||
            !file.copy(previous_file, file, overwrite = TRUE))
          stop("Could not stage the verified point replay: ", previous)
        cat("Reusing verified point replay from ", previous, "\n", sep = "")
      } else {
        cat("Point replay cache is incompatible; a fresh replay is required: ", previous, "\n", sep = "")
      }
    }
  }
  list(multiplier = m, file = file, input = x)
})
names(scenario_inputs) <- formatC(cfg$multipliers, format = "f", digits = 1L)
if (anyDuplicated(names(scenario_inputs))) stop("Forecast multipliers need distinct one-decimal scenario keys.")
cal_key <- names(scenario_inputs)[which.min(abs(cfg$multipliers - 1))]
if (!length(cal_key) || abs(scenario_inputs[[cal_key]]$multiplier - 1) > 1e-10) {
  stop("Scenario vector must include the 1.0 reference scenario.")
}

run_results <- list()
run_dirs <- list()
run_order <- c(cal_key, setdiff(names(scenario_inputs), cal_key))
for (key in run_order) {
  item <- scenario_inputs[[key]]
  run_dir <- file.path(out_dir, paste0("scenario_FMSY_x", gsub("\\.", "_", key)))
  is_calibration <- identical(key, cal_key)
  parameter_file <- saved_parameter_file
  cached <- forecast_stage_valid(run_dir, model_dir, parameter_file, stage_exe, item$file) &&
    file.exists(file.path(run_dir, "Forecast-report.sso")) &&
    file.exists(file.path(run_dir, "Report.sso")) &&
    file.info(file.path(run_dir, "Forecast-report.sso"))$size > 1000 &&
    file.info(file.path(run_dir, "Report.sso"))$size > 1000 &&
    file.exists(file.path(run_dir, "forecast.ss")) &&
    forecast_inputs_equivalent(file.path(run_dir, "forecast.ss"), item$file) &&
    identical(unname(tools::md5sum(file.path(run_dir, "ss3.exe"))),
      unname(tools::md5sum(if (!is.null(cfg$executable)) resolve_config_path(cfg$executable) else file.path(model_dir, "ss3.exe"))))
  if (!cached) {
    forecast_prepare_run_dir(
      source_dir = model_dir, run_dir = run_dir, forecast_file = item$file,
      parameter_file = parameter_file,
      fixed_parameters = !is.null(parameter_file) || !is.null(fitted_control_file),
      executable = if (!is.null(cfg$executable)) resolve_config_path(cfg$executable) else NULL,
      fitted_control_file = fitted_control_file
    )
    tryCatch(forecast_execute_ss3(run_dir), error = function(e) {
      if (cfg$forecast_horizon > forecast_horizon_resolution$saved_parameter_schema_horizon)
        stop("Requested horizon ", cfg$forecast_horizon, " exceeds the fitted horizon ",
          forecast_horizon_resolution$saved_parameter_schema_horizon,
          "; the native fixed-parameter replay failed. ", conditionMessage(e),
          " Scenario: ", run_dir, call. = FALSE)
      stop(e)
    })
  }
  run_dirs[[key]] <- run_dir
  run_results[[key]] <- forecast_report_stage(file.path(run_dir, "Forecast-report.sso"))
  expected_years <- seq.int(endyr + 1L, endyr + cfg$forecast_horizon)
  if (!all(expected_years %in% run_results[[key]]$year))
    stop("SS3 did not return every requested forecast year for scenario ", key, ".")
  forecast_assert_same_input(item$file, file.path(run_dir, "forecast.ss"))
  apical_check <- forecast_check_prescribed_apical_F(file.path(run_dir, "Forecast-report.sso"),
    item$input$apical_schedule, populations = seq_len(as.integer(saved$nareas)),
    seasons = seq_len(as.integer(saved$nseasons)),
    years = seq.int(endyr + 1L, endyr + item$input$forecast_horizon))
  write.csv(apical_check, file.path(run_dir, "native-apical-F-validation.csv"), row.names = FALSE)
  if (any(!apical_check$accepted))
    stop("Native F-controlled seasonal apical F validation failed in ", key,
      "; see native-apical-F-validation.csv.")
  if (item$multiplier == 0 && zero_F_epsilon == 0) {
    native <- run_results[[key]]
    check <- forecast_check_reported_F(data.frame(year = expected_years[-1L], F = 0),
      native, expected_years[-1L], exact_zero = TRUE, intermediate_year = expected_years[1L])
    if (any(!check$accepted))
      stop("SS3 returned nonzero fishing mortality or catch after the bridge in the exact-zero scenario.")
  }
  intermediate <- run_results[[key]][run_results[[key]]$year == endyr + 1L, , drop = FALSE]
  if (sum(catch_rows$Obs, na.rm = TRUE) > 0 &&
      (!nrow(intermediate) || !is.finite(intermediate$Total_Catch[1L]) || intermediate$Total_Catch[1L] <= 0))
    stop("SS3 returned no intermediate-year catch despite positive fixed-catch inputs; inspect forecast tuning.")
  {
    forecast_report <- forecast_read_saved_model(run_dir)
    comparison <- forecast_compare_saved_history(saved, forecast_report,
      end_year = endyr, tolerance = cfg$history_tolerance_relative)
    f_at_age <- forecast_compare_saved_f_at_age(saved, forecast_report,
      end_year = endyr, tolerance = cfg$history_tolerance_relative)
    write.csv(f_at_age, file.path(run_dir, "F_at_age_reproduction_check.csv"), row.names = FALSE)
    write.csv(comparison, file.path(run_dir, "historical_reproduction_check.csv"), row.names = FALSE)
    if (!forecast_reproduction_within_tolerance(comparison, cfg$history_tolerance_relative)) {
      write.csv(comparison, file.path(out_dir, "historical_reproduction_check.csv"), row.names = FALSE)
      stop("Isolated refit did not reproduce saved historical values within configured tolerance.")
    }
    refit_ref <- forecast_reference_values(forecast_report, cfg$reference_point_basis, cfg$regulated_reference)
    refit_ssb_ref <- forecast_reference_values(forecast_report, cfg$ssb_reference_point_basis, cfg$regulated_reference)
    refs <- data.frame(
      basis = c(cfg$reference_point_basis, cfg$ssb_reference_point_basis),
      quantity = c(ref$F_name, ssb_ref$SSB_name),
      saved_value = c(ref$F, ssb_ref$SSB),
      refit_value = c(refit_ref$F, refit_ssb_ref$SSB),
      relative_difference = c(abs(refit_ref$F-ref$F)/abs(ref$F),
                              abs(refit_ssb_ref$SSB-ssb_ref$SSB)/abs(ssb_ref$SSB))
    )
    write.csv(refs, file.path(run_dir,"reference_point_reproduction_check.csv"), row.names=FALSE)
    if (any(refs$relative_difference > cfg$history_tolerance_relative)) {
      write.csv(refs, file.path(out_dir, "reference_point_reproduction_check.csv"), row.names = FALSE)
      stop("Isolated refit reference points do not reproduce the saved values within tolerance.")
    }
    if (is_calibration) write.csv(comparison, file.path(out_dir, "historical_reproduction_check.csv"), row.names = FALSE)
    if (is_calibration) write.csv(refs, file.path(out_dir, "reference_point_reproduction_check.csv"), row.names = FALSE)
  }
}

seasonal_allocation <- allocation$apical_by_fleet_season
seasonal_allocation$terminal_share <- with(seasonal_allocation,
  apical_terminal * duration / sum(apical_terminal * duration))
seasonal_allocation$terminal_reported_F <- allocation$terminal_reported_F
seasonal_allocation$selected_F_reference <- ref$F
seasonal_allocation$scenario_1x_apical_F <- unname(scenario_inputs[[cal_key]]$input$native_F_by_fleet_season)
utils::write.csv(seasonal_allocation, file.path(out_dir, "fleet_season_allocation.csv"), row.names = FALSE)

calibration <- forecast_read_saved_model(run_dirs[[cal_key]])
ref_final <- forecast_reference_values(calibration, cfg$reference_point_basis, cfg$regulated_reference)
ssb_final <- forecast_reference_values(calibration, cfg$ssb_reference_point_basis, cfg$regulated_reference)
table_rows <- list()
fleet_rows <- list()
forecast_paths <- list()
fleet_f_cols <- grep("^F:_", names(run_results[[1]]), value = TRUE)
fleet_c_cols <- grep("^dead\\(B\\):_", names(run_results[[1]]), value = TRUE)
fleet_n <- length(fleet_f_cols)
forecast_years <- seq.int(endyr + 1L, endyr + cfg$forecast_horizon)
if (length(forecast_years) < 3L) stop("The configured forecast horizon must include an intermediate year and two scenario years.")
intermediate_year <- forecast_years[[1L]]
advice_year <- forecast_years[[2L]]
subsequent_year <- forecast_years[[3L]]
for (key in names(scenario_inputs)) {
  d <- run_results[[key]]
  d$year <- as.integer(d$year)
  d <- d[d$year %in% seq.int(endyr + 1L, endyr + cfg$forecast_horizon), , drop = FALSE]
  d$scenario <- key
  d$multiplier <- scenario_inputs[[key]]$multiplier
  d$requested_reported_F <- d$multiplier * ref_final$F
  d$ssb_relative <- d$SpawnBio / ssb_final$SSB
  d$f_relative <- as.numeric(d$ann_F) / ref_final$F
  d$recruitment_scaled <- as.numeric(d$`recruit-0`) / cfg$recruitment_scale
  forecast_paths[[key]] <- d
  r_intermediate <- d[d$year == intermediate_year, , drop = FALSE]
  r_advice <- d[d$year == advice_year, , drop = FALSE]
  r_subsequent <- d[d$year == subsequent_year, , drop = FALSE]
  starter_f <- forecast_annual_f_std(file.path(run_dirs[[key]], "Report.sso"))
  if (!nrow(r_intermediate) || !nrow(r_advice) || !nrow(r_subsequent))
    stop("The configured forecast horizon does not contain all requested reporting years.")
  # Loop 3 is the native SS3 result with the input catch/F records applied.
  sumrow <- data.frame(
    scenario = key, multiplier = scenario_inputs[[key]]$multiplier,
    requested_reported_F = scenario_inputs[[key]]$input$requested_reported_F,
    applied_native_F_total = sum(scenario_inputs[[key]]$input$native_F_by_fleet),
    intermediate_year = intermediate_year, advice_year = advice_year,
    subsequent_year = subsequent_year,
    realized_reported_F_advice = mean(as.numeric(r_advice$ann_F), na.rm = TRUE),
    starter_F_std_advice = starter_f$F_std[match(advice_year, starter_f$year)],
    catch_intermediate = sum(as.numeric(r_intermediate$Total_Catch), na.rm = TRUE),
    catch_advice = sum(as.numeric(r_advice$Total_Catch), na.rm = TRUE),
    catch_subsequent = sum(as.numeric(r_subsequent$Total_Catch), na.rm = TRUE),
    SSB_intermediate = sum(as.numeric(r_intermediate$SpawnBio), na.rm = TRUE),
    SSB_advice = sum(as.numeric(r_advice$SpawnBio), na.rm = TRUE),
    SSB_subsequent = sum(as.numeric(r_subsequent$SpawnBio), na.rm = TRUE),
    recruitment_intermediate = sum(as.numeric(r_intermediate$recruitment_scaled), na.rm = TRUE),
    recruitment_advice = sum(as.numeric(r_advice$recruitment_scaled), na.rm = TRUE),
    SSB_advice_relative = mean(as.numeric(r_advice$ssb_relative), na.rm = TRUE),
    SSB_subsequent_relative = mean(as.numeric(r_subsequent$ssb_relative), na.rm = TRUE),
    F_advice_relative = mean(as.numeric(r_advice$f_relative), na.rm = TRUE)
  )
  for (j in seq_len(fleet_n)) {
    fleet <- sub("^F:_", "", fleet_f_cols[j])
    in_f <- scenario_inputs[[key]]$input$native_F_by_fleet[[fleet]] %||% NA_real_
    ccol <- paste0("dead(B):_", fleet)
    sumrow[[paste0("fleet_", fleet, "_native_apical_F")]] <- in_f
    sumrow[[paste0("fleet_", fleet, "_catch_intermediate")]] <- sum(as.numeric(r_intermediate[[ccol]]), na.rm = TRUE)
    sumrow[[paste0("fleet_", fleet, "_catch_advice")]] <- sum(as.numeric(r_advice[[ccol]]), na.rm = TRUE)
    sumrow[[paste0("fleet_", fleet, "_catch_subsequent")]] <- sum(as.numeric(r_subsequent[[ccol]]), na.rm = TRUE)
    fleet_rows[[length(fleet_rows) + 1L]] <- data.frame(
      scenario = key, multiplier = scenario_inputs[[key]]$multiplier,
      fleet = fleet, native_apical_F = in_f,
      realized_advice_F = mean(as.numeric(r_advice[[fleet_f_cols[j]]]), na.rm = TRUE),
      intermediate_year = intermediate_year, advice_year = advice_year,
      subsequent_year = subsequent_year,
      catch_intermediate = sum(as.numeric(r_intermediate[[ccol]]), na.rm = TRUE),
      catch_advice = sum(as.numeric(r_advice[[ccol]]), na.rm = TRUE),
      catch_subsequent = sum(as.numeric(r_subsequent[[ccol]]), na.rm = TRUE)
    )
  }
  table_rows[[length(table_rows) + 1L]] <- sumrow
}
scenario_table <- do.call(rbind, table_rows)
fleet_table <- do.call(rbind, fleet_rows)
paths <- do.call(rbind, forecast_paths)

dir.create(file.path(out_dir, "plots"), showWarnings = FALSE)
scenario_prefix <- switch(toupper(cfg$reference_point_basis), MSY = "FMSY",
  REGULATED_F30 = "Regulated F30", TARGET = "Ftarget", SPR = "FSPR")
scenario_labels <- setNames(paste0(scenario_prefix, " x ", scenario_table$multiplier), scenario_table$scenario)
scenario_labels[scenario_table$multiplier == 0] <- if (zero_F_epsilon == 0) "Exact zero (F = 0)" else
  paste0("Negligible fishing (F = ", format(zero_F_epsilon, scientific = FALSE, trim = TRUE), ")")
scenario_table$scenario_label <- unname(scenario_labels[scenario_table$scenario])
paths$scenario_label <- scenario_labels[paths$scenario]
if (identical(tolower(cfg$catch_units), "tonnes")) {
  bridge <- data.frame(scenario = scenario_table$scenario_label, year = endyr + 1L,
    requested_tonnes = sum(catch_rows$Obs),
    realised_tonnes = scenario_table$catch_intermediate)
  bridge$difference_tonnes <- bridge$realised_tonnes - bridge$requested_tonnes
  bridge$status <- ifelse(abs(bridge$difference_tonnes) <= 1e-6 * max(1, sum(catch_rows$Obs)),
    "matched within report precision", "different; inspect native catch tuning and restrictions")
  utils::write.csv(bridge, file.path(out_dir, "intermediate-catch-validation.csv"), row.names = FALSE)
}
utils::write.csv(scenario_table, file.path(out_dir, "scenario_comparison.csv"), row.names = FALSE)
utils::write.csv(fleet_table, file.path(out_dir, "fleet_scenario_details.csv"), row.names = FALSE)
utils::write.csv(paths, file.path(out_dir, "ss3_loop3_forecast_rows.csv"), row.names = FALSE)

scenario_reports <- lapply(run_dirs[names(scenario_inputs)], forecast_read_saved_model)
names(scenario_reports) <- unname(scenario_labels[names(scenario_reports)])
native_figures <- forecast_native_figures(
  scenario_reports = scenario_reports, historical_report = saved, forecast_rows = paths,
  reference_F = ref_final$F, reference_SSB = ssb_final$SSB,
  reference_F_label = ref_final$F_name, reference_SSB_label = ssb_final$SSB_name,
  start_year = max(min(history$year), endyr - cfg$plot_history_years + 1L),
  end_year = endyr + cfg$forecast_horizon, intermediate_year = endyr + 1L,
  f_units = cfg$f_units, ssb_units = cfg$ssb_units,
  catch_units = cfg$catch_units, recruitment_units = cfg$recruitment_units,
  recruitment_scale = cfg$recruitment_scale,
  scenario_labels = scenario_labels
)
native_table <- ss3diags2::ss3_fwdtable(native_figures$stocks, year = endyr + 2L)
wg_table <- forecast_working_group_table(
  scenario_rows = scenario_table, native_table = native_table,
  reference_SSB = ssb_final$SSB, reference_SSB_label = ssb_final$SSB_name,
  catch_units = cfg$catch_units, ssb_units = cfg$ssb_units, f_units = cfg$f_units,
  intermediate_year = intermediate_year, advice_year = advice_year,
  subsequent_year = subsequent_year
)
utils::write.csv(wg_table, file.path(out_dir, "working_group_catch_scenario_table.csv"), row.names = FALSE)
comparison_figures <- forecast_scenario_comparison_figures(
  scenario_table = scenario_table, reference_F = ref_final$F,
  f_reference_label = ref_final$F_name, f_units = cfg$f_units,
  catch_units = cfg$catch_units, ssb_units = cfg$ssb_units,
  intermediate_F = mean(paths$ann_F[paths$year == intermediate_year], na.rm = TRUE),
  intermediate_catch = mean(paths$Total_Catch[paths$year == intermediate_year], na.rm = TRUE),
  intermediate_SSB = mean(paths$SpawnBio[paths$year == advice_year], na.rm = TRUE),
  intermediate_year = intermediate_year, advice_year = advice_year,
  subsequent_year = subsequent_year
)
ggplot2::ggsave(file.path(out_dir, "plots", "historical_projected_four_panel.png"),
  native_figures$four_panel, width = 12, height = 8, dpi = 200)
ggplot2::ggsave(file.path(out_dir, "plots", "relative_biomass_fishing_mortality.png"),
  native_figures$relative, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(out_dir, "plots", "catch_vs_F_over_reference.png"),
  comparison_figures$catch_vs_F, width = 9, height = 7.5, dpi = 200)
ggplot2::ggsave(file.path(out_dir, "plots", "subsequent_SSB_vs_F_over_reference.png"),
  comparison_figures$subsequent_SSB_vs_F, width = 9, height = 7.5, dpi = 200)
ggplot2::ggsave(file.path(out_dir, "plots", "historical_projected_kobe.png"),
  native_figures$kobe, width = 9, height = 7, dpi = 200)

forecast_meta <- readLines(file.path(run_dirs[[cal_key]], "Forecast-report.sso"), warn = FALSE)
msy_proxy <- any(grepl("set_Fmsy=Fbtgt", forecast_meta, fixed = TRUE))
writeLines(c(
  paste("Selected F reference point:", cfg$reference_point_basis, ref_final$F_name, "=", ref_final$F, cfg$f_units),
  paste("Selected SSB denominator:", cfg$ssb_reference_point_basis, ssb_final$SSB_name, "=", ssb_final$SSB, cfg$ssb_units),
  paste("Saved SS3 MSY definition uses target proxy:", msy_proxy),
  "Reference-point values are read from the saved model's derived quantities after a historical reproduction check.",
  paste("SS3 F reporting definition:", forecast_f_reporting_definition(starter_resolution$path)$description),
  paste("Scenario F ratios use final annual SS3 ann_F divided by", ref_final$F_name,
    ". The technical comparison retains starter F_std separately."),
  "The starter-defined F_std measure is a separate SS3 reporting quantity, with its own option and units recorded in technical_summary.txt.",
  "Native forecast F inputs use apical F; scenario allocations preserve terminal fleet and seasonal apical proportions."
), file.path(out_dir, "reference_point_basis.txt"))

forecast_input_lines <- readLines(file.path(run_dirs[[cal_key]], "forecast.ss"), warn = FALSE)
recruitment_settings <- c(
  first_stochastic_recruitment_loop = forecast_input_scalar(forecast_input_lines, "First_forecast_loop_with_stochastic_recruitment"),
  recruitment_option = forecast_input_scalar(forecast_input_lines, "Forecast_recruitment"),
  recruitment_value = forecast_input_scalar(forecast_input_lines, "value is ignored"),
  first_year_for_caps_and_allocations = forecast_input_scalar(forecast_input_lines, "FirstYear_for_caps_and_allocations"),
  implementation_error_sd = forecast_input_scalar(forecast_input_lines, "stddev_of_log_catch_ratio")
)
f_reporting <- forecast_f_reporting_definition(starter_resolution$path)
f_reporting_text <- paste0("option ", f_reporting$option, ": ", f_reporting$description,
  " (", f_reporting$unit, ")",
  if (!is.null(f_reporting$age_range)) paste0("; ages ", paste(f_reporting$age_range, collapse = "–")) else "")
writeLines(c(
  paste("StockPilot deterministic single-model forecast pilot:", cfg$stock_name),
  paste("Historical end year:", endyr),
  paste("Reference basis:", cfg$reference_point_basis, "(F =", ref_final$F, cfg$f_units, ")"),
  paste("SSB denominator:", cfg$ssb_reference_point_basis, "(SSB =", ssb_final$SSB, cfg$ssb_units, ")"),
  paste("SS3 F_std reporting definition:", f_reporting_text),
  paste("Terminal SS3 F_std:", allocation$terminal_reported_F, f_reporting$unit),
  paste("Terminal apical F sum:", sum(allocation$fleet_apical)),
  paste("Terminal apical-F total / F_std ratio (not a unit conversion):", allocation$apical_per_reported_F),
  "Scenario inputs use native apical F. Reported annual fishing mortality is tracked separately.",
  "Scenario multipliers are applied to native apical F. Reported F ratios describe achieved annual F.",
  paste("Nominal zero scenario: absolute native apical F =", zero_F_epsilon,
    "after the intermediate catch year."),
  "Reference-point metadata: see reference_point_basis.txt and Forecast-report.sso.",
  paste(intermediate_year, "uses fixed terminal catch; scenario F is applied in", advice_year,
    "and held through", subsequent_year, "."),
  paste("Native forecast.ss recruitment and catch settings:", paste(names(recruitment_settings), recruitment_settings, collapse = "; ")),
  paste(advice_year, "spawning biomass is recorded before", advice_year,
    "fishing;", subsequent_year, "spawning biomass is recorded before", subsequent_year,
    "fishing and reflects the scenario F applied in", advice_year, "."),
  "All forecast scenarios are deterministic. No advice, risk analysis, or stock-status interpretation is generated."
), file.path(out_dir, "technical_summary.txt"))
writeLines(capture.output(str(list(
  stock = cfg$stock_name, reference_point_basis = cfg$reference_point_basis,
  ssb_reference_point_basis = cfg$ssb_reference_point_basis,
  multipliers = cfg$multipliers, zero_F_epsilon = zero_F_epsilon,
  years = seq.int(endyr + 1L, endyr + cfg$forecast_horizon),
  internal_model_horizon = forecast_horizon_resolution$model_horizon,
  saved_parameter_schema_horizon = forecast_horizon_resolution$saved_parameter_schema_horizon,
  forecast_horizon_source = forecast_horizon_resolution$source,
  effective_starter_source = starter_resolution$kind,
  effective_starter_ss3_version = starter_resolution$ss3_version,
  recruitment_settings = recruitment_settings
))), file.path(out_dir, "resolved_configuration.txt"))
cat("Forecast outputs written to ", out_dir, "\n")
