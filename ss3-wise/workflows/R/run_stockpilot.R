# Operational dispatcher for the shared, saved-output-first StockPilot workflow.
# It never runs the assessment fit or retrospectives implicitly. Forecast execution is opt-in.
stockpilot_forecasts_required_by_presentation_mode <- function(content_mode,
                                                               custom_selection = NULL,
                                                               custom_selection_path = NULL) {
  mode <- tolower(as.character(content_mode[[1L]] %||% "full"))
  if (mode %in% c("full", "standard")) return(TRUE)
  if (mode != "custom") return(FALSE)
  selected_values <- character()
  if (is.list(custom_selection)) {
    selected_values <- unlist(custom_selection[c("topics", "families", "slide_ids",
      "slide_id", "ids")], use.names = FALSE)
  }
  if (!is.null(custom_selection_path) && length(custom_selection_path) == 1L &&
      file.exists(custom_selection_path)) {
    selection <- tryCatch(utils::read.csv(custom_selection_path,
      stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
    if (is.data.frame(selection) && nrow(selection)) {
      keep <- if ("selected" %in% names(selection))
        tolower(as.character(selection$selected)) %in% c("true", "1", "yes") else
        rep(TRUE, nrow(selection))
      selected_values <- c(selected_values,
        as.character(selection$slide_id[keep] %||% character()),
        as.character(selection$family_id[keep] %||% character()),
        as.character(selection$topic[keep] %||% character()))
    }
  }
  selected_values <- tolower(as.character(selected_values))
  any(grepl("forecast", selected_values, fixed = TRUE) |
        selected_values %in% c("forecasts", "forecast"))
}

stockpilot_run <- function(assessment_dir, output_dir, stock_name = NULL,
                           modules = "review", bundle_file = NULL,
                           diagnostic_output_dir = NULL, config = list(),
                           mode = c("operational", "development"), force = FALSE) {
  mode <- match.arg(mode)
  allowed <- c("review", "process_error", "reference_points", "fishing_impact",
    "forecasts", "presentation", "report")
  if (!length(modules) || any(!modules %in% allowed))
    stop("modules must be selected from: ", paste(allowed, collapse = ", "))
  if (is.null(stock_name)) stock_name <- basename(normalizePath(assessment_dir))
  if ("presentation" %in% modules) {
    opts <- config[["presentation"]]
    output <- if (is.null(config$presentation_output)) "modular" else config$presentation_output
    if (!identical(output, "modular")) stop("Only modular presentation output is supported.")
    if (output == "modular") {
      view <- match.arg(tolower(if (is.null(opts$content_mode)) "full" else opts$content_mode),
        c("full", "standard", "custom"))
      if (is.null(opts$hierarchical_output_path))
        opts$hierarchical_output_path <- file.path(output_dir, paste0("StockPilot-", view, ".html"))
      # The catalogue selects content after assembly. Keep every applicable
      # fishing-impact figure in the shared linear source.
      if (is.null(opts$presentation_mode)) opts$presentation_mode <- "extended"
    } else {
      opts$hierarchical_output_path <- NULL
    }
    config$presentation <- if (is.null(opts)) list() else opts
  }
  source("ss3-wise/workflows/R/path_management.R")
  ss3_assert_output_root_budget(output_dir, reserve_characters = 80L)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop("Could not create output_dir.")
  pipeline_started <- proc.time()[["elapsed"]]
  timing_started <- pipeline_started
  source("ss3-wise/workflows/R/cache.R")
  source("ss3-wise/workflows/R/load_workflows.R")
  ss3_load_workflows(envir = environment())
  log <- data.frame(component = character(), item = character(), status = character(), seconds = numeric(),
    detail = character(), stringsAsFactors = FALSE)
  log_scalar <- function(x, fallback = "") {
    if (is.null(x) || !length(x)) return(fallback)
    z <- as.character(x)
    z <- z[!is.na(z)]
    if (!length(z)) return(fallback)
    paste(z, collapse = "; ")
  }
  record <- function(component, status, start, detail = "", item = stock_name) log <<- rbind(log,
    data.frame(component = log_scalar(component, "unknown"), item = log_scalar(item, stock_name),
      status = log_scalar(status, "unknown"),
      seconds = unname(proc.time()[["elapsed"]] - start), detail = log_scalar(detail, ""),
      stringsAsFactors = FALSE))
  record_state <- function(component, status, detail = "", item = stock_name) log <<- rbind(log,
    data.frame(component = log_scalar(component, "unknown"), item = log_scalar(item, stock_name),
      status = log_scalar(status, "unknown"), seconds = NA_real_,
      detail = log_scalar(detail, ""), stringsAsFactors = FALSE))
  append_timing_file <- function(path) {
    if (!is.null(path) && file.exists(path)) {
      z <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE), error = function(e) NULL)
      if (is.data.frame(z) && nrow(z)) {
        z$item <- if ("item" %in% names(z)) z$item else if ("model" %in% names(z)) z$model else stock_name
        z$detail <- if ("detail" %in% names(z)) z$detail else ""
        z <- z[, c("component", "item", "status", "elapsed_seconds", "detail"), drop = FALSE]
        names(z)[names(z) == "elapsed_seconds"] <- "seconds"
        log <<- rbind(log, z)
      }
    }
    invisible(NULL)
  }
  record("model_discovery_and_configuration", "resolved", timing_started,
    paste("Assessment directory:", normalizePath(assessment_dir, winslash = "/")))
  record_state("ss3_estimation", "not_run",
    "Saved-output review does not execute assessment estimation.")
  record_state("retrospective_execution", "not_run",
    "Saved-output review reads existing peels only.")

  if ("review" %in% modules) {
    bundle_file <- file.path(output_dir, "assessment-review-data.rds")
    review_dir <- file.path(output_dir, "review")
    timing_started <- proc.time()[["elapsed"]]
    review_options <- config$review %||% list()
    life_history_settings <- config$life_history %||% list()
    review_options$life_history_settings <- life_history_settings
    config$review <- review_options
    # The main assessment and its saved peels both determine the review.
    # Fingerprinting only the retrospective subdirectory misses changes to the fit.
    fingerprint_dir <- normalizePath(assessment_dir, winslash = "/", mustWork = TRUE)
    external_retro_key <- NULL
    if (!is.null(review_options$retrospective_dir) && nzchar(review_options$retrospective_dir)) {
      candidate <- normalizePath(file.path(assessment_dir, review_options$retrospective_dir),
        winslash = "/", mustWork = FALSE)
      if (dir.exists(candidate) && !startsWith(tolower(paste0(candidate, "/")),
          tolower(paste0(fingerprint_dir, "/")))) {
        external_retro_key <- ss3_cache_fingerprint(candidate, packages = character())$key
      }
    }
    key <- ss3_cache_fingerprint(fingerprint_dir,
      configuration = list(stock_name = stock_name, review = config$review,
        life_history = life_history_settings, external_retro_key = external_retro_key),
      code_files = c("ss3-wise/workflows/R/review.R", "ss3-wise/workflows/R/diagnostics.R",
        "ss3-wise/workflows/R/assessment.R", "ss3-wise/workflows/R/multimodel.R",
        "ss3-wise/workflows/R/trajectories.R", "ss3-wise/workflows/R/load_workflows.R",
        "ss3-wise/workflows/R/life_history.R"))
    manifest <- file.path(output_dir, "review-cache-manifest.rds")
    cached <- !force && file.exists(bundle_file) && file.exists(manifest) &&
      identical(tryCatch(readRDS(manifest)$key, error = function(e) NULL), key$key)
    record("input_fingerprint_and_cache_lookup", if (cached) "hit" else "miss", timing_started,
      paste(nrow(key$metadata$files), "saved-input/output files fingerprinted"))
    started <- proc.time()[["elapsed"]]
    if (!cached) {
      opts <- review_options
      do.call(ss3_review_assessment, c(list(assessment_dir = assessment_dir,
        output_dir = review_dir, assessment_id = stock_name, render_html = FALSE), opts))
      candidate <- file.path(review_dir, "assessment-review-data.rds")
      if (!file.exists(candidate)) stop("Review did not create its expected analytical bundle.")
      if (!file.copy(candidate, bundle_file, overwrite = TRUE)) stop("Could not save the reusable analytical bundle.")
      saveRDS(list(key = key$key, fingerprint = key$metadata), manifest)
      append_timing_file(file.path(review_dir, "stockpilot-review-component-timing.csv"))
    }
    bundle <- readRDS(bundle_file)
    life <- ss3_resolve_longevity(life_history_settings, parsed = bundle$saved$parsed)
    if ("rho_range" %in% names(config$review) && !is.null(config$review$rho_range)) {
      life$rho_range <- config$review$rho_range
      life$analyst_override <- TRUE
      life$source <- paste(life$source, "Explicit retrospective rho-range override", sep = "; ")
    }
    screened_scorecard <- ss3_apply_mohn_rho_screen(bundle$scorecard, life$rho_range)
    review_changed <- !identical(bundle$life_history, life) ||
      !identical(bundle$scorecard, screened_scorecard)
    if (review_changed) {
      bundle$life_history <- life
      bundle$scorecard <- screened_scorecard
      saveRDS(bundle, bundle_file, version = 3L)
    }
    if (review_changed || !file.exists(file.path(output_dir, "life-history-classification.csv")))
      utils::write.csv(data.frame(classification = life$classification,
      maximum_age = life$maximum_age, source = life$source,
      analyst_override = life$analyst_override,
      rho_lower = if (length(life$rho_range)) life$rho_range[[1L]] else NA_real_,
      rho_upper = if (length(life$rho_range)) life$rho_range[[2L]] else NA_real_),
      file.path(output_dir, "life-history-classification.csv"), row.names = FALSE)
    if (review_changed && file.exists(file.path(review_dir, "screening-scorecard.csv")))
      utils::write.csv(bundle$scorecard, file.path(review_dir, "screening-scorecard.csv"), row.names = FALSE)
    record("review", if (cached) "reused" else "calculated", started, bundle_file)
    if (is.null(diagnostic_output_dir)) diagnostic_output_dir <- review_dir
  }
  if (is.null(bundle_file) || !file.exists(bundle_file))
    stop("A validated analytical bundle is required for selected output modules.")
  if (any(c("process_error", "reference_points", "fishing_impact") %in% modules)) {
    local_bundle <- file.path(output_dir, "assessment-review-data.rds")
    if (normalizePath(bundle_file, winslash = "/") != normalizePath(local_bundle, winslash = "/", mustWork = FALSE)) {
      if (!file.copy(bundle_file, local_bundle, overwrite = TRUE)) stop("Could not stage the analytical bundle.")
      bundle_file <- local_bundle
    }
  }

  if ("process_error" %in% modules) {
    started <- proc.time()[["elapsed"]]
    bundle <- readRDS(bundle_file)
    if (is.null(bundle$saved$parsed)) stop("Process-error analysis requires a parsed saved assessment.")
    view_dir <- file.path(output_dir, "process-error")
    dir.create(view_dir, recursive = TRUE, showWarnings = FALSE)
    if (!is.null(diagnostic_output_dir) && dir.exists(diagnostic_output_dir) &&
        normalizePath(diagnostic_output_dir) != normalizePath(view_dir)) {
      files <- list.files(diagnostic_output_dir, full.names = TRUE, recursive = FALSE)
      files <- files[!dir.exists(files)]
      if (length(files)) file.copy(files, view_dir, overwrite = FALSE)
    }
    workflow_reference <- config$presentation$diagnostic_config$workflow_options$reference_points
    if (is.null(workflow_reference)) workflow_reference <- tryCatch(
      ss3_workflow_options()$reference_points, error = function(e) list())
    configured_reference <- config$regulated_reference_options %||% list()
    reference_options <- list(
      biology_window_years = workflow_reference$regulated_biology_window_years %||% 5L,
      recruitment_window_years = workflow_reference$regulated_recruitment_window_years %||% 15L,
      dynamic_B0_years = workflow_reference$regulated_dynamic_B0_years %||% 3L,
      estimator = workflow_reference$regulated_recruitment_estimator %||%
        "Lognormal bias-corrected mean",
      target_fraction = workflow_reference$regulated_biomass_target_fraction %||% 0.30)
    reference_options <- modifyList(reference_options, configured_reference)
    if (!is.null(config$regulated_reference_point_file) && file.exists(config$regulated_reference_point_file)) {
      candidate_reference <- ss3_read_regulated_dynamic_reference(
        config$regulated_reference_point_file, parsed = bundle$saved$parsed)
      reference_options <- candidate_reference$configuration
    }
    screen <- ss3_process_error(bundle$saved$parsed, assessment_dir, view_dir,
      settings = config$process_error %||% list(), reference_options = reference_options, force = force)
    bundle$process_error <- screen$value
    # Native Dynamic B0 is a saved SS3 output, not a new reference-point
    # search. Extract it from the saved report when the newly built review
    # bundle does not already carry the dimension-validated trajectory; this
    # keeps the conditional reference-point history slide available in a
    # fresh-cache run without executing SS3 or calculating regulated F.
    if (is.null(bundle$native_dynamic_b0$data) &&
        exists("ss3_native_dynamic_b0", mode = "function")) {
      native_started <- proc.time()[["elapsed"]]
      native <- tryCatch(ss3_native_dynamic_b0(bundle$saved$parsed, assessment_dir),
        error = identity)
      if (!inherits(native, "error")) {
        bundle$native_dynamic_b0 <- native
        record("native_dynamic_B0_saved_output_extraction", "available", native_started,
          native$source %||% "Saved SS3 no-fishing quantities")
      } else {
        record("native_dynamic_B0_saved_output_extraction", "unavailable", native_started,
          conditionMessage(native))
      }
    }
    # Keep configured window metadata with the analytical bundle even when
    # reference-point calculations were not selected. This supports accurate
    # process-screen and calendar-period reporting without triggering a
    # reference-point calculation.
    bundle$reference_options <- reference_options
    saveRDS(bundle, bundle_file, version = 3L)
    diagnostic_output_dir <- view_dir
    record("process_error_and_regime_screen", screen$status, started, view_dir)
  } else record_state("process_error_and_regime_screen", "not_selected")

  if ("reference_points" %in% modules) {
    artifact <- config$regulated_reference_point_file
    started <- proc.time()[["elapsed"]]
    bundle <- readRDS(bundle_file)
    regulated_expected <- modifyList(list(biology_window_years = 5L, recruitment_window_years = 15L,
      dynamic_B0_years = 3L, estimator = "Lognormal bias-corrected mean", target_fraction = 0.30),
      config$regulated_reference_options %||% list())
    native <- ss3_native_dynamic_b0(bundle$saved$parsed, assessment_dir)
    bundle$native_dynamic_b0 <- native
    bundle$reference_options <- regulated_expected
    saveRDS(bundle, bundle_file, version = 3L)
    artifact_compatibility <- NULL
    if (!is.null(artifact) && file.exists(artifact)) {
      artifact_compatibility <- tryCatch({
        ref_check <- ss3_read_regulated_dynamic_reference(artifact,
          options = regulated_expected, parsed = bundle$saved$parsed)
        ref_check$assessment_compatibility
      }, error = identity)
      if (inherits(artifact_compatibility, "error")) {
        record("regulated_reference_artifact_compatibility", "rejected", started,
          conditionMessage(artifact_compatibility))
        artifact <- NULL
      }
    }
    if (is.null(artifact) || !file.exists(artifact)) {
      parsed <- bundle$saved$parsed
      if (is.null(parsed)) stop("reference_points requires a parsed saved SS3 output.")
      artifact <- file.path(output_dir, "regulated-dynamic-reference-artifact.rds")
      result <- tryCatch(ss3_calculate_regulated_dynamic_reference(parsed, assessment_dir,
        options = config$regulated_reference_options %||% list(),
        output_file = artifact, cache_dir = file.path(output_dir, "cache"), force = force), error = identity)
      if (inherits(result, "error")) {
        status <- ss3_regulated_reference_status(list(status = "unavailable",
          reason = conditionMessage(result)))
        record("regulated_dynamic_B0_and_matched_F30",
          status$classification %||% "calculation_error", started, status$reason)
        bundle$regulated_reference_status <- status
        saveRDS(bundle, bundle_file, version = 3L)
        artifact <- NULL
      } else {
        record("regulated_dynamic_B0_and_matched_F30", result$cache_status %||% "calculated",
          started, paste(artifact, "F=0 error %:", signif(result$validation$max_abs_F0_SSB_difference_percent, 5)))
        config$regulated_reference_point_file <- artifact
        bundle$regulated_reference_status <- list(status = "available", reason = "Validated regulated reference artifact is available.")
      }
    } else {
      artifact <- normalizePath(artifact, winslash = "/")
      record("regulated_dynamic_reference_artifact", "reused", started, artifact)
      bundle$regulated_reference_status <- list(status = "available", reason = "Compatible saved regulated reference artifact was reused.")
    }
    bundle$reference_point_artifact <- artifact
    reference <- if (!is.null(artifact)) readRDS(artifact) else NULL
    calendar_reference <- reference %||% list(configuration = bundle$reference_options,
      trajectory = ss3_saved_time_years(bundle$saved$parsed))
    bundle$reference_calendar <- ss3_reference_calendar(calendar_reference,
      fixed_biology = isTRUE(bundle$process_error$fixed_biology),
      parsed = bundle$saved$parsed)
    saveRDS(bundle, bundle_file, version = 3L)
    record("reference_point_artifact_attachment",
      if (is.null(bundle$reference_point_artifact)) "unavailable" else "attached", started,
      bundle$reference_point_artifact %||% "No validated regulated artifact is available.")
  }
  if (!("reference_points" %in% modules)) {
    record_state("native_reference_point_extraction", "not_selected",
      "No reference-point module was selected; no calculations were run.")
    record_state("regulated_dynamic_B0", "not_selected",
      "No regulated dynamic reference-point calculation was requested.")
    record_state("matched_F_reference_search", "not_selected",
      "No matched F reference-point search was requested.")
  }
  if ("fishing_impact" %in% modules) {
    started <- proc.time()[["elapsed"]]
    bundle <- readRDS(bundle_file)
    parsed <- ss3_extract_saved_parsed(bundle)
    if (is.null(parsed)) stop("Fishing-impact analysis requires parsed saved SS3 outputs.")
    units <- ss3_resolve_units(parsed, overrides = config$unit_overrides, bundle = bundle)
    impact <- ss3_fishing_impact_calculate(parsed, assessment_dir,
      cache_dir = file.path(output_dir, "cache"),
      output_dir = file.path(output_dir, "fishing-impact"),
      spawning_unit = units$labels$spawning_output, force = force)
    bundle$fishing_impact <- impact
    saveRDS(bundle, bundle_file, version = 3L)
    record("fishing_impact", impact$cache_status, started,
      paste(impact$method, "cache", impact$cache_key,
        "no-fishing/native Dynamic B0 maximum relative difference",
        signif(impact$validation$no_fishing_vs_native_dynamic_b0_max_relative_difference, 5)))
  } else record_state("fishing_impact", "not_selected",
    "No fishing-impact analysis was selected; no counterfactual was calculated.")
  map_result <- NULL
  if (any(c("presentation", "report") %in% modules)) {
    map_started <- proc.time()[["elapsed"]]
    # Presentation-only runs may enter without the local `bundle` object
    # created by review/reference-point modules. Read the supplied saved
    # bundle explicitly before resolving a verified stock-area polygon.
    map_bundle <- readRDS(bundle_file)
    geography <- config$geography %||% NULL
    map_caption <- if (is.list(geography)) geography$caption %||% NULL else NULL
    if (is.list(geography) && length(geography)) {
      map_cache <- file.path(output_dir, "geography-cache")
      if (!is.null(geography$database_root) && nzchar(as.character(geography$database_root))) {
        map_result <- tryCatch(ss3_database_stock_area_map(
          assessment_dir = assessment_dir, parsed = map_bundle$saved$parsed,
          database_root = geography$database_root, cache_dir = map_cache,
          coastline_file = geography$coastline_file %||% NULL,
          coastline_layer = geography$coastline_layer %||% "ne_10m_land",
          expected_stock_name = stock_name, stock_code = geography$stock_code), error = function(e)
            list(status = "calculation_error", reason = conditionMessage(e),
              stock_id = NA_character_, output_file = NA_character_, cache_status = "error"))
        if (is.null(map_caption) && !is.null(map_result$caption)) map_caption <- map_result$caption
      } else {
        map_settings <- geography[setdiff(names(geography), "caption")]
        map_args <- modifyList(list(stock_id = NULL, registry_file = NULL,
          geometry_file = NULL, coastline_file = NULL,
          cache_dir = map_cache), map_settings)
        map_result <- tryCatch(do.call(ss3_cached_stock_area_map, map_args),
          error = function(e) list(status = "calculation_error", reason = conditionMessage(e),
            stock_id = map_args$stock_id, output_file = NA_character_, cache_status = "error"))
      }
    } else {
      configured <- config$presentation$distribution_map_path %||%
        config$report$distribution_map_path %||% NULL
      map_id <- config$presentation$distribution_map_id %||% config$report$distribution_map_id %||% NA_character_
      verified <- isTRUE(config$distribution_map_verified) && !is.null(configured) && file.exists(configured)
      map_result <- list(status = if (verified) "available" else "unavailable",
        reason = if (verified) "Existing map path was explicitly marked as externally verified." else
          "No verified geographical stock configuration was supplied; no distribution map was inferred.",
        stock_id = map_id, output_file = if (verified) normalizePath(configured, winslash = "/") else NA_character_,
        cache_status = "not_configured")
    }
    map_status_file <- file.path(output_dir, "distribution-map-availability.csv")
    map_record <- data.frame(status = as.character(map_result$status %||% "unavailable"),
      reason = as.character(map_result$reason %||% "No reason recorded."),
      stock_id = as.character(map_result$stock_id %||% NA_character_),
      output_file = as.character(map_result$output_file %||% NA_character_),
      cache_status = as.character(map_result$cache_status %||% "not_configured"),
      source_layer = as.character(map_result$source_layer %||% NA_character_),
      stock_name = as.character(map_result$stock_name %||% NA_character_),
      scientific_name = as.character(map_result$scientific_name %||% NA_character_),
      source_registry = as.character(map_result$database_registry %||% NA_character_),
      is_proxy = as.logical(map_result$is_proxy %||% NA),
      assessment_identity = as.character(map_result$assessment_identity %||% NA_character_),
      stringsAsFactors = FALSE)
    utils::write.csv(map_record, map_status_file, row.names = FALSE, na = "")
    if (identical(map_result$status, "available")) {
      if ("presentation" %in% modules) {
        config$presentation <- config$presentation %||% list()
        config$presentation$distribution_map_path <- map_result$output_file
        config$presentation$distribution_map_id <- map_result$stock_id
        if (is.null(config$presentation$distribution_map_caption) && !is.null(map_caption))
          config$presentation$distribution_map_caption <- map_caption
      }
      if ("report" %in% modules) {
        config$report <- config$report %||% list()
        config$report$distribution_map_path <- map_result$output_file
        config$report$distribution_map_id <- map_result$stock_id
        if (is.null(config$report$distribution_map_caption) && !is.null(map_caption))
          config$report$distribution_map_caption <- map_caption
      }
    }
    record("stock_distribution_map", if (identical(map_result$status, "available"))
      paste0("available_", map_result$cache_status %||% "configured") else map_result$status %||% "unavailable",
      map_started, paste(map_result$reason %||% "", map_status_file))
  }
  if ("forecasts" %in% modules) {
    rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    forecast_options <- config$forecast_options %||% list()
    forecast_root <- file.path(output_dir, "forecasts")
    deterministic_dir <- file.path(forecast_root, "deterministic")
    stochastic_dir <- file.path(forecast_root, "stochastic")
    dir.create(forecast_root, recursive = TRUE, showWarnings = FALSE)
    parameter_file <- forecast_options$saved_parameter_file %||% file.path(assessment_dir, "ss3.par")
    if (!file.exists(parameter_file)) stop("Forecasts require a saved fitted SS3 parameter file; no model fit will be started.")
    regulated_file <- config$regulated_reference_point_file
    analysis_bundle <- readRDS(bundle_file)
    parsed_for_units <- ss3_extract_saved_parsed(analysis_bundle)
    if (identical(toupper(forecast_options$reference_point_basis), "REGULATED_B30") ||
        identical(toupper(forecast_options$ssb_reference_point_basis), "REGULATED_F30"))
      stop("Use REGULATED_F30 for fishing mortality and REGULATED_B30 for biomass.")
    needs_regulated <- identical(forecast_options$biomass_threshold_basis, "regulated_dynamic_B0") ||
      identical(toupper(forecast_options$reference_point_basis), "REGULATED_F30") ||
      identical(toupper(forecast_options$ssb_reference_point_basis), "REGULATED_B30")
    regulated <- if (needs_regulated)
      ss3_read_regulated_dynamic_reference(regulated_file, parsed = parsed_for_units)
    if (needs_regulated && is.null(regulated))
      stop("The selected regulated forecast references require a compatible saved artifact.")
    regulated_summary <- if (needs_regulated) regulated$summary
    if (needs_regulated) {
      if (is.null(regulated_summary$B0_value)) regulated_summary$B0_value <- regulated_summary$B0_tonnes
      if (is.null(regulated_summary$B30_value)) regulated_summary$B30_value <- regulated_summary$B30_tonnes
    }
    resolved_units <- ss3_resolve_units(parsed_for_units, overrides = config$unit_overrides,
      bundle = analysis_bundle)
    forecast_unit_labels <- resolved_units$labels
    forecast_recruitment_scale <- if (is.finite(resolved_units$display_factors[["recruitment"]]) &&
      resolved_units$display_factors[["recruitment"]] > 0) 1 / resolved_units$display_factors[["recruitment"]] else 1
    fcfg <- modifyList(list(
      stock_name = stock_name, model_dir = normalizePath(assessment_dir, winslash = "/"),
      output_dir = normalizePath(deterministic_dir, winslash = "/", mustWork = FALSE),
      stochastic_output_dir = normalizePath(stochastic_dir, winslash = "/", mustWork = FALSE),
      saved_parameter_file = normalizePath(parameter_file, winslash = "/", mustWork = TRUE),
      fitted_control_file = NULL,
      executable = if (file.exists(file.path(assessment_dir, "ss3.exe")))
        file.path(assessment_dir, "ss3.exe") else NULL,
      forecast_horizon = 3L, plot_history_years = 20L,
      reference_point_basis = "MSY", ssb_reference_point_basis = "MSY",
      multipliers = seq(0, 1.4, by = 0.2),
      zero_F_epsilon = 0.001,
      catch_units = forecast_unit_labels$catch, ssb_units = forecast_unit_labels$spawning_output,
      recruitment_units = forecast_unit_labels$recruitment, recruitment_scale = forecast_recruitment_scale,
      f_units = forecast_unit_labels$fishing_mortality, history_tolerance_relative = 0.001,
      forecast_method = "stochastic", stochastic_simulations = 1000L,
      stochastic_seed = 20261211L, stochastic_interval = c(0.025, 0.975),
      stochastic_common_random_numbers = TRUE, stochastic_uncertainty_method = "joint_mvln",
      forecast_workers = 2L, stochastic_hessian = TRUE,
      biomass_threshold_basis = "equilibrium_B0", blim_fraction = 0.15,
      btarget_fraction = 0.30, dynamic_B0_years = 3L,
      explicit_Blim = NULL, explicit_Btarget = NULL,
      regulated_reference = regulated_summary,
      regulated_dynamic_B0_value = if (needs_regulated) as.numeric(regulated_summary$B0_value) else NULL,
      r_library_paths = .libPaths()), forecast_options)
    forecast_config <- config$forecast_config
    if (is.null(forecast_config) || !file.exists(forecast_config)) {
      forecast_config <- file.path(forecast_root, "resolved-forecast-config.R")
      dput(fcfg, file = forecast_config, control = "all")
    }
    forecast_options <- source(forecast_config)$value
    deterministic_runner <- config$deterministic_forecast_runner %||% "ss3-wise/forecast/run_forecasts.R"
    stochastic_runner <- config$stochastic_forecast_runner %||% "ss3-wise/forecast/run_stochastic_forecasts.R"
    forecast_method <- tolower(as.character(forecast_options$forecast_method %||% "stochastic"))
    if (length(forecast_method) != 1L || !forecast_method %in% c("deterministic", "stochastic"))
      stop("forecast_method must be deterministic or stochastic.")
    runner_specs <- list(c("deterministic_forecasts", deterministic_runner))
    if (identical(forecast_method, "stochastic")) {
      runner_specs[[length(runner_specs) + 1L]] <- c("stochastic_forecasts", stochastic_runner)
    }
    for (spec in runner_specs) {
      runner_started <- proc.time()[["elapsed"]]
      status <- system2(rscript, c(shQuote(spec[[2L]]), shQuote(forecast_config)),
        stdout = TRUE, stderr = TRUE)
      code <- attr(status, "status") %||% 0L
      if (code != 0L) stop(spec[[1L]], " failed (", code, "): ", paste(status, collapse = "\n"))
      record(spec[[1L]], "executed", runner_started, forecast_config)
    }
    if (identical(forecast_method, "deterministic")) {
      record_state("stochastic_forecasts", "not_selected",
        "Deterministic-only validation was requested; stochastic simulations were not launched.")
      config$forecast_output_dir <- forecast_options$output_dir
    } else {
      config$forecast_output_dir <- forecast_options$stochastic_output_dir
    }
  } else {
    record_state("forecast_scenario_execution", "not_selected",
      "No forecast module was selected; no scenario process was launched.")
    record_state("stochastic_uncertainty_calculation", "not_selected",
      "No stochastic forecast calculations were requested.")
  }
  if ("presentation" %in% modules) {
    started <- proc.time()[["elapsed"]]
    source("ss3-wise/presentation/render_assessment_presentation.R")
    source("ss3-wise/workflows/R/quarto_discovery.R")
    presentation_options <- config$presentation %||% list()
    content_mode <- match.arg(tolower(presentation_options$content_mode %||% "full"),
      c("full", "standard", "custom"))
    custom_selection <- presentation_options$custom_selection
    custom_selection_path <- presentation_options$custom_selection_path
    forecasts_required <- stockpilot_forecasts_required_by_presentation_mode(
      content_mode, custom_selection, custom_selection_path)
    if (forecasts_required) {
      if (is.null(presentation_options$diagnostic_config)) {
        source("ss3-wise/workflows/R/diagnostic_config.R")
        presentation_options$diagnostic_config <- ss3_diagnostic_config("extended")
      }
      if (is.null(presentation_options$diagnostic_config$outputs))
        presentation_options$diagnostic_config$outputs <- list()
      presentation_options$diagnostic_config$outputs$forecasts <- TRUE
    }
    presentation_options$content_mode <- NULL
    presentation_options$custom_selection <- NULL
    presentation_options$custom_selection_path <- NULL
    if (is.null(presentation_options$introduction_asset_dir))
      presentation_options$introduction_asset_dir <- "ss3-wise/presentation/assets/architecture"
    if ("forecasts" %in% modules && is.null(presentation_options$diagnostic_config)) {
      source("ss3-wise/workflows/R/diagnostic_config.R")
      presentation_options$diagnostic_config <- ss3_diagnostic_config("standard",
        workflow_options = list(outputs = list(forecasts = TRUE)))
    }
    hierarchy_output_path <- presentation_options$hierarchical_output_path
    linear_output_path <- presentation_options$linear_output_path
    if (!is.null(linear_output_path)) {
      if (is.null(hierarchy_output_path) || !file.exists(linear_output_path))
        stop("Supply an existing linear source for modular output only.")
      prior <- utils::read.csv(file.path(dirname(linear_output_path), "presentation-manifest.csv"),
        stringsAsFactors = FALSE)
      matches <- which(prior$stock_name == stock_name &
        prior$source_bundle_md5 == unname(tools::md5sum(bundle_file)) &
        prior$presentation_md5 == unname(tools::md5sum(linear_output_path)))
      if (!length(matches)) stop("Linear source does not match the saved bundle and presentation manifest.")
      presentation_options$presentation_mode <- prior$presentation_mode[tail(matches, 1L)]
    }
    presentation_options$linear_output_path <- NULL
    presentation_options$hierarchical_output_path <- NULL
    ss3_assert_safe_path(file.path(output_dir, "presentation", "assessment-presentation.html"),
      "Final linear presentation destination")
    if (!is.null(hierarchy_output_path)) ss3_assert_safe_path(hierarchy_output_path,
      "Final hierarchical presentation destination")
    args <- modifyList(list(data_file = bundle_file,
      output_dir = file.path(output_dir, "presentation"),
      assessment_label = stock_name, stock_name = stock_name,
      diagnostic_output_dir = diagnostic_output_dir,
      navigation_layout = "linear"), presentation_options)
    configured_quarto <- args$quarto_bin %||% config$quarto_bin %||% NULL
    resolved_quarto <- tryCatch(ss3_resolve_quarto_path(configured_quarto,
      required = FALSE, verify = TRUE), error = function(e) NULL)
    if (!is.null(resolved_quarto)) args$quarto_bin <- resolved_quarto
    if (!is.null(config$regulated_reference_point_file)) args$regulated_reference_point_file <- config$regulated_reference_point_file
    if (!is.null(config$forecast_output_dir)) args$forecast_output_dir <- config$forecast_output_dir
    presentation_cache_enabled <- !identical(config$presentation_cache, FALSE) &&
      !is.null(hierarchy_output_path)
    presentation_cache_dir <- config$asset_cache_dir %||%
      file.path(".sp", "stockpilot-cache", "hierarchical-presentations")
    presentation_cache <- NULL
    presentation_cache_key <- NULL
    cache_lookup_started <- proc.time()[["elapsed"]]
    if (presentation_cache_enabled) {
      cache_input_paths <- c(assessment = assessment_dir,
        bundle = args$data_file,
        diagnostics = args$diagnostic_output_dir %||% "",
        population_process_figure = args$process_deviation_figure_file %||% "",
        architecture_assets = args$introduction_asset_dir %||% "",
        branding_logo = args$presenter_logo_path %||% "",
        distribution_map = args$distribution_map_path %||% "",
        scorecard = args$scorecard_file %||% "",
        francis_weights = args$francis_file %||% "",
        biology_assets = args$biology_cache_dir %||% "",
        forecasts = args$forecast_output_dir %||% "",
        regulated_reference = args$regulated_reference_point_file %||% "",
        recruitment_results = config$paired_recruitment_results_dir %||% "",
        recruitment_assessment = config$paired_recruitment_assessment %||% "")
      path_arguments <- c("data_file", "output_dir", "diagnostic_output_dir",
        "process_deviation_figure_file",
        "introduction_asset_dir", "quarto_bin", "scorecard_file", "francis_file",
        "distribution_map_path", "biology_cache_dir", "forecast_output_dir",
        "regulated_reference_point_file")
      cache_settings <- args[setdiff(names(args), path_arguments)]
      cache_settings$navigation_layout <- "hierarchical-v1"
      cache_settings$content_mode <- content_mode
      cache_settings$custom_selection <- custom_selection
      if (!is.null(custom_selection_path) && file.exists(custom_selection_path))
        cache_input_paths <- c(cache_input_paths, custom_selection = custom_selection_path)
      cache_input_paths <- c(cache_input_paths,
        slide_catalogue = "ss3-wise/presentation/slide-catalogue.csv")
      if (!is.null(linear_output_path) && length(linear_output_path) == 1L &&
          file.exists(linear_output_path))
        cache_input_paths <- c(cache_input_paths, full_linear_source = linear_output_path)
      cache_settings$map_status <- as.character(map_result$status %||% "unavailable")
      cache_code_roots <- c(presentation = "ss3-wise/presentation",
        workflows = "ss3-wise/workflows/R", forecasts = "ss3-wise/forecast/R")
      quarto_version <- if (!is.null(resolved_quarto)) {
        as.character(attr(resolved_quarto, "quarto_version") %||% "available")
      } else "unavailable"
      presentation_cache_key <- ss3_presentation_cache_fingerprint(stock_name,
        settings = cache_settings, input_paths = cache_input_paths,
        code_roots = cache_code_roots, quarto_version = quarto_version)
      presentation_cache <- ss3_presentation_cache_lookup(presentation_cache_dir,
        presentation_cache_key)
      record("presentation_asset_cache", presentation_cache$status, cache_lookup_started,
        paste(presentation_cache$reason, "key", presentation_cache_key$key))
    } else {
      record_state("presentation_asset_cache", "disabled",
        "Only hierarchical output can use the completed-presentation cache.")
    }
    if (presentation_cache_enabled && identical(presentation_cache$status, "hit")) {
      cache_copy_started <- proc.time()[["elapsed"]]
      hierarchical_path <- hierarchy_output_path
      inventory_file <- file.path(dirname(hierarchical_path), "hierarchical-slide-inventory.csv")
      validation_file <- file.path(dirname(hierarchical_path), "slide-manifest-check.csv")
      mode_selection_file <- file.path(dirname(hierarchical_path), "presentation-mode-selection.csv")
      ss3_presentation_cache_copy(presentation_cache, hierarchical_path, inventory_file,
        validation_file, mode_selection = if (content_mode != "full") mode_selection_file else NULL)
      if (!identical(as.character(presentation_cache$manifest$validation_status), "passed"))
        stop("Cached hierarchical presentation does not contain a passed completeness result.")
      record("presentation_and_figure_generation", "reused",
        cache_copy_started, "Content-addressed, completeness-validated presentation asset cache hit.")
      record("hierarchical_presentation_assembly", "reused",
        cache_copy_started, hierarchical_path)
      timing <- data.frame(component = c("presentation_preparation",
        "presentation_quarto_figures_tables_and_render",
        "presentation_html_finalization_and_manifest",
        "hierarchical_presentation_assembly", "presentation_total_inclusive"),
        item = c(stock_name, basename(hierarchical_path), basename(hierarchical_path),
          basename(hierarchical_path), stock_name),
        elapsed_seconds = c(0, 0, 0, 0,
          unname(proc.time()[["elapsed"]] - started)),
        status = c("reused", "reused", "reused", "reused", "inclusive"),
        detail = c(rep("No regeneration; validated content-addressed presentation cache hit.", 4L),
          "Inclusive cache lookup and artifact copy time."), stringsAsFactors = FALSE)
      presentation_dir <- file.path(output_dir, "presentation")
      dir.create(presentation_dir, recursive = TRUE, showWarnings = FALSE)
      utils::write.csv(timing, file.path(presentation_dir,
        "presentation-component-timing.csv"), row.names = FALSE, na = "")
    } else {
    reuse_full_linear <- !is.null(linear_output_path)
    if (!reuse_full_linear) do.call(ss3_render_assessment_presentation, args)
    presentation_dir <- if (reuse_full_linear) dirname(normalizePath(linear_output_path,
      winslash = .Platform$file.sep, mustWork = TRUE)) else file.path(output_dir, "presentation")
    if (reuse_full_linear) {
      record("full_linear_source", "reused", started,
        "Reused the supplied Full linear source; did not rerender figures or read its historical timing records.")
    } else {
      append_timing_file(file.path(presentation_dir, "presentation-component-timing.csv"))
    }
    presentation_manifest <- file.path(presentation_dir, "presentation-manifest.csv")
    presentation_render_seconds <- NA_real_
    if (file.exists(presentation_manifest)) {
      z <- tryCatch(utils::read.csv(presentation_manifest, stringsAsFactors = FALSE), error = function(e) NULL)
      if (is.data.frame(z) && nrow(z) && "render_seconds" %in% names(z)) {
        presentation_render_seconds <- as.numeric(z$render_seconds[[1L]])
      }
    }
    if (!reuse_full_linear && !file.exists(file.path(presentation_dir, "presentation-component-timing.csv")))
      record("presentation_and_figure_generation", "rendered", started,
        "Shared renderer; saved analytical bundle only.")
    if (!is.null(hierarchy_output_path)) {
      if (!is.null(config$hierarchical_builder)) {
        record_state("legacy_hierarchical_builder_ignored", "canonical_renderer_used",
          "Phase-specific builders are retained as wrappers; operational rendering uses the shared canonical builder.")
      }
      builder <- file.path("ss3-wise", "presentation", "build_hierarchical_presentation.ps1")
      if (!file.exists(builder)) stop("Canonical hierarchical presentation renderer not found: ", builder)
      linear_path <- linear_output_path %||%
        if (file.exists(file.path(presentation_dir, "presentation-manifest.csv"))) {
          z <- utils::read.csv(file.path(presentation_dir, "presentation-manifest.csv"), stringsAsFactors = FALSE)
          requested_mode <- presentation_options$presentation_mode %||% "standard"
          if ("presentation_mode" %in% names(z)) {
            candidates <- which(as.character(z$presentation_mode) == as.character(requested_mode))
            if (!length(candidates)) stop("No rendered linear presentation matches requested mode '", requested_mode, "'.")
            z$presentation_path[[tail(candidates, 1L)]]
          } else {
            if (nrow(z) != 1L) stop("Presentation manifest has multiple rows but no presentation_mode field; specify linear_output_path explicitly.")
            z$presentation_path[[1L]]
          }
        } else NULL
      hierarchical_path <- hierarchy_output_path
      if (is.null(linear_path) || is.null(hierarchical_path))
        stop("hierarchical_output_path requires a generated linear path or linear_output_path in presentation config.")
      powershell <- Sys.which("powershell.exe")
      if (!nzchar(powershell)) powershell <- Sys.which("powershell")
      if (!nzchar(powershell)) stop("The canonical hierarchical renderer requires a PowerShell executable.")
      ps_quote <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
      builder_command <- paste("Import-Module Microsoft.PowerShell.Utility -ErrorAction Stop; &",
        ps_quote(normalizePath(builder, winslash = "\\", mustWork = TRUE)),
        "-LinearPath", ps_quote(normalizePath(linear_path, winslash = "\\", mustWork = TRUE)),
        "-OutputPath", ps_quote(normalizePath(hierarchical_path, winslash = "\\", mustWork = FALSE)),
        "-ContentMode", ps_quote(tools::toTitleCase(content_mode)),
        "-AssessmentLabel", ps_quote(stock_name))
      if (content_mode == "custom") {
        if (is.null(custom_selection_path)) {
          if (is.null(custom_selection) || !is.list(custom_selection))
            stop("Custom mode requires custom_selection or custom_selection_path.")
          selector_rows <- list()
          selector_add <- function(type, values) {
            if (length(values)) for (value in unique(as.character(values)))
              selector_rows[[length(selector_rows) + 1L]] <<- data.frame(
                selector_type = type, selector_value = value, stringsAsFactors = FALSE)
          }
          selector_add("topic", custom_selection$topics)
          selector_add("family", custom_selection$families)
          selector_add("slide_id", custom_selection$slide_ids)
          selector_add("fleet", custom_selection$fleets)
          selector_add("area", custom_selection$areas)
          selector_add("exclude_topic", custom_selection$exclude_topics)
          selector_add("exclude_family", custom_selection$exclude_families)
          selector_add("exclude_slide_id", custom_selection$exclude_slide_ids)
          selector_add("exclude_fleet", custom_selection$exclude_fleets)
          selector_add("exclude_area", custom_selection$exclude_areas)
          if (!length(selector_rows)) stop("Custom selection has no supported selectors.")
          custom_selection_path <- file.path(dirname(hierarchical_path), "custom-selection.csv")
          dir.create(dirname(custom_selection_path), recursive = TRUE, showWarnings = FALSE)
          utils::write.csv(do.call(rbind, selector_rows), custom_selection_path,
            row.names = FALSE, na = "")
        }
        builder_command <- paste(builder_command, "-CustomSelectionPath",
          ps_quote(normalizePath(custom_selection_path, winslash = "\\", mustWork = TRUE)))
      }
      reference_bundle <- readRDS(bundle_file)
      if (is.null(reference_bundle$process_error) &&
          exists("ss3_load_valid_process_error_cache", mode = "function")) {
        process_cache_started <- proc.time()[["elapsed"]]
        cached_process <- tryCatch(ss3_load_valid_process_error_cache(
          file.path(output_dir, "process-error", "cache"), assessment_dir),
          error = function(e) NULL)
        if (is.list(cached_process)) {
          reference_bundle$process_error <- cached_process
          record("reference_process_error_cache", "reused", process_cache_started,
            "Assessment and code fingerprint matched the saved process-error cache.")
        }
      }
      reference_path <- config$regulated_reference_point_file %||% reference_bundle$reference_point_artifact
      reference <- if (!is.null(reference_path) && file.exists(reference_path))
        ss3_read_regulated_dynamic_reference(reference_path,
          parsed = reference_bundle$saved$parsed) else NULL
      configured_process_figure <- args$process_deviation_figure_file %||% NULL
      process_figure_file <- if (length(configured_process_figure) == 1L &&
          !is.na(configured_process_figure) && file.exists(configured_process_figure))
        configured_process_figure else if (!is.null(diagnostic_output_dir) && nzchar(diagnostic_output_dir))
          file.path(diagnostic_output_dir, "process-deviation-figure.png") else NULL
      reference_requirements <- ss3_reference_presentation_requirements(reference_bundle,
        reference, process_figure_file)
      supplement_path <- config$hierarchical_supplemental_slides_path
      if (is.null(supplement_path) && any(reference_requirements)) {
        supplement_path <- ss3_reference_presentation_slides(reference_bundle, reference,
          file.path(output_dir, "reference-presentation-assets"), presentation_options$diagnostic_config,
          paired_recruitment_results_dir = config$paired_recruitment_results_dir %||% NULL,
          paired_recruitment_assessment = config$paired_recruitment_assessment %||% NULL,
          process_figure_file = process_figure_file)
      }
      spatial_supplement <- file.path(presentation_dir, "spatial", "slides.html")
      spatial_availability_path <- file.path(presentation_dir, "spatial", "spatial-results-availability.csv")
      spatial_enabled <- FALSE
      if (file.exists(spatial_availability_path)) {
        spatial_availability <- tryCatch(utils::read.csv(spatial_availability_path, stringsAsFactors = FALSE),
          error = function(e) data.frame())
        spatial_enabled <- is.data.frame(spatial_availability) && nrow(spatial_availability) > 0L &&
          any(spatial_availability$component == "spatial_window" & spatial_availability$status == "available")
      }
      if (!is.null(supplement_path) && spatial_enabled) {
        embed_supplement_images <- function(path) {
          txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
          matches <- gregexpr("(?is)<section\\b[^>]*>.*?</section\\s*>", txt, perl = TRUE)
          sections <- regmatches(txt, matches)[[1L]]
          if (!length(sections)) stop("Supplement contains no flat slide sections: ", path)
          sections <- vapply(sections, function(section) {
            tags <- regmatches(section, gregexpr("(?is)<img\\b[^>]*>", section, perl = TRUE))[[1L]]
            if (!length(tags)) return(section)
            for (tag in tags) {
              src_match <- regmatches(tag, regexec("(?is)(?<![\\w-])src\\s*=\\s*([\\\"'])(.*?)\\1", tag, perl = TRUE))[[1L]]
              if (length(src_match) < 3L || grepl("^(data:|https?:|//|#)", src_match[[3L]], ignore.case = TRUE)) next
              source <- utils::URLdecode(src_match[[3L]])
              image_path <- if (grepl("^[A-Za-z]:[/\\\\]", source)) source else file.path(dirname(path), source)
              if (!file.exists(image_path)) stop("Supplemental figure not found: ", image_path)
              absolute_image <- normalizePath(image_path, winslash = "/", mustWork = TRUE)
              section <- sub(src_match[[3L]], absolute_image, section, fixed = TRUE)
            }
            section
          }, character(1))
          sections
        }
        supplement_paths <- c(supplement_path, spatial_supplement)
        combined <- unlist(lapply(supplement_paths, embed_supplement_images), use.names = FALSE)
        supplement_path <- file.path(output_dir, "hierarchical-supplements.html")
        writeLines(combined, supplement_path, useBytes = TRUE)
      } else if (is.null(supplement_path) && spatial_enabled) {
        supplement_path <- spatial_supplement
      }
      if (!is.null(supplement_path)) {
        supplement <- normalizePath(supplement_path, winslash = "\\", mustWork = TRUE)
        builder_command <- paste(builder_command, "-SupplementalSlidesPath", ps_quote(supplement))
      }
      rm(reference_bundle)
      hierarchy_started <- proc.time()[["elapsed"]]
      status <- system2(powershell, c("-NoProfile", "-ExecutionPolicy", "Bypass",
        "-Command", builder_command), stdout = TRUE, stderr = TRUE)
      code <- attr(status, "status") %||% 0L
      if (code != 0L) stop("Hierarchical builder failed: ", paste(status, collapse = "\n"))
      record("hierarchical_presentation_assembly", "rendered", hierarchy_started, hierarchical_path)
      inventory_file <- file.path(dirname(hierarchical_path), "hierarchical-slide-inventory.csv")
      availability_file <- file.path(presentation_dir, "presentation-slide-availability.csv")
      source("ss3-wise/presentation/validate_slide_manifest.R")
      manifest_mode <- presentation_options$presentation_mode %||% "standard"
      current_presentation <- if (file.exists(presentation_manifest)) {
        z <- utils::read.csv(presentation_manifest, stringsAsFactors = FALSE)
        z <- z[as.character(z$presentation_mode) == as.character(manifest_mode), , drop = FALSE]
        if (nrow(z)) z[nrow(z), , drop = FALSE] else data.frame()
      } else data.frame()
      available_forecast_figures <- if (nrow(current_presentation) &&
          "forecast_figure_keys" %in% names(current_presentation) &&
          nzchar(current_presentation$forecast_figure_keys[[1L]]))
        strsplit(as.character(current_presentation$forecast_figure_keys[[1L]]), ";", fixed = TRUE)[[1L]] else character()
      manifest_check <- ss3_validate_slide_manifest(inventory_file = inventory_file,
        reference_requirements = reference_requirements, html_file = hierarchical_path,
        forecast_requested = nrow(current_presentation) > 0L &&
          identical(as.character(current_presentation$forecast_status[[1L]]), "available"),
        available_forecast_figures = available_forecast_figures,
        distribution_map_available = identical(map_result$status, "available"),
        availability_file = availability_file,
        content_mode = content_mode,
        mode_selection_file = file.path(dirname(hierarchical_path), "presentation-mode-selection.csv"),
        output_file = file.path(dirname(hierarchical_path), "slide-manifest-check.csv"))
      if (!identical(attr(manifest_check, "validation_status"), "passed"))
        stop("Hierarchical presentation completeness check failed; see slide-manifest-check.csv.")
      if (presentation_cache_enabled) {
        cache_metadata <- list(validation_status = attr(manifest_check, "validation_status"),
          reference_requirements = reference_requirements,
          forecast_requested = nrow(current_presentation) > 0L &&
            identical(as.character(current_presentation$forecast_status[[1L]]), "available"),
          available_forecast_figures = available_forecast_figures,
          distribution_map_available = identical(map_result$status, "available"))
        cache_write_started <- proc.time()[["elapsed"]]
        ss3_presentation_cache_store(presentation_cache_dir, presentation_cache_key,
          hierarchical_path, inventory_file,
          file.path(dirname(hierarchical_path), "slide-manifest-check.csv"),
          metadata = cache_metadata,
          mode_selection = if (file.exists(file.path(dirname(hierarchical_path),
            "presentation-mode-selection.csv"))) file.path(dirname(hierarchical_path),
            "presentation-mode-selection.csv") else NULL)
        record("presentation_asset_cache_write", "stored", cache_write_started,
          paste("Content-addressed presentation; key", presentation_cache_key$key))
      }
    }
    }
  }
  if ("report" %in% modules) {
    started <- proc.time()[["elapsed"]]
    source("ss3-wise/writing/render_complete_assessment_report.R")
    args <- modifyList(list(data_file = bundle_file,
      output_dir = file.path(output_dir, "report"),
      assessment_label = stock_name, stock_name = stock_name,
      cached_results_dir = diagnostic_output_dir,
      formats = c("html", "docx"), introduction_asset_dir = "ss3-wise/presentation/assets/architecture"), config$report %||% list())
    if (!is.null(config$regulated_reference_point_file)) args$regulated_reference_point_file <- config$regulated_reference_point_file
    if (!is.null(config$forecast_output_dir)) {
      args$forecast_output_dir <- config$forecast_output_dir
      if (is.null(args$diagnostic_config)) {
        args$diagnostic_config <- ss3_diagnostic_config("standard",
          workflow_options = list(outputs = list(forecasts = TRUE)))
      }
    }
    do.call(ss3_render_complete_assessment_report, args)
    append_timing_file(file.path(output_dir, "report", "report-component-timing.csv"))
    report_manifest <- file.path(output_dir, "report", "complete-report-manifest.csv")
    report_render_total <- 0
    if (file.exists(report_manifest)) {
      z <- tryCatch(utils::read.csv(report_manifest, stringsAsFactors = FALSE), error = function(e) NULL)
      if (is.data.frame(z) && nrow(z)) for (i in seq_len(nrow(z))) {
        report_render_total <- report_render_total + as.numeric(z$render_seconds[[i]])
        log <- rbind(log, data.frame(component = paste0("report_", z$report_format[[i]], "_render"),
          item = basename(z$report_path[[i]]), status = z$status[[i]],
          seconds = as.numeric(z$render_seconds[[i]]), detail = "Manifest-measured document rendering."))
      }
    }
    if (!file.exists(file.path(output_dir, "report", "report-component-timing.csv")))
      log <- rbind(log, data.frame(component = "report_preparation_and_io",
        item = stock_name, status = "rendered",
        seconds = max(0, unname(proc.time()[["elapsed"]] - started) - report_render_total),
        detail = "Fallback timing: data preparation and output I/O outside format render times."))
  }
  record("pipeline_total_inclusive", "measured", pipeline_started,
    "Includes all selected StockPilot components above.")
  write.csv(log, file.path(output_dir, "stockpilot-execution-log.csv"), row.names = FALSE)
  # Parent-stage and end-to-end rows are inclusive; omit them from the additive
  # component summary to avoid presenting overlapping durations as a total.
  summary <- aggregate(seconds ~ component + status,
    data = log[log$status != "inclusive" & log$component != "pipeline_total_inclusive", , drop = FALSE], FUN = sum)
  write.csv(summary, file.path(output_dir, "stockpilot-timing-summary.csv"), row.names = FALSE)
  writeLines(c(paste("Total elapsed seconds:", round(proc.time()[["elapsed"]] - pipeline_started, 3)),
    paste("Mode:", mode), paste("Modules:", paste(modules, collapse = ", ")),
    paste("Executed SS3 assessment fits:", sum(log$component == "ss3_estimation" & log$status == "executed")),
    paste("Generated retrospective runs:", sum(log$component == "retrospective_execution" & log$status == "executed"))),
    file.path(output_dir, "stockpilot-run-summary.txt"))
  invisible(list(bundle_file = bundle_file, log = log, mode = mode,
    strategy = "read first; reuse bundle; run only selected modules"))
}

`%||%` <- function(x, y) if (is.null(x)) y else x
