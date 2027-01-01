# Render the expanded technical report from one validated saved-output bundle.
# No assessment directory is read and Stock Synthesis is never executed.

ss3_render_complete_assessment_report <- function(data_file, output_dir,
                                                   assessment_label = NULL,
                                                   quarto_bin = NULL,
                                                   scorecard_file = NULL,
                                                   introduction_asset_dir = NULL,
                                                   formats = c("html", "docx"),
                                                   report_suffix = "_complete_assessment_report",
                                                   stock_name = NULL,
                                                   distribution_map_path = NULL,
                                                   distribution_map_id = NULL,
                                                   distribution_map_caption = NULL,
                                                   biology_cache_dir = NULL,
                                                   cached_results_dir = NULL,
                                                   unit_labels = NULL,
                                                   diagnostic_config = NULL,
                                                   forecast_output_dir = NULL,
                                                   regulated_reference_point_file = NULL) {
  renderer_started <- proc.time()[["elapsed"]]
  formats <- match.arg(formats, c("html", "docx"), several.ok = TRUE)
  if (!file.exists(data_file)) stop("Validated output bundle not found: ", data_file)
  if (is.null(quarto_bin) || !nzchar(quarto_bin)) {
    quarto_bin <- Sys.getenv("QUARTO_PATH", unset = Sys.which("quarto"))
  }
  if (!nzchar(quarto_bin) || !file.exists(quarto_bin)) {
    stop("Quarto executable not found. Set QUARTO_PATH or pass quarto_bin.")
  }
  required_packages <- c("quarto", "flextable")
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) stop("Required installed package(s) unavailable: ", paste(missing_packages, collapse = ", "))

  data_file <- normalizePath(data_file, winslash = "/", mustWork = TRUE)
  if (!is.null(regulated_reference_point_file)) {
    if (!file.exists(regulated_reference_point_file)) stop("Regulated reference-point artifact not found: ", regulated_reference_point_file)
    regulated_reference_point_file <- normalizePath(regulated_reference_point_file, winslash = "/", mustWork = TRUE)
  }
  if (!is.null(introduction_asset_dir)) {
    if (!dir.exists(introduction_asset_dir)) stop("Introduction asset directory not found: ", introduction_asset_dir)
    introduction_asset_dir <- normalizePath(introduction_asset_dir, winslash = "/", mustWork = TRUE)
  }
  if (!is.null(scorecard_file)) scorecard_file <- normalizePath(scorecard_file, winslash = "/", mustWork = TRUE)
  if (!is.null(distribution_map_path) && file.exists(distribution_map_path)) {
    distribution_map_path <- normalizePath(distribution_map_path, winslash = "/", mustWork = TRUE)
  } else {
    distribution_map_path <- NULL
  }
  if (!is.null(biology_cache_dir) && !dir.exists(biology_cache_dir)) {
    stop("Configured biological figure cache not found: ", biology_cache_dir)
  }
  if (!is.null(cached_results_dir) && !dir.exists(cached_results_dir)) {
    stop("Configured saved diagnostic-result cache not found: ", cached_results_dir)
  }
  if (!is.null(biology_cache_dir)) biology_cache_dir <- normalizePath(biology_cache_dir, winslash = "/", mustWork = TRUE)
  if (!is.null(cached_results_dir)) cached_results_dir <- normalizePath(cached_results_dir, winslash = "/", mustWork = TRUE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop("Could not create report output directory: ", output_dir)
  source_file <- normalizePath(file.path("ss3-wise", "writing", "complete-assessment-report.qmd"),
    winslash = "/", mustWork = TRUE)
  template_dir <- dirname(source_file)
  bundle_md5_before <- unname(tools::md5sum(data_file))
  bundle <- readRDS(data_file)
  source(file.path(template_dir, "..", "workflows", "R", "units.R"))
  parsed_for_units <- ss3_extract_saved_parsed(bundle)
  resolved_units <- ss3_resolve_units(parsed_for_units, overrides = unit_labels, bundle = bundle)
  unit_labels <- ss3_units_for_legacy_labels(resolved_units)
  utils::write.csv(ss3_unit_provenance_table(resolved_units),
    file.path(output_dir, "unit-provenance.csv"), row.names = FALSE, na = "")
  assessment_id <- if (!is.null(bundle$assessment_id) && nzchar(bundle$assessment_id))
    bundle$assessment_id else basename(dirname(data_file))
  stem <- gsub("[^A-Za-z0-9_-]+", "_", assessment_id)
  render_manifest <- data.frame()
  report_timing_rows <- list()
  Sys.setenv(QUARTO_PATH = quarto_bin)
  Sys.setenv(PATH = paste(R.home("bin"), Sys.getenv("PATH"), sep = .Platform$path.sep))
  Sys.setenv(R_LIBS_USER = paste(.libPaths(), collapse = .Platform$path.sep))

  source(file.path(template_dir, "..", "workflows", "R", "biology_descriptions.R"))
  source(file.path(template_dir, "..", "workflows", "R", "diagnostic_config.R"))
  source(file.path(template_dir, "..", "workflows", "R", "rendering_helpers.R"))
  source(file.path(template_dir, "..", "workflows", "R", "scorecard_display.R"))
  source(file.path(template_dir, "..", "workflows", "R", "plotting.R"))
  source(file.path(template_dir, "..", "workflows", "R", "population_biology_plots.R"))
  source(file.path(template_dir, "..", "workflows", "R", "presentation_assets.R"))
  source(file.path(template_dir, "..", "forecast", "R", "forecast_scenarios.R"))
  source(file.path(template_dir, "..", "forecast", "R", "forecast_reporting.R"))
  diagnostic_config <- ss3_resolve_diagnostic_config(diagnostic_config, preset = "standard")
  scorecard_source <- if (is.null(scorecard_file)) bundle$scorecard else
    utils::read.csv(scorecard_file, stringsAsFactors = FALSE, check.names = FALSE)
  diagnostic_bundle <- bundle$diagnostics
  if (is.list(diagnostic_bundle) &&
      identical(diagnostic_bundle$retrospective$status, "available") &&
      !is.null(diagnostic_bundle$retrospective$value)) {
    if (!exists("ss3_mohn_with_peel_reference_points", mode = "function")) {
      source(file.path(template_dir, "..", "workflows", "R", "multimodel.R"))
    }
    if (!exists("ss3_capture_diagnostic", mode = "function")) {
      source(file.path(template_dir, "..", "workflows", "R", "diagnostics.R"))
    }
    mohn_corrected <- ss3_mohn_with_peel_reference_points(
      diagnostic_bundle$retrospective$value)
    diagnostic_bundle$mohn <- ss3_capture_diagnostic(mohn_corrected$value)
    diagnostic_bundle$mohn_reference_audit <- mohn_corrected$reference_audit
    bundle$diagnostics <- diagnostic_bundle
    scorecard_source <- ss3_update_scorecard_mohn(scorecard_source,
      mohn_corrected$value)
    corrected_bundle_path <- file.path(output_dir,
      "assessment-review-data-reference-corrected.rds")
    saveRDS(bundle, corrected_bundle_path, version = 3L)
    data_file <- normalizePath(corrected_bundle_path, winslash = "/", mustWork = TRUE)
    bundle_md5_before <- unname(tools::md5sum(data_file))
    utils::write.csv(mohn_corrected$reference_audit,
      file.path(output_dir, "mohn-reference-point-audit.csv"),
      row.names = FALSE, na = "")
  }
  selected_scorecard <- ss3_filter_diagnostic_scorecard(scorecard_source, diagnostic_config)
  selected_scorecard_path <- file.path(output_dir, "diagnostic-scorecard-selected.csv")
  utils::write.csv(selected_scorecard, selected_scorecard_path, row.names = FALSE, na = "")
  scorecard_file <- normalizePath(selected_scorecard_path, winslash = "/")
  config_table <- data.frame(preset = diagnostic_config$preset,
    module = names(diagnostic_config$switches), enabled = unlist(diagnostic_config$switches),
    stringsAsFactors = FALSE)
  config_path <- file.path(output_dir, "diagnostic-configuration.csv")
  utils::write.csv(config_table, config_path, row.names = FALSE, na = "")
  reference_point_config_path <- file.path(output_dir, "reference-point-configuration.csv")
  auxiliary_status <- list()
  if (!is.null(cached_results_dir)) {
    cache_status <- function(file, value_file = NULL) {
      path <- file.path(cached_results_dir, file)
      if (file.exists(path)) {
        z <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE), error = function(e) NULL)
        if (is.data.frame(z) && nrow(z)) {
          if ("status" %in% names(z)) return(as.character(z$status[[1L]]))
          return("available")
        }
      }
      if (!is.null(value_file) && file.exists(file.path(cached_results_dir, value_file))) return("available")
      NA_character_
    }
    auxiliary_status$process_error_residuals <- cache_status("process-deviation-status.csv",
      "process-deviation-figure.png")
    auxiliary_status$recruitment_deviations <- cache_status("time-varying-deviations.csv")
    auxiliary_status$francis_composition_weights <- cache_status("francis-composition-weights.csv")
  }
  parsed <- parsed_for_units
  reference_point_content <- ss3_reference_point_content(parsed, unit_labels,
    enabled = isTRUE(diagnostic_config$switches$reference_point_trajectories),
    basis = diagnostic_config$reference_point_basis)
  rp_options <- diagnostic_config$reference_points
  regulated_options <- list(biology_window_years = rp_options$regulated_biology_window_years,
    recruitment_window_years = rp_options$regulated_recruitment_window_years,
    estimator = rp_options$regulated_recruitment_estimator,
    dynamic_B0_years = rp_options$regulated_dynamic_B0_years,
    target_fraction = rp_options$regulated_biomass_target_fraction)
  regulated_reference <- if (isTRUE(rp_options$regulated_dynamic_enabled))
    ss3_read_regulated_dynamic_reference(regulated_reference_point_file, regulated_options,
      parsed = parsed) else NULL
  reference_point_content <- ss3_attach_regulated_reference(reference_point_content,
    regulated_reference, unit_labels)
  reference_point_content$configuration$regulated_reference_status <-
    if (is.null(regulated_reference)) "unavailable" else "available"
  regulated_status <- ss3_regulated_reference_status(bundle$regulated_reference_status)
  if (is.null(regulated_reference) && identical(regulated_status$classification,
      "unsupported_model_configuration")) {
    reference_point_content$configuration$reason <- regulated_status$reason
    reference_point_content$basis_note <- paste(trimws(reference_point_content$basis_note),
      "Experimental Regulated Dynamic B0 and matched F30:", regulated_status$reason)
  }
  reference_point_content$configuration$regulated_reference_file <-
    if (is.null(regulated_reference_point_file)) NA_character_ else regulated_reference_point_file
  if (!is.null(regulated_reference)) {
    reference_point_content$configuration$regulated_B0_tonnes <- regulated_reference$summary$B0_tonnes
    reference_point_content$configuration$regulated_B30_tonnes <- regulated_reference$summary$B30_tonnes
    reference_point_content$configuration$regulated_apical_F30 <- regulated_reference$summary$apical_F30
    reference_point_content$configuration$regulated_reported_F30_option5 <- regulated_reference$summary$reported_F30
    reference_point_content$configuration$regulated_settings <- paste(
      regulated_options$biology_window_years, regulated_options$recruitment_window_years,
      regulated_options$estimator, regulated_options$dynamic_B0_years,
      regulated_options$target_fraction, sep = ";")
  }
  reference_point_comparison <- ss3_reference_point_comparison_plot(parsed, unit_labels,
    enabled = isTRUE(diagnostic_config$switches$reference_point_trajectories),
    selected_content = reference_point_content,
    regulated_reference = regulated_reference)
  reference_point_content$plots$comparison <- reference_point_comparison$plot
  reference_point_content$captions$comparison <- reference_point_comparison$caption
  utils::write.csv(reference_point_content$configuration, reference_point_config_path,
    row.names = FALSE, na = "")
  utils::write.csv(data.frame(status = reference_point_comparison$status,
    detail = reference_point_comparison$detail,
    bases = paste(reference_point_comparison$bases, collapse = ";"),
    regulated_reference_status = if (is.null(regulated_reference)) "unavailable" else "available",
    stringsAsFactors = FALSE),
    file.path(output_dir, "reference-point-comparison-availability.csv"), row.names = FALSE, na = "")
  auxiliary_status$reference_point_trajectories <- reference_point_content$configuration$status
  diagnostic_coverage <- ss3_diagnostic_coverage(bundle, diagnostic_config, auxiliary_status)
  diagnostic_coverage_path <- file.path(output_dir, "diagnostic-module-coverage.csv")
  utils::write.csv(diagnostic_coverage, diagnostic_coverage_path, row.names = FALSE, na = "")
  reference_point_content_path <- file.path(output_dir, "reference-point-content.rds")
  saveRDS(reference_point_content, reference_point_content_path)
  stock_title <- ss3_stock_title(stock_name, assessment_label, bundle$assessment_id)
  ss3_version <- if (is.data.frame(bundle$model_set$metadata) && nrow(bundle$model_set$metadata) &&
      "ss3_version" %in% names(bundle$model_set$metadata)) {
    as.character(bundle$model_set$metadata$ss3_version[[1L]])
  } else "Not recorded"
  biology_plot_dir <- file.path(output_dir, "biology-assets")
  dir.create(biology_plot_dir, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(biology_cache_dir)) {
    inventory_file <- file.path(biology_cache_dir, "biological-figure-inventory.csv")
    availability_file <- file.path(biology_cache_dir, "biological-component-availability.csv")
    if (!file.exists(inventory_file) || !file.exists(availability_file)) {
      stop("Configured biology cache is missing its inventory files.")
    }
    cached_plots <- utils::read.csv(inventory_file, stringsAsFactors = FALSE, check.names = FALSE)
    cached_plots <- ss3_complete_biology_inventory(cached_plots)
    if (nrow(cached_plots) && (!"path" %in% names(cached_plots) || !all(file.exists(cached_plots$path)))) {
      stop("Configured biology cache has missing figure files.")
    }
    cached_availability <- utils::read.csv(availability_file, stringsAsFactors = FALSE)
    biology <- list(plots = cached_plots,
      unavailable = if ("reason" %in% names(cached_availability)) unique(cached_availability$reason) else character())
    utils::write.csv(cached_plots, file.path(biology_plot_dir,
      "biological-figure-inventory.csv"), row.names = FALSE, na = "")
    utils::write.csv(cached_availability, file.path(biology_plot_dir,
      "biological-component-availability.csv"), row.names = FALSE, na = "")
  } else {
    biology <- ss3_prepare_population_biology(parsed, ss3_version, biology_plot_dir)
  }
  biology$plots <- ss3_final_population_biology_selection(biology$plots)
  utils::write.csv(biology$plots,
    file.path(biology_plot_dir, "biological-figure-inventory.csv"),
    row.names = FALSE, na = "")
  file.copy(file.path(biology_plot_dir, "biological-figure-inventory.csv"),
    file.path(output_dir, "biological-figure-inventory.csv"), overwrite = TRUE)
  file.copy(file.path(biology_plot_dir, "biological-component-availability.csv"),
    file.path(output_dir, "biological-component-availability.csv"), overwrite = TRUE)
  biology_markdown <- ss3_population_biology_markdown(parsed, ss3_version,
    if (is.data.frame(biology$plots) && nrow(biology$plots))
      biology$plots[biology$plots$presentation_selected, , drop = FALSE] else biology$plots,
    biology$unavailable, template_dir, image_width = "6.3in", unit_labels = unit_labels)
  template_lines <- readLines(source_file, warn = FALSE, encoding = "UTF-8")
  if (!file.exists(file.path(template_dir, "reference.docx"))) {
    if ("docx" %in% formats) message("Using the Quarto default Word template.")
    template_lines <- template_lines[!grepl("^ +reference-doc: reference[.]docx", template_lines)]
  }
  introduction_markdown <- ss3_model_architecture_markdown(introduction_asset_dir,
    template_dir, image_width = "6.3in")
  assembled_lines <- ss3_insert_markdown_section(template_lines,
    "<!-- SS3_INTRODUCTION_SECTION -->", introduction_markdown)
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- POPULATION_BIOLOGY_SECTION -->", biology_markdown)
  conditions <- ss3_assessment_content_conditions(bundle, parsed, diagnostic_config,
    reference_point_content)
  if (!is.null(cached_results_dir)) {
    process_file <- file.path(cached_results_dir, "process-deviation-screen.csv")
    tv_file <- file.path(cached_results_dir, "time-varying-deviations.csv")
    conditions$has_process <- isTRUE(diagnostic_config$switches$process_error_residuals) &&
      file.exists(process_file) && nrow(utils::read.csv(process_file)) > 0L
    conditions$has_tvdev <- isTRUE(diagnostic_config$switches$recruitment_deviations) &&
      file.exists(tv_file) && nrow(utils::read.csv(tv_file)) > 0L
    conditions$has_process_or_tvdev <- conditions$has_process || conditions$has_tvdev
  }
  conditions$has_regime <- isTRUE(diagnostic_config$switches$process_error_residuals) &&
    !is.null(cached_results_dir) && file.exists(file.path(cached_results_dir, "regime-screen.csv")) &&
    nrow(utils::read.csv(file.path(cached_results_dir, "regime-screen.csv"))) > 0L
  conditions$has_regime_plot <- conditions$has_regime &&
    file.exists(file.path(cached_results_dir, "recruitment-regime-figure.png"))
  conditions$has_stock_map <- !is.null(distribution_map_path)
  conditions$has_scorecard <- nrow(selected_scorecard) > 0L &&
    isTRUE(diagnostic_config$switches$scorecard)
  conditions$show_tvdev_figure <- !is.data.frame(biology$plots) ||
    !nrow(biology$plots) || !any(biology$plots$presentation_selected %in% TRUE &
      biology$plots$component == "recruitment_variability")
  forecast_content <- list(status = "disabled", markdown = "", reason = "Forecast output was not requested.")
  if (isTRUE(diagnostic_config$outputs$forecasts) && !is.null(forecast_output_dir)) {
    forecast_output_dir <- normalizePath(forecast_output_dir, winslash = "/", mustWork = TRUE)
    forecast_content <- ss3_forecast_reporting_prepare(forecast_output_dir, output_dir,
      format = "report", forecast_options = diagnostic_config$forecasts,
      unit_labels = unit_labels, unit_spec = resolved_units, historical_parsed = parsed)
  }
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- STOCKPILOT_FORECAST_SECTION -->",
    if (identical(forecast_content$status, "available")) forecast_content$markdown else "")
  assembled_lines <- ss3_filter_optional_blocks(assembled_lines, conditions)
  assembled_lines <- sub('^title: ".*"$', paste0("title: '", gsub("'", "''", stock_title, fixed = TRUE), "'"),
    assembled_lines)
  render_file <- tempfile("ss3-wise-report-", tmpdir = template_dir, fileext = ".qmd")
  writeLines(assembled_lines, render_file, useBytes = TRUE)
  on.exit(unlink(render_file), add = TRUE)
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(template_dir)
  prepared_at <- proc.time()[["elapsed"]]
  report_timing_rows[[length(report_timing_rows) + 1L]] <- data.frame(
    component = "report_preparation_and_saved_table_figure_data",
    item = assessment_id, elapsed_seconds = max(0, prepared_at - renderer_started),
    status = "executed",
    detail = "Configuration, cached figures, reference-point/table data and report source assembly before Quarto.",
    stringsAsFactors = FALSE)

  for (format in formats) {
    output_file <- paste0(stem, report_suffix, ".", format)
    started <- proc.time()[["elapsed"]]
    message("Rendering ", format, " report for ", stock_title, "...")
    ss3_quarto_render(
      quarto_bin = quarto_bin, input = render_file,
      output_format = format, output_file = output_file, output_dir = output_dir,
      execute_params = list(data_file = data_file, assessment_label = assessment_label,
        stock_name = stock_title,
        output_dir = output_dir, biology_plot_dir = biology_plot_dir,
        scorecard_file = scorecard_file,
        distribution_map_path = if (is.null(distribution_map_path)) "" else distribution_map_path,
        distribution_map_id = if (is.null(distribution_map_id)) "" else distribution_map_id,
      distribution_map_caption = if (is.null(distribution_map_caption)) "" else distribution_map_caption,
        forecast_requested = isTRUE(diagnostic_config$outputs$forecasts),
        forecast_status = forecast_content$status,
        forecast_output_dir = if (identical(forecast_content$status, "available")) forecast_output_dir else "",
        introduction_asset_dir = introduction_asset_dir,
        unit_labels = unit_labels,
        cached_results_dir = if (is.null(cached_results_dir)) "" else cached_results_dir,
        diagnostic_switches = diagnostic_config$switches,
        diagnostic_preset = diagnostic_config$preset,
        diagnostic_coverage_path = diagnostic_coverage_path,
        standard_configuration = list(reference_points = diagnostic_config$reference_points,
          regime_switch = diagnostic_config$regime_switch, reporting = modifyList(diagnostic_config$reporting,
            list(life_history = bundle$life_history, configuration_calendar = bundle$reference_calendar))),
        reference_point_content_file = normalizePath(reference_point_content_path, winslash = "/")),
      profile = NULL
    )
    elapsed <- proc.time()[["elapsed"]] - started
    report_timing_rows[[length(report_timing_rows) + 1L]] <- data.frame(
      component = paste0("report_", format, "_quarto_figures_tables_and_render"),
      item = basename(report_path <- file.path(output_dir, output_file)),
      elapsed_seconds = elapsed, status = "executed",
      detail = "Quarto runtime includes the format's figure, table and rendering work.",
      stringsAsFactors = FALSE)
    if (!file.exists(report_path)) stop("Quarto did not create ", report_path)
    postprocess_started <- proc.time()[["elapsed"]]
    if (identical(format, "docx")) {
      layout_helper <- file.path(template_dir, "fit_reference_point_figure_docx.ps1")
      powershell <- Sys.which("powershell.exe")
      if (!file.exists(layout_helper) || !nzchar(powershell)) {
        stop("The Word document layout helper or Windows PowerShell is unavailable.")
      }
      layout_status <- system2(powershell,
        c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File",
          shQuote(layout_helper), shQuote(report_path),
          if (!inherits(reference_point_content$plots$comparison, "patchwork")) "-SkipFigureFit"),
        stdout = TRUE, stderr = TRUE)
      status_code <- attr(layout_status, "status")
      if (!is.null(status_code) && status_code != 0L) {
        stop("Could not finalize the Word document layout: ",
          paste(layout_status, collapse = "\n"))
      }
      message(paste(layout_status, collapse = "\n"))
    }
    report_timing_rows[[length(report_timing_rows) + 1L]] <- data.frame(
      component = paste0("report_", format, "_post_render_validation_and_io"),
      item = basename(report_path),
      elapsed_seconds = unname(proc.time()[["elapsed"]] - postprocess_started),
      status = "executed", detail = "File validation, optional Word layout fitting and manifest preparation.",
      stringsAsFactors = FALSE)
    render_manifest <- rbind(render_manifest, data.frame(
      assessment_id = assessment_id, bundle_path = data_file,
      bundle_md5_before = bundle_md5_before, bundle_md5_after = NA_character_,
      report_format = format, report_path = normalizePath(report_path, winslash = "/"),
      distribution_map_id = if (is.null(distribution_map_id)) NA_character_ else distribution_map_id,
      distribution_map_path = if (is.null(distribution_map_path)) NA_character_ else distribution_map_path,
      report_md5 = unname(tools::md5sum(report_path)), report_bytes = file.info(report_path)$size,
      render_seconds = elapsed, status = "rendered", R = R.version.string,
      quarto = as.character(quarto::quarto_version()),
      quarto_R_package = utils::packageDescription("quarto")$Version,
      flextable = utils::packageDescription("flextable")$Version,
      scorecard_path = if (is.null(scorecard_file)) NA_character_ else scorecard_file,
      scorecard_md5 = if (is.null(scorecard_file)) NA_character_ else unname(tools::md5sum(scorecard_file)),
      diagnostic_preset = diagnostic_config$preset,
      forecast_status = forecast_content$status,
      forecast_output_dir = if (identical(forecast_content$status, "available")) forecast_output_dir else NA_character_,
      forecast_figure_keys = if (identical(forecast_content$status, "available")) paste(forecast_content$figure_keys, collapse = ";") else NA_character_,
      forecast_scenario_table_columns = if (identical(forecast_content$status, "available")) paste(forecast_content$scenario_table_columns, collapse = ";") else NA_character_,
      forecast_probability_plot = if (identical(forecast_content$status, "available")) isTRUE(diagnostic_config$forecasts$probability_plot) else NA,
      reference_point_basis = diagnostic_config$reference_point_basis,
      regulated_reference_point_file = if (is.null(regulated_reference_point_file)) NA_character_ else regulated_reference_point_file,
      regulated_reference_point_md5 = if (is.null(regulated_reference_point_file)) NA_character_ else unname(tools::md5sum(regulated_reference_point_file)),
      reference_point_configuration_path = normalizePath(reference_point_config_path, winslash = "/"),
      diagnostic_configuration_path = normalizePath(config_path, winslash = "/"),
      diagnostic_coverage_path = normalizePath(diagnostic_coverage_path, winslash = "/"),
      diagnostic_switches = paste(names(diagnostic_config$switches),
        unlist(diagnostic_config$switches), sep = "=", collapse = ";"),
      stringsAsFactors = FALSE
    ))
    message(format, " complete in ", round(elapsed, 1), " seconds: ", report_path)
  }

  bundle_md5_after <- unname(tools::md5sum(data_file))
  if (!identical(bundle_md5_before, bundle_md5_after)) stop("Validated source bundle changed during report rendering.")
  render_manifest$bundle_md5_after <- bundle_md5_after
  render_manifest$bundle_md5_before[is.na(render_manifest$bundle_md5_before)] <- bundle_md5_before
  render_manifest <- render_manifest[!is.na(render_manifest$report_format), , drop = FALSE]
  utils::write.csv(render_manifest, file.path(output_dir, "complete-report-manifest.csv"),
    row.names = FALSE, na = "")
  report_timing_rows[[length(report_timing_rows) + 1L]] <- data.frame(
    component = "report_total_inclusive", item = assessment_id,
    elapsed_seconds = unname(proc.time()[["elapsed"]] - renderer_started),
    status = "inclusive", detail = "Inclusive report-pipeline time; do not add to component rows.",
    stringsAsFactors = FALSE)
  utils::write.csv(do.call(rbind, report_timing_rows),
    file.path(output_dir, "report-component-timing.csv"), row.names = FALSE, na = "")
  invisible(render_manifest)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 2L || length(args) > 4L) {
    stop("Usage: Rscript ss3-wise/writing/render_complete_assessment_report.R <validated-bundle.rds> <output-dir> [assessment-label] [quarto-executable]")
  }
  ss3_render_complete_assessment_report(args[[1L]], args[[2L]],
    assessment_label = if (length(args) >= 3L) args[[3L]] else NULL,
    quarto_bin = if (length(args) == 4L) args[[4L]] else NULL)
}
