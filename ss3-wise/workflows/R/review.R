# One-assessment, saved-output review entry point. No function in this file runs SS3.

ss3_canonical_comparison_path <- function(path) {
  path <- path.expand(as.character(path[[1L]]))
  missing <- character()
  ancestor <- path
  while (!file.exists(ancestor) && !dir.exists(ancestor)) {
    parent <- dirname(ancestor)
    if (identical(parent, ancestor)) break
    missing <- c(basename(ancestor), missing)
    ancestor <- parent
  }
  if (!file.exists(ancestor) && !dir.exists(ancestor))
    return(tolower(gsub("\\\\", "/", path)))
  base <- normalizePath(ancestor, winslash = "/", mustWork = TRUE)
  if (identical(.Platform$OS.type, "windows")) base <- utils::shortPathName(base)
  if (length(missing)) base <- do.call(file.path, as.list(c(base, missing)))
  tolower(gsub("\\\\", "/", base))
}

ss3_review_assessment <- function(assessment_dir, output_dir, assessment_id = NULL,
                                 osa_seed = 1L, osa_simulations = 999L,
                                 osa_alpha = 0.05, runs_p_threshold = 0.05,
                                 adjusted_mase_threshold = 1,
                                 mase_baseline_floor = 0.1, render_html = TRUE,
                                 rho_range = NULL, life_history_settings = list(),
                                 retrospective_read_workers = 2L,
                                 retrospective_reference_version = NULL,
                                 retrospective_dir = "Retrospective") {
  stopifnot(length(assessment_dir) == 1L, dir.exists(assessment_dir),
            length(output_dir) == 1L)
  source_dir <- normalizePath(assessment_dir, winslash = "/", mustWork = TRUE)
  output_path <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  source_key <- sub("/$", "", ss3_canonical_comparison_path(source_dir))
  output_key <- sub("/$", "", ss3_canonical_comparison_path(output_dir))
  if (identical(source_key, output_key) || startsWith(output_key, paste0(source_key, "/"))) {
    stop("Report output must be outside the assessment directory.", call. = FALSE)
  }
  dir.create(output_path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_path)) stop("Could not create report output directory.", call. = FALSE)
  if (is.null(assessment_id) || !nzchar(assessment_id)) assessment_id <- basename(source_dir)

  timing_rows <- list()
  record_timing <- function(component, started, status = "executed", detail = "") {
    timing_rows[[length(timing_rows) + 1L]] <<- data.frame(component = component,
      item = assessment_id, elapsed_seconds = unname(proc.time()[["elapsed"]] - started),
      status = status, detail = detail, stringsAsFactors = FALSE)
  }

  stage <- proc.time()[["elapsed"]]
  inventory_before <- ss3_inventory(source_dir)
  record_timing("assessment_discovery_and_integrity_inventory", stage,
    detail = paste(nrow(inventory_before), "files hashed"))
  model_dirs <- stats::setNames(source_dir, assessment_id)
  stage <- proc.time()[["elapsed"]]
  model_set <- ss3_read_multimodel_assessments(model_dirs, read_retrospectives = TRUE,
    retrospective_workers = retrospective_read_workers,
    retrospective_reference_version = retrospective_reference_version,
    retrospective_dir = retrospective_dir)
  record_timing("saved_assessment_and_retrospective_output_extraction", stage,
    detail = "Saved Report.sso and saved retrospective Report.sso files only; no SS3 execution.")
  saved <- model_set$models[[assessment_id]]
  parsed <- if (is.list(saved)) saved$parsed else NULL
  life_history <- ss3_resolve_longevity(life_history_settings, parsed = parsed)
  if (!is.null(rho_range)) {
    life_history$rho_range <- rho_range
    life_history$analyst_override <- TRUE
    life_history$source <- paste(life_history$source,
      "Explicit retrospective rho-range override", sep = "; ")
  } else {
    rho_range <- life_history$rho_range
  }
  read_status <- if (is.null(parsed)) "unavailable" else "available"
  read_reason <- if (!is.null(parsed)) "" else if (is.list(saved) && length(saved$error))
    as.character(saved$error[[1L]]) else "Report.sso could not be read."
  report_header <- tryCatch(ss3_read_report_header(file.path(source_dir, "Report.sso")),
                            error = function(e) NULL)
  if (!is.null(parsed)) report_header <- saved$report_header

  stage <- proc.time()[["elapsed"]]
  diagnostics <- ss3_collect_multimodel_diagnostics(model_set, osa_seed, osa_simulations,
    osa_alpha, mase_baseline_floor)
  record_timing("standard_diagnostics", stage)
  stage <- proc.time()[["elapsed"]]
  scorecard <- ss3_multimodel_scorecard(diagnostics,
    runs_p_threshold = runs_p_threshold,
    adjusted_mase_threshold = adjusted_mase_threshold, rho_range = rho_range)
  record_timing("diagnostic_scorecard", stage)
  inventory <- inventory_before

  input_row <- data.frame(assessment_id = assessment_id, status = "unavailable",
    start_year = NA_integer_, end_year = NA_integer_, seasons = NA_integer_,
    sexes = NA_integer_, age_bins = NA_integer_, areas = NA_integer_, fleets = NA_integer_,
    catch_rows = NA_integer_, index_rows = NA_integer_, age_composition_rows = NA_integer_,
    length_composition_rows = NA_integer_, input_data_file = NA_character_,
    input_control_file = NA_character_, input_names_match_report = NA,
    starter_version = NA_character_, report_version = NA_character_, reason = read_reason,
    stringsAsFactors = FALSE)
  stage <- proc.time()[["elapsed"]]
  starter <- NULL
  if (file.exists(file.path(source_dir, "starter.ss"))) {
    starter <- tryCatch(r4ss::SS_readstarter(file.path(source_dir, "starter.ss"), verbose = FALSE),
                        error = function(e) NULL)
  }
  starter_data <- if (!is.null(starter) && length(starter$datfile)) as.character(starter$datfile[[1L]]) else NA_character_
  report_data <- if (!is.null(report_header) && length(report_header$data_file))
    as.character(report_header$data_file[[1L]]) else NA_character_
  starter_control <- if (!is.null(starter) && length(starter$ctlfile)) as.character(starter$ctlfile[[1L]]) else NA_character_
  report_control <- if (!is.null(report_header) && length(report_header$control_file))
    as.character(report_header$control_file[[1L]]) else NA_character_
  preferred_data <- if (!is.na(report_data) && file.exists(file.path(source_dir, report_data))) report_data else
    if (!is.na(starter_data) && file.exists(file.path(source_dir, starter_data))) starter_data else NA_character_
  data_candidates <- list.files(source_dir, pattern = "\\.(dat|ss)$", ignore.case = TRUE,
                                full.names = FALSE)
  if (is.na(preferred_data) && length(data_candidates) == 1L) preferred_data <- data_candidates[[1L]]
  data_path <- if (!is.na(preferred_data)) file.path(source_dir, preferred_data) else character()
  data <- if (length(data_path) && file.exists(data_path))
    tryCatch(r4ss::SS_readdat(data_path, version = "3.30", verbose = FALSE), error = function(e) e) else NULL
  data_error <- inherits(data, "error")
  data_error_message <- if (data_error) conditionMessage(data) else ""
  if (data_error) data <- NULL
  input_row$input_data_file <- if (is.na(preferred_data)) NA_character_ else preferred_data
  input_row$input_control_file <- if (!is.na(report_control)) report_control else starter_control
  input_row$input_names_match_report <- if (!is.na(starter_data) && !is.na(report_data) &&
      !is.na(starter_control) && !is.na(report_control))
    identical(starter_data, report_data) && identical(starter_control, report_control) else NA
  input_row$starter_version <- if (is.null(starter) || is.null(starter$SSversion) ||
      !length(starter$SSversion)) NA_character_ else as.character(starter$SSversion[[1L]])
  input_row$report_version <- if (is.null(report_header) || !length(report_header$version_build))
    NA_character_ else as.character(report_header$version_build[[1L]])
  if (!is.null(data)) {
    input_row$status <- "available"
    input_row$start_year <- data$styr
    input_row$end_year <- data$endyr
    input_row$seasons <- data$nseas
    input_row$sexes <- data$Nsexes
    input_row$age_bins <- data$Nages
    input_row$areas <- data$N_areas
    input_row$fleets <- data$Nfleets
    input_row$catch_rows <- if (is.data.frame(data$catch)) nrow(data$catch) else NA_integer_
    # CPUEinfo is the configured series table, not the abundance observation
    # count. Prefer input CPUE data rows; fall back to finite observations in
    # the saved Report.sso extraction when that field is absent.
    input_row$index_rows <- if (is.data.frame(data$CPUE)) nrow(data$CPUE) else
      if (is.data.frame(parsed$cpue) && "Obs" %in% names(parsed$cpue))
        sum(is.finite(suppressWarnings(as.numeric(as.character(parsed$cpue$Obs))))) else NA_integer_
    input_row$age_composition_rows <- if (is.data.frame(data$agecomp)) nrow(data$agecomp) else NA_integer_
    input_row$length_composition_rows <- if (is.data.frame(data$lencomp)) nrow(data$lencomp) else NA_integer_
    input_row$reason <- if (identical(input_row$input_names_match_report, FALSE))
      "Starter and saved report input filenames differ; the report-named data file was preferred where available." else ""
  } else {
    input_row$status <- if (length(data_candidates) > 1L && is.na(preferred_data))
      "ambiguous_input_data_files" else if (data_error) "input_parse_error" else "input_data_unavailable"
    input_row$reason <- if (data_error) data_error_message else
      if (length(data_candidates) > 1L && is.na(preferred_data))
        paste("Multiple data files found without an unambiguous starter/report reference:",
              paste(data_candidates, collapse = ", ")) else
        "No unambiguous readable data file was identified."
  }
  record_timing("assessment_configuration_and_data_extraction", stage,
    status = if (identical(input_row$status, "available")) "available" else input_row$status,
    detail = paste("SS3 data file:", input_row$input_data_file))

  stage <- proc.time()[["elapsed"]]
  diagnostics_one <- diagnostics[[assessment_id]]
  trajectory <- if (!is.null(parsed)) tryCatch(ss3_extract_trajectories(saved), error = function(e) e) else
    structure(data.frame(), class = "data.frame")
  trajectory_status <- if (inherits(trajectory, "error")) "calculation_error" else
    if (!is.null(parsed) && nrow(trajectory)) "available" else "unavailable"
  trajectory_reason <- if (inherits(trajectory, "error")) conditionMessage(trajectory) else
    if (trajectory_status == "unavailable") read_reason else ""
  if (inherits(trajectory, "error")) trajectory <- data.frame()
  if (nrow(trajectory)) trajectory$assessment_id <- assessment_id
  record_timing("population_trajectory_extraction", stage, status = trajectory_status)

  stage <- proc.time()[["elapsed"]]
  covariance <- if (!is.null(parsed)) parsed$CoVar else NULL
  covariance_dim <- if (is.matrix(covariance) || is.data.frame(covariance)) dim(covariance) else integer()
  covariance_summary <- data.frame(assessment_id = assessment_id,
    status = if (length(covariance_dim) == 2L && all(covariance_dim > 0L)) "available" else "unavailable",
    rows = if (length(covariance_dim) == 2L) covariance_dim[[1L]] else NA_integer_,
    columns = if (length(covariance_dim) == 2L) covariance_dim[[2L]] else NA_integer_,
    stringsAsFactors = FALSE)

  uncertainty <- data.frame(assessment_id = assessment_id,
    quantity = c("SSB", "recruitment", "catch", "fishing_mortality"),
    status = "unavailable", stringsAsFactors = FALSE)
  if (!is.null(parsed)) {
    stock <- tryCatch(ss3diags2::ss3stk(parsed, output = "mle"), error = function(e) NULL)
    se <- if (is.null(stock)) NULL else attr(stock, "se.log")
    quantities <- c("SSB", "Rec", "Catch", "F")
    uncertainty$status <- vapply(quantities, function(q)
      if (!is.null(se[[q]]) && length(se[[q]])) "available_from_saved_covariance" else
        "unavailable_from_saved_output", character(1))
  }
  record_timing("saved_uncertainty_extraction", stage,
    status = if (!is.null(parsed)) "available_or_unavailable_from_saved_output" else "unavailable")

  status_rows <- list()
  diagnostic_fields <- c("index_residuals", "age_residuals", "pearson_age", "osa_age",
    "osa_test", "osa_length", "osa_test_length", "pearson_caal", "osa_caal", "osa_test_caal",
    "runs_index", "runs_age", "retrospective", "mohn")
  for (field in diagnostic_fields) {
    result <- diagnostics_one[[field]]
    status_rows[[length(status_rows) + 1L]] <- data.frame(assessment_id = assessment_id,
      diagnostic = field, status = if (is.null(result)) "unavailable" else result$status,
      reason = if (is.null(result)) read_reason else result$reason,
      warnings = if (is.null(result)) "" else paste(result$warnings, collapse = " | "),
      stringsAsFactors = FALSE)
  }
  status_rows[[length(status_rows) + 1L]] <- data.frame(assessment_id = assessment_id,
    diagnostic = "population_trajectories", status = trajectory_status,
    reason = trajectory_reason, warnings = "", stringsAsFactors = FALSE)
  if (length(diagnostics_one$hindcast)) for (q in names(diagnostics_one$hindcast)) {
    z <- diagnostics_one$hindcast[[q]]
    status_rows[[length(status_rows) + 1L]] <- data.frame(assessment_id = assessment_id,
      diagnostic = paste("hindcast", q), status = z$status, reason = z$reason,
      warnings = paste(z$warnings, collapse = " | "), stringsAsFactors = FALSE)
  }
  status_table <- do.call(rbind, status_rows)

  residual_rows <- list()
  for (field in c("index_residuals", "age_residuals", "pearson_age", "osa_age", "osa_length", "pearson_caal", "osa_caal")) {
    z <- diagnostics_one[[field]]
    if (!is.null(z) && identical(z$status, "available")) {
      value <- tryCatch(as.data.frame(ss3diags2::flqs2long(z$value)), error = function(e) NULL)
      if (!is.null(value)) {
        value$assessment_id <- assessment_id
        value$diagnostic <- field
        residual_rows[[length(residual_rows) + 1L]] <- value
      }
    }
  }
  residual_table <- ss3_bind_rows(residual_rows)
  osa_rows <- list()
  for (field in c("osa_test", "osa_test_length", "osa_test_caal")) {
    z <- diagnostics_one[[field]]
    if (!is.null(z) && identical(z$status, "available")) {
      value <- as.data.frame(z$value)
      value$assessment_id <- assessment_id
      value$quantity <- switch(field, osa_test = "age", osa_test_length = "length", osa_test_caal = "conditional age-at-length")
      osa_rows[[length(osa_rows) + 1L]] <- value
    }
  }
  osa_table <- ss3_bind_rows(osa_rows)
  parameter_table <- if (!is.null(parsed) && is.data.frame(parsed$parameters)) parsed$parameters else data.frame()
  fleets <- if (!is.null(parsed)) tryCatch(ss3diags2::ss3_fleets(parsed), error = function(e) NULL) else NULL
  fleet_table <- if (is.data.frame(fleets)) fleets else data.frame()
  if (nrow(parameter_table)) parameter_table$assessment_id <- assessment_id
  if (nrow(fleet_table)) fleet_table$assessment_id <- assessment_id
  convergence <- if (!is.null(parsed)) ss3_convergence_summary(saved) else data.frame()
  if (nrow(convergence)) convergence$assessment_id <- assessment_id
  warnings <- if (!is.null(parsed)) c(saved$reader_warnings, as.character(parsed$warnings)) else character()
  warnings <- warnings[!is.na(warnings) & nzchar(warnings)]
  warning_table <- data.frame(assessment_id = assessment_id,
    status = if (length(warnings)) "warning_recorded" else "none_recorded",
    warning = if (length(warnings)) warnings else "", stringsAsFactors = FALSE)

  stage <- proc.time()[["elapsed"]]
  inventory_after <- ss3_inventory(source_dir)
  source_paths <- sort(union(inventory_before$relative_path, inventory_after$relative_path))
  before_index <- match(source_paths, inventory_before$relative_path)
  after_index <- match(source_paths, inventory_after$relative_path)
  hash_before <- inventory_before$sha256[before_index]
  hash_after <- inventory_after$sha256[after_index]
  source_integrity <- data.frame(relative_path = source_paths,
    sha256_before = hash_before, sha256_after = hash_after,
    status = ifelse(is.na(hash_before), "added_during_review",
      ifelse(is.na(hash_after), "removed_during_review",
        ifelse(hash_before == hash_after, "unchanged", "changed_during_review"))),
    stringsAsFactors = FALSE)
  record_timing("post_review_input_integrity_inventory", stage,
    detail = paste(nrow(inventory_after), "files rehashed"))

  package_names <- c("r4ss", "ss3diags2", "ss3diags", "FLCore", "ggplot2", "gridExtra",
                     "rmarkdown", "knitr", "quarto")
  package_provenance <- do.call(rbind, lapply(package_names, function(pkg) {
    path <- find.package(pkg, quiet = TRUE)
    d <- if (length(path)) read.dcf(file.path(path, "DESCRIPTION"),
      fields = c("Version", "RemoteRepo", "RemoteSha", "Built")) else matrix(NA_character_, nrow = 1L,
      ncol = 4L, dimnames = list(NULL, c("Version", "RemoteRepo", "RemoteSha", "Built")))
    data.frame(package = pkg, version = d[1L, "Version"], remote_repo = d[1L, "RemoteRepo"],
      remote_sha = d[1L, "RemoteSha"], built = d[1L, "Built"], stringsAsFactors = FALSE)
  }))

  write.csv(inventory_before, file.path(output_path, "file-inventory.csv"), row.names = FALSE)
  write.csv(model_set$metadata, file.path(output_path, "assessment-metadata.csv"), row.names = FALSE)
  write.csv(input_row, file.path(output_path, "input-coverage.csv"), row.names = FALSE)
  write.csv(status_table, file.path(output_path, "diagnostic-status.csv"), row.names = FALSE)
  write.csv(scorecard, file.path(output_path, "screening-scorecard.csv"), row.names = FALSE)
  write.csv(convergence, file.path(output_path, "convergence.csv"), row.names = FALSE)
  write.csv(trajectory, file.path(output_path, "population-trajectories.csv"), row.names = FALSE)
  write.csv(residual_table, file.path(output_path, "residuals.csv"), row.names = FALSE)
  write.csv(osa_table, file.path(output_path, "osa-anderson-darling.csv"), row.names = FALSE)
  write.csv(parameter_table, file.path(output_path, "parameter-estimates.csv"), row.names = FALSE)
  write.csv(fleet_table, file.path(output_path, "fleet-configuration.csv"), row.names = FALSE)
  write.csv(covariance_summary, file.path(output_path, "covariance-availability.csv"), row.names = FALSE)
  write.csv(uncertainty, file.path(output_path, "trajectory-uncertainty.csv"), row.names = FALSE)
  write.csv(model_set$retrospective_inventory, file.path(output_path, "retrospective-inventory.csv"), row.names = FALSE)
  write.csv(warning_table, file.path(output_path, "saved-warnings.csv"), row.names = FALSE)
  write.csv(source_integrity, file.path(output_path, "source-integrity.csv"), row.names = FALSE)
  write.csv(package_provenance, file.path(output_path, "software-provenance.csv"), row.names = FALSE)
  if (any(source_integrity$status != "unchanged"))
    stop("Assessment source files changed during the review; see source-integrity.csv.", call. = FALSE)

  bundle <- list(assessment_id = assessment_id, assessment_dir = source_dir,
    read_status = read_status, read_reason = read_reason, saved = saved, model_set = model_set,
    diagnostics = diagnostics_one, scorecard = scorecard, input_coverage = input_row,
    diagnostic_status = status_table, trajectories = trajectory, uncertainty = uncertainty,
    covariance = covariance_summary, convergence = convergence, warnings = warning_table,
    inventory = inventory_before, source_integrity = source_integrity,
    software = package_provenance, settings = list(osa_seed = osa_seed,
      osa_simulations = osa_simulations, osa_alpha = osa_alpha,
      runs_p_threshold = runs_p_threshold, adjusted_mase_threshold = adjusted_mase_threshold,
      mase_baseline_floor = mase_baseline_floor, rho_range = rho_range),
    life_history = life_history)
  utils::write.csv(data.frame(classification = life_history$classification,
    maximum_age = life_history$maximum_age, source = life_history$source,
    analyst_override = life_history$analyst_override,
    rho_lower = if (length(life_history$rho_range)) life_history$rho_range[[1L]] else NA_real_,
    rho_upper = if (length(life_history$rho_range)) life_history$rho_range[[2L]] else NA_real_),
    file.path(output_path, "life-history-classification.csv"), row.names = FALSE)
  data_file <- file.path(output_path, "assessment-review-data.rds")
  stage <- proc.time()[["elapsed"]]
  saveRDS(bundle, data_file)
  record_timing("analytical_bundle_construction_and_write", stage,
    detail = paste(file.info(data_file)$size, "bytes"))
  review_timings <- if (length(timing_rows)) do.call(rbind, timing_rows) else data.frame()
  detailed_timings <- list(review_timings)
  if (is.data.frame(model_set$timings) && nrow(model_set$timings)) {
    z <- model_set$timings
    z$detail <- ifelse(z$component == "retrospective_read", "Saved retrospective Report.sso extraction.",
      "Saved main Report.sso extraction.")
    detailed_timings[[length(detailed_timings) + 1L]] <- z[, names(review_timings), drop = FALSE]
  }
  diagnostic_timings <- attr(diagnostics, "timings")
  if (is.data.frame(diagnostic_timings) && nrow(diagnostic_timings)) {
    z <- diagnostic_timings
    z$item <- z$model
    z$detail <- "Existing validated diagnostic function applied to saved outputs."
    detailed_timings[[length(detailed_timings) + 1L]] <- z[, names(review_timings), drop = FALSE]
  }
  utils::write.csv(do.call(rbind, detailed_timings),
    file.path(output_path, "stockpilot-review-component-timing.csv"), row.names = FALSE, na = "")
  report_file <- NA_character_
  if (isTRUE(render_html)) {
    if (!requireNamespace("rmarkdown", quietly = TRUE)) stop("rmarkdown is required to render HTML.", call. = FALSE)
    report_file <- rmarkdown::render("ss3-wise/workflows/templates/assessment-review.Rmd",
      output_format = "html_document", output_file = "assessment-review.html",
      output_dir = output_path,
      params = list(data_file = normalizePath(data_file, winslash = "/"),
                    assessment_id = assessment_id),
      envir = new.env(parent = globalenv()), quiet = TRUE)
  }
  invisible(list(bundle = bundle, output_dir = normalizePath(output_path, winslash = "/"),
                 report = report_file))
}
