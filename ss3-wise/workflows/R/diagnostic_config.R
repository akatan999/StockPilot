# Shared diagnostic switches for reports and linear presentations.
# Defaults preserve the approved Phase 7 standard and extended content.

ss3_diagnostic_switches <- function() {
  defaults <- stats::setNames(rep(TRUE, 18L), c(
    "convergence", "index_residuals", "composition_residuals", "runs_tests",
    "osa_residuals", "osa_statistical_tests", "retrospective_analysis",
    "hindcast_mase", "process_error_residuals", "recruitment_deviations",
    "parameter_correlations_uncertainty", "parameter_estimates",
    "likelihood_components", "francis_composition_weights",
    "other_advanced_diagnostics", "diagnostic_coverage", "scorecard",
    "reference_point_trajectories"))
  defaults[["diagnostic_coverage"]] <- FALSE
  defaults
}

ss3_reference_point_bases <- function() {
  c("assessment_target", "MSY", "dynamic_B0")
}

ss3_workflow_options <- function() {
  list(execution = list(run_model = FALSE, run_retrospectives = FALSE,
      retrospective_peels = 5L, workers = 1L, reuse_valid_runs = TRUE,
      force_fresh = FALSE, executable = NULL, preserve_source = TRUE),
    outputs = list(generate_plots = TRUE, standard_presentation = TRUE,
      extended_presentation = TRUE, hierarchical_presentation = TRUE,
      html_report = TRUE, word_report = TRUE, forecasts = FALSE),
    forecasts = list(kobe_density = TRUE, density_years = NULL,
      density_scenarios = c(0.6, 1.0, 1.4), density_levels = c(0.5, 0.8, 0.95),
      probability_plot = TRUE,
      scenario_table_columns = c("f_ratio", "reported_f", "catch_intermediate_year",
        "catch_advice_year", "catch_subsequent_year",
        "ssb_subsequent_year", "catch_change", "ssb_change",
        "p_f_above_reference", "p_below_blim", "p_above_btarget")),
    reference_points = list(dynamic_B0_years = 3L,
      six_panel_comparison = TRUE, kobe_plot = TRUE,
      regulated_dynamic_enabled = TRUE,
      regulated_biology_window_years = 5L,
      regulated_recruitment_window_years = 15L,
      regulated_recruitment_estimator = "Lognormal bias-corrected mean",
      regulated_dynamic_B0_years = 3L,
      regulated_biomass_target_fraction = 0.30,
      biomass_threshold_basis = "equilibrium_B0",
      blim_fraction = 0.15, btarget_fraction = 0.30,
      explicit_Blim = NULL, explicit_Btarget = NULL),
    regime_switch = list(minimum_persistence_years = 5L,
      stars_L = 10L, stars_p = 0.10, window_changes = "Analyst approval required"),
    reporting = list(configuration_applied = NULL, configuration_calendar = NULL,
      explicit_settings = character()))
}

ss3_merge_workflow_options <- function(defaults, overrides = NULL) {
  if (is.null(overrides)) return(defaults)
  if (!is.list(overrides)) stop("Workflow options must be supplied as a named list.")
  unknown <- setdiff(names(overrides), names(defaults))
  if (length(unknown)) stop("Unknown workflow option group(s): ", paste(unknown, collapse = ", "))
  for (group in names(overrides)) {
    if (!is.list(overrides[[group]])) stop("Workflow option group '", group, "' must be a named list.")
    unknown_items <- setdiff(names(overrides[[group]]), names(defaults[[group]]))
    if (length(unknown_items)) stop("Unknown ", group, " option(s): ", paste(unknown_items, collapse = ", "))
    defaults[[group]][names(overrides[[group]])] <- overrides[[group]]
  }
  defaults
}

ss3_diagnostic_config <- function(preset = c("standard", "extended", "custom"), switches = NULL,
                                  reference_point_basis = "assessment_target",
                                  workflow_options = NULL) {
  preset <- match.arg(preset)
  if (!is.character(reference_point_basis) || length(reference_point_basis) != 1L ||
      is.na(reference_point_basis) || !reference_point_basis %in% ss3_reference_point_bases()) {
    stop("reference_point_basis must be one of: ",
      paste(ss3_reference_point_bases(), collapse = ", "))
  }
  defaults <- ss3_diagnostic_switches()
  if (!is.null(switches)) {
    if (is.list(switches)) switches <- unlist(switches, use.names = TRUE)
    if (!is.logical(switches) || is.null(names(switches)) || any(!nzchar(names(switches)))) {
      stop("Diagnostic switch overrides must be a named logical vector or list.")
    }
    unknown <- setdiff(names(switches), names(defaults))
    if (length(unknown)) stop("Unknown diagnostic switch(es): ", paste(unknown, collapse = ", "))
    if (anyNA(switches) || any(lengths(as.list(switches)) != 1L)) {
      stop("Each diagnostic switch must be one TRUE or FALSE value.")
    }
    defaults[names(switches)] <- switches
  }
  workflow <- ss3_merge_workflow_options(ss3_workflow_options(), workflow_options)
  structure(list(preset = if (is.null(switches)) preset else "custom",
    switches = as.list(defaults), reference_point_basis = reference_point_basis,
    execution = workflow$execution, outputs = workflow$outputs,
    forecasts = workflow$forecasts,
    reference_points = workflow$reference_points, regime_switch = workflow$regime_switch,
    reporting = workflow$reporting),
    class = "ss3_diagnostic_config")
}

# Resolve explicit module selections in a short natural-language request to
# the existing switch names. This is intentionally a small rule set, not a
# second diagnostics configuration system.
ss3_diagnostic_config_from_request <- function(request) {
  if (!is.character(request) || length(request) != 1L || is.na(request) || !nzchar(trimws(request))) {
    stop("A single non-empty natural-language diagnostic request is required.")
  }
  text <- tolower(request)
  base_preset <- if (grepl("\\bextended\\b", text, perl = TRUE)) "extended" else "standard"
  basis_mentions <- c(
    assessment_target = grepl("\\b(assessment\\s+target|target[- ]based|target reference point|target basis)\\b", text, perl = TRUE),
    MSY = grepl("\\b(msy|maximum sustainable yield)\\b", text, perl = TRUE),
    dynamic_B0 = grepl("\\b(dynamic\\s*b\\s*0|dynamic\\s+unfished biomass|b0\\s*dynamic)\\b", text, perl = TRUE))
  selected_bases <- names(basis_mentions)[basis_mentions]
  if (length(selected_bases) > 1L) {
    stop("The request specifies conflicting reference-point bases: ",
      paste(selected_bases, collapse = ", "))
  }
  reference_point_basis <- if (length(selected_bases)) selected_bases[[1L]] else "assessment_target"
  switches <- ss3_diagnostic_config(base_preset)$switches
  if (grepl("\\b(including|include)\\b[^.]*\\bprocess error\\b", text, perl = TRUE)) {
    switches$process_error_residuals <- TRUE
  }
  workflow <- ss3_workflow_options()
  if (grepl("\\b(run|execute|rerun)\\b[^.]*\\b(model|assessment|ss3)\\b", text, perl = TRUE)) {
    workflow$execution$run_model <- TRUE
  }
  if (grepl("\\b(retrospective|peel)s?\\b", text, perl = TRUE)) {
    workflow$execution$run_retrospectives <- TRUE
    count <- regmatches(text, regexpr("\\b[0-9]+\\s+(?:new\\s+)?(?:retrospective\\s+)?peels?\\b", text, perl = TRUE))
    if (length(count) && nzchar(count)) workflow$execution$retrospective_peels <-
      as.integer(sub("^([0-9]+).*$", "\\1", count))
  }
  worker <- regmatches(text, regexpr("\\b[0-9]+\\s+(?:parallel\\s+)?workers?\\b", text, perl = TRUE))
  if (length(worker) && nzchar(worker)) workflow$execution$workers <-
    as.integer(sub("^([0-9]+).*$", "\\1", worker))
  if (grepl("\\b(force fresh|fresh execution|do not reuse|don't reuse|regenerate all)\\b", text, perl = TRUE)) {
    workflow$execution$force_fresh <- TRUE
    workflow$execution$reuse_valid_runs <- FALSE
  }
  if (grepl("\\b(hierarchical|clickable topic)\\b", text, perl = TRUE)) workflow$outputs$hierarchical_presentation <- TRUE
  if (grepl("\\bextended\\b", text, perl = TRUE)) workflow$outputs$extended_presentation <- TRUE
  if (grepl("\\bstandard\\b", text, perl = TRUE)) workflow$outputs$standard_presentation <- TRUE
  if (grepl("\\bword|docx\\b", text, perl = TRUE)) workflow$outputs$word_report <- TRUE
  if (grepl("\\bhtml\\b", text, perl = TRUE)) workflow$outputs$html_report <- TRUE
  if (grepl("\\b(forecast|forecasts|forecasting)\\b", text, perl = TRUE)) workflow$outputs$forecasts <- TRUE
  if (grepl("\\b(no|without|exclude|excluding)\\b[^.]*\\bforecast(s|ing)?\\b", text, perl = TRUE)) workflow$outputs$forecasts <- FALSE
  density_years <- regmatches(text, regexec("\\b(?:kobe )?(?:density )?(?:contours? )?(?:for )?(?:years? )?([0-9]{4})\\s*(?:to|through|[-–])\\s*([0-9]{4})\\b", text, perl = TRUE))[[1L]]
  if (length(density_years) > 2L) workflow$forecasts$density_years <-
    seq.int(as.integer(density_years[2L]), as.integer(density_years[3L]))
  scenario_values <- regmatches(text, gregexpr("\\b(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)\\s*(?:x|×)\\s*(?:f\\s*(?:ref|reference|msy|target))?\\b", text, perl = TRUE))[[1L]]
  if (length(scenario_values) && scenario_values[[1L]] != "") {
    multipliers <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", scenario_values)))
    multipliers <- unique(multipliers[is.finite(multipliers)])
    if (length(multipliers)) workflow$forecasts$density_scenarios <- multipliers
  }
  contour_levels <- regmatches(text, gregexpr("\\b(50|80|95)\\s*%", text, perl = TRUE))[[1L]]
  if (length(contour_levels) && contour_levels[[1L]] != "") {
    levels <- unique(as.numeric(gsub("[^0-9]", "", contour_levels)) / 100)
    if (length(levels)) workflow$forecasts$density_levels <- levels
  }
  if (grepl("\\b(no|without|exclude|excluding)\\b[^.]*\\bdensity|\\bno kobe contours?\\b", text, perl = TRUE)) workflow$forecasts$kobe_density <- FALSE
  if (grepl("\\b(include|show|add)\\b[^.]*\\b(risk\\s+probability|probability[- ]of[- ]risk|risk|probability) plot\\b", text, perl = TRUE)) workflow$forecasts$probability_plot <- TRUE
  if (grepl("\\b(no|without|exclude|excluding|omit|remove|disable)\\b[^.]*\\b(risk\\s+probability|probability[- ]of[- ]risk|risk|probability) plot\\b", text, perl = TRUE)) workflow$forecasts$probability_plot <- FALSE
  if (grepl("\\bwithout plots|no diagnostic plots\\b", text, perl = TRUE)) workflow$outputs$generate_plots <- FALSE
  dynamic_years <- regmatches(text, regexpr("\\b[0-9]+\\s+(?:last\\s+)?(?:fitted\\s+)?assessment years?\\b", text, perl = TRUE))
  if (length(dynamic_years) && nzchar(dynamic_years)) workflow$reference_points$dynamic_B0_years <-
    as.integer(sub("^([0-9]+).*$", "\\1", dynamic_years))
  if (grepl("\\b(regulated|current[- ]productivity)\\s+dynamic\\s*b\\s*0\\b", text, perl = TRUE)) {
    workflow$reference_points$regulated_dynamic_enabled <- TRUE
  }
  bio_window <- regmatches(text, regexec("\\b([0-9]+)\\s*[- ]year\\s+biology\\s+(?:averaging\\s+)?window\\b", text, perl = TRUE))[[1L]]
  if (length(bio_window) > 1L) workflow$reference_points$regulated_biology_window_years <- as.integer(bio_window[2L])
  recruitment_window <- regmatches(text, regexec("\\b([0-9]+)\\s*[- ]year\\s+(?:recruitment|productivity)\\s+(?:productivity\\s+)?(?:averaging\\s+)?window\\b", text, perl = TRUE))[[1L]]
  if (length(recruitment_window) > 1L) workflow$reference_points$regulated_recruitment_window_years <- as.integer(recruitment_window[2L])
  dynamic_average <- regmatches(text, regexec("\\b([0-9]+)\\s+(?:terminal|last)\\s+(?:fitted\\s+)?assessment years?\\b", text, perl = TRUE))[[1L]]
  if (length(dynamic_average) > 1L) workflow$reference_points$regulated_dynamic_B0_years <- as.integer(dynamic_average[2L])
  regulated_target <- regmatches(text, regexec("\\b([0-9]+(?:\\.[0-9]+)?)\\s*%\\s*(?:regulated\\s+)?b\\s*0\\s+(?:target|biomass target)\\b", text, perl = TRUE))[[1L]]
  if (length(regulated_target) > 1L) workflow$reference_points$regulated_biomass_target_fraction <- as.numeric(regulated_target[2L]) / 100
  if (grepl("\\blognormal\\s+bias[- ]corrected\\s+mean\\b", text, perl = TRUE)) {
    workflow$reference_points$regulated_recruitment_estimator <- "Lognormal bias-corrected mean"
  }
  threshold_bases <- c(
    equilibrium_B0 = grepl("\\b(conventional|equilibrium|equilibrium-based)\\s+b\\s*0\\b", text, perl = TRUE),
    dynamic_B0 = grepl("\\b(dynamic\\s*b\\s*0|dynamic\\s+unfished biomass)\\b", text, perl = TRUE),
    explicit = grepl("\\b(explicit|user[- ]specified)\\s+(biomass )?(reference points|thresholds|blim|btarget)\\b", text, perl = TRUE))
  selected_threshold_bases <- names(threshold_bases)[threshold_bases]
  if (length(selected_threshold_bases) > 1L) stop("The request specifies conflicting biomass-threshold bases.")
  if (length(selected_threshold_bases)) workflow$reference_points$biomass_threshold_basis <- selected_threshold_bases[[1L]]
  blim_fraction <- regmatches(text, regexec("\\bblim\\s*(?:=|of)?\\s*([0-9]+(?:\\.[0-9]+)?)\\s*%\\s*b\\s*0\\b", text, perl = TRUE))[[1L]]
  if (length(blim_fraction) > 1L) workflow$reference_points$blim_fraction <- as.numeric(blim_fraction[2L]) / 100
  btarget_fraction <- regmatches(text, regexec("\\bbtarget\\s*(?:=|of)?\\s*([0-9]+(?:\\.[0-9]+)?)\\s*%\\s*b\\s*0\\b", text, perl = TRUE))[[1L]]
  if (length(btarget_fraction) > 1L) workflow$reference_points$btarget_fraction <- as.numeric(btarget_fraction[2L]) / 100
  explicit_blim <- regmatches(text, regexec("\\bblim\\s*(?:=|of)\\s*([0-9]+(?:\\.[0-9]+)?)\\s*(?:tonnes?|t)\\b", text, perl = TRUE))[[1L]]
  if (length(explicit_blim) > 1L) workflow$reference_points$explicit_Blim <- as.numeric(explicit_blim[2L])
  explicit_btarget <- regmatches(text, regexec("\\bbtarget\\s*(?:=|of)\\s*([0-9]+(?:\\.[0-9]+)?)\\s*(?:tonnes?|t)\\b", text, perl = TRUE))[[1L]]
  if (length(explicit_btarget) > 1L) workflow$reference_points$explicit_Btarget <- as.numeric(explicit_btarget[2L])
  exclusion <- regmatches(text, regexpr("\\b(excluding|exclude)\\b[^.]*", text, perl = TRUE))
  if (length(exclusion) && nzchar(exclusion)) {
    if (grepl("\\bretrospective\\b", exclusion, perl = TRUE)) switches$retrospective_analysis <- FALSE
    if (grepl("\\bhindcast\\b", exclusion, perl = TRUE)) switches$hindcast_mase <- FALSE
    if (grepl("\\bosa\\b", exclusion, perl = TRUE)) {
      switches$osa_residuals <- FALSE
      switches$osa_statistical_tests <- FALSE
    }
  }
  out <- ss3_diagnostic_config("custom", switches,
    reference_point_basis = reference_point_basis, workflow_options = workflow)
  out$base_preset <- base_preset
  out
}

ss3_resolve_diagnostic_config <- function(config = NULL, preset = "standard") {
  if (is.null(config)) return(ss3_diagnostic_config(preset = preset))
  if (inherits(config, "ss3_diagnostic_config")) {
    config_preset <- if (is.null(config$preset) || !length(config$preset)) preset else config$preset
    basis <- config$reference_point_basis
    if (is.null(basis) || !length(basis)) basis <- "assessment_target"
    resolved <- ss3_diagnostic_config(preset = config_preset, switches = config$switches,
      reference_point_basis = basis, workflow_options = list(
        execution = config$execution, outputs = config$outputs,
        forecasts = config$forecasts, reference_points = config$reference_points,
        regime_switch = if (is.null(config$regime_switch)) list() else config$regime_switch,
        reporting = if (is.null(config$reporting)) list() else config$reporting))
    resolved$preset <- config_preset
    return(resolved)
  }
  ss3_diagnostic_config(preset = preset, switches = config)
}

ss3_scorecard_switch <- function(diagnostic) {
  label <- tolower(trimws(as.character(diagnostic)))
  if (grepl("^runs\\b", label)) return("runs_tests")
  if (grepl("^adjusted mase\\b", label)) return("hindcast_mase")
  if (grepl("mohn|forecast rho", label)) return("retrospective_analysis")
  "other_advanced_diagnostics"
}

ss3_filter_diagnostic_scorecard <- function(scorecard, config) {
  if (!is.data.frame(scorecard) || !nrow(scorecard)) return(scorecard)
  if (!all(c("diagnostic", "value", "threshold", "status") %in% names(scorecard))) {
    stop("Diagnostic scorecard must contain diagnostic, value, threshold, and status columns.")
  }
  switches <- ss3_resolve_diagnostic_config(config)$switches
  keep <- if (is.null(switches$scorecard)) TRUE else switches$scorecard
  # The scorecard's visibility is governed by whether any score-bearing module
  # is enabled; rows retain their existing values, statuses, and thresholds.
  if (!isTRUE(keep)) return(scorecard[FALSE, , drop = FALSE])
  row_modules <- vapply(scorecard$diagnostic, ss3_scorecard_switch, character(1))
  included <- vapply(row_modules, function(module) isTRUE(switches[[module]]), logical(1))
  scorecard[included, , drop = FALSE]
}

ss3_diagnostic_coverage <- function(bundle, config, auxiliary_status = list()) {
  switches <- ss3_resolve_diagnostic_config(config)$switches
  diagnostics <- if (is.null(bundle$diagnostics)) list() else bundle$diagnostics
  parsed <- bundle$saved$parsed
  status_table <- bundle$diagnostic_status
  status_for <- function(key) {
    if (is.list(diagnostics[[key]]) && length(diagnostics[[key]]$status)) {
      return(as.character(diagnostics[[key]]$status[[1L]]))
    }
    if (is.data.frame(status_table) && all(c("diagnostic", "status") %in% names(status_table))) {
      value <- status_table$status[status_table$diagnostic == key]
      if (length(value)) return(as.character(value[[1L]]))
    }
    NA_character_
  }
  has_rows <- function(x) (is.data.frame(x) || is.matrix(x)) && NROW(x) > 0L
  composition <- has_rows(parsed$agedbase) || has_rows(parsed$lendbase)
  index <- has_rows(parsed$cpue)
  specs <- list(
    convergence = list(keys = character(), supported = !is.null(parsed) &&
      is.data.frame(bundle$convergence) && nrow(bundle$convergence) > 0L,
      present = is.data.frame(bundle$convergence) && nrow(bundle$convergence) > 0L),
    index_residuals = list(keys = "index_residuals", supported = index),
    composition_residuals = list(keys = c("age_residuals", "pearson_age"), supported = composition),
    runs_tests = list(keys = c("runs_index", "runs_age"), supported = index || composition),
    osa_residuals = list(keys = c("osa_age", "osa_length"), supported = composition),
    osa_statistical_tests = list(keys = c("osa_test", "osa_test_length"), supported = composition),
    retrospective_analysis = list(keys = c("retrospective", "mohn"), supported = TRUE),
    hindcast_mase = list(keys = paste("hindcast", c("cpue", "age", "len")), supported = index || composition),
    process_error_residuals = list(keys = character(), supported = !is.null(parsed) &&
      !identical(parsed$SpawnOutputUnits, "numbers")),
    recruitment_deviations = list(keys = character(), supported = !is.null(parsed)),
    parameter_correlations_uncertainty = list(keys = character(), supported =
      is.data.frame(bundle$covariance) && nrow(bundle$covariance) > 0L ||
      is.data.frame(bundle$uncertainty) && nrow(bundle$uncertainty) > 0L,
      present = is.data.frame(bundle$covariance) && nrow(bundle$covariance) > 0L ||
      is.data.frame(bundle$uncertainty) && nrow(bundle$uncertainty) > 0L),
    parameter_estimates = list(keys = character(), supported = has_rows(parsed$parameters),
      present = has_rows(parsed$parameters)),
    likelihood_components = list(keys = character(), supported = has_rows(parsed$likelihoods_used),
      present = has_rows(parsed$likelihoods_used)),
    francis_composition_weights = list(keys = character(), supported = composition),
    other_advanced_diagnostics = list(keys = character(), supported = TRUE),
    diagnostic_coverage = list(keys = character(), supported = TRUE, present = TRUE),
    scorecard = list(keys = character(), supported = is.data.frame(bundle$scorecard) && nrow(bundle$scorecard) > 0L,
      present = is.data.frame(bundle$scorecard) &&
        nrow(ss3_filter_diagnostic_scorecard(bundle$scorecard, config)) > 0L),
    reference_point_trajectories = list(keys = character(), supported =
      !is.null(parsed) && is.data.frame(parsed$derived_quants) &&
        any(grepl("^(SSB_(Btgt|MSY|unfished)|annF_Btgt)$", parsed$derived_quants$Label)),
      present = !is.null(parsed) && is.data.frame(parsed$derived_quants) &&
        any(grepl("^(SSB_(Btgt|MSY|unfished)|annF_Btgt)$", parsed$derived_quants$Label)))
  )
  rows <- lapply(names(switches), function(module) {
    enabled <- isTRUE(switches[[module]])
    spec <- specs[[module]]
    statuses <- if (!is.null(spec) && length(spec$keys))
      vapply(spec$keys, status_for, character(1)) else character()
    extra <- auxiliary_status[[module]]
    if (!is.null(extra) && length(extra)) statuses <- c(statuses, as.character(extra))
    statuses <- statuses[!is.na(statuses) & nzchar(statuses)]
    statuses[statuses == "applicable_but_unavailable"] <- "unavailable"
    statuses[statuses == "not applicable"] <- "not_applicable"
    present <- !is.null(spec$present) && isTRUE(spec$present)
    if (!enabled) {
      state <- "disabled"
      reason <- "Disabled by the shared diagnostic configuration."
    } else if (any(statuses == "calculation_error")) {
      state <- "calculation_error"
      reason <- "At least one selected diagnostic result has a recorded calculation error."
    } else if (any(statuses == "available")) {
      state <- "available"
      reason <- "At least one selected diagnostic result is available in the saved bundle or validated cache."
    } else if (any(statuses == "not_applicable")) {
      state <- "not_applicable"
      reason <- "The selected diagnostic module is not applicable to this assessment."
    } else if (any(statuses == "unavailable")) {
      state <- "unavailable"
      reason <- "The selected diagnostic module could not be resolved from the saved bundle or native plotting functions."
    } else if (present) {
      state <- "available"
      reason <- "The selected diagnostic result is present in the saved bundle."
    } else if (!is.null(spec) && !isTRUE(spec$supported)) {
      state <- "not_applicable"
      reason <- "The selected assessment has no supporting model structure or observations for this module."
    } else {
      state <- "unavailable"
      reason <- "The selected module has no available saved result in the bundle or validated cache."
    }
    data.frame(module = module, enabled = enabled, status = state,
      available_components = if (enabled) sum(statuses == "available") +
        as.integer(present && !any(statuses == "available")) else 0L,
      component_statuses = paste(statuses, collapse = ";"), reason = reason,
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
