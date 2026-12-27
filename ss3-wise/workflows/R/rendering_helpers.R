# Shared stock-title and conditional-section helpers for generic report/deck rendering.

ss3_stock_title <- function(stock_name = NULL, assessment_label = NULL,
                            assessment_id = NULL) {
  value <- stock_name
  if (!is.null(value) && length(value)) value <- as.character(value[[1L]])
  if (is.null(value) || !length(value) || is.na(value) || !nzchar(trimws(value))) {
    value <- assessment_label
  }
  if (!is.null(value) && length(value)) value <- as.character(value[[1L]])
  if (is.null(value) || !length(value) || is.na(value) || !nzchar(trimws(value))) {
    value <- NULL
  }
  if (is.null(value)) return("Stock name not recorded")
  value <- trimws(value)
  # Strip only explicit assessment/run suffixes; retain scientific names and
  # acronyms such as Yellowfin tuna ICCAT.
  value <- sub("[[:space:]]*(?:[—–-][[:space:]]*)?(?:Run[[:space:]_-]*[[:alnum:]]+|R[[:digit:]]+|Model[[:space:]_-]*[[:alnum:]]+)$",
    "", value, ignore.case = TRUE, perl = TRUE)
  if (!nzchar(value)) "Stock name not recorded" else value
}

ss3_filter_optional_blocks <- function(lines, conditions) {
  output <- character()
  active <- TRUE
  stack <- logical()
  for (line in lines) {
    start <- regexec("^\\s*<!-- SS3_IF:([A-Za-z0-9_-]+) -->\\s*$", line)
    start_match <- regmatches(line, start)[[1L]]
    if (length(start_match)) {
      key <- start_match[[2L]]
      if (!key %in% names(conditions)) stop("Unknown optional-content condition: ", key)
      stack <- c(stack, active)
      active <- active && isTRUE(conditions[[key]])
      next
    }
    if (grepl("^\\s*<!-- SS3_END_IF -->\\s*$", line)) {
      if (!length(stack)) stop("Unmatched SS3_END_IF marker.")
      active <- stack[[length(stack)]]
      stack <- stack[-length(stack)]
      next
    }
    if (active) output <- c(output, line)
  }
  if (length(stack)) stop("Unclosed optional-content marker in template.")
  output
}

ss3_assessment_content_conditions <- function(bundle, parsed = bundle$saved$parsed,
                                               diagnostic_config = NULL,
                                               reference_point_content = NULL) {
  switches <- ss3_resolve_diagnostic_config(diagnostic_config)$switches
  has_rows <- function(x) (is.data.frame(x) || is.matrix(x)) && NROW(x) > 0L
  is_available <- function(x) is.list(x) && identical(x$status, "available")
  diagnostics <- bundle$diagnostics
  if (is.null(diagnostics)) diagnostics <- list()
  hindcast <- diagnostics$hindcast
  has_hindcast <- is.list(hindcast) && any(vapply(hindcast, is_available, logical(1)))
  has_age_composition <- has_rows(parsed$agedbase)
  has_length_composition <- has_rows(parsed$lendbase)
  has_conditional_age_composition <- has_rows(parsed$condbase)
  age_fit_summary <- parsed$age_comp_fit_table
  has_age_fit_summary <- has_rows(age_fit_summary) &&
    all(c("Yr", "All_obs_mean", "All_exp_mean") %in% names(age_fit_summary))
  length_fit_summary <- parsed$Length_Comp_Fit_Summary
  has_length_fit_summary <- has_rows(length_fit_summary)
  has_catch <- has_rows(parsed$catch)
  length_compositions <- if (has_length_composition && requireNamespace("ss3diags2", quietly = TRUE)) {
    tryCatch(ss3diags2::ss3_lencomp(parsed), error = function(e) NULL)
  } else NULL
  has_sex_ratio <- is.list(length_compositions) && length(length_compositions) > 0L &&
    any(vapply(length_compositions, function(z) {
      units <- dimnames(z)$unit
      !is.null(units) && all(c("F", "M") %in% units)
    }, logical(1)))
  caal <- if (isTRUE(switches$composition_residuals) && has_rows(parsed$condbase) &&
      requireNamespace("ss3diags2", quietly = TRUE)) {
    tryCatch(ss3diags2::ss3_resid(parsed, quant = "con", long = TRUE), error = function(e) NULL)
  } else NULL
  has_convergence <- is.data.frame(bundle$convergence) && nrow(bundle$convergence) > 0L
  has_likelihoods <- is.data.frame(parsed$likelihoods_used) && nrow(parsed$likelihoods_used) > 0L
  tvdev <- if (isTRUE(switches$recruitment_deviations) && !is.null(parsed) &&
      requireNamespace("ss3diags2", quietly = TRUE)) {
    tryCatch(ss3diags2::ss3_tvdevs(parsed, wtfleet = 0L), error = function(e) NULL)
  } else NULL
  covariance_available <- is.data.frame(bundle$covariance) && nrow(bundle$covariance) > 0L
  process_available <- covariance_available && !identical(parsed$SpawnOutputUnits, "numbers")
  has_osa_age <- is_available(diagnostics$osa_age) && isTRUE(switches$osa_residuals)
  has_osa_length <- is_available(diagnostics$osa_length) && isTRUE(switches$osa_residuals)
  has_osa_caal <- is_available(diagnostics$osa_caal) && isTRUE(switches$osa_residuals)
  has_pearson_caal <- is_available(diagnostics$pearson_caal) && isTRUE(switches$composition_residuals)
  has_osa_tests <- (is_available(diagnostics$osa_test) || is_available(diagnostics$osa_test_length) ||
    is_available(diagnostics$osa_test_caal)) &&
    isTRUE(switches$osa_statistical_tests)
  has_index_residuals <- is_available(diagnostics$index_residuals) && isTRUE(switches$index_residuals)
  has_pearson_age <- is_available(diagnostics$pearson_age) && isTRUE(switches$composition_residuals)
  has_index_runs <- is_available(diagnostics$runs_index) && isTRUE(switches$runs_tests)
  has_runs <- isTRUE(switches$runs_tests) &&
    (is_available(diagnostics$runs_index) || is_available(diagnostics$runs_age) ||
      has_rows(parsed$cpue) || has_age_composition || has_length_composition)
  has_retrospective <- is_available(diagnostics$retrospective) && isTRUE(switches$retrospective_analysis)
  has_hindcast <- has_hindcast && isTRUE(switches$hindcast_mase)
  has_mohn <- is_available(diagnostics$mohn) && isTRUE(switches$retrospective_analysis)
  has_process <- process_available && isTRUE(switches$process_error_residuals)
  has_tvdev <- is.data.frame(tvdev) && nrow(tvdev) > 0L && isTRUE(switches$recruitment_deviations)
  has_parameter_estimates <- has_rows(parsed$parameters) && isTRUE(switches$parameter_estimates)
  has_parameter_uncertainty <- (covariance_available || is.data.frame(bundle$uncertainty) &&
    nrow(bundle$uncertainty) > 0L) && isTRUE(switches$parameter_correlations_uncertainty)
  has_likelihoods <- has_likelihoods && isTRUE(switches$likelihood_components)
  list(
    has_index = has_rows(parsed$cpue),
    has_age_composition = has_age_composition,
    has_length_composition = has_length_composition,
    has_age_or_fit_summary = has_age_composition || has_age_fit_summary,
    has_length_or_fit_summary = has_length_composition || has_length_fit_summary,
    has_conditional_age_composition = has_conditional_age_composition,
    has_age_fit_summary = has_age_fit_summary,
    has_length_fit_summary = has_length_fit_summary,
    has_caal = is.data.frame(caal) && nrow(caal) > 0L,
    has_sex_ratio = has_sex_ratio,
    has_catch = has_catch,
    has_observations = has_catch || has_rows(parsed$cpue) || has_age_composition || has_length_composition || has_conditional_age_composition,
    has_compositions = has_age_composition || has_length_composition || has_conditional_age_composition || has_age_fit_summary || has_length_fit_summary,
    has_convergence = has_convergence && isTRUE(switches$convergence),
    has_likelihoods = has_likelihoods,
    has_alk = !is.null(parsed$ALK) && length(parsed$ALK) > 0L,
    has_trajectories = is.data.frame(bundle$trajectories) && nrow(bundle$trajectories) > 0L,
    has_reference_point_table = isTRUE(switches$reference_point_trajectories) &&
      is.data.frame(reference_point_content$table) && nrow(reference_point_content$table) > 0L,
    has_relative_biomass = isTRUE(switches$reference_point_trajectories) &&
      inherits(reference_point_content$plots$relative_biomass, "ggplot"),
    has_relative_fishing_mortality = isTRUE(switches$reference_point_trajectories) &&
      inherits(reference_point_content$plots$relative_fishing_mortality, "ggplot"),
    has_reference_point_comparison = isTRUE(switches$reference_point_trajectories) &&
      inherits(reference_point_content$plots$comparison, "ggplot"),
    has_reference_point_kobe = isTRUE(switches$reference_point_trajectories) &&
      inherits(reference_point_content$plots$kobe, "ggplot"),
    has_reference_point_content = isTRUE(switches$reference_point_trajectories) &&
      (is.data.frame(reference_point_content$table) && nrow(reference_point_content$table) > 0L ||
        length(reference_point_content$plots) > 0L),
    has_osa_age = has_osa_age,
    has_osa_length = has_osa_length,
    has_any_osa = has_osa_age || has_osa_length || has_osa_caal || has_osa_tests,
    has_osa_statistical_tests = has_osa_tests,
    has_index_residuals = has_index_residuals,
    has_index_runs = has_index_runs,
    has_pearson_age = has_pearson_age,
    has_pearson_caal = has_pearson_caal,
    has_residual_panels = has_index_residuals || has_pearson_age,
    has_runs = has_runs,
    has_retrospective = has_retrospective,
    has_hindcast = has_hindcast,
    has_mohn = has_mohn,
    has_parameters = has_rows(parsed$parameters),
    has_parameter_estimates = has_parameter_estimates,
    has_parameter_uncertainty = has_parameter_uncertainty,
    has_likelihood_components = has_likelihoods,
    has_parameter_detail = has_parameter_estimates || has_parameter_uncertainty || has_likelihoods,
    has_francis = (has_age_composition || has_length_composition) &&
      isTRUE(switches$francis_composition_weights),
    has_residual_detail = has_index_runs ||
      is_available(diagnostics$runs_age) && isTRUE(switches$runs_tests) ||
      has_osa_age || has_osa_length || has_osa_caal || has_osa_tests || has_pearson_caal || has_age_composition && isTRUE(switches$composition_residuals),
    has_process = has_process,
    has_tvdev = has_tvdev,
    has_process_or_tvdev = has_process || has_tvdev,
    has_retrospective_or_hindcast = has_retrospective || has_hindcast,
    has_scorecard = is.data.frame(bundle$scorecard) && nrow(bundle$scorecard) > 0L &&
      isTRUE(switches$scorecard),
    has_diagnostic_coverage = isTRUE(switches$diagnostic_coverage)
  )
}

ss3_reference_point_table <- function(parsed, unit_labels = NULL) {
  empty <- data.frame(`SS3 reference quantity` = character(), `Saved value` = numeric(),
    `Saved SD` = numeric(), Units = character(), Status = character(), stringsAsFactors = FALSE,
    check.names = FALSE)
  values <- parsed$derived_quants
  if (!is.data.frame(values) || !all(c("Label", "Value") %in% names(values))) return(empty)
  labels <- as.character(values$Label)
  selected <- grepl(
    "^(SSB_(virgin|unfished|Blim|Btgt|Btarget|SPR|MSY)|Recr_(unfished|MSY_bmarkbio)|SPR_(Btgt|SPR|MSY)|annF_(Blim|Btgt|Btarget|SPR|MSY)|Dead_Catch_(Btgt|SPR|MSY)|Ret_Catch_(Btgt|SPR|MSY)|B_MSY/SSB_unfished)$",
    labels, ignore.case = TRUE)
  z <- values[selected, , drop = FALSE]
  if (!nrow(z)) return(empty)
  val <- suppressWarnings(as.numeric(as.character(z$Value)))
  sd <- if ("StdDev" %in% names(z)) suppressWarnings(as.numeric(as.character(z$StdDev))) else rep(NA_real_, nrow(z))
  # SS3 derived recruitment reference quantities are stored as individual fish.
  # Convert only the displayed values when verified assessment configuration
  # declares a scaled unit; the saved bundle and plot inputs remain untouched.
  recruitment_unit <- if (is.list(unit_labels)) unit_labels$recruitment else NULL
  # display_factors is a named numeric vector in the shared unit resolver.
  # Accept that canonical representation (and legacy lists) so display-only
  # conversions are applied to derived-quantity values and standard errors.
  factors <- unit_labels$display_factors
  if (is.null(factors) || !(is.list(factors) || is.atomic(factors))) factors <- list()
  factor_for <- function(key) {
    if (!key %in% names(factors)) return(1)
    value <- factors[[key]]
    if (length(value) == 1L && is.finite(as.numeric(value))) as.numeric(value) else 1
  }
  recruitment_rows <- grepl("^Recr_", as.character(z$Label))
  val[recruitment_rows] <- val[recruitment_rows] * factor_for("recruitment")
  sd[recruitment_rows] <- sd[recruitment_rows] * factor_for("recruitment")
  biomass_rows <- grepl("^SSB_", as.character(z$Label))
  val[biomass_rows] <- val[biomass_rows] * factor_for("spawning_output")
  sd[biomass_rows] <- sd[biomass_rows] * factor_for("spawning_output")
  catch_rows <- grepl("^(Dead_Catch_|Ret_Catch_)", as.character(z$Label))
  val[catch_rows] <- val[catch_rows] * factor_for("catch")
  sd[catch_rows] <- sd[catch_rows] * factor_for("catch")
  f_rows <- grepl("^annF_", as.character(z$Label))
  val[f_rows] <- val[f_rows] * factor_for("fishing_mortality")
  sd[f_rows] <- sd[f_rows] * factor_for("fishing_mortality")
  keep <- is.finite(val)
  z <- z[keep, , drop = FALSE]
  val <- val[keep]
  sd <- sd[keep]
  if (!length(val)) return(empty)
  units_for <- function(label) {
    key <- if (grepl("^(SSB_|B_MSY/)", label)) "spawning_output" else
      if (grepl("^Recr_", label)) "recruitment" else
      if (grepl("^(Dead_Catch_|Ret_Catch_)", label)) "catch" else
      if (grepl("^annF_", label)) "fishing_mortality" else ""
    unit <- if (length(key) && is.list(unit_labels)) unit_labels[[key]] else NULL
    if (identical(key, "spawning_output") && is.list(unit_labels) &&
        (is.null(unit) || !length(unit) || is.na(unit) || !nzchar(unit))) {
      aliases <- c("SSB", "biomass", "spawning_biomass")
      candidates <- unit_labels[intersect(aliases, names(unit_labels))]
      candidates <- candidates[vapply(candidates, function(x) length(x) == 1L &&
        !is.na(x) && nzchar(as.character(x)), logical(1))]
      if (length(candidates)) unit <- candidates[[1L]]
    }
    if (grepl("^SPR_", label)) return("proportion")
    if (grepl("^B_MSY/", label)) return("dimensionless ratio")
    if (!is.null(unit) && length(unit) && !is.na(unit) && nzchar(unit)) return(as.character(unit))
    defaults <- if (exists("ss3_standard_unit_defaults", mode = "function"))
      ss3_standard_unit_defaults() else list(
        biomass_reference_points = "tonnes", recruitment = "thousands of individuals",
        catch = "tonnes", fishing_mortality = "yr^-1")
    if (grepl("^SSB_", label)) {
      return(if (identical(tolower(as.character(parsed$SpawnOutputUnits %||% "")), "numbers"))
        "individuals (spawning output)" else defaults$biomass_reference_points)
    }
    if (grepl("^Recr_", label)) return(defaults$recruitment)
    if (grepl("^(Dead_Catch_|Ret_Catch_)", label)) return(defaults$catch)
    if (grepl("^annF_", label)) return(defaults$fishing_mortality)
    "dimensionless ratio"
  }
  label <- as.character(z$Label)
  spr_labels <- grepl("^(SSB_SPR|SPR_SPR|annF_SPR|Dead_Catch_SPR|Ret_Catch_SPR)$", label)
  invalid_spr_combo <- any(label %in% c("SSB_SPR", "Dead_Catch_SPR") & val <= 0)
  status <- ifelse(spr_labels & invalid_spr_combo,
    "Native SS3 SPR equilibrium combination invalid (negative biomass/yield); values retained for provenance, not management interpretation",
    "Available native SS3 output")
  data.frame(`SS3 reference quantity` = label, `Saved value` = val,
    `Saved SD` = sd, Units = vapply(label, units_for, character(1)), Status = status,
    stringsAsFactors = FALSE, check.names = FALSE)
}

# Shared explanatory table used by every presentation and assessment report.
# This is methodological content, distinct from assessment-specific saved values.
ss3_b0_definition_table <- function() {
  data.frame(
    `Method / status` = c(
      "Virgin B0\nNative SS3",
      "Current equilibrium B0\nNative SS3",
      "Native dynamic B0\nNative SS3",
      "Smoothed dynamic B0\nPost-processing",
      "Current-productivity equilibrium B0\nExperimental",
      "Regulated dynamic B0\nExperimental (Phase 9F method)"
    ),
    `Calculation and assumptions` = c(
      "Initial-condition unfished equilibrium; initial-year biology, fitted virgin recruitment, and equilibrium age structure.",
      "Stationary unfished equilibrium under selected benchmark biology and stock-recruitment settings; expected recruitment and equilibrium age structure.",
      "Annual historical no-fishing pass; year-specific biology and evolving cohorts. Expected recruitment responds to counterfactual SSB; configured deviations and bias adjustment apply.",
      "Smoothing applied to native dynamic B0; population is not rerun. Inherits recruitment assumptions and events from the native series.",
      "Proposed stationary equilibrium using selected recent biology and a persistent productivity adjustment estimated relative to fitted stock-recruitment expectations.",
      "Proposed unfished trajectory with regulated biology and recruitment inputs and evolving cohorts; persistent productivity must be separated from annual deviations and bias."
    ),
    `Interpretation, limitations and F reference` = c(
      "Native initial baseline; may not represent recent conditions. No F is inherent; any associated F needs a separate equilibrium-yield definition.",
      "Native stationary comparator; sensitive to benchmark settings. A matched equilibrium F curve can be available when calculated under the same assumptions.",
      "Native historical trajectory retains cohort effects but can reflect exceptional cohorts; it is not an equilibrium. No positive-F dynamic point is implied without a matched fished trajectory.",
      "May reduce annual variation but adds window choices and lag; not a native SS3 quantity. No F is inherent in smoothing alone.",
      "Experimental and not scientifically validated; may represent persistent change but is sensitive to estimator and window. F requires a matched calculation under the same assumptions.",
      "Experimental alternative with regulated biological and recruitment inputs and evolving cohorts. A corresponding F is available only from a matched historical constant-F counterfactual; reference-point uncertainty is not propagated."
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

ss3_reference_point_content <- function(parsed, unit_labels = NULL, enabled = TRUE,
                                        basis = "assessment_target") {
  table <- ss3_reference_point_table(parsed, unit_labels)
  basis <- match.arg(basis, c("assessment_target", "MSY", "dynamic_B0"))
  basis_labels <- c(assessment_target = "assessment target", MSY = "MSY reference",
    dynamic_B0 = "three-year mean dynamic B0")
  out <- list(table = table, stock = NULL, plots = list(), basis = basis,
    basis_label = unname(basis_labels[[basis]]), basis_note = "",
    fishing_basis_label = if (basis == "dynamic_B0") "saved fishing reference" else
      unname(basis_labels[[basis]]),
    captions = list(relative_biomass = "", relative_fishing_mortality = "", kobe = ""),
    error = "", configuration = data.frame(requested_basis = basis,
      ss3diags2_function = "ss3diags2::ss3stk;ss3plot_trj;ss3plot_kobe",
      ss3stk_arguments = NA_character_,
      ss3diags2_version = if (requireNamespace("ss3diags2", quietly = TRUE))
        as.character(utils::packageVersion("ss3diags2")) else NA_character_,
      resolved_B_reference = NA_character_, resolved_F_reference = NA_character_,
      status = if (isTRUE(enabled)) "pending" else "disabled", detail = "",
      stringsAsFactors = FALSE))
  if (!isTRUE(enabled)) {
    out$configuration$detail <- "Reference-point trajectories are disabled by the shared diagnostic configuration."
    return(out)
  }
  if (is.null(parsed)) {
    out$configuration$status <- "unavailable"
    out$configuration$detail <- "No parsed saved assessment output was supplied."
    out$basis_note <- "No reference-point trajectory was produced because parsed saved assessment output was unavailable."
    return(out)
  }
  if (!requireNamespace("ss3diags2", quietly = TRUE)) {
    out$configuration$status <- "unavailable"
    out$configuration$detail <- "The ss3diags2 package is not available in the active R library."
    out$basis_note <- "No reference-point trajectory was produced because ss3diags2 is unavailable."
    return(out)
  }
  stock_args <- list(x = parsed, output = "mle", source = "derived", fwd = FALSE)
  if (basis == "assessment_target") stock_args$Fref <- "Btgt"
  if (basis == "MSY") stock_args$Fref <- "MSY"
  if (basis == "dynamic_B0") {
    end_year <- suppressWarnings(as.integer(as.character(parsed$endyr[[1L]])))
    if (!length(end_year) || is.na(end_year)) {
      out$configuration$status <- "unavailable"
      out$configuration$detail <- "The saved assessment end year is unavailable; no dynamic-B0 period was substituted."
      out$basis_note <- paste0("Requested ", basis_labels[[basis]],
        " basis, but the saved assessment end year was unavailable.")
      return(out)
    }
    stock_args$dynB0 <- seq.int(end_year - 2L, end_year)
  }
  out$configuration$ss3stk_arguments <- paste(names(stock_args)[-1L],
    vapply(stock_args[-1L], function(x) paste(x, collapse = ","), character(1)),
    sep = "=", collapse = ";")
  stock_result <- tryCatch(do.call(ss3diags2::ss3stk, stock_args), error = identity)
  if (inherits(stock_result, "error")) {
    out$error <- conditionMessage(stock_result)
    out$configuration$status <- "unavailable"
    out$configuration$detail <- out$error
    out$basis_note <- paste0("Requested ", basis_labels[[basis]],
      " basis could not be resolved by ss3diags2 from the saved assessment configuration: ",
      out$error, ". No alternative basis was substituted.")
    return(out)
  }
  stock <- stock_result
  out$stock <- stock
  basis <- attr(stock, "basis")
  b_basis <- if (is.list(basis) && length(basis$B) && nzchar(as.character(basis$B))) as.character(basis$B) else "not resolved"
  f_basis <- if (is.list(basis) && length(basis$F) && nzchar(as.character(basis$F))) as.character(basis$F) else "not resolved"
  out$configuration$resolved_B_reference <- b_basis
  out$configuration$resolved_F_reference <- f_basis
  if (out$basis == "dynamic_B0") out$fishing_basis_label <- paste("saved", f_basis)
  out$configuration$status <- "available"
  b_desc <- if (is.list(basis) && length(basis$bbasis)) as.character(basis$bbasis) else "not recorded"
  f_desc <- if (is.list(basis) && length(basis$fbasis)) as.character(basis$fbasis) else "not recorded"
  out$configuration$detail <- paste0("Biomass ratio basis: ", b_desc,
    "; F report basis: ", f_desc)
  b_denominator <- if (out$basis == "dynamic_B0") "B/B0" else "B/Btgt"
  out$basis_note <- paste0("Requested basis: ", basis_labels[[out$basis]],
    ". Native ss3diags2 resolved the plotted biomass reference as ", b_basis,
    " (", if (out$basis == "dynamic_B0") "dynamic B0 averaged over the last three assessment years" else "assessment reference basis",
    ") and fishing reference as ", f_basis, ". The plotted biomass ratio is ", b_denominator,
    "; assessment-defined labels and proxy relationships are retained without relabelling.")
  if (out$basis == "assessment_target" && identical(b_basis, "B40")) {
    out$basis_note <- paste(out$basis_note,
      "For this saved SS3 configuration, B40/F40 are the native labels for the assessment target; the report table preserves the corresponding SSB_Btgt/annF_Btgt quantities.")
  }
  if (out$basis == "MSY" && !is.null(parsed$Kobe_MSY_basis) &&
      length(parsed$Kobe_MSY_basis) && nzchar(as.character(parsed$Kobe_MSY_basis))) {
    msy_setting <- paste0("Saved SS3 MSY-basis setting: ", as.character(parsed$Kobe_MSY_basis), ".")
    out$basis_note <- paste(out$basis_note, msy_setting)
    out$configuration$detail <- paste(out$configuration$detail, msy_setting)
  }
  refs <- tryCatch(FLCore::refpts(stock), error = function(e) NULL)
  ref_names <- if (!is.null(refs) && "params" %in% names(dimnames(refs))) dimnames(refs)$params else character()
  if ("Btgt" %in% ref_names && (out$basis != "dynamic_B0" || "B0" %in% ref_names)) {
    biomass_type <- if (out$basis == "dynamic_B0") "B/B0" else "B/Btgt"
    out$plots$relative_biomass <- tryCatch(ss3diags2::ss3plot_trj(stock,
      type = biomass_type, refpts = TRUE, ci = TRUE, text = TRUE), error = function(e) NULL)
  }
  if ("Ftgt" %in% ref_names) {
    out$plots$relative_fishing_mortality <- tryCatch(ss3diags2::ss3plot_trj(stock,
      type = "F/Ftgt", refpts = TRUE, ci = TRUE, text = TRUE), error = function(e) NULL)
  }
  refs <- tryCatch(FLCore::refpts(stock), error = function(e) NULL)
  ref_names <- if (!is.null(refs) && "params" %in% names(dimnames(refs))) dimnames(refs)$params else character()
  if (all(c("Btgt", "Ftgt") %in% ref_names)) {
    out$plots$kobe <- tryCatch(ss3diags2::ss3plot_kobe(stock,
      year = attr(stock, "endyr"), contours = FALSE, style = "points", text = TRUE),
      error = function(e) NULL)
  }
  # SS3 can instruct ss3diags2 to use Bmsy for the native B/Btgt and Kobe x
  # coordinates even when Fref="Btgt". If that happens, preserve the native
  # trajectories but convert their dimensionless x/y ratios to the explicitly
  # requested assessment target using the saved derived quantities.
  if (out$basis == "assessment_target" && is.list(basis) &&
      identical(as.character(basis$B), "Bmsy")) {
    value_for <- function(label) {
      i <- match(label, as.character(out$table[["SS3 reference quantity"]]))
      if (is.na(i)) NA_real_ else suppressWarnings(as.numeric(out$table[["Saved value"]][i]))
    }
    native_denominator <- value_for("SSB_MSY")
    target_denominator <- value_for("SSB_Btgt")
    if (is.finite(native_denominator) && native_denominator > 0 &&
        is.finite(target_denominator) && target_denominator > 0) {
      factor <- native_denominator / target_denominator
      scale_biomass_data <- function(data) {
        if (!is.data.frame(data)) return(data)
        if ("quant" %in% names(data)) {
          is_biomass_ratio <- as.character(data$quant) %in% c("B/Btgt", "B/Bmsy")
          for (nm in intersect(c("est", "lci", "lo1", "hi1", "uci"), names(data)))
            data[[nm]][is_biomass_ratio] <- as.numeric(data[[nm]][is_biomass_ratio]) * factor
          if ("label" %in% names(data)) data$label[] <- "Btarget"
        }
        data
      }
      biomass_plot <- out$plots$relative_biomass
      if (inherits(biomass_plot, "ggplot")) {
        biomass_plot$data <- scale_biomass_data(biomass_plot$data)
        for (i in seq_along(biomass_plot$layers))
          if (is.data.frame(biomass_plot$layers[[i]]$data))
            biomass_plot$layers[[i]]$data <- scale_biomass_data(biomass_plot$layers[[i]]$data)
        quant_levels <- if ("quant" %in% names(biomass_plot$data)) {
          if (is.factor(biomass_plot$data$quant)) levels(biomass_plot$data$quant) else
            unique(as.character(biomass_plot$data$quant))
        } else character()
        if (length(quant_levels)) biomass_plot$facet$params$labeller <-
          ggplot2::as_labeller(stats::setNames(rep("B/Btarget", length(quant_levels)), quant_levels))
        out$plots$relative_biomass <- biomass_plot
      }
      kobe_plot <- out$plots$kobe
      scale_kobe_data <- function(data) {
        if (!is.data.frame(data)) return(data)
        # Scale the historical/terminal coordinates; keep the quadrant boundary
        # at one so it represents the requested Btarget after conversion.
        if ("stock" %in% names(data) && "harvest" %in% names(data))
          data$stock <- as.numeric(data$stock) * factor
        data
      }
      if (inherits(kobe_plot, "ggplot")) {
        for (i in seq_along(kobe_plot$layers))
          if (is.data.frame(kobe_plot$layers[[i]]$data))
            kobe_plot$layers[[i]]$data <- scale_kobe_data(kobe_plot$layers[[i]]$data)
        out$plots$kobe <- kobe_plot + ggplot2::labs(x = "SSB / Btarget (dimensionless ratio)",
          y = "Reported F / Ftarget (dimensionless ratio)")
      }
      out$configuration$detail <- paste0(out$configuration$detail,
        "; native ss3diags2 B/Bmsy values rescaled by SSB_MSY / SSB_Btgt = ",
        formatC(factor, format = "f", digits = 6),
        " for the requested assessment-target biomass denominator")
      out$configuration$resolved_B_reference <- "SSB_Btgt"
      out$basis_note <- paste0("Requested basis: assessment target. Native ss3diags2 supplied SSB/SSB_MSY coordinates; these were rescaled by saved SSB_MSY / SSB_Btgt = ",
        formatC(factor, format = "f", digits = 6),
        " to display SSB/SSB_Btgt. The fishing-mortality ratio uses saved annF_Btgt (native SS3 F40 representation).")
    }
  }
  if (!length(out$plots)) {
    out$configuration$status <- "unavailable"
    out$configuration$detail <- paste0(out$configuration$detail,
      "; no relative trajectories or Kobe plot were available for the selected basis")
  } else {
    out$configuration$detail <- paste0(out$configuration$detail,
      "; available figures: ", paste(names(out$plots), collapse = ", "))
  }
  actual_b <- if (nzchar(b_basis)) b_basis else "reference basis"
  actual_f <- if (nzchar(f_basis)) f_basis else "reference basis"
  out$captions$relative_biomass <- paste0("Saved stock biomass relative to ",
    if (out$basis == "dynamic_B0") "the dynamic B0 averaged over the last three assessment years" else
      paste0("the assessment-defined ", actual_b, " reference"),
    ", using the native ss3diags2 plot and uncertainty where available.")
  out$captions$relative_fishing_mortality <- paste0("Saved aggregate fishing mortality relative to the ",
    actual_f, " reference, using the native ss3diags2 plot and uncertainty where available.")
  out$captions$kobe <- paste0("Saved historical trajectory and terminal-year position using the native ss3diags2 ",
    "reference definitions (", actual_b, " for biomass; ", actual_f, " for fishing mortality).")
  if (out$basis == "assessment_target" &&
      identical(as.character(out$configuration$resolved_B_reference), "SSB_Btgt")) {
    out$captions$relative_biomass <- paste0("Saved spawning biomass relative to the saved assessment SSB_Btgt (",
      unit_labels$spawning_output %||% "tonnes",
      "), converted from the native ss3diags2 Bmsy ratio; uncertainty intervals are retained.")
    out$captions$relative_fishing_mortality <- "Saved aggregate reported fishing mortality relative to the saved assessment annF_Btgt (SS3 F40 representation); uncertainty intervals are retained."
    out$captions$kobe <- "Saved historical and terminal-year positions using SSB/Btarget and reported F/Ftarget; the native ss3diags2 Bmsy coordinates were rescaled to the saved assessment target, with quadrant boundaries at one."
  }
  out
}

ss3_reference_fitted_series_digest <- function(parsed) {
  ts <- parsed$annual_time_series
  if (!is.data.frame(ts) || !all(c("year", "Era", "SSB", "F_std") %in% names(ts)))
    stop("Cannot hash fitted reference series: annual SSB and reported F are unavailable.")
  ts <- ts[as.character(ts$Era) == "TIME", , drop = FALSE]
  keep <- is.finite(as.numeric(ts$year)) & is.finite(as.numeric(ts$SSB)) &
    is.finite(as.numeric(ts$F_std))
  ts <- ts[keep, , drop = FALSE]
  lines <- paste(as.integer(ts$year), sprintf("%.17g", as.numeric(ts$SSB)),
    sprintf("%.17g", as.numeric(ts$F_std)), sep = "\t")
  f <- tempfile("stockpilot-fitted-series-")
  on.exit(unlink(f), add = TRUE)
  writeBin(charToRaw(paste(lines, collapse = "\n")), f)
  unname(tools::md5sum(f))[[1L]]
}

ss3_validate_regulated_reference_assessment <- function(reference, parsed,
                                                        tolerance = 1e-4) {
  if (is.null(parsed) || !is.list(parsed) || !is.data.frame(parsed$annual_time_series))
    stop("Cannot validate regulated reference-point provenance without parsed assessment time series.")
  ts <- parsed$annual_time_series
  if (!all(c("year", "Era", "SSB", "F_std") %in% names(ts)))
    stop("Cannot validate regulated reference-point provenance: saved annual SSB and reported F are unavailable.")
  ts <- ts[as.character(ts$Era) == "TIME", , drop = FALSE]
  ts <- ts[is.finite(as.numeric(ts$year)) & is.finite(as.numeric(ts$SSB)) &
             is.finite(as.numeric(ts$F_std)), , drop = FALSE]
  tr <- reference$trajectory
  ssb_col <- intersect(c("observed_SSB", "observed_SSB_t"), names(tr))
  if (!length(ssb_col)) stop("Regulated reference-point artifact has no observed SSB series.")
  ssb_col <- ssb_col[[1L]]
  req <- c("year", ssb_col, "observed_reported_F_option5")
  if (!all(req %in% names(tr))) stop("Regulated reference-point artifact lacks the assessment-comparison series.")
  tr <- tr[is.finite(as.numeric(tr$year)) & is.finite(as.numeric(tr[[ssb_col]])) &
             is.finite(as.numeric(tr$observed_reported_F_option5)), , drop = FALSE]
  years <- intersect(as.integer(ts$year), as.integer(tr$year))
  if (length(years) < 3L)
    stop("Regulated reference-point artifact does not overlap the assessment by at least three fitted years.")
  it <- match(years, as.integer(tr$year)); ip <- match(years, as.integer(ts$year))
  compare <- function(a, b) {
    keep <- is.finite(a) & is.finite(b)
    if (!any(keep)) return(Inf)
    max(abs(a[keep] - b[keep]) / pmax(abs(b[keep]), 1e-8))
  }
  ssb_error <- compare(as.numeric(tr[[ssb_col]][it]), as.numeric(ts$SSB[ip]))
  f_error <- compare(as.numeric(tr$observed_reported_F_option5[it]), as.numeric(ts$F_std[ip]))
  if (!is.finite(ssb_error) || !is.finite(f_error) || ssb_error > tolerance || f_error > tolerance) {
    stop(sprintf(paste0("Regulated reference-point artifact is incompatible with the selected assessment: ",
      "maximum relative fitted SSB difference %.6g; reported-F difference %.6g (tolerance %.6g)."),
      ssb_error, f_error, tolerance))
  }
  digest_status <- "legacy artifact verified by fitted-series numerical match"
  expected_digest <- reference$provenance$fitted_series_md5
  if (!is.null(expected_digest) && length(expected_digest) == 1L && nzchar(expected_digest)) {
    observed_digest <- ss3_reference_fitted_series_digest(parsed)
    if (!identical(observed_digest, as.character(expected_digest)))
      stop("Regulated reference-point artifact provenance does not match the selected assessment's fitted-series digest.")
    digest_status <- "assessment fitted-series digest and numerical series match"
  }
  list(compatible = TRUE, comparison = "artifact fitted SSB and SS3 reported F against selected saved assessment",
    compared_years = length(years), first_year = min(years), last_year = max(years),
    max_relative_SSB_difference = ssb_error, max_relative_reported_F_difference = f_error,
    tolerance = tolerance, provenance_status = digest_status)
}

ss3_regulated_reference_status <- function(status) {
  if (identical(status$reason,
    "A morph must have one verified settlement area in the no-movement pathway.")) {
    status$classification <- "unsupported_model_configuration"
    status$reason <- paste(
      "Unsupported model configuration: the seasonal regulated method requires one",
      "settlement area per morph and no movement. It does not reconstruct recruitment",
      "of the same morph into multiple areas or subsequent transitions between sexes.")
  }
  status
}

ss3_read_regulated_dynamic_reference <- function(path, options = NULL, parsed = NULL) {
  if (is.null(path) || !length(path) || is.na(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  x <- readRDS(path)
  if (!is.list(x) || !is.list(x$summary) || !is.data.frame(x$trajectory)) {
    stop("Regulated reference-point artifact must contain a summary list and trajectory data frame.")
  }
  has_biomass <- all(c("B0_value", "B30_value") %in% names(x$summary)) ||
    all(c("B0_tonnes", "B30_tonnes") %in% names(x$summary))
  has_trajectory <- is.data.frame(x$trajectory) && "year" %in% names(x$trajectory) &&
    any(c("observed_SSB", "observed_SSB_t") %in% names(x$trajectory)) &&
    "observed_reported_F_option5" %in% names(x$trajectory)
  if (!has_biomass || !all(c("apical_F30", "reported_F30") %in% names(x$summary)) ||
      !has_trajectory) {
    stop("Regulated reference-point artifact is missing required saved values or trajectory fields.")
  }
  if (!is.null(options)) {
    expected <- c(biology_window_years = "biology_window_years",
      recruitment_window_years = "recruitment_window_years",
      dynamic_B0_years = "dynamic_B0_years",
      target_fraction = "target_fraction",
      estimator = "estimator")
    for (nm in names(expected)) {
      want <- options[[unname(expected[[nm]])]]
      got <- x$configuration[[nm]]
      want_value <- as.character(want)
      got_value <- as.character(got)
      if (identical(nm, "estimator")) {
        want_value <- tolower(trimws(want_value))
        got_value <- tolower(trimws(got_value))
      }
      if (length(want) && length(got) && !isTRUE(all.equal(want_value, got_value))) {
        stop("Regulated reference-point artifact configuration mismatch for ", nm, ".")
      }
    }
  }
  if (!is.null(parsed)) x$assessment_compatibility <-
    ss3_validate_regulated_reference_assessment(x, parsed)
  x
}

ss3_attach_regulated_reference <- function(content, reference, unit_labels = NULL) {
  if (is.null(reference)) return(content)
  s <- reference$summary
  b0 <- if (!is.null(s$B0_value)) as.numeric(s$B0_value) else as.numeric(s$B0_tonnes)
  b30 <- if (!is.null(s$B30_value)) as.numeric(s$B30_value) else as.numeric(s$B30_tonnes)
  biomass_units <- if (!is.null(unit_labels$spawning_output) &&
      nzchar(as.character(unit_labels$spawning_output))) as.character(unit_labels$spawning_output) else
    if (!is.null(s$biomass_units) && nzchar(as.character(s$biomass_units)) &&
        !identical(as.character(s$biomass_units), "assessment biomass units"))
      as.character(s$biomass_units) else "tonnes"
  values <- data.frame(
    `SS3 reference quantity` = c("Regulated_Dynamic_B0 (experimental)",
      "Regulated_B30 (experimental)", "Regulated_F30_apical (experimental)",
      "Regulated_F30_reported_option5 (experimental)"),
    `Saved value` = c(b0, b30, as.numeric(s$apical_F30), as.numeric(s$reported_F30)),
    `Saved SD` = NA_real_,
    Units = c(biomass_units, biomass_units, "yr^-1 (apical F)", "yr^-1 (reported F, SS3 option 5)"),
    Status = "Experimental; reference-point uncertainty not propagated",
    stringsAsFactors = FALSE, check.names = FALSE
  )
  old <- content$table
  content$table <- if (is.data.frame(old) && ncol(old) == ncol(values))
    rbind(old, values) else values
  o <- reference$configuration
  note <- paste0("Experimental regulated reference points (uncertainty not propagated): B0 = ",
    formatC(b0, format = "f", digits = 2, big.mark = ","),
    " ", biomass_units, "; 30% B0 = ",
    formatC(b30, format = "f", digits = 2, big.mark = ","),
    " ", biomass_units, "; matched historical constant-F F30 = ",
    formatC(as.numeric(s$reported_F30), format = "f", digits = 4),
    " yr-1 reported (SS3 option 5), corresponding apical F = ",
    formatC(as.numeric(s$apical_F30), format = "f", digits = 4),
    " yr-1. Settings: ", o$biology_window_years, "-year biology; ",
    o$recruitment_window_years, "-year recruitment productivity using ", o$estimator,
    "; B0 averaged over ", o$dynamic_B0_years,
    " terminal fitted years; target = ", formatC(as.numeric(o$target_fraction) * 100,
      format = "f", digits = 0), "% B0. Experimental reference-point uncertainty is not propagated.")
  content$basis_note <- paste(c(content$basis_note[nzchar(content$basis_note)], note), collapse = " ")
  content$regulated_reference <- reference
  content
}

ss3_reference_point_comparison_plot <- function(parsed, unit_labels = NULL,
                                                enabled = TRUE,
                                                selected_content = NULL,
                                                regulated_reference = NULL) {
  out <- list(plot = NULL, caption = "", bases = character(), status =
    if (isTRUE(enabled)) "pending" else "disabled", detail = "")
  if (!isTRUE(enabled)) {
    out$detail <- "Reference-point comparisons are disabled by the shared diagnostic configuration."
    return(out)
  }
  if (is.null(parsed)) {
    out$status <- "unavailable"
    out$detail <- "Parsed saved assessment output is unavailable."
    return(out)
  }
  if (!requireNamespace("patchwork", quietly = TRUE) ||
      !requireNamespace("ggplot2", quietly = TRUE)) {
    out$status <- "unavailable"
    out$detail <- "patchwork or ggplot2 is unavailable for arranging the native trajectory panels."
    return(out)
  }

  bases <- c("assessment_target", "MSY", "dynamic_B0")
  content <- setNames(vector("list", length(bases)), bases)
  for (basis in bases) {
    content[[basis]] <- if (is.list(selected_content) &&
      identical(selected_content$basis, basis)) selected_content else
        ss3_reference_point_content(parsed, unit_labels, enabled = TRUE, basis = basis)
  }
  table_value <- function(x, label) {
    tab <- x$table
    if (!is.data.frame(tab) || !all(c("SS3 reference quantity", "Saved value") %in% names(tab)))
      return(NA_real_)
    i <- match(label, as.character(tab[["SS3 reference quantity"]]))
    if (is.na(i)) return(NA_real_)
    suppressWarnings(as.numeric(as.character(tab[["Saved value"]][i])))
  }
  table_unit <- function(x, label) {
    tab <- x$table
    if (!is.data.frame(tab) || !all(c("SS3 reference quantity", "Units") %in% names(tab)))
      return("")
    i <- match(label, as.character(tab[["SS3 reference quantity"]]))
    if (is.na(i)) "" else as.character(tab[["Units"]][i])
  }
  ref_value <- function(x, label) {
    refs <- tryCatch(FLCore::refpts(x$stock), error = function(e) NULL)
    ref_names <- if (!is.null(refs) && "params" %in% names(dimnames(refs)))
      dimnames(refs)$params else names(refs)
    if (is.null(refs) || !label %in% ref_names) return(NA_real_)
    suppressWarnings(as.numeric(refs[label][1L]))
  }
  fmt <- function(x, digits = 0L) formatC(x, format = "f", digits = digits,
    big.mark = ",")
  scale_plot <- function(plot, factor = 1, quant, ref_label) {
    if (!inherits(plot, "ggplot")) return(NULL)
    plot <- unserialize(serialize(plot, NULL))
    plot$layers <- Filter(function(layer) {
      is_reference_line <- inherits(layer$geom, "GeomHline")
      d <- layer$data
      is_reference_label <- inherits(layer$geom, "GeomText") && is.data.frame(d) &&
        all(c("name", "value", "label") %in% names(d))
      !is_reference_line && !is_reference_label
    }, plot$layers)
    scale_data <- function(d) {
      if (!is.data.frame(d)) return(d)
      for (nm in intersect(c("est", "lci", "lo1", "hi1", "uci", "yintercept"), names(d)))
        d[[nm]] <- suppressWarnings(as.numeric(d[[nm]])) * factor
      if ("label" %in% names(d)) d$label <- ref_label
      d
    }
    plot$data <- scale_data(plot$data)
    for (i in seq_along(plot$layers)) {
      if (is.data.frame(plot$layers[[i]]$data))
        plot$layers[[i]]$data <- scale_data(plot$layers[[i]]$data)
    }
    if ("quant" %in% names(plot$data)) {
      facet_levels <- if (is.factor(plot$data$quant)) levels(plot$data$quant) else
        unique(as.character(plot$data$quant))
      plot$facet$params$labeller <- ggplot2::as_labeller(
        stats::setNames(rep(quant, length(facet_levels)), facet_levels))
    }
    plot + ggplot2::labs(y = "Relative SSB (ratio)")
  }
  relabel_facets <- function(plot, quant) {
    if (!inherits(plot, "ggplot") || !"quant" %in% names(plot$data)) return(plot)
    facet_levels <- if (is.factor(plot$data$quant)) levels(plot$data$quant) else
      unique(as.character(plot$data$quant))
    plot$facet$params$labeller <- ggplot2::as_labeller(
      stats::setNames(rep(quant, length(facet_levels)), facet_levels))
    plot
  }
  panels <- list()
  panel_meta <- list()
  msy_basis <- if (is.null(parsed$Kobe_MSY_basis)) "" else as.character(parsed$Kobe_MSY_basis[[1L]])
  msy_proxy <- grepl("set_Fmsy\\s*=\\s*Fbtgt", msy_basis, ignore.case = TRUE)
  specs <- list(
    assessment_target = list(label = "Assessment target", B = "SSB_Btgt", F = "annF_Btgt",
      bq = "SSB / Btarget", fq = "Reported F / Ftarget", bref = "Btarget", fref = "Ftarget"),
    MSY = list(label = if (msy_proxy) "MSY proxy (target)" else "MSY", B = "SSB_MSY", F = "annF_MSY",
      bq = "SSB / SSBMSY", fq = "Reported F / Fmsy", bref = "SSB_MSY", fref = "Fmsy"),
    dynamic_B0 = list(label = "Native dynamic B0", B = "SSB_unfished", F = "annF_MSY",
      bq = "SSB / (30% B0)", fq = "Reported F / Fmsy proxy", bref = "30% B0", fref = "Fmsy proxy")
  )
  compact_biomass_value <- function(value, units) {
    unit_text <- tolower(trimws(as.character(units)))
    if (grepl("tonne|metric ton", unit_text) && is.finite(value) && abs(value) >= 1e6)
      return(paste0(formatC(value / 1e6, format = "f", digits = 3), " Mt"))
    suffix <- if (grepl("tonne|metric ton", unit_text)) " t" else if (nzchar(unit_text)) paste0(" ", units) else ""
    paste0(formatC(value, format = "f", digits = 0, big.mark = ","), suffix)
  }
  compact_f_value <- function(value) paste0(formatC(value, format = "f", digits = 4), " yr^-1")
  compact_year_scale <- function(plot) plot + ggplot2::scale_x_continuous(
    breaks = function(x) pretty(x, n = 4))
  for (basis in bases) {
    z <- content[[basis]]
    spec <- specs[[basis]]
    if (!identical(z$configuration$status, "available")) next
    b_den <- if (basis == "dynamic_B0") ref_value(z, "B0") else table_value(z, spec$B)
    # Dynamic B0 has no independent dynamic-F reference; use its saved F basis.
    f_den <- table_value(z, spec$F)
    if (!is.finite(b_den) || b_den <= 0 || !is.finite(f_den) || f_den <= 0) next
    bplot <- z$plots$relative_biomass
    if (!inherits(bplot, "ggplot")) next
    # The saved MSY panel must use its own biomass denominator. Build it from
    # the assessment-target trajectory and convert both estimates and intervals
    # from SSB/Btarget to SSB/SSB_MSY using the saved reference quantities.
    if (basis == "MSY") {
      target_den <- table_value(content$assessment_target, "SSB_Btgt")
      if (is.finite(target_den) && target_den > 0) {
        bplot <- content$assessment_target$plots$relative_biomass
        bplot <- scale_plot(bplot, target_den / b_den, spec$bq, spec$bref)
      } else {
        bplot <- NULL
      }
    } else if (basis == "dynamic_B0") {
      b_den <- b_den * 0.30
      bplot <- scale_plot(bplot, 1 / 0.30, spec$bq, spec$bref)
    } else {
      bplot <- scale_plot(bplot, 1, spec$bq,
        if (basis == "dynamic_B0") {
          yrs <- tryCatch(attr(z$stock, "basis")$dynB0, error = function(e) NULL)
          if (length(yrs)) paste0("B0 (", min(yrs), "-", max(yrs), ")") else "B0"
        } else spec$bref)
    }
    fplot <- z$plots$relative_fishing_mortality
    if (!inherits(bplot, "ggplot") || !inherits(fplot, "ggplot")) next
    years <- if (basis == "dynamic_B0") tryCatch(attr(z$stock, "basis")$dynB0,
      error = function(e) NULL) else NULL
    b_unit <- if (basis == "dynamic_B0") table_unit(z, "SSB_unfished") else table_unit(z, spec$B)
    f_unit <- table_unit(z, spec$F)
    b_label <- if (basis == "dynamic_B0") "30% B0" else spec$bref
    b_unit_text <- if (nzchar(b_unit) && !tolower(b_unit) %in% c("not recorded", "unknown", "na")) paste0(" ", b_unit) else ""
    f_unit_text <- if (nzchar(f_unit) && !tolower(f_unit) %in% c("not recorded", "unknown", "na")) paste0(" ", f_unit) else ""
    b_subtitle <- paste0(b_label, " = ", compact_biomass_value(b_den, b_unit))
    f_subtitle <- paste0(spec$fref, " = ", compact_f_value(f_den))
    bplot <- compact_year_scale(bplot) + ggplot2::labs(title = spec$label, subtitle = b_subtitle)
    fplot <- relabel_facets(fplot, spec$fq) + ggplot2::labs(title = NULL, subtitle = f_subtitle,
      y = "Reported F / reference (dimensionless ratio)")
    fplot <- compact_year_scale(fplot)
      if (basis == "dynamic_B0") fplot <- fplot + ggplot2::labs(
      subtitle = paste0("Fmsy proxy = ", compact_f_value(f_den)))
    fplot <- fplot + ggplot2::labs(y = "Relative F (ratio)")
    panels[[paste0(basis, "_B")]] <- bplot
    panels[[paste0(basis, "_F")]] <- fplot
    panel_meta[[basis]] <- list(B = b_den, F = f_den, B_label = b_label,
      F_label = spec$fref, years = years, B_unit = b_unit, F_unit = f_unit)
  }
  if (is.list(regulated_reference) && is.list(regulated_reference$summary)) {
    base_content <- content$assessment_target
    b_den <- suppressWarnings(as.numeric(if (!is.null(regulated_reference$summary$B30_value))
      regulated_reference$summary$B30_value else regulated_reference$summary$B30_tonnes))
    f_den <- suppressWarnings(as.numeric(regulated_reference$summary$reported_F30))
    biomass_units <- if (!is.null(unit_labels$spawning_output) &&
      nzchar(as.character(unit_labels$spawning_output))) as.character(unit_labels$spawning_output) else
      if (!is.null(regulated_reference$summary$biomass_units) &&
      nzchar(as.character(regulated_reference$summary$biomass_units)) &&
      !identical(as.character(regulated_reference$summary$biomass_units), "assessment biomass units"))
        as.character(regulated_reference$summary$biomass_units) else "tonnes"
    base_b <- table_value(base_content, "SSB_Btgt")
    base_f <- table_value(base_content, "annF_Btgt")
    bplot <- base_content$plots$relative_biomass
    fplot <- base_content$plots$relative_fishing_mortality
    if (all(is.finite(c(b_den, f_den, base_b, base_f))) && all(c(b_den, f_den, base_b, base_f) > 0) &&
        inherits(bplot, "ggplot") && inherits(fplot, "ggplot")) {
      opts <- regulated_reference$configuration
      bio_n <- if (is.null(opts$biology_window_years)) NA_integer_ else opts$biology_window_years
      rec_n <- if (is.null(opts$recruitment_window_years)) NA_integer_ else opts$recruitment_window_years
      rec_est <- if (is.null(opts$estimator)) "configured estimator" else opts$estimator
      terminal_n <- if (is.null(opts$dynamic_B0_years)) NA_integer_ else opts$dynamic_B0_years
      b_label <- "B30"
      bplot <- scale_plot(bplot, base_b / b_den, "SSB / B30", b_label)
      fplot <- scale_plot(fplot, base_f / f_den, "Reported F / F30", "Reported F30 (SS3 option 5)")
      bplot <- compact_year_scale(bplot) + ggplot2::labs(title = "Regulated dynamic",
        subtitle = paste0("B30 = ", compact_biomass_value(b_den, biomass_units)))
      fplot <- relabel_facets(fplot, "Reported F / F30") + ggplot2::labs(
        title = NULL,
        subtitle = paste0("F30 = ", compact_f_value(f_den)),
        y = "Reported F / reference (dimensionless ratio)")
      fplot <- compact_year_scale(fplot)
      panels[["regulated_dynamic_B"]] <- bplot
      panels[["regulated_dynamic_F"]] <- fplot
      panel_meta[["regulated_dynamic"]] <- list(B = b_den, F = f_den,
        B_label = b_label, F_label = "Reported F30% (SS3 option 5)",
        biology_window_years = bio_n, recruitment_window_years = rec_n,
        estimator = rec_est, dynamic_B0_years = terminal_n)
    }
  }
  if (!length(panel_meta)) {
    out$status <- "unavailable"
    out$detail <- "No complete saved biomass and fishing-mortality reference panel was available; no proxy basis was substituted."
    return(out)
  }
  common_ylim <- function(plots) {
    vals <- unlist(lapply(plots, function(p) {
      built <- tryCatch(ggplot2::ggplot_build(p)$data, error = function(e) list())
      unlist(lapply(built, function(d) unlist(d[intersect(c("y", "ymin", "ymax", "yintercept"), names(d))],
        use.names = FALSE)), use.names = FALSE)
    }), use.names = FALSE)
    vals <- vals[is.finite(vals)]
    if (!length(vals)) return(NULL)
    range(c(vals, 1), finite = TRUE)
  }
  add_target_line <- function(plot) {
    built <- tryCatch(ggplot2::ggplot_build(plot)$data, error = function(e) list())
    has_one <- any(vapply(built, function(d) "yintercept" %in% names(d) &&
      any(abs(as.numeric(d$yintercept) - 1) < 1e-10, na.rm = TRUE), logical(1)))
    if (has_one) plot else plot + ggplot2::geom_hline(yintercept = 1,
      colour = "#006B3C", linewidth = 0.35, linetype = "dashed")
  }
  ordered_basis <- c(bases[bases %in% names(panel_meta)],
    if ("regulated_dynamic" %in% names(panel_meta)) "regulated_dynamic")
  biomass <- lapply(ordered_basis, function(b) add_target_line(panels[[paste0(b, "_B")]]))
  fishing <- lapply(ordered_basis, function(b) add_target_line(panels[[paste0(b, "_F")]]))
  b_lim <- common_ylim(biomass); f_lim <- common_ylim(fishing)
  if (!is.null(b_lim)) biomass <- lapply(biomass, function(p) p + ggplot2::coord_cartesian(ylim = b_lim))
  if (!is.null(f_lim)) fishing <- lapply(fishing, function(p) p + ggplot2::coord_cartesian(ylim = f_lim))
  caption_text <- paste0("Saved ss3diags2 trajectories and uncertainty where available. ",
    if (msy_proxy) "MSY is an assessment-defined target proxy. " else "MSY uses saved MSY values. ",
    "Native dynamic B0 has no matched F30; its Fmsy panel is an independent proxy. ",
    "Regulated B0 and matched F30 are experimental; reference-point uncertainty is not propagated.")
  caption_text <- paste(strwrap(caption_text, width = 115L), collapse = "\n")
  out$plot <- patchwork::wrap_plots(c(biomass, fishing), ncol = length(ordered_basis),
    byrow = TRUE, heights = c(1.15, 1)) + patchwork::plot_annotation(
      title = "Historical stock status against reference points",
      caption = caption_text
    ) & ggplot2::theme(text = ggplot2::element_text(size = 12),
      plot.title = ggplot2::element_text(size = 13, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 10),
      plot.caption = ggplot2::element_text(size = 8.5),
      axis.title = ggplot2::element_text(size = 10),
      axis.text = ggplot2::element_text(size = 9),
      strip.text = ggplot2::element_text(size = 10))
  out$bases <- ordered_basis
  out$panel_meta <- panel_meta[ordered_basis]
  out$status <- "available"
  out$detail <- paste0("Available reference bases: ", paste(ordered_basis, collapse = ", "),
    "; shared biomass and fishing-mortality axis limits within rows; saved uncertainty layers retained.")
  out$caption <- "Historical spawning biomass and reported fishing mortality relative to each displayed reference. Panel subtitles identify denominator values and reference-point status; native assessment uncertainty is retained where available, conditional on experimental regulated reference-point values."
  out
}

ss3_available_rows <- function(x, fields) {
  if (!is.data.frame(x) || !nrow(x)) return(x)
  fields <- intersect(fields, names(x))
  if (!length(fields)) return(x)
  keep <- rep(FALSE, nrow(x))
  for (field in fields) {
    value <- trimws(as.character(x[[field]]))
    keep <- keep | (!is.na(value) & nzchar(value) &
      !tolower(value) %in% c("not recorded", "na", "n/a", "unknown"))
  }
  x[keep, , drop = FALSE]
}

ss3_quarto_render <- function(quarto_bin, input, output_format, output_file,
                              output_dir, execute_params, profile = NULL) {
  if (!requireNamespace("yaml", quietly = TRUE)) stop("The installed yaml package is required to pass Quarto parameters.")
  params_file <- tempfile("ss3-wise-params-", tmpdir = dirname(input), fileext = ".yml")
  on.exit(unlink(params_file), add = TRUE)
  yaml::write_yaml(execute_params, params_file)
  # Quarto's single-document CLI accepts a basename, but not --output-dir.
  # These HTML and Word formats embed their assets before relocation.
  staged_name <- paste0(tools::file_path_sans_ext(basename(input)), ".", tools::file_ext(output_file))
  staged_file <- file.path(dirname(input), staged_name)
  on.exit(unlink(staged_file), add = TRUE)
  args <- c("render", input, "--to", output_format,
    "--output", staged_name,
    "--execute-params", params_file)
  if (!is.null(profile) && nzchar(profile)) args <- c(args, "--profile", profile)
  status <- system2(quarto_bin, args = shQuote(args, type = "cmd"), stdout = "", stderr = "")
  if (!identical(as.integer(status), 0L)) stop("Quarto render failed with exit status ", status, ".")
  if (!file.copy(staged_file, file.path(output_dir, output_file), overwrite = TRUE))
    stop("Could not place rendered output in ", output_dir, ".")
  invisible(status)
}
