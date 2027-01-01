# Strict provenance checks for stochastic forecast scenario caches.
# Legacy caches without a complete manifest are intentionally unverifiable.

forecast_cache_file_hash <- function(path) {
  if (is.null(path) || length(path) != 1L || !file.exists(path)) return(NA_character_)
  unname(tools::md5sum(path)[[1L]])
}

forecast_cache_object_hash <- function(x) {
  f <- tempfile("stockpilot-forecast-provenance-")
  on.exit(unlink(f), add = TRUE)
  saveRDS(x, f, version = 3L)
  forecast_cache_file_hash(f)
}

forecast_cache_provenance <- function(model_dir, parameter_file, scenario,
                                      intermediate_catches, fleet_allocation,
                                      reference_basis, reference_values,
                                      forecast_years, settings, forecast_inputs) {
  model_dir <- normalizePath(model_dir, winslash = "/", mustWork = TRUE)
  core <- list.files(model_dir, full.names = TRUE, recursive = FALSE)
  core <- core[!dir.exists(core) & grepl(
    "^(starter\\.ss|.*\\.(dat|ctl)|ss3\\.(par|std)|Report\\.sso|covar\\.sso|forecast\\.ss)$",
    basename(core), ignore.case = TRUE)]
  core <- sort(core)
  list(
    schema = "stockpilot-forecast-cache-v1",
    assessment = list(path = model_dir, files = stats::setNames(
      vapply(core, forecast_cache_file_hash, character(1)), basename(core))),
    parameter_file_hash = forecast_cache_file_hash(parameter_file),
    scenario = scenario,
    intermediate_catch_hash = forecast_cache_object_hash(intermediate_catches),
    fleet_allocation_hash = forecast_cache_object_hash(fleet_allocation),
    reference = list(basis = reference_basis, values = reference_values),
    forecast_years = as.integer(forecast_years),
    settings = settings,
    forecast_input_hashes = forecast_inputs
  )
}

forecast_cache_provenance_compare <- function(expected, observed) {
  required <- c("schema", "assessment", "parameter_file_hash", "scenario",
    "intermediate_catch_hash", "fleet_allocation_hash", "reference",
    "forecast_years", "settings", "forecast_input_hashes")
  missing <- setdiff(required, names(observed))
  if (length(missing)) return(list(compatible = FALSE,
    reason = paste("Missing provenance fields:", paste(missing, collapse = ", ")),
    mismatches = missing))
  # File identity is keyed by name, independently of locale-dependent sort order.
  if (is.list(expected$assessment) && is.list(observed$assessment)) {
    a <- expected$assessment$files
    b <- observed$assessment$files
    if (!is.null(names(a)) && !is.null(names(b)) && !anyDuplicated(names(a)) &&
        !anyDuplicated(names(b)) && setequal(names(a), names(b)))
      observed$assessment$files <- b[names(a)]
  }
  mismatches <- required[!vapply(required, function(nm)
    isTRUE(all.equal(expected[[nm]], observed[[nm]], check.attributes = TRUE)), logical(1))]
  list(compatible = !length(mismatches),
    reason = if (length(mismatches)) paste("Provenance differs:", paste(mismatches, collapse = ", ")) else "All required provenance matches.",
    mismatches = mismatches)
}

forecast_cache_validate_scenario <- function(expected, scenario_dir) {
  path <- file.path(scenario_dir, "stockpilot-forecast-cache-provenance.rds")
  if (!file.exists(path)) return(list(compatible = FALSE,
    reason = "No complete StockPilot cache provenance is recorded; do not reuse this scenario silently.",
    mismatches = "missing_manifest"))
  observed <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(observed)) return(list(compatible = FALSE,
    reason = "The forecast cache provenance file cannot be read.", mismatches = "unreadable_manifest"))
  forecast_cache_provenance_compare(expected, observed)
}

forecast_fleet_allocation_status <- function(allocation, total_catch) {
  allocation <- as.numeric(allocation); total_catch <- as.numeric(total_catch)
  if (length(total_catch) == 1L && is.finite(total_catch) && total_catch == 0)
    return("valid zero-catch scenario; allocation not required")
  if (!length(allocation) || any(!is.finite(allocation)))
    return("undefined: fleet allocation unavailable")
  if (length(total_catch) != 1L || !is.finite(total_catch))
    return("undefined: total catch unavailable")
  if (any(allocation < 0) || sum(allocation) <= 0)
    return("undefined: allocation values invalid")
  "defined"
}
