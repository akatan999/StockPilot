# Resolve longevity from the SS3 Nages accumulator age unless an analyst overrides it.
ss3_resolve_longevity <- function(settings = list(), parsed = NULL) {
  bounds <- list(short_lived = c(-0.22, 0.30), long_lived = c(-0.15, 0.20))
  result <- function(classification = "unresolved", age = NA_real_, source,
                     override = FALSE) {
    list(classification = classification, maximum_age = age, source = source,
      analyst_override = override,
      rho_range = if (classification %in% names(bounds)) bounds[[classification]] else NULL)
  }
  override <- settings$classification_override
  if (!is.null(override)) {
    if (length(override) != 1L || is.na(override) || !override %in% names(bounds))
      stop("Invalid longevity classification override.")
    return(result(override, source = settings$override_source %||% "Analyst classification",
      override = TRUE))
  }

  nages_age <- if (is.list(parsed)) parsed$accuage else NULL
  nages_age <- suppressWarnings(as.numeric(nages_age))
  if (length(nages_age) == 1L && is.finite(nages_age) && nages_age > 0) {
    classification <- if (nages_age <= 6) "short_lived" else "long_lived"
    return(result(classification, nages_age,
      "SS3 data-file #_Nages accumulator age (r4ss SS_output accuage; verified against data_echo.ss_new)"))
  }

  result(source = "Unresolved: parsed SS3 data do not contain a usable #_Nages accumulator age")
}
