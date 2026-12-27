# Lightweight output checks for saved forecast/report artifacts. These checks
# validate labels and transfer integrity; they do not recalculate science.
forecast_regression_check <- function(table, scenario_inputs = NULL,
                                      expected_biomass_denominator = NULL,
                                      expected_F_reference = NULL,
                                      expected_biomass_unit = NULL,
                                      reference_table = NULL,
                                      apical_inputs = NULL,
                                      stochastic_draws = NULL,
                                      html_files = character()) {
  errors <- character()
  nms <- names(table)
  prob <- grep("^P\\(", nms, value = TRUE)
  if (length(prob) < 3L || any(!vapply(table[prob], function(x)
    is.numeric(x) && length(x) == nrow(table) && all(is.finite(x)), logical(1))))
    errors <- c(errors, "Forecast risk probability columns are empty or non-finite.")
  required_probability_patterns <- c("^P\\(F ", "^P\\(SSB below Blim", "^P\\(SSB above risk Btarget")
  if (!all(vapply(required_probability_patterns, function(p) any(grepl(p, nms)), logical(1))))
    errors <- c(errors, "One or more mandatory F/Blim/risk-Btarget probability columns are missing or mislabeled.")
  if (anyDuplicated(nms) || any(grepl("\\.x$|\\.y$", nms)))
    errors <- c(errors, "Forecast table contains duplicate or merge-suffixed fields.")
  if (!is.null(expected_biomass_denominator) &&
      !any(grepl(expected_biomass_denominator, nms, fixed = TRUE)))
    errors <- c(errors, paste("Forecast relative biomass denominator label does not identify", expected_biomass_denominator))
  if (!is.null(expected_biomass_denominator) &&
      any(grepl("SSB / SSB_MSY|SSB/SSBMSY|SSB / MSY", nms, ignore.case = TRUE)))
    errors <- c(errors, "Forecast relative biomass label conflicts with the configured denominator.")
  if (!is.null(expected_F_reference)) {
    f_probability_labels <- grep("^P\\(F (?:exceeds|>)", nms, value = TRUE, perl = TRUE)
    if (!any(grepl(expected_F_reference, paste(nms, collapse = " "), fixed = TRUE)) ||
        !any(grepl(expected_F_reference, f_probability_labels, fixed = TRUE)))
      errors <- c(errors, paste("Forecast fishing reference label does not consistently identify", expected_F_reference))
  }
  if (!is.null(scenario_inputs)) {
    required <- c("multiplier", "requested_reported_F", "selected_reported_F_reference")
    if (!all(required %in% names(scenario_inputs))) {
      errors <- c(errors, "Scenario inputs do not retain selected F reference and requested F for consistency checking.")
    } else if (any(abs(scenario_inputs$requested_reported_F -
        scenario_inputs$multiplier * scenario_inputs$selected_reported_F_reference) >
        1e-6 * pmax(1, abs(scenario_inputs$requested_reported_F)), na.rm = TRUE)) {
      errors <- c(errors, "Requested forecast F does not match multiplier × selected reported-F reference.")
    }
    advice_year <- if ("advice_year" %in% names(scenario_inputs)) unique(as.integer(scenario_inputs$advice_year))[1L] else NA_integer_
    realized_col <- if (is.finite(advice_year)) grep(paste0("^Reported F ", advice_year, " \\("), nms, value = TRUE) else character()
    if (length(realized_col) == 1L && all(c("Scenario", "scenario_label", "realized_reported_F_advice") %in% c(nms, names(scenario_inputs)))) {
      at <- match(as.character(table$Scenario), as.character(scenario_inputs$scenario_label))
      if (anyNA(at) || any(abs(as.numeric(table[[realized_col]]) -
          scenario_inputs$realized_reported_F_advice[at]) > 1e-8, na.rm = TRUE))
        errors <- c(errors, "Displayed realized reported F does not match the saved SS3 option-5 result for its scenario.")
    }
  }
  if (!is.null(apical_inputs) && is.data.frame(apical_inputs)) {
    req <- c("scenario_label", "multiplier", "selected_reported_F_reference", "requested_reported_F",
      "year", "season", "fleet", "apical_F_input", "basis")
    if (!all(req %in% names(apical_inputs)) || any(!apical_inputs$basis %in% c(5L,99L)) ||
        any(!is.finite(apical_inputs$apical_F_input)) || any(apical_inputs$apical_F_input < 0))
      errors <- c(errors, "Applied seasonal/fleet F inputs are incomplete or lack native annual-scalar or fleet F controls.")
    if (any(apical_inputs$basis == 5L) && !is.null(scenario_inputs)) {
      sums <- aggregate(apical_F_input ~ scenario_label + year, apical_inputs, sum)
      at <- match(sums$scenario_label,scenario_inputs$scenario_label)
      if (!"realized_apical_F" %in% names(scenario_inputs) || anyNA(at) ||
          any(abs(sums$apical_F_input-scenario_inputs$realized_apical_F[at])>1e-4))
        errors <- c(errors, "Seasonal shares do not reproduce the effective SS3 annual F multiplier.")
    }
    if (!is.null(scenario_inputs) &&
        !all(unique(as.character(scenario_inputs$scenario_label)) %in% unique(as.character(apical_inputs$scenario_label))))
      errors <- c(errors, "One or more scenarios lack applied seasonal/fleet apical-F inputs.")
    if (!is.null(scenario_inputs) && all(c("scenario_label", "selected_reported_F_reference", "requested_reported_F") %in% names(scenario_inputs)) &&
        all(c("scenario_label", "selected_reported_F_reference", "requested_reported_F") %in% names(apical_inputs))) {
      keys <- unique(as.character(scenario_inputs$scenario_label))
      for (key in keys) {
        si <- scenario_inputs[as.character(scenario_inputs$scenario_label) == key, , drop = FALSE]
        ai <- apical_inputs[as.character(apical_inputs$scenario_label) == key, , drop = FALSE]
        if (!nrow(ai) || length(unique(ai$selected_reported_F_reference)) != 1L ||
            length(unique(ai$requested_reported_F)) != 1L ||
            abs(unique(ai$selected_reported_F_reference) - si$selected_reported_F_reference[1L]) > 1e-8 ||
            abs(unique(ai$requested_reported_F) - si$requested_reported_F[1L]) > 1e-8 ||
            ("multiplier" %in% names(si) && any(abs(ai$multiplier - si$multiplier[1L]) > 1e-8)))
          errors <- c(errors, paste("Selected F reference or requested F does not match applied season/fleet inputs for", key))
      }
    }
  }
  if (!is.null(stochastic_draws) && !is.null(expected_biomass_denominator) &&
      !is.null(scenario_inputs) && "scenario_label" %in% names(scenario_inputs)) {
    relative_ssb_col <- grep("^Relative SSB .*median", nms, value = TRUE)
    if (length(relative_ssb_col) != 1L) {
      errors <- c(errors, "A unique relative-SSB summary is required to verify the biomass denominator.")
    } else if (is.list(stochastic_draws$mvln)) {
      for (key in as.character(scenario_inputs$scenario_label)) {
        mv <- stochastic_draws$mvln[[key]]$kb
        if (is.null(mv) || !all(c("year", "stock") %in% names(mv))) {
          errors <- c(errors, paste("Paired stochastic SSB/reference draws are unavailable for", key))
          next
        }
        rel <- stats::median(mv$stock[mv$year == max(mv$year, na.rm = TRUE)], na.rm = TRUE)
        row <- match(key, as.character(table$Scenario))
        shown <- if (is.na(row)) NA_real_ else as.numeric(table[[relative_ssb_col]][row])
        if (!is.finite(rel) || !is.finite(shown) || abs(rel - shown) > 0.0011)
          errors <- c(errors, paste("Relative SSB does not match paired draws using", expected_biomass_denominator, "for", key))
      }
    }
  }
  if (!is.null(reference_table) && !is.null(expected_biomass_unit) &&
      is.data.frame(reference_table) && all(c("SS3 reference quantity", "Units") %in% names(reference_table))) {
    rows <- grepl("^SSB_", reference_table[["SS3 reference quantity"]])
    bad <- rows & (is.na(reference_table$Units) | reference_table$Units %in% c("Not recorded", "Not verified", ""))
    if (any(bad)) errors <- c(errors, "Known biomass quantities have an undocumented unit.")
    if (any(rows & reference_table$Units != expected_biomass_unit, na.rm = TRUE))
      errors <- c(errors, "Biomass reference-point units do not match verified assessment units.")
  }
  for (f in html_files[file.exists(html_files)]) {
    raw <- readBin(f, "raw", n = file.info(f)$size)
    txt <- rawToChar(raw)
    if (grepl("(?:â.|Ã.|ï¿½|�)", txt, perl = TRUE)) errors <- c(errors, paste("Corrupted character encoding detected:", basename(f)))
  }
  if (length(errors)) stop(paste(unique(errors), collapse = "\n"), call. = FALSE)
  invisible(list(status = "pass", probability_columns = prob,
    checked_html_files = html_files[file.exists(html_files)]))
}
