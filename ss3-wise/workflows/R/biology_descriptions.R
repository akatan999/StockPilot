# Version-aware, stock-independent descriptions of SS3 biological options.

ss3_option_description <- function(parsed, field, ss3_version, descriptions = character()) {
  value <- parsed[[field]]
  if (is.null(value) || !length(value) || all(is.na(value))) {
    return(NA_character_)
  }
  code <- as.character(value[[1L]])
  if (!grepl("^3\\.30\\.", as.character(ss3_version))) {
    return(paste0("Not translated for SS3 ", ss3_version))
  }
  description <- unname(descriptions[code])
  if (!length(description) || is.na(description)) {
    "Not translated for this documented SS3 3.30 option"
  } else {
    description
  }
}

ss3_biology_option_summary <- function(parsed, ss3_version) {
  list(
    Growth = ss3_option_description(parsed, "GrowthModel_option", ss3_version,
      c(`1` = "von Bertalanffy length-at-age model",
        `2` = "generalized growth curve; details depend on this SS3 version",
        `3` = "age-specific growth coefficient increases from the base value",
        `4` = "age-specific growth coefficient decreases from the final base value",
        `5` = "age-specific growth-coefficient deviations from a base value",
        `8` = "growth-cessation model")),
    `Natural mortality` = ss3_option_description(parsed, "NatMort_option", ss3_version,
      c(`0` = "one natural-mortality parameter for each configured sex and growth pattern",
        `1` = "age-specific natural mortality represented by age breakpoints",
        `2` = "Lorenzen natural-mortality relationship",
        `3` = "age-specific values read from input, without seasonal interpolation",
        `4` = "age-specific values read from input, with seasonal interpolation where applicable",
        `5` = "age-specific mortality linked to length and maturity (Maunder formulation)",
        `6` = "Lorenzen mortality over the configured age range")),
    Maturity = ss3_option_description(parsed, "Maturity_option", ss3_version,
      c(`1` = "logistic maturity-at-length",
        `2` = "logistic maturity-at-age",
        `3` = "age-specific maturity values read by growth pattern",
        `4` = "age-specific maturity/fecundity values read by growth pattern",
        `5` = "maturity disabled",
        `6` = "length-specific maturity values read from input")),
    Fecundity = ss3_option_description(parsed, "Fecundity_option", ss3_version,
      c(`1` = "fecundity from body weight: weight × (a + b × weight)",
        `2` = "fecundity from length: a × length^b",
        `3` = "fecundity from body weight: a × weight^b",
        `4` = "fecundity from length: a + b × length",
        `5` = "fecundity from body weight: a + b × weight")),
    `Stock–recruit relationship` = ss3_option_description(parsed, "SRRtype", ss3_version,
      c(`2` = "Ricker stock–recruit relationship",
        `3` = "standard Beverton–Holt stock–recruit relationship",
        `4` = "recruitment not constrained by steepness; no bias adjustment",
        `5` = "hockey-stick stock–recruit relationship",
        `6` = "Beverton–Holt with a flat top beyond unfished spawning biomass",
        `7` = "survivorship-based stock–recruit relationship",
        `8` = "re-parameterized Shepherd stock–recruit relationship",
        `9` = "re-parameterized Ricker stock–recruit relationship",
        `10` = "alpha–beta Beverton–Holt stock–recruit relationship")),
    `Weight-at-age input` = if (isTRUE(parsed$wtatage_switch) &&
        !is.null(parsed$wtatage) && NROW(parsed$wtatage)) {
      "Empirical population weight-at-age is included in the saved output"
    } else if (isTRUE(parsed$wtatage_switch)) {
      "Empirical weight-at-age is configured, but its saved values were not found"
    } else {
      "Weight-at-age is calculated from the model's length and weight relationships"
    }
  )
}

ss3_biology_parameter_status <- function(parsed, pattern) {
  parameters <- parsed$parameters
  if (!is.data.frame(parameters) || !all(c("Label", "Phase") %in% names(parameters))) {
    return("")
  }
  rows <- parameters[grepl(pattern, parameters$Label, ignore.case = TRUE), , drop = FALSE]
  if (!nrow(rows)) return("")
  phases <- suppressWarnings(as.numeric(rows$Phase))
  phases <- phases[is.finite(phases)]
  if (!length(phases)) return("")
  estimated <- sort(unique(phases[phases > 0]))
  if (length(estimated)) {
    paste0("Estimated in phase", if (length(estimated) > 1L) "s " else " ",
      paste(estimated, collapse = ", "))
  } else {
    paste0("Fixed/not estimated (saved parameter phase values: ",
      paste(sort(unique(phases)), collapse = ", "), ")")
  }
}

ss3_biology_structure_description <- function(parsed) {
  "Biological figures reflect the age/length, sex, season and spatial structures recorded in the saved model; their dimensions are summarized once in the assessment configuration table."
}

ss3_biology_narrative <- function(parsed, ss3_version) {
  options <- ss3_biology_option_summary(parsed, ss3_version)
  parameter_status <- function(pattern) ss3_biology_parameter_status(parsed, pattern)
  option_text <- function(name, fallback) {
    value <- options[[name]]
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) fallback else value
  }
  join_text <- function(...) paste(Filter(nzchar, unlist(list(...), use.names = FALSE)), collapse = " ")
  empirical_wtatage <- isTRUE(parsed$wtatage_switch) &&
    !is.null(parsed$wtatage) && NROW(parsed$wtatage) > 0L
  list(
    structure = ss3_biology_structure_description(parsed),
    growth = join_text(paste0("Length-at-age is represented by ",
      option_text("Growth", "the saved model's growth configuration"), "."),
      parameter_status("L_at_Amin|L_at_Amax|VonBert_K")),
    growth_variability = paste0("The available length-at-age display uses the saved growth parameters. ",
      "Its shaded band is the package's plus/minus two standard-deviation display when a standard deviation is present; ",
      "this is not an observation interval."),
    mortality = join_text(paste0("Natural mortality is configured as ",
      option_text("Natural mortality", "specified by the saved model configuration"), "."),
      parameter_status("^NatM"), "The native age-specific panel is included only when the saved report provides it."),
    maturity = if (empirical_wtatage) {
      join_text(paste0("The saved control metadata records ",
        option_text("Maturity", "the saved model's maturity configuration"), "."),
        parameter_status("^Mat"),
        "The assessment also supplies empirical weight-at-age and age-specific spawning-output inputs; r4ss therefore does not provide a separate maturity curve for this configuration. The combined spawning-output plot is shown separately.")
    } else {
      join_text(paste0("Maturity is configured as ", option_text("Maturity", "specified by the saved model configuration"), "."),
        parameter_status("^Mat"), "A separate native maturity plot is included when available in the saved report.")
    },
    length_weight = if (empirical_wtatage) {
      "The model uses empirical population weight-at-age values. A fitted length–weight curve is not represented by this input, so it is not shown as a model-derived relationship."
    } else {
      paste0("Population weight-at-age is derived from the configured growth and length–weight relationships. ",
        "A native length–weight figure is included when the saved biological output supports it.")
    },
    weight_at_age = if (empirical_wtatage) {
      "Population weight-at-age is read as an empirical age-by-year input in the saved assessment; it is not calculated from the length–weight curve."
    } else {
      "Population weight-at-age is calculated from the configured growth and length–weight relationships."
    },
    fecundity = if (empirical_wtatage) {
      "The saved model includes empirical age-specific spawning-output/fecundity inputs. The separate fecundity option is not used to derive this input, so a separate fitted fecundity curve is not shown."
    } else {
      join_text(paste0("Fecundity is configured as ", option_text("Fecundity", "specified by the saved model configuration"), "."),
        parameter_status("^Eggs|^Fecund"), "A native fecundity figure is included when available.")
    },
    spawning_output = join_text(if (!is.null(parsed$SpawnOutputLabel) && length(parsed$SpawnOutputLabel) && nzchar(parsed$SpawnOutputLabel[[1L]]))
      paste0("The saved spawning quantity is labelled '", parsed$SpawnOutputLabel[[1L]], "'.") else "",
      "The native plot is read from the saved model report; units are shown only when recorded."),
    stock_recruit = join_text(paste0("Recruitment is linked to spawning output by ",
      option_text("Stock–recruit relationship", "the saved model's recruitment relationship"), "."),
      parameter_status("^SR_LN\\(R0\\)$|^SR_BH_steep|^SR_sigmaR")),
    recruitment_variability = join_text("Annual recruitment deviations are displayed with uncertainty when supported by the saved report.",
      if (nzchar(parameter_status("^SR_sigmaR"))) paste0("Recruitment variability parameters: ", parameter_status("^SR_sigmaR"), ".") else ""),
    time_varying = "Time-varying biological parameter plots are generated from the saved SS3 report. Each available series is shown separately and its parameter family is translated in the slide heading."
  )
}
