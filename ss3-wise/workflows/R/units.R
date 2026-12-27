# Shared StockPilot display-unit defaults and provenance-aware display helpers.
# Native parsed SS3 values and the analytical bundle are never modified.

ss3_standard_unit_defaults <- function() {
  list(
    weight = "kg",
    weight_at_age = "kg",
    length = "cm",
    length_at_age = "cm",
    catch = "tonnes",
    landings = "tonnes",
    discards = "tonnes",
    biomass = "tonnes",
    spawning_output = "tonnes",
    biomass_reference_points = "tonnes",
    recruitment = "thousands of individuals",
    population_numbers = "thousands of individuals",
    fishing_mortality = "yr^-1",
    natural_mortality = "yr^-1",
    age = "years",
    maturity = "proportion",
    selectivity = "proportion",
    exploitation_rate = "proportion",
    spr = "proportion",
    relative_biomass = "dimensionless ratio",
    relative_fishing_mortality = "dimensionless ratio",
    risk_probability = "percent"
  )
}

ss3_standard_unit_factor <- function(from, to) {
  if (is.null(from) || is.null(to) || length(from) != 1L || length(to) != 1L ||
      is.na(from) || is.na(to)) return(NA_real_)
  from <- tolower(gsub("\\s+", " ", trimws(as.character(from))))
  to <- tolower(gsub("\\s+", " ", trimws(as.character(to))))
  if (identical(from, to)) return(1)
  known <- c(
    "individuals|thousands of individuals" = 0.001,
    "individual fish|thousands of individuals" = 0.001,
    "individuals|millions of individuals" = 1e-6,
    "g|kg" = 0.001,
    "grams|kg" = 0.001,
    "mm|cm" = 0.1,
    "millimetres|cm" = 0.1,
    "kg|tonnes" = 0.001,
    "kilograms|tonnes" = 0.001,
    "tonnes|kg" = 1000,
    "cm|mm" = 10,
    "thousands of individuals|individuals" = 1000
  )
  key <- paste(from, to, sep = "|")
  if (key %in% names(known)) unname(known[[key]]) else NA_real_
}

ss3_resolve_units <- function(parsed = NULL, overrides = NULL, bundle = NULL) {
  defaults <- ss3_standard_unit_defaults()
  labels <- defaults
  native <- stats::setNames(rep("unverified", length(defaults)), names(defaults))
  factors <- stats::setNames(rep(1, length(defaults)), names(defaults))
  sources <- stats::setNames(rep("StockPilot standard default; native scale retained", length(defaults)), names(defaults))

  # SS3 annual derived-quantity names and the extracted trajectories establish
  # annual-rate and individual-recruitment semantics. A trajectory's historical
  # FLCore unit attribute can be inconsistent with its saved numeric scale, so
  # the verified native number scale is explicit here.
  if (is.list(parsed)) {
    spawn_units <- tolower(as.character(parsed$SpawnOutputUnits %||% ""))
    if (identical(spawn_units, "biomass")) {
      native[c("spawning_output", "biomass", "biomass_reference_points")] <- "assessment biomass scale"
      sources[c("spawning_output", "biomass", "biomass_reference_points")] <-
        "SS3 SpawnOutputUnits=biomass; StockPilot default scale is tonnes"
    } else if (identical(spawn_units, "numbers")) {
      labels$spawning_output <- "individuals (spawning output)"
      native["spawning_output"] <- "individuals"
      sources["spawning_output"] <- "SS3 SpawnOutputUnits=numbers; not relabelled as biomass"
    }
    fish <- which(as.logical(parsed$IsFishFleet %||% logical()))
    codes <- suppressWarnings(as.integer(parsed$catch_units[fish]))
    if (length(codes) && all(codes == 1L, na.rm = TRUE)) {
      native[c("catch", "landings", "discards")] <- "assessment biomass scale"
      sources[c("catch", "landings", "discards")] <-
        "All catch-producing fleets use SS3 catch_units=1 (biomass); standard tonne scale"
    } else if (length(codes) && all(codes == 2L, na.rm = TRUE)) {
      labels[c("catch", "landings", "discards")] <- "thousands of individuals"
      native[c("catch", "landings", "discards")] <- "SS3 population-number scale"
      sources[c("catch", "landings", "discards")] <-
        "All catch-producing fleets use SS3 catch_units=2 (numbers); unit scale requires assessment metadata"
    } else if (length(codes) && any(codes == 1L, na.rm = TRUE) && any(codes == 2L, na.rm = TRUE)) {
      labels[c("catch", "landings", "discards")] <- "mixed native units (not aggregated)"
      native[c("catch", "landings", "discards")] <- "mixed biomass and numbers"
      sources[c("catch", "landings", "discards")] <-
        "Catch-producing fleets use mixed biomass and number units; no aggregate conversion applied"
    }
    if (!is.null(parsed$derived_quants) && is.data.frame(parsed$derived_quants) &&
        any(grepl("^annF_", as.character(parsed$derived_quants$Label)))) {
      native["fishing_mortality"] <- "annual SS3 fishing-mortality quantity"
      sources["fishing_mortality"] <- "SS3 annual derived quantities (annF_*)"
    }
    if (!is.null(parsed$M_at_age) || !is.null(parsed$natage)) {
      native["natural_mortality"] <- "annual SS3 mortality rate"
      sources["natural_mortality"] <- "SS3 annual mortality schedule"
    }
  }

  # Preserve older metadata keys while accepting full unit specifications.
  aliases <- c(SSB = "spawning_output", B0 = "biomass_reference_points",
    biomass = "biomass", catch = "catch", recruitment = "recruitment",
    reported_F = "fishing_mortality", apical_F = "fishing_mortality")
  if (is.list(bundle$phase10C$units)) {
    bundle_units <- bundle$phase10C$units
    for (nm in intersect(names(bundle_units), names(aliases))) {
      key <- unname(aliases[[nm]])
      val <- bundle_units[[nm]]
      if (length(val) == 1L && !is.na(val) && nzchar(as.character(val)) &&
          !grepl("assessment .* units", val, ignore.case = TRUE)) {
        value <- as.character(val)
        if (key == "fishing_mortality" && grepl("annual rate", value, ignore.case = TRUE)) value <- "yr^-1"
        if (key == "recruitment" && grepl("^1000( individuals)?$", value, ignore.case = TRUE)) value <- defaults$recruitment
        if (key %in% c("catch", "biomass", "spawning_output", "biomass_reference_points") &&
            grepl("^tonnes?$", value, ignore.case = TRUE)) value <- "tonnes"
        labels[[key]] <- value
        sources[[key]] <- "Saved assessment unit metadata in analytical bundle"
      }
    }
  }
  # SS3 recruitment trajectories and Recr_* reference quantities are counts of
  # individual fish in the validated saved bundles; this is a display-only scale.
  native["recruitment"] <- "individual fish"
  factors["recruitment"] <- 0.001
  sources["recruitment"] <- "Verified SS3 recruitment counts converted to thousands for display (factor 0.001)"
  if (is.list(overrides)) {
    for (nm in intersect(names(overrides), names(labels))) {
      spec <- overrides[[nm]]
      if (is.list(spec)) {
        target <- spec$unit %||% spec$label
        from <- spec$native_unit %||% spec$from
        scale <- spec$factor %||% spec$scale
        if (!is.null(target) && length(target) == 1L && !is.na(target)) labels[[nm]] <- as.character(target)
        if (!is.null(from) && length(from) == 1L && !is.na(from)) native[[nm]] <- as.character(from)
        if (!is.null(scale)) {
          scale <- as.numeric(scale)
          if (length(scale) != 1L || !is.finite(scale) || scale <= 0) stop("Invalid unit conversion factor for ", nm)
          factors[[nm]] <- scale
        } else if (!is.null(from) && !identical(as.character(from), labels[[nm]])) {
          factor <- ss3_standard_unit_factor(from, labels[[nm]])
          if (!is.finite(factor)) stop("No documented unit conversion from ", from, " to ", labels[[nm]], " for ", nm)
          factors[[nm]] <- factor
        }
        sources[[nm]] <- as.character(spec$source %||% "Explicit analyst unit override")
      } else if (length(spec) == 1L && !is.na(spec) && nzchar(as.character(spec))) {
        # A bare label overrides the label only; values are not converted.
        labels[[nm]] <- as.character(spec)
        factor <- as.numeric(factors[[nm]])
        sources[[nm]] <- if (is.finite(factor) && factor != 1) {
          paste0("Explicit display-unit override; documented display factor ", format(factor, scientific = FALSE), " applied")
        } else "Explicit unit-label override; values unchanged"
      }
    }
  }
  list(labels = labels, native_units = native, display_factors = factors,
    sources = sources, standard = defaults)
}

ss3_units_for_legacy_labels <- function(unit_spec) {
  z <- unit_spec$labels
  z$spawning_output <- z$spawning_output
  z$SSB <- z$spawning_output
  z$B0 <- z$biomass_reference_points
  z$recruitment_scale <- if (identical(z$recruitment, "thousands of individuals")) 1000 else 1
  z$display_factors <- unit_spec$display_factors
  z
}

ss3_unit_provenance_table <- function(unit_spec) {
  data.frame(quantity = names(unit_spec$labels),
    standard_unit = unlist(unit_spec$standard, use.names = FALSE),
    display_unit = unlist(unit_spec$labels, use.names = FALSE),
    native_unit = unlist(unit_spec$native_units, use.names = FALSE),
    display_factor = unlist(unit_spec$display_factors, use.names = FALSE),
    source = unlist(unit_spec$sources, use.names = FALSE),
    stringsAsFactors = FALSE)
}

ss3_extract_saved_parsed <- function(bundle) {
  if (!is.null(bundle$saved$parsed)) return(bundle$saved$parsed)
  models <- bundle$model_set$models
  if (is.list(models) && length(models)) {
    available <- which(vapply(models, function(x) is.list(x) && is.list(x$parsed), logical(1)))
    if (length(available)) return(models[[available[[1L]]]]$parsed)
  }
  NULL
}

ss3_scale_parsed_for_display <- function(parsed, unit_spec) {
  out <- parsed
  factor <- as.numeric(unit_spec$display_factors[["recruitment"]] %||% 1)
  if (is.list(out) && is.data.frame(out$timeseries) && factor != 1 &&
      "Recruit_0" %in% names(out$timeseries)) {
    out$timeseries$Recruit_0 <- as.numeric(out$timeseries$Recruit_0) * factor
  }
  out
}

`%||%` <- function(x, y) if (is.null(x)) y else x
