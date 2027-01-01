# Saved-results gate for the CBH production example.
source("ss3-wise/forecast/R/forecast_scenarios.R", local = TRUE)

ss3_check_cbh_production_example <- function(example, output = NULL, saved = NULL) {
  cfg <- dget(file.path(example, "forecasts", "resolved-forecast-config.R"))
  directory <- file.path(example, "forecasts", "stochastic")
  retros <- read.csv(file.path(example, "retrospective-inventory.csv"))
  runs <- read.csv(file.path(directory, "scenario_run_validation.csv"))
  bridge <- read.csv(file.path(directory, "intermediate-catch-inputs.csv"))
  inputs <- read.csv(file.path(directory, "applied_forecast_apical_F_inputs.csv"))
  if (is.null(saved)) saved <- readRDS(file.path(example, "assessment-review-data.rds"))
  parsed <- saved$saved$parsed
  terminal <- forecast_terminal_catches(parsed, parsed$endyr)
  peels <- sort(unique(retros$peel[grepl("^retro-[0-9]+$", retros$peel) & retros$status == "available"]))
  nominal_zero <- inputs[is.finite(inputs$multiplier) & inputs$multiplier == 0, ]
  epsilon_by_year <- tapply(nominal_zero$apical_F_input, nominal_zero$year, sum)
  actual_years <- sort(unique(inputs$year))
  target_grid <- seq(0, 1.4, 0.2)
  bridge_keys <- function(x) paste(x$Fleet, x$Seas, sep = "/")
  at <- match(bridge_keys(terminal), bridge_keys(bridge))
  bridge_matches <- nrow(bridge) == nrow(terminal) && !anyNA(at) &&
    isTRUE(all.equal(terminal$Obs, bridge$Obs[at], tolerance = 1e-8))
  has_science <- length(saved$diagnostics) > 0L && length(saved$scorecard) > 0L &&
    !is.null(saved$reference_point_artifact) && !is.null(saved$fishing_impact)

  # Validate actual paired paths in every forecast year, including the bridge.
  years <- as.integer(parsed$endyr) + seq_len(3L)
  draw_data <- readRDS(file.path(directory, "stochastic_forecast_draws.rds"))
  draw_paths <- vapply(draw_data$mvln, function(scenario) {
    draws <- scenario$kb[scenario$kb$year %in% years, , drop = FALSE]
    required <- c("iter", "year", "SSB", "F")
    if (!all(required %in% names(draws)) || !nrow(draws) ||
        anyNA(draws[, required]) || any(!is.finite(draws$SSB) | !is.finite(draws$F)) ||
        anyDuplicated(draws[, c("iter", "year")]) ||
        !setequal(unique(draws$year), years) ||
        any(table(draws$iter) != length(years))) return(0L)
    as.integer(length(unique(draws$iter)))
  }, integer(1))
  same_iterations <- length(draw_data$mvln) == 8L &&
    all(vapply(draw_data$mvln, function(scenario) {
      a <- scenario$kb
      b <- draw_data$mvln[[1L]]$kb
      setequal(a$iter[a$year %in% years], b$iter[b$year %in% years])
    }, logical(1)))
  draws_valid <- same_iterations && setequal(names(draw_data$mvln), as.character(runs$scenario_label)) &&
    all(draw_paths == 1000L)
  report <- data.frame(
    component = c("Retrospective peels", "Scenario grid", "Stochastic draws per scenario",
      "Saved paired forecast draws", "Forecast horizon and F-controlled years", "Intermediate catch",
      "MSY references", "Nominal zero apical F", "Diagnostics, reference points and fishing impact"),
    observed = c(length(peels), paste(sort(runs$multiplier), collapse = ", "),
      paste(sort(unique(runs$simulation_count)), collapse = ", "),
      paste(sum(draw_paths), "complete paths over", length(years), "years"),
      paste(cfg$forecast_horizon, "years. F-controlled:", paste(actual_years, collapse = ", ")),
      paste(sum(bridge$Obs), "t staged.", sum(terminal$Obs), "t from terminal records"),
      paste(cfg$reference_point_basis, cfg$ssb_reference_point_basis, sep = " / "),
      paste(epsilon_by_year, collapse = ", "), if (has_science) "available" else "incomplete"),
    passed = c(identical(peels, sort(paste0("retro-", 1:5))),
      nrow(runs) == 8L && isTRUE(all.equal(sort(runs$multiplier), target_grid)),
      isTRUE(cfg$stochastic_simulations == 1000L) && all(runs$simulation_count == 1000L),
      draws_valid, isTRUE(cfg$forecast_horizon == 3L) &&
        identical(as.integer(actual_years), as.integer(parsed$endyr) + 2:3),
      is.null(cfg$intermediate_catch_tonnes) && all(bridge$year == parsed$endyr + 1L) && bridge_matches,
      identical(cfg$reference_point_basis, "MSY") && identical(cfg$ssb_reference_point_basis, "MSY"),
      isTRUE(cfg$zero_F_epsilon == 0.001) && length(epsilon_by_year) == 2L &&
        all(abs(epsilon_by_year - 0.001) < 1e-8), has_science))
  if (!is.null(output)) write.csv(report, output, row.names = FALSE)
  report
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  example <- if (length(args) >= 1L) args[[1L]] else "examples/validated-results/portable/CBH"
  report <- ss3_check_cbh_production_example(example, output = if (length(args) >= 2L) args[[2L]] else NULL)
  print(report, row.names = FALSE)
  if (!all(report$passed %in% TRUE)) stop("CBH bundle fails the production release gate.")
}

