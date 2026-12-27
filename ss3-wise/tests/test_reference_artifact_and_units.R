source("ss3-wise/workflows/R/rendering_helpers.R")
source("ss3-wise/workflows/R/units.R")

parsed <- list(annual_time_series = data.frame(
  year = 2020:2022, Era = "TIME", SSB = c(100, 110, 120),
  F_std = c(0.2, 0.21, 0.22), stringsAsFactors = FALSE))
artifact <- list(summary = list(B0_value = 200, B30_value = 60,
  apical_F30 = 0.3, reported_F30 = 0.21),
  configuration = list(biology_window_years = 5L),
  trajectory = data.frame(year = 2020:2022,
    observed_SSB = c(100, 110, 120),
    observed_reported_F_option5 = c(0.2, 0.21, 0.22)))
stopifnot(isTRUE(ss3_validate_regulated_reference_assessment(artifact, parsed)$compatible))
wrong <- artifact
wrong$trajectory$observed_SSB <- wrong$trajectory$observed_SSB / 100
stopifnot(inherits(try(ss3_validate_regulated_reference_assessment(wrong, parsed),
  silent = TRUE), "try-error"))

ref <- data.frame(Label = c("Recr_unfished", "SSB_unfished"),
  Value = c(29171400, 300000), StdDev = c(1994810, 1000),
  stringsAsFactors = FALSE)
units <- list(recruitment = "thousands of individuals",
  display_factors = c(recruitment = 0.001, spawning_output = 1,
    biomass_reference_points = 1))
out <- ss3_reference_point_table(list(derived_quants = ref), units)
stopifnot(isTRUE(all.equal(out$`Saved value`[[1L]], 29171.4)))
stopifnot(isTRUE(all.equal(out$`Saved SD`[[1L]], 1994.81)))
stopifnot(identical(out$Units[[1L]], "thousands of individuals"))
cat("Reference artifact compatibility and unit conversion checks passed.\n")
