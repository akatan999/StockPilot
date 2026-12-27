# Synthetic checks for saved-retrospective validation and diagnostic status handling.
source(file.path("ss3-wise", "workflows", "R", "diagnostics.R"))

years <- 1903:2025
make_report <- function(retro_year) {
  list(
    SS_version = "3.30.24.00;_safe",
    Retro_year = retro_year,
    startyr = 1903L,
    endyr = 2025L,
    timeseries = data.frame(Yr = years, Era = "TIME"),
    annual_time_series = data.frame(year = years, Era = "TIME", SSB = 1,
                                    recruits = 1, `F=Z-M` = 0.1, check.names = FALSE),
    parameters = data.frame(Label = "p", Value = 1),
    derived_quants = data.frame(Label = "q", Value = 1)
  )
}

expected <- c(retro0 = 2025L, `retro-1` = 2024L)
complete <- list(retro0 = make_report(2025L), `retro-1` = make_report(2024L))
checked <- ss3_validate_retrospective_set(complete, expected, 1903L, 2025L, "3.30.24.00")
stopifnot(all(checked$status == "available"))

# Native r4ss reports may expose the year series only in `timeseries`; the
# optional StockPilot `annual_time_series` extension must not be required.
native_only <- list(retro0 = make_report(2025L), `retro-1` = make_report(2024L))
native_only$retro0$annual_time_series <- TRUE
native_only$`retro-1`$annual_time_series <- TRUE
checked_native <- ss3_validate_retrospective_set(native_only, expected, 1903L, 2025L,
                                                 "3.30.24.00")
stopifnot(all(checked_native$status == "available"))

incomplete <- list(retro0 = make_report(2025L))
checked_missing <- ss3_validate_retrospective_set(incomplete, expected, 1903L, 2025L,
                                                 "3.30.24.00")
stopifnot(checked_missing$status[checked_missing$peel == "retro-1"] == "missing_report")

wrong_year <- list(retro0 = make_report(2024L), `retro-1` = make_report(2024L))
checked_year <- ss3_validate_retrospective_set(wrong_year, expected, 1903L, 2025L,
                                               "3.30.24.00")
stopifnot(checked_year$status[checked_year$peel == "retro0"] == "peel_year_mismatch")

short_report <- make_report(2024L)
short_report$annual_time_series <- short_report$annual_time_series[
  seq_len(nrow(short_report$annual_time_series) - 2L), ]
checked_short <- ss3_validate_retrospective_set(
  list(retro0 = make_report(2025L), `retro-1` = short_report), expected, 1903L, 2025L,
  "3.30.24.00")
stopifnot(checked_short$status[checked_short$peel == "retro-1"] == "incomplete_time_series")

version_mismatch <- list(retro0 = make_report(2025L), `retro-1` = make_report(2024L))
version_mismatch$`retro-1`$SS_version <- "3.30.22.00;_safe"
checked_version <- ss3_validate_retrospective_set(
  version_mismatch, expected, 1903L, 2025L, "3.30.24.00")
stopifnot(checked_version$status[checked_version$peel == "retro-1"] == "version_mismatch")

ok <- ss3_capture_diagnostic(1 + 1)
unavailable <- ss3_capture_diagnostic(stop("must not run"), supported = FALSE,
                                      unavailable_reason = "no required data")
failed <- ss3_capture_diagnostic(stop("synthetic calculation failure"))
stopifnot(ok$status == "available", ok$value == 2,
          unavailable$status == "unavailable", unavailable$reason == "no required data",
          failed$status == "calculation_error",
          grepl("synthetic calculation failure", failed$reason, fixed = TRUE))

cat("Synthetic advanced-diagnostics status checks passed.\n")
