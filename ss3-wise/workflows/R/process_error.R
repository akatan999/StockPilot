# Saved-output Phase 11 screen. Uses native ss3diags2 methods and the Phase 11 gate.
source("ss3-wise/presentation/image_validation.R", local = TRUE)

ss3_process_deviation_png <- function(process_deviations, parsed, width = 1800L,
                                      height = 1050L, res = 170L) {
  if (!is.data.frame(process_deviations) ||
      !all(c("year", "B", "SP", "d") %in% names(process_deviations)))
    stop("Saved SS3 process-deviation rows are incomplete.")
  render <- function(plot) {
    path <- tempfile("ss3-process-", fileext = ".png")
    on.exit(unlink(path), add = TRUE)
    grDevices::png(path, width = width, height = height, res = res, bg = "white")
    tryCatch(print(plot), finally = grDevices::dev.off())
    check <- ss3_validate_image_file(path)
    if (!isTRUE(check$valid)) stop(check$reason)
    readBin(path, "raw", n = file.info(path)$size)
  }
  # Prefer the native ss3diags2 visualization when it renders correctly in the
  # installed ggplot stack. Some supported package combinations error while
  # validating the native S7 theme; in that case render the same saved native
  # ss3procdev rows with a small compatibility plot.
  native <- tryCatch(ss3diags2::ss3plot_procdev(process_deviations, parsed),
    error = function(e) NULL)
  if (!is.null(native)) {
    value <- tryCatch(render(native), error = function(e) NULL)
    if (is.raw(value) && length(value)) return(value)
  }
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("ggplot2 is required for the native process-deviation compatibility plot.")
  process <- as.data.frame(process_deviations)
  p2 <- ggplot2::ggplot(process, ggplot2::aes(x = year, y = d)) +
    ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "grey50") +
    ggplot2::geom_line(linewidth = 0.65, colour = "#0072B2", na.rm = TRUE) +
    ggplot2::geom_point(size = 1.4, colour = "#0072B2", na.rm = TRUE) +
    ggplot2::labs(x = "Year", y = "Process deviation d(t) (dimensionless)",
      subtitle = "Surplus-production anomaly") +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  render(p2)
}

ss3_reference_recruitment_timing <- function(parsed) {
  unknown <- list(lag_years = NA_integer_, status = "unresolved",
    detail = "Saved recruitment timing or age-zero reproductive output is incomplete; no cohort-to-biomass year offset is inferred.")
  if (is.null(parsed)) return(unknown)
  settlement <- parsed$recruitment_dist$recruit_dist
  if (!is.data.frame(settlement) || !all(c("Age", "Seas", "Time_w/in_seas") %in% names(settlement)))
    return(unknown)
  recruitment_ages <- unique(suppressWarnings(as.numeric(settlement$Age)))
  fecund <- parsed$ageselex
  if (!is.data.frame(fecund) || !"Factor" %in% names(fecund)) return(unknown)
  fecund <- fecund[fecund$Factor == "Fecund", , drop = FALSE]
  if (!nrow(fecund) || !"0" %in% names(fecund)) return(unknown)
  age_zero_output <- suppressWarnings(as.numeric(fecund[["0"]]))
  if (!length(recruitment_ages) || any(!is.finite(recruitment_ages)) ||
      any(recruitment_ages != 0) || !length(age_zero_output) ||
      any(!is.finite(age_zero_output)) || any(age_zero_output != 0))
    return(unknown)
  spawn_season <- suppressWarnings(as.integer(parsed$Spawn_seas %||% parsed$spawnseas))
  spawn_time <- suppressWarnings(as.numeric(parsed$Spawn_timing_in_season))
  rec_seasons <- sort(unique(suppressWarnings(as.integer(settlement$Seas))))
  rec_times <- sort(unique(suppressWarnings(as.numeric(settlement[["Time_w/in_seas"]]))))
  rec_detail <- paste0("Recruitment is assigned to age zero in the cohort year, after that year's spawning calculation; age-zero reproductive output is zero.")
  timing_detail <- paste0(" Saved SS3 timing: spawning season ",
    if (length(spawn_season) == 1L && is.finite(spawn_season)) spawn_season else "not recorded",
    " at within-season time ",
    if (length(spawn_time) == 1L && is.finite(spawn_time)) format(spawn_time, trim = TRUE) else "not recorded",
    "; recruitment settlement season(s) ", paste(rec_seasons, collapse = ", "),
    " at within-season time(s) ", paste(format(rec_times, trim = TRUE), collapse = ", "), ".")
  list(lag_years = 1L, status = "verified", detail = paste0(rec_detail, timing_detail))
}

ss3_saved_time_years <- function(parsed) {
  empty <- data.frame(year = integer(), stringsAsFactors = FALSE)
  if (is.null(parsed) || !is.list(parsed)) return(empty)
  annual <- parsed$annual_time_series
  if (is.data.frame(annual) && "year" %in% names(annual)) {
    year <- suppressWarnings(as.integer(annual$year))
    if ("Era" %in% names(annual)) year <- year[as.character(annual$Era) == "TIME"]
    return(data.frame(year = sort(unique(year[is.finite(year)]))))
  }
  # r4ss names the saved annual table `timeseries` and its year field `Yr`.
  # Accept that native structure when an annual_time_series extension is absent.
  ts <- parsed$timeseries
  year_col <- intersect(c("year", "Yr"), names(ts))
  if (is.data.frame(ts) && length(year_col)) {
    keep <- if ("Era" %in% names(ts)) as.character(ts$Era) == "TIME" else rep(TRUE, nrow(ts))
    year <- suppressWarnings(as.integer(ts[[year_col[[1L]]]][keep]))
    return(data.frame(year = sort(unique(year[is.finite(year)]))))
  }
  empty
}

ss3_reference_calendar <- function(artifact, fixed_biology = FALSE, parsed = NULL) {
  cfg <- artifact$configuration
  years <- sort(unique(as.integer(artifact$trajectory$year)))
  n <- cfg$dynamic_B0_years
  if (!length(years) || length(n) != 1L || !is.finite(n) || n < 1L) return(NULL)
  terminal <- tail(years, n)
  window <- function(y, width, end_year = y) {
    selected <- years[years >= max(min(years), end_year - width + 1L) & years <= end_year]
    if (!length(selected)) return("No fitted years")
    groups <- split(selected, cumsum(c(TRUE, diff(selected) != 1L)))
    paste(vapply(groups, function(z) paste(range(z), collapse = "-"), character(1)), collapse = ", ")
  }
  timing <- ss3_reference_recruitment_timing(parsed)
  recruitment_periods <- if (identical(timing$status, "verified"))
    paste(vapply(terminal, function(y) paste0(y, ": ", window(y,
      cfg$recruitment_window_years, y - timing$lag_years)), character(1)), collapse = "; ") else
        "Not resolved from saved recruitment timing"
  result <- data.frame(actual_years_used = c(if (isTRUE(fixed_biology)) "Not applicable: fixed biology" else
    paste(vapply(terminal, function(y) paste0(y, ": ", window(y, cfg$biology_window_years)), character(1)), collapse = "; "),
    recruitment_periods, paste(terminal, collapse = ", ")), stringsAsFactors = FALSE)
  attr(result, "recruitment_timing") <- timing
  result
}

ss3_process_error <- function(parsed, assessment_dir, output_dir, settings = list(),
                              reference_options = NULL, force = FALSE) {
  if (!requireNamespace("ss3diags2", quietly = TRUE)) stop("ss3diags2 is required.")
  fixed <- settings$fixed_biology
  if (is.null(fixed)) {
    # Derived weight-at-age output alone is not evidence of varying biology.
    # Require explicit fixed input flags and no native biological deviations.
    tv_check <- tryCatch(ss3diags2::ss3_tvdevs(parsed), error = function(e) NULL)
    known_flags <- length(parsed$Empirical_wt_at_age) == 1L &&
      length(parsed$NatMort_option) == 1L && length(parsed$GrowthModel_option) == 1L &&
      length(parsed$Maturity_option) == 1L && length(parsed$Fecundity_option) == 1L &&
      length(parsed$wtatage_switch) == 1L && length(parsed$growthvaries) == 1L
    fixed <- known_flags && identical(as.numeric(parsed$Empirical_wt_at_age), 0) &&
      parsed$NatMort_option %in% 1:3 && !isTRUE(parsed$wtatage_switch) &&
      !isTRUE(parsed$growthvaries) && is.data.frame(tv_check) &&
      "component" %in% names(tv_check) &&
      all(as.character(tv_check$component) %in% c("Recruitment deviation", "Weight-at-age (year effect)"))
  }
  overrides <- settings$overrides
  mapping <- c(biology_window_years = "biology_window_years", recruitment_window_years = "recruitment_window_years",
    dynamic_B0_years = "terminal_dynamic_B0_years", estimator = "recruitment_estimator")
  for (key in intersect(names(reference_options), names(mapping))) {
    if (is.null(overrides$reference_points[[mapping[[key]]]]))
      overrides$reference_points[[mapping[[key]]]] <- reference_options[[key]]
  }
  cfg <- phase11b_resolve_config(request = settings$request, overrides = overrides, fixed_biology = fixed)
  fingerprint <- ss3_cache_fingerprint(assessment_dir,
    configuration = list(screen = cfg, biological_relevance = settings$biological_relevance),
    code_files = c("ss3-wise/workflows/R/process_error.R", "ss3-wise/workflows/R/regime_screen.R"))
  cache <- ss3_cache_get_or_compute(file.path(output_dir, "cache"), "process-error", fingerprint, function() {
    tv <- ss3diags2::ss3_tvdevs(parsed)
    if (!is.data.frame(tv) || !all(c("component", "type", "year", "value") %in% names(tv)))
      stop("The native time-varying deviation table is unavailable or has an unsupported structure.")
    rec <- tv[tv$component == "Recruitment deviation" & tv$type == "Main", , drop = FALSE]
    rec <- rec[order(rec$year), , drop = FALSE]
    sc <- cfg$regime_switch$screening
    screens <- list(); errors <- character(); figures <- list()
    capture <- function(label, expr) tryCatch(expr, error = function(e) {
      errors <<- c(errors, paste(label, conditionMessage(e), sep = ": ")); NULL
    })
    png_bytes <- function(label, draw) capture(label, {
      path <- tempfile(fileext = ".png"); on.exit(unlink(path), add = TRUE)
      grDevices::png(path, width = 1800, height = 1050, res = 170)
      tryCatch(draw(), finally = grDevices::dev.off())
      readBin(path, "raw", n = file.info(path)$size)
    })
    if (nrow(rec) >= max(10L, sc$stars_L + 1L)) {
      screens$recruitment <- capture("recruitment regime", stars_eval(rec, cfg, run_loo = TRUE,
        domain = "recruitment", biological_relevance = isTRUE(settings$biological_relevance)))
      st <- attr(screens$recruitment, "native_stars")
      if (!is.null(st)) figures$recruitment <- png_bytes("recruitment plot", function()
        print(ss3diags2::ss3plot_stars(st, ylab = "Fitted recruitment deviation (log scale)")))
    } else errors <- c(errors, "Recruitment screen unavailable: insufficient fitted Main years.")
    pd_summary <- NULL
    if (!identical(parsed$SpawnOutputUnits, "numbers")) {
      pd <- capture("process deviations", ss3diags2::ss3_procdev(parsed))
      if (!is.null(pd) && length(intersect(rec$year, pd$year)) >= 9L) {
        pd_diag <- capture("process screen", ss3diags2::ss3_procdiag(pd,
          years = intersect(rec$year, pd$year), L = sc$stars_L, p = sc$stars_p,
          nsim = sc$null_simulations, seed = sc$seed))
        if (!is.null(pd_diag)) pd_summary <- as.data.frame(pd_diag$summary)
        figures$process <- capture("process plot", ss3_process_deviation_png(pd, parsed))
      }
    } else errors <- c(errors, "Process screen inapplicable: spawning output is in numbers.")
    varying <- settings$biology_time_varying %||% (length(parsed$NatMort_option) == 1L &&
      !isTRUE(fixed) && (isTRUE(parsed$growthvaries) || isTRUE(parsed$wtatage_switch) ||
        !identical(as.numeric(parsed$NatMort_option), 3)))
    if (!isTRUE(fixed) && isTRUE(varying)) {
      components <- "Natural mortality"
      if (isTRUE(parsed$wtatage_switch) || identical(as.numeric(parsed$Empirical_wt_at_age), 1))
        components <- c(components, "Weight-at-age (year effect)")
      for (component in components) {
        d <- tv[tv$component == component, , drop = FALSE]
        if (component == "Natural mortality") d <- d[d$type == "log(M/mean)", , drop = FALSE]
        if (component == "Weight-at-age (year effect)") d <- d[d$type == "fleet 0", , drop = FALSE]
        d <- d[order(d$year), , drop = FALSE]
        if (nrow(d) && length(unique(d$year)) == nrow(d)) {
          changed <- which(is.finite(d$value) & abs(d$value - d$value[1]) > sqrt(.Machine$double.eps) * max(1, abs(d$value[1])))
          if (length(changed)) d <- d[d$year >= d$year[min(changed)], , drop = FALSE] else d <- d[0, ]
          if (nrow(d) > sc$stars_L) screens[[component]] <- capture(component,
            stars_eval(d, cfg, run_loo = TRUE, domain = "biology",
              biological_relevance = isTRUE(settings$biological_relevance)))
        }
      }
    }
    if (isTRUE(fixed)) tv <- tv[tv$component == "Recruitment deviation", , drop = FALSE]
    list(config = cfg, screens = screens, process_summary = pd_summary, time_varying = tv,
      process_deviations = pd,
      figures = figures, errors = errors, fixed_biology = fixed)
  }, force = force)
  value <- cache$value
  for (name in names(value$screens)) {
    if (is.null(value$screens[[name]])) next
    domain <- value$screens[[name]]$domain[[1L]]
    key <- if (domain == "biology") "biology_window_years" else "recruitment_window_years"
    applied <- if (is.null(reference_options)) NA_integer_ else reference_options[[key]] %||% NA_integer_
    if (domain == "biology" && isTRUE(value$fixed_biology)) applied <- NA_integer_
    value$screens[[name]]$actually_applied_window_years <- as.integer(applied)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(value$process_summary) && nrow(value$process_summary))
    utils::write.csv(value$process_summary, file.path(output_dir, "process-deviation-screen.csv"), row.names = FALSE)
  if (nrow(value$time_varying)) utils::write.csv(value$time_varying,
    file.path(output_dir, "time-varying-deviations.csv"), row.names = FALSE)
  if (length(value$figures$process)) writeBin(value$figures$process, file.path(output_dir, "process-deviation-figure.png"))
  if (length(value$figures$recruitment)) writeBin(value$figures$recruitment, file.path(output_dir, "recruitment-regime-figure.png"))
  rows <- Filter(Negate(is.null), value$screens)
  if (length(rows)) utils::write.csv(do.call(rbind, lapply(rows, function(x) { attr(x, "native_stars") <- NULL; x })),
    file.path(output_dir, "regime-screen.csv"), row.names = FALSE)
  ledger <- phase11b_configuration_ledger(value$config)
  reference_map <- c(biology_window_years = "biology_window_years", recruitment_window_years = "recruitment_window_years",
    dynamic_B0_years = "terminal_dynamic_B0_years", estimator = "recruitment_estimator")
  for (key in names(reference_map)) {
    row <- ledger$setting == paste0("reference_points.", reference_map[[key]])
    if (!any(row)) next
    applied <- reference_options[[key]]
    ledger$actually_applied[row] <- if (is.null(applied)) "Not recorded" else as.character(applied)
    if (key == "biology_window_years" && isTRUE(value$fixed_biology) && !is.null(reference_options))
      ledger$actually_applied[row] <- "Not applicable: fixed biology"
  }
  utils::write.csv(ledger, file.path(output_dir, "regime-configuration.csv"), row.names = FALSE)
  utils::write.csv(data.frame(status = if (length(value$errors)) "partial" else "available",
    reason = paste(value$errors, collapse = "; ")), file.path(output_dir, "process-deviation-status.csv"), row.names = FALSE)
  list(value = value, status = cache$status, fingerprint = cache$fingerprint)
}
