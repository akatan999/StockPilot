# Regulated Dynamic B0/F30 using saved SS3 outputs only. This is the Phase 9F/10B
# matched historical counterfactual, parameterized from the selected assessment.
ss3_regulated_reference_provenance <- function(parsed, assessment_dir) {
  core <- list.files(assessment_dir, full.names = TRUE, recursive = FALSE)
  core <- core[!dir.exists(core) & grepl(
    "^(starter\\.ss|.*\\.(dat|ctl)|wtatage\\.ss|forecast\\.ss|ss3\\.(par|std)|Report\\.sso|covar\\.sso)$",
    basename(core), ignore.case = TRUE)]
  core <- sort(core)
  hashes <- if (length(core)) unname(tools::md5sum(core)) else character()
  names(hashes) <- basename(core)
  list(schema = "stockpilot-regulated-reference-v1",
    assessment_id = if (is.null(parsed$Data_File)) "unknown" else as.character(parsed$Data_File),
    model_structure = list(start_year = as.integer(parsed$startyr), end_year = as.integer(parsed$endyr),
      areas = as.integer(parsed$nareas), seasons = as.integer(parsed$nseasons),
      sexes = as.integer(parsed$nsexes), growth_patterns = as.integer(parsed$ngpatterns)),
    input_output_md5 = hashes,
    fitted_series_md5 = ss3_reference_fitted_series_digest(parsed))
}

ss3_calculate_regulated_dynamic_reference <- function(parsed, assessment_dir,
    options = list(), output_file = NULL, cache_dir = NULL, force = FALSE) {
  defaults <- list(biology_window_years = 5L, recruitment_window_years = 15L,
    estimator = "Lognormal bias-corrected mean", dynamic_B0_years = 3L,
    target_fraction = 0.30, f0_tolerance_percent = 0.02)
  cfg <- utils::modifyList(defaults, options)
  cfg$biology_window_years <- as.integer(cfg$biology_window_years)
  cfg$recruitment_window_years <- as.integer(cfg$recruitment_window_years)
  cfg$dynamic_B0_years <- as.integer(cfg$dynamic_B0_years)
  cfg$target_fraction <- as.numeric(cfg$target_fraction)
  if (any(c(cfg$biology_window_years, cfg$recruitment_window_years,
            cfg$dynamic_B0_years) < 1L) || !is.finite(cfg$target_fraction) ||
      cfg$target_fraction <= 0 || cfg$target_fraction >= 1)
    stop("Invalid regulated reference-point configuration.")
  if (!identical(cfg$estimator, "Lognormal bias-corrected mean"))
    stop("Only the Phase 9F/10B validated lognormal bias-corrected estimator is operational.")
  if (!requireNamespace("r4ss", quietly = TRUE)) stop("Package r4ss is required.")

  # Cache identity includes saved assessment files, implementation and all settings.
  if (!is.null(cache_dir)) {
    fp <- ss3_cache_fingerprint(assessment_dir, configuration = cfg,
      code_files = c("ss3-wise/workflows/R/regulated_reference.R",
        "ss3-wise/workflows/R/regulated_reference_seasonal.R",
        "ss3-wise/forecast/R/forecast_scenarios.R"))
    cached <- ss3_cache_get_or_compute(cache_dir, "regulated-reference", fp,
      function() ss3_calculate_regulated_dynamic_reference(parsed, assessment_dir,
        cfg, output_file = NULL, cache_dir = NULL, force = TRUE), force = force)
    ans <- cached$value
    ans$cache_status <- cached$status
    if (!is.null(output_file)) {
      dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
      saveRDS(ans, output_file, version = 3L)
    }
    return(ans)
  }

  native_b0 <- ss3_native_dynamic_b0(parsed, assessment_dir)
  parsed$Dynamic_Bzero <- native_b0$data
  parsed$native_b0_dimensions <- native_b0
  ages <- grep("^\\d+$", names(parsed$natage_annual_1_no_fishery), value = TRUE)
  ages <- ages[order(as.integer(ages))]
  years <- sort(unique(as.integer(parsed$annual_time_series$year[
    parsed$annual_time_series$Era == "TIME"])))
  sexes <- sort(unique(as.character(parsed$natage_annual_1_no_fishery$Sex)))
  seasons <- sort(unique(as.integer(parsed$ageselex$Seas[parsed$ageselex$Factor == "Asel2"])))
  if (!length(seasons)) seasons <- sort(unique(as.integer(parsed$ageselex$Seas[parsed$ageselex$Factor == "Asel"])))
  if (!length(ages) || !length(years) || !length(sexes) || !length(seasons) ||
      any(diff(as.integer(ages)) != 1L)) stop("Saved output lacks contiguous ages, years, sexes, seasons or selectivity schedules.")
  if (length(seasons) > 1L)
    return(ss3_regulated_reference_seasonal(parsed, assessment_dir, cfg, output_file))
  start_year <- min(years); end_year <- max(years)
  Ntab <- parsed$natage_annual_1_no_fishery
  Mtab <- parsed$M_at_age
  Ftab <- parsed$ageselex[parsed$ageselex$Factor == "Fecund", , drop = FALSE]
  dyn <- parsed$Dynamic_Bzero
  if (!nrow(Ftab) || !all(c("Yr", "SSB_nofishing") %in% names(dyn)))
    stop("Native no-fishing SSB or reproductive-output-at-age schedules are unavailable.")
  sex_ix <- seq_along(sexes); age_ix <- seq_along(ages); year_keys <- as.character(years)
  make_array <- function(fill = NA_real_) array(fill,
    dim = c(length(years), length(sexes), length(ages)),
    dimnames = list(year_keys, sexes, ages))
  native_N <- make_array()
  M <- make_array()
  fec <- make_array()
  take_row <- function(df, y, sx, age_cols = ages) {
    z <- df[df$Yr == y & as.character(df$Sex) == sx, , drop = FALSE]
    if (!nrow(z)) z <- df[as.character(df$Sex) == sx & df$Yr <= y, , drop = FALSE]
    if (!nrow(z)) return(rep(NA_real_, length(age_cols)))
    z <- z[which.max(z$Yr), , drop = FALSE]
    as.numeric(z[1L, age_cols, drop = TRUE])
  }
  for (y in years) for (sx in sexes) {
    nr <- Ntab[Ntab$Yr == y & as.character(Ntab$Sex) == sx, ages, drop = FALSE]
    if (nrow(nr) != 1L) stop("Native no-fishing numbers-at-age are missing or duplicated for year ", y, ", sex ", sx, ".")
    native_N[as.character(y), sx, ] <- as.numeric(nr[1L, ])
    M[as.character(y), sx, ] <- take_row(Mtab, y, sx)
    fec_row <- take_row(Ftab, y, sx)
    # SS3 can emit reproductive output only for spawning sex(es); absent
    # sex-specific rows represent zero reproductive contribution.
    if (all(!is.finite(fec_row)) && !any(as.character(Ftab$Sex) == sx)) fec_row[] <- 0
    fec[as.character(y), sx, ] <- fec_row
  }
  # SS3 does not always print a separate mortality value for the terminal
  # plus group; its grouped terminal age uses the preceding age schedule.
  for (y in years) for (sx in sexes) {
    ky <- as.character(y)
    if (!is.finite(M[ky, sx, ages[length(ages)]]) &&
        is.finite(M[ky, sx, ages[length(ages) - 1L]]))
      M[ky, sx, ages[length(ages)]] <- M[ky, sx, ages[length(ages) - 1L]]
  }
  if (any(!is.finite(native_N)) || any(!is.finite(M)) || any(!is.finite(fec))) {
    miss <- function(x) {
      ix <- which(!is.finite(x), arr.ind = TRUE)
      if (!nrow(ix)) return("none")
      paste(apply(head(ix, 4L), 1L, function(i) paste(dimnames(x)[[1L]][i[1L]],
        dimnames(x)[[2L]][i[2L]], dimnames(x)[[3L]][i[3L]], sep = "/")), collapse = ",")
    }
    stop("Saved no-fishing numbers, M-at-age or reproductive output contain missing values. N: ",
      miss(native_N), "; M: ", miss(M), "; reproductive: ", miss(fec))
  }
  native_ssb <- stats::setNames(as.numeric(dyn$SSB_nofishing[match(years, dyn$Yr)]), year_keys)
  native_ssb_calc <- vapply(years, function(y) sum(native_N[as.character(y), , ] *
    fec[as.character(y), , ]), numeric(1))
  names(native_ssb_calc) <- year_keys
  ssb_direct_error <- max(abs(native_ssb_calc - native_ssb) / pmax(abs(native_ssb), 1), na.rm = TRUE) * 100

  pars <- parsed$parameters
  par_value <- function(pattern) {
    i <- grep(pattern, as.character(pars$Label), perl = TRUE)
    if (length(i) != 1L) stop("Expected exactly one fitted stock-recruit parameter matching ", pattern, ".")
    as.numeric(pars$Value[i])
  }
  R0 <- exp(par_value("^SR_LN\\(R0\\)$"))
  SSB0 <- as.numeric(parsed$derived_quants$Value[match("SSB_Virgin", parsed$derived_quants$Label)])
  if (!is.finite(R0) || !is.finite(SSB0) || SSB0 <= 0)
    stop("Fitted unfished recruitment or virgin spawning biomass is unavailable.")
  if (any(grepl("^SR_BH_steep", pars$Label))) {
    steep <- par_value("^SR_BH_steep")
    if (!is.finite(steep) || steep <= 0 || steep >= 1)
      stop("The fitted Beverton-Holt steepness is outside its supported domain.")
    sr_type <- "Beverton-Holt"
    SR <- function(B) R0 * (4 * steep * B) / (SSB0 * (1 - steep) + (5 * steep - 1) * B)
  } else if (any(grepl("^SR_Ricker_beta", pars$Label))) {
    beta <- par_value("^SR_Ricker_beta")
    if (!is.finite(beta) || beta <= 0) stop("The fitted Ricker beta is outside its supported domain.")
    sr_type <- "Ricker"
    SR <- function(B) R0 * (B / SSB0) * exp(beta * (1 - B / SSB0))
  } else stop("Unsupported SS3 stock-recruit parameterization; no reference point was calculated.")
  # Verify the selected equation against SS3's saved expected recruitment
  # before using it counterfactually. This also guards against unit/label errors.
  rec_fit <- parsed$recruit
  sr_check <- rec_fit[is.finite(rec_fit$SpawnBio) & is.finite(rec_fit$exp_recr) & rec_fit$exp_recr > 0, , drop = FALSE]
  sr_relerr <- abs(SR(sr_check$SpawnBio) / sr_check$exp_recr - 1)
  if (!length(sr_relerr) || max(sr_relerr, na.rm = TRUE) > 0.001)
    stop("The reconstructed ", sr_type, " stock-recruit equation does not match saved SS3 expected recruitment within 0.1%.")
  native_rec <- vapply(years, function(y) sum(native_N[as.character(y), , ages[1L]]), numeric(1))
  qraw <- stats::setNames(native_rec / SR(native_ssb), year_keys)
  if (any(!is.finite(qraw)) || any(qraw <= 0)) stop("Native effective recruitment-productivity series could not be reconstructed.")
  q_native <- qraw
  estimate_q <- function(x) {
    z <- log(x[is.finite(x) & x > 0])
    if (!length(z)) return(1)
    exp(mean(z) + if (length(z) > 1L) stats::var(z) / 2 else 0)
  }
  q_reg <- stats::setNames(vapply(years, function(y) {
    ix <- years >= max(start_year, y - cfg$recruitment_window_years + 1L) & years <= y
    estimate_q(q_native[as.character(years[ix])])
  }, numeric(1)), year_keys)
  average_schedule <- function(x, y) {
    ix <- years >= max(start_year, y - cfg$biology_window_years + 1L) & years <= y
    apply(x[as.character(years[ix]), , , drop = FALSE], c(2L, 3L), mean)
  }
  M_reg <- fec_reg <- make_array()
  for (y in years) {
    M_reg[as.character(y), , ] <- average_schedule(M, y)
    fec_reg[as.character(y), , ] <- average_schedule(fec, y)
  }
  sex_share <- matrix(0, length(years), length(sexes), dimnames = list(year_keys, sexes))
  for (y in years) {
    rr <- native_N[as.character(y), , ages[1L]]
    sex_share[as.character(y), ] <- rr / sum(rr)
  }
  simulate <- function(mort, repro, q, apical_F = 0, selectivity = NULL,
                       return_numbers = FALSE) {
    N <- matrix(native_N[year_keys[1L], , ], nrow = length(sexes), ncol = length(ages),
      dimnames = list(sexes, ages))
    ssb <- stats::setNames(numeric(length(years)), year_keys)
    N_path <- array(NA_real_, dim = dim(native_N), dimnames = dimnames(native_N))
    N_path[year_keys[1L], , ] <- N
    for (i in seq_along(years)) {
      y <- years[i]; ky <- as.character(y)
      sel <- if (is.null(selectivity) || apical_F == 0) matrix(0, length(sexes), length(ages)) else selectivity[[ky]]
      if (apical_F > 0) sel <- sel * apical_F
      ssb[ky] <- sum(N * repro[ky, , ])
      if (i == length(years)) next
      surv <- N * exp(-(mort[ky, , ] + sel))
      nxt <- matrix(0, length(sexes), length(ages), dimnames = list(sexes, ages))
      nxt[, 2:length(ages)] <- surv[, 1:(length(ages) - 1L), drop = FALSE]
      nxt[, length(ages)] <- nxt[, length(ages)] + surv[, length(ages)]
      yn <- years[i + 1L]; kyn <- as.character(yn)
      recruits <- SR(sum(nxt * repro[kyn, , ])) * q[kyn]
      nxt[, 1L] <- recruits * sex_share[kyn, ]
      N <- nxt
      N_path[kyn, , ] <- N
    }
    if (return_numbers) return(list(ssb = ssb, numbers = N_path))
    ssb
  }
  # F=0 gate: use raw SS3 schedules and the effective native recruitment
  # multipliers. This must reproduce native dynamic B0 before regulation.
  gate <- simulate(M, fec, q_native, return_numbers = TRUE)
  gate_ssb <- gate$ssb
  gate_error <- max(abs(gate_ssb - native_ssb) / pmax(abs(native_ssb), 1), na.rm = TRUE) * 100
  gate_N_error <- max(abs(gate$numbers - native_N) / pmax(abs(native_N), 1), na.rm = TRUE) * 100
  if (!is.finite(gate_error) || !is.finite(gate_N_error) ||
      gate_error > cfg$f0_tolerance_percent || gate_N_error > cfg$f0_tolerance_percent)
    stop("Native F=0 reconstruction failed: maximum relative SSB error ", signif(gate_error, 5),
      "%, numbers-at-age error ", signif(gate_N_error, 5), "% (limit ",
      cfg$f0_tolerance_percent, "%). No regulated reference point was saved.")

  source("ss3-wise/forecast/R/forecast_scenarios.R", local = TRUE)
  report_ages <- forecast_extract_reported_F_ages(file.path(assessment_dir, "starter.ss"))
  allocation <- forecast_terminal_fleet_allocation(parsed, end_year, report_ages)
  fish <- as.character(names(allocation$fleet_apical))
  sel_factor <- if (any(parsed$ageselex$Factor == "Asel2")) "Asel2" else "Asel"
  sel_rows <- parsed$ageselex[parsed$ageselex$Factor == sel_factor &
    parsed$ageselex$Fleet %in% as.integer(fish), , drop = FALSE]
  if (!nrow(sel_rows)) stop("Saved fishing selectivity for the forecast allocation is unavailable.")
  fshare <- allocation$fleet_apical / sum(allocation$fleet_apical)
  durations <- parsed$seasdurations
  if (is.null(durations) || any(!is.finite(durations))) durations <- rep(1 / length(seasons), length(seasons))
  selectivity <- stats::setNames(vector("list", length(years)), year_keys)
  for (y in years) {
    pat <- matrix(0, length(sexes), length(ages), dimnames = list(sexes, ages))
    for (fleet in fish) for (sx in sexes) {
      z <- sel_rows[sel_rows$Fleet == as.integer(fleet) & as.character(sel_rows$Sex) == sx & sel_rows$Yr <= y, , drop = FALSE]
      if (!nrow(z)) next
      z <- z[which.max(z$Yr), , drop = FALSE]
      pat[sx, ] <- pat[sx, ] + fshare[[fleet]] * as.numeric(z[1L, ages, drop = TRUE])
    }
    peak <- max(pat, na.rm = TRUE)
    if (!is.finite(peak) || peak <= 0) stop("Could not construct a positive fleet-weighted apical-F pattern for year ", y, ".")
    selectivity[[as.character(y)]] <- pat / peak
  }
  terminal_ratio <- allocation$apical_per_reported_F
  if (!is.finite(terminal_ratio) || terminal_ratio <= 0) stop("Could not derive the saved SS3 reported/apical F conversion.")
  terminal_years <- tail(years, cfg$dynamic_B0_years)
  if (length(terminal_years) < cfg$dynamic_B0_years) stop("Too few fitted years for configured dynamic B0 averaging.")
  reg_unfished <- simulate(M_reg, fec_reg, q_reg)
  B0 <- mean(reg_unfished[as.character(terminal_years)])
  Btarget <- B0 * cfg$target_fraction
  objective <- function(f) mean(simulate(M_reg, fec_reg, q_reg, f, selectivity)[as.character(terminal_years)]) / B0 - cfg$target_fraction
  grid <- seq(0, 8, by = 0.1); val <- vapply(grid, objective, numeric(1))
  bracket <- which(val[-length(val)] * val[-1L] <= 0)
  if (!length(bracket)) stop("The matched historical constant-F target was not bracketed between apical F=0 and 8.")
  apical_F30 <- stats::uniroot(objective, c(grid[bracket[1L]], grid[bracket[1L] + 1L]), tol = 1e-8)$root
  trajectory <- data.frame(year = years,
    observed_SSB = as.numeric(parsed$annual_time_series$SSB[match(years, parsed$annual_time_series$year)]),
    observed_reported_F_option5 = as.numeric(parsed$annual_time_series$F_std[match(years, parsed$annual_time_series$year)]),
    native_dynamic_B0 = as.numeric(native_ssb), regulated_dynamic_B0 = as.numeric(reg_unfished),
    stringsAsFactors = FALSE)
  artifact <- list(
    summary = list(B0_value = B0, B30_value = Btarget, apical_F30 = apical_F30,
      reported_F30 = apical_F30 / terminal_ratio,
      biomass_units = "assessment biomass units"),
    configuration = c(cfg, list(terminal_years = paste(range(terminal_years), collapse = "-"),
      fleet_allocation = paste(names(fshare), signif(fshare, 6), collapse = ";"),
      reported_F_ages = paste(range(report_ages), collapse = "-"))),
    trajectory = trajectory,
    validation = list(F0_tolerance_percent = cfg$f0_tolerance_percent,
      max_abs_F0_SSB_difference_percent = gate_error,
      max_abs_F0_numbers_at_age_difference_percent = gate_N_error,
      max_direct_native_SSB_difference_percent = ssb_direct_error,
      stock_recruit_equation = sr_type,
      max_relative_stock_recruit_fit_difference = max(sr_relerr, na.rm = TRUE),
      reported_F_formula = paste0("SS3 option 5; saved reporting ages ", paste(range(report_ages), collapse = "-"),
        "; conversion from saved terminal fleet apical allocation and F_std."),
      source = "saved SS3 native no-fishing numbers, M-at-age, Fecund output, fitted stock-recruit parameters, and saved terminal fleet allocation"),
    provenance = ss3_regulated_reference_provenance(parsed, assessment_dir)
  )
  class(artifact) <- c("ss3_regulated_reference", "list")
  if (!is.null(output_file)) {
    dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(artifact, output_file, version = 3L)
  }
  artifact
}
