# Seasonal extension of the Phase 10 matched historical counterfactual.
# Use SS3's native morph, settlement, seasonal mortality and fishing schedules.
# The same F=0 gate as the annual pathway is required before any result is saved.
ss3_regulated_reference_seasonal <- function(parsed, assessment_dir, cfg, output_file = NULL) {
  fail <- function(message) stop(message, call. = FALSE)
  multi <- parsed$nareas > 1L || parsed$N_bio_patterns > 1L
  if (multi) {
    ctl <- file.path(assessment_dir, "control.ss_new")
    if (!file.exists(ctl)) ctl <- file.path(assessment_dir, "control.ss")
    lines <- if (file.exists(ctl)) readLines(ctl, warn = FALSE) else character()
    movement <- grep("#_?N_movement_definitions", lines, value = TRUE)
    if (length(movement) != 1L || !grepl("^\\s*0\\s*#", movement))
      fail("Multi-area seasonal reconstruction requires verified absence of movement; movement schedules are not supported.")
  }
  if (length(parsed$spawnseas) != 1L || parsed$spawnseas != 1L ||
      !is.finite(parsed$Spawn_timing_in_season) || parsed$Spawn_timing_in_season != 0)
    fail("Seasonal counterfactual requires spawning at the beginning of season one.")
  durations <- as.numeric(parsed$seasdurations)
  ns <- length(durations)
  if (ns < 2L || any(!is.finite(durations)) || any(durations <= 0) ||
      abs(sum(durations) - 1) > 1e-8) fail("Invalid SS3 seasonal durations.")
  mi <- parsed$morph_indexing
  if (is.null(mi) || !all(c("Index", "GP", "Sex", "BirthSeas", "Platoon_Dist") %in% names(mi)))
    fail("Native SS3 morph indexing is unavailable.")
  mi <- mi[order(mi$Index), , drop = FALSE]
  morph <- as.integer(mi$Index); sex <- as.integer(mi$Sex); nm <- length(morph)
  if (any(mi$BirthSeas < 1L | mi$BirthSeas > ns))
    fail("Unsupported seasonal morph or settlement structure.")
  rd <- parsed$recruitment_dist$recruit_dist_timeseries
  rd_map <- parsed$recruitment_dist$recruit_dist
  if (is.null(rd) || nrow(rd) < 5L || is.null(rd_map))
    fail("Native recruitment distribution by settlement is unavailable.")
  area <- integer(nm)
  for (j in seq_len(nm)) {
    d <- rd_map[rd_map$G_pattern == mi$GP[j] & rd_map$Seas == mi$BirthSeas[j], , drop = FALSE]
    if (nrow(d) != 1L) fail("A morph must have one verified settlement area in the no-movement pathway.")
    area[j] <- as.integer(d$Area)
  }
  yrs <- sort(unique(as.integer(parsed$annual_time_series$year[parsed$annual_time_series$Era == "TIME"])))
  nat <- parsed$natage_annual_1_no_fishery
  ages <- grep("^[0-9]+$", names(nat), value = TRUE)
  ages <- ages[order(as.integer(ages))]; na <- length(ages)
  if (length(yrs) < cfg$dynamic_B0_years || na < 2L ||
      any(diff(yrs) != 1L) || any(diff(as.integer(ages)) != 1L))
    fail("Incomplete annual ages or years for seasonal counterfactual.")
  keys <- as.character(yrs); ny <- length(yrs)
  arr <- function() array(0, c(ny, nm, na), dimnames = list(keys, as.character(morph), ages))
  M <- fec <- native_by_morph <- arr()
  seasonal_M <- array(NA_real_, c(ny, nm, ns, na),
    dimnames = list(keys, as.character(morph), as.character(seq_len(ns)), ages))
  nmort <- parsed$Natural_Mortality
  fecund <- parsed$ageselex[parsed$ageselex$Factor == "Fecund", , drop = FALSE]
  for (i in seq_len(ny)) for (j in seq_len(nm)) {
    z <- nmort[nmort$Yr == yrs[i] & nmort$Morph == morph[j] & nmort$Area == area[j] & nmort[["Beg/Mid"]] == "B", , drop = FALSE]
    if (!nrow(z)) z <- nmort[nmort$Yr == yrs[i] & nmort$Morph == morph[j] & nmort$Area == area[j], , drop = FALSE]
    z <- z[order(z$Seas), , drop = FALSE]
    if (nrow(z) != ns || !identical(as.integer(z$Seas), seq_len(ns)))
      fail("Missing or duplicated seasonal natural mortality.")
    seasonal_M[i, j, , ] <- as.matrix(z[, ages, drop = FALSE])
    f <- fecund[fecund$Yr == yrs[i] & fecund$Morph == morph[j], , drop = FALSE]
    if (nrow(f)) fec[i, j, ] <- as.numeric(f[1L, ages, drop = TRUE])
  }
  if (any(!is.finite(seasonal_M)) || any(seasonal_M < 0) || any(!is.finite(fec)))
    fail("Seasonal mortality or reproductive output is incomplete.")
  # At age zero SS3 introduces recruits in their settlement season.
  # At the beginning-of-year spawning event, later settlers cannot contribute.
  if (any(fec[, , 1L] != 0))
    fail("Seasonal counterfactual requires zero age-zero spawning output at the opening spawning event.")
  for (i in seq_len(ny)) for (j in seq_len(nm)) for (a in seq_len(na)) {
    d <- durations
    if (a == 1L && mi$BirthSeas[j] > 1L) d[seq_len(mi$BirthSeas[j] - 1L)] <- 0
    M[i, j, a] <- sum(seasonal_M[i, j, , a] * d)
  }
  # Read the native time-varying recruitment distribution, retaining sex and settlement.
  rd <- parsed$recruitment_dist$recruit_dist_timeseries
  rd_map <- parsed$recruitment_dist$recruit_dist
  if (is.null(rd) || nrow(rd) < 5L || is.null(rd_map))
    fail("Native recruitment distribution by settlement is unavailable.")
  hdr <- as.matrix(rd[1:4, -1, drop = FALSE])
  cols <- integer(nm)
  for (j in seq_len(nm)) {
    d <- rd_map[rd_map$G_pattern == mi$GP[j] & rd_map$Seas == mi$BirthSeas[j] &
      rd_map$Area == area[j], , drop = FALSE]
    if (nrow(d) != 1L) fail("Cannot map native recruitment settlement to morph.")
    k <- which(hdr[1, ] == mi$GP[j] & hdr[2, ] == d[["settle_timing#"]][1L] &
      hdr[3, ] == area[j] & hdr[4, ] == sex[j])
    if (length(k) != 1L) fail("Ambiguous native recruitment distribution.")
    cols[j] <- k + 1L
  }
  weights <- matrix(0, ny, nm)
  for (i in seq_len(ny)) {
    row <- rd[as.character(rd[[1L]]) == keys[i], , drop = FALSE]
    if (nrow(row) != 1L) fail("Missing annual recruitment distribution.")
    w <- as.numeric(row[1L, cols, drop = TRUE]) * as.numeric(mi$Platoon_Dist)
    if (any(!is.finite(w)) || any(w < 0) || sum(w) <= 0) fail("Invalid recruitment allocation.")
    weights[i, ] <- w / sum(w)
  }
  groups <- unique(data.frame(GP = mi$GP, Sex = sex))
  group <- match(paste(mi$GP, sex), paste(groups$GP, groups$Sex))
  native_N <- array(0, c(ny, nrow(groups), na),
    dimnames = list(keys, as.character(seq_len(nrow(groups))), ages))
  for (i in seq_len(ny)) for (g in seq_len(nrow(groups))) {
    z <- nat[nat$Yr == yrs[i] & nat$Sex == groups$Sex[g] & nat$Bio_Pattern == groups$GP[g], ages, drop = FALSE]
    if (nrow(z) != 1L) fail("Native no-fishing numbers by biological pattern, sex and age are incomplete.")
    native_N[i, as.character(g), ] <- as.numeric(z[1L, , drop = TRUE])
  }
  # Preserve native pattern and sex shares of age-zero numbers.
  for (i in seq_len(ny)) {
    sex_total <- sum(native_N[i, , 1L])
    for (g in seq_len(nrow(groups))) {
      ix <- which(group == g)
      subtotal <- sum(weights[i, ix])
      if (subtotal <= 0 || sex_total <= 0) fail("Invalid native sex allocation.")
      weights[i, ix] <- weights[i, ix] / subtotal * native_N[i, as.character(g), 1L] / sex_total
    }
  }
  dyn <- parsed$Dynamic_Bzero
  native_ssb <- as.numeric(dyn$SSB_nofishing[match(yrs, dyn$Yr)])
  if (any(!is.finite(native_N)) || any(!is.finite(native_ssb)) || any(native_ssb <= 0))
    fail("Native no-fishing numbers or spawning biomass are unavailable.")
  # Initialize the morph proportions from the initial unfished equilibrium.
  # Aggregate to the native sex-at-age totals, retaining seasonal survival.
  stable <- matrix(0, nm, na)
  stable[, 1L] <- weights[1L, ]
  for (a in 2:na) stable[, a] <- stable[, a - 1L] * exp(-M[1L, , a - 1L])
  stable[, na] <- stable[, na] / (-expm1(-M[1L, , na]))
  initial <- stable
  for (g in seq_len(nrow(groups))) for (a in seq_len(na)) {
    ix <- which(group == g); total <- sum(stable[ix, a])
    if (!is.finite(total) || total <= 0) fail("Invalid initial morph proportions.")
    initial[ix, a] <- native_N[1L, as.character(g), a] * stable[ix, a] / total
  }
  p <- parsed$parameters
  value <- function(pattern) {
    ix <- grep(pattern, as.character(p$Label), perl = TRUE)
    if (length(ix) != 1L) fail(paste("Expected one stock-recruit parameter", pattern))
    as.numeric(p$Value[ix])
  }
  R0 <- exp(value("^SR_LN\\(R0\\)$"))
  S0 <- as.numeric(parsed$derived_quants$Value[match("SSB_Virgin", parsed$derived_quants$Label)])
  if (!is.finite(R0) || !is.finite(S0) || S0 <= 0) fail("Missing virgin stock-recruit parameters.")
  if (any(grepl("^SR_BH_steep", p$Label))) {
    h <- value("^SR_BH_steep")
    if (!is.finite(h) || h <= 0 || h >= 1) fail("Invalid Beverton-Holt steepness.")
    SR <- function(B) R0 * 4 * h * B / (S0 * (1 - h) + (5 * h - 1) * B)
    sr_type <- "Beverton-Holt"
  } else if (any(grepl("^SR_Ricker_beta", p$Label))) {
    beta <- value("^SR_Ricker_beta")
    if (!is.finite(beta) || beta <= 0) fail("Invalid Ricker parameter.")
    SR <- function(B) R0 * (B / S0) * exp(beta * (1 - B / S0))
    sr_type <- "Ricker"
  } else fail("Unsupported stock-recruit parameterization.")
  rec <- parsed$recruit
  # Initial-age recruitment rows use the initial equilibrium rather than the
  # fitted historical stock-recruit curve.
  ok <- rec$era %in% c("Main", "Fore") & is.finite(rec$SpawnBio) &
    is.finite(rec$exp_recr) & rec$exp_recr > 0
  sr_error <- abs(SR(rec$SpawnBio[ok]) / rec$exp_recr[ok] - 1)
  if (!length(sr_error) || max(sr_error) > 0.001)
    fail("Stock-recruit equation does not match native expected recruitment.")
  native_rec <- vapply(seq_len(ny), function(i) sum(native_N[i, , 1L]), numeric(1))
  q_native <- native_rec / SR(native_ssb)
  if (any(!is.finite(q_native)) || any(q_native <= 0)) fail("Invalid native recruitment productivity.")
  estimate_q <- function(x) {
    z <- log(x)
    exp(mean(z) + if (length(z) > 1L) stats::var(z) / 2 else 0)
  }
  q_reg <- vapply(seq_len(ny), function(i)
    estimate_q(q_native[seq.int(max(1L, i - cfg$recruitment_window_years + 1L), i)]), numeric(1))
  Mr <- fr <- arr()
  for (i in seq_len(ny)) {
    ix <- seq.int(max(1L, i - cfg$biology_window_years + 1L), i)
    Mr[i, , ] <- apply(M[ix, , , drop = FALSE], c(2L, 3L), mean)
    fr[i, , ] <- apply(fec[ix, , , drop = FALSE], c(2L, 3L), mean)
  }
  # Match the Phase 10 three-year fishing pattern preceding the terminal
  # biomass year. F rows contain native instantaneous F at age.
  f_pattern_years <- if (ny > 3L) tail(head(yrs, -1L), 3L) else yrs
  fish <- parsed$fleet_ID[parsed$IsFishFleet]
  ftab <- parsed$ageselex[parsed$ageselex$Factor == "F" &
    parsed$ageselex$Fleet %in% fish & parsed$ageselex$Yr %in% f_pattern_years, , drop = FALSE]
  if (!nrow(ftab)) fail("Native fishing mortality schedules are unavailable.")
  fseason <- array(0, c(nm, ns, na))
  for (j in seq_len(nm)) for (s in seq_len(ns)) for (fl in fish) {
    if (parsed$fleet_area[match(fl, parsed$fleet_ID)] != area[j]) next
    z <- ftab[ftab$Morph == morph[j] & ftab$Seas == s & ftab$Fleet == fl, , drop = FALSE]
    if (nrow(z)) fseason[j, s, ] <- fseason[j, s, ] + colMeans(as.matrix(z[, ages, drop = FALSE]))
  }
  if (any(!is.finite(fseason)) || any(fseason < 0)) fail("Invalid seasonal fishing mortality.")
  annual_pattern <- matrix(0, nm, na)
  for (j in seq_len(nm)) for (a in seq_len(na)) {
    d <- durations
    if (a == 1L && mi$BirthSeas[j] > 1L) d[seq_len(mi$BirthSeas[j] - 1L)] <- 0
    annual_pattern[j, a] <- sum(fseason[j, , a] * d)
  }
  peak <- max(annual_pattern)
  if (!is.finite(peak) || peak <= 0) fail("No positive terminal apical fishing mortality pattern.")
  annual_pattern <- annual_pattern / peak
  source("ss3-wise/forecast/R/forecast_scenarios.R", local = TRUE)
  report_ages <- forecast_extract_reported_F_ages(file.path(assessment_dir, "starter.ss"))
  starter <- r4ss::SS_readstarter(file = file.path(assessment_dir, "starter.ss"), verbose = FALSE)
  if (!identical(as.integer(starter$F_std_units), 5L))
    fail("Seasonal reported F currently requires SS3 reporting option 5.")
  ri <- match(as.character(seq.int(report_ages[1L], report_ages[2L])), ages)
  if (anyNA(ri)) fail("Reported F age range is outside the saved age schedule.")
  # Verify option 5 against the actual saved fished population and seasonal F,
  # independently of the counterfactual and its terminal allocation pattern.
  f_errors <- numeric(ny)
  for (i in seq_len(ny)) {
    n <- ff <- matrix(0, nm, na)
    for (j in seq_len(nm)) {
      z <- parsed$natage[parsed$natage$Yr == yrs[i] & parsed$natage$Seas == 1L &
        parsed$natage[["Beg/Mid"]] == "B" & parsed$natage$Morph == morph[j] &
        parsed$natage$Area == area[j], ages, drop = FALSE]
      if (nrow(z) != 1L) fail("Native fished numbers by area and morph are incomplete.")
      n[j, ] <- as.numeric(z[1L, , drop = TRUE])
      for (s in seq_len(ns)) {
        z <- parsed$ageselex[parsed$ageselex$Factor == "F" & parsed$ageselex$Yr == yrs[i] &
          parsed$ageselex$Morph == morph[j] & parsed$ageselex$Seas == s &
          parsed$ageselex$Fleet %in% fish, , drop = FALSE]
        z <- z[parsed$fleet_area[match(z$Fleet, parsed$fleet_ID)] == area[j], , drop = FALSE]
        if (nrow(z)) ff[j, ] <- ff[j, ] + colSums(as.matrix(z[, ages, drop = FALSE])) * durations[s]
      }
    }
    calculated <- mean(vapply(ri, function(a) log(sum(n[, a] * exp(-M[i, , a])) /
      sum(n[, a] * exp(-M[i, , a] - ff[, a]))), numeric(1)))
    saved_f <- parsed$annual_time_series$F_std[match(yrs[i], parsed$annual_time_series$year)]
    f_errors[i] <- abs(calculated - saved_f) / max(abs(saved_f), 1) * 100
  }
  if (any(!is.finite(f_errors)) || max(f_errors) > cfg$f0_tolerance_percent)
    fail(paste0("Native reported-F reconstruction failed: ", signif(max(f_errors), 6), "%."))
  simulate <- function(mort, repro, q, f = 0, numbers = FALSE) {
    N <- initial
    out <- numeric(ny); fstd <- rep(NA_real_, ny)
    path <- if (numbers) arr() else NULL
    for (i in seq_len(ny)) {
      if (numbers) path[i, , ] <- N
      out[i] <- sum(N * repro[i, , ])
      if (f > 0) {
        fm <- vapply(ri, function(a) {
          m <- mort[i, , a]; ff <- f * annual_pattern[, a]
          log(sum(N[, a] * exp(-m)) / sum(N[, a] * exp(-m - ff)))
        }, numeric(1))
        fstd[i] <- mean(fm)
      }
      if (i == ny) break
      surv <- N * exp(-mort[i, , ] - f * annual_pattern)
      nxt <- matrix(0, nm, na)
      nxt[, 2:na] <- surv[, seq_len(na - 1L), drop = FALSE]
      nxt[, na] <- nxt[, na] + surv[, na]
      ssb_next <- sum(nxt * repro[i + 1L, , ])
      recruits <- SR(ssb_next) * q[i + 1L]
      if (!is.finite(recruits) || recruits < 0) fail("Invalid counterfactual recruitment.")
      nxt[, 1L] <- recruits * weights[i + 1L, ]
      N <- nxt
    }
    list(ssb = out, reported_F = fstd, numbers = path)
  }
  gate <- simulate(M, fec, q_native, numbers = TRUE)
  gate_ssb <- max(abs(gate$ssb - native_ssb) / pmax(abs(native_ssb), 1)) * 100
  gate_N <- 0
  for (i in seq_len(ny)) for (g in seq_len(nrow(groups))) {
    got <- colSums(gate$numbers[i, group == g, , drop = FALSE], dims = 2L)
    expected <- native_N[i, as.character(g), ]
    gate_N <- max(gate_N, max(abs(got - expected) / pmax(abs(expected), 1)) * 100)
  }
  area_gate <- NA_real_
  native_dimensions <- parsed$native_b0_dimensions
  if (!is.null(native_dimensions$dimensions)) {
    dims <- native_dimensions$dimensions
    native_values <- native_dimensions$no_fishing_by_area_pattern
    rows <- match(yrs, native_dimensions$data$Yr)
    area_gate <- 0
    for (i in seq_len(ny)) for (k in seq_len(nrow(dims))) {
      ix <- which(area == dims$area[k] & mi$GP == dims$biological_pattern[k])
      got <- if (length(ix)) sum(gate$numbers[i, ix, , drop = FALSE] * fec[i, ix, , drop = FALSE]) else 0
      expected <- native_values[rows[i], k]
      area_gate <- max(area_gate, abs(got - expected) / max(abs(expected), 1) * 100)
    }
    if (!is.finite(area_gate) || area_gate > cfg$f0_tolerance_percent)
      fail(paste0("Native area-pattern spawning reconstruction failed: ", signif(area_gate, 6), "%."))
  }
  if (!is.finite(gate_ssb) || !is.finite(gate_N) ||
      gate_ssb > cfg$f0_tolerance_percent || gate_N > cfg$f0_tolerance_percent)
    fail(paste0("Native seasonal F=0 reconstruction failed: SSB ", signif(gate_ssb, 6),
      "%, numbers-at-age ", signif(gate_N, 6), "%; limit ", cfg$f0_tolerance_percent, "%."))
  terminal <- tail(seq_len(ny), cfg$dynamic_B0_years)
  unfished <- simulate(Mr, fr, q_reg)$ssb
  B0 <- mean(unfished[terminal])
  objective <- function(f) mean(simulate(Mr, fr, q_reg, f)$ssb[terminal]) / B0 - cfg$target_fraction
  grid <- seq(0, 8, by = 0.1); val <- vapply(grid, objective, numeric(1))
  brackets <- which(val[-length(val)] * val[-1L] <= 0)
  if (!length(brackets)) fail("Matched seasonal constant-F target was not bracketed.")
  f30 <- stats::uniroot(objective, grid[c(brackets[1L], brackets[1L] + 1L)], tol = 1e-8)$root
  matched <- simulate(Mr, fr, q_reg, f30)
  reported <- mean(matched$reported_F[terminal])
  result <- list(summary = list(B0_value = B0, B30_value = B0 * cfg$target_fraction,
      apical_F30 = f30, reported_F30 = reported, biomass_units = "assessment biomass units"),
    configuration = c(cfg, list(terminal_years = paste(range(yrs[terminal]), collapse = "-"),
      fleet_allocation = paste("Native fleet, season, sex and morph F pattern",
        paste(range(f_pattern_years), collapse = "-")),
      reported_F_ages = paste(report_ages, collapse = "-"), calculation_path = "seasonal")),
    trajectory = data.frame(year = yrs,
      observed_SSB = parsed$annual_time_series$SSB[match(yrs, parsed$annual_time_series$year)],
      observed_reported_F_option5 = parsed$annual_time_series$F_std[match(yrs, parsed$annual_time_series$year)],
      native_dynamic_B0 = native_ssb, regulated_dynamic_B0 = unfished),
    validation = list(F0_tolerance_percent = cfg$f0_tolerance_percent,
      max_abs_F0_SSB_difference_percent = gate_ssb,
      max_abs_F0_numbers_at_age_difference_percent = gate_N,
      max_abs_F0_numbers_at_age_by_sex_difference_percent = gate_N,
      max_abs_F0_area_pattern_SSB_difference_percent = area_gate,
      max_abs_reported_F_reconstruction_difference_percent = max(f_errors),
      stock_recruit_equation = sr_type, max_relative_stock_recruit_fit_difference = max(sr_error),
      reported_F_formula = paste0("SS3 option 5; unweighted mean of log survivor ratios at ages ",
        paste(report_ages, collapse = "-"), ", aggregated across sexes and morphs."),
      source = "Native SS3 seasonal mortality, recruitment distribution, reproductive output and fleet F-at-age."),
    provenance = ss3_regulated_reference_provenance(parsed, assessment_dir),
    class_note = "Seasonal matched historical counterfactual")
  class(result) <- c("ss3_regulated_reference", "list")
  if (!is.null(output_file)) {
    dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(result, output_file, version = 3L)
  }
  result
}

