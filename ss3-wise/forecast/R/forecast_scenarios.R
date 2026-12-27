`%||%` <- function(x, y) if (is.null(x)) y else x

forecast_percent_change_checked <- function(current, prior) {
  current <- as.numeric(current); prior <- as.numeric(prior)
  n <- max(length(current), length(prior))
  current <- rep_len(current, n); prior <- rep_len(prior, n)
  value <- rep(NA_real_, n)
  valid <- is.finite(current) & is.finite(prior) & prior != 0
  value[valid] <- 100 * (current[valid] / prior[valid] - 1)
  status <- ifelse(!is.finite(prior), "undefined: denominator unavailable",
    ifelse(prior == 0, "undefined: zero denominator", "defined"))
  list(value = value, status = status)
}

forecast_read_saved_model <- function(model_dir, covar = FALSE) {
  if (!requireNamespace("r4ss", quietly = TRUE)) stop("Package r4ss is required.")
  r4ss::SS_output(
    dir = model_dir, forecast = TRUE, covar = isTRUE(covar), readwt = FALSE,
    warn = FALSE, verbose = FALSE
  )
}

# A saved parameter file can outlive the Report.sso that accompanies it. Compare
# the high-precision objective in the parameter header with SS3's printed total
# likelihood before using it as a fixed forecast input. Report.sso prints this
# total to two decimal places, so the default guard allows 0.02 absolute units.
forecast_validate_parameter_provenance <- function(parameter_file, report_file,
                                                   objective_tolerance = 0.02) {
  if (!file.exists(parameter_file) || !file.exists(report_file))
    stop("Cannot verify fitted parameter provenance: parameter file or Report.sso is missing.")
  par_head <- readLines(parameter_file, n = 1L, warn = FALSE)
  par_match <- regexec("Number of parameters\\s*=\\s*([0-9]+).*Objective function value\\s*=\\s*([-+0-9.eE]+)",
    par_head, perl = TRUE)
  par_bits <- regmatches(par_head, par_match)[[1L]]
  report_lines <- readLines(report_file, warn = FALSE)
  like_line <- grep("^LIKELIHOOD report:2\\s+", report_lines, value = TRUE)
  report_npar_line <- grep("^Number_of_parameters:", report_lines, value = TRUE)
  if (length(par_bits) != 3L || length(like_line) != 1L)
    stop("Cannot verify fitted parameter provenance: SS3 objective headers could not be read uniquely.")
  report_obj <- suppressWarnings(as.numeric(sub("^LIKELIHOOD report:2\\s+([-+0-9.eE]+).*$", "\\1", like_line)))
  par_obj <- suppressWarnings(as.numeric(par_bits[[3L]]))
  par_n <- suppressWarnings(as.integer(par_bits[[2L]]))
  report_n <- if (length(report_npar_line) == 1L)
    suppressWarnings(as.integer(sub("^Number_of_parameters:\\s*([0-9]+).*$", "\\1", report_npar_line))) else NA_integer_
  difference <- abs(par_obj - report_obj)
  if (!is.finite(par_obj) || !is.finite(report_obj) || !is.finite(objective_tolerance) ||
      objective_tolerance < 0 || difference > objective_tolerance) {
    stop(sprintf(paste0("Saved fitted parameter file does not match the saved assessment report: ",
      "parameter objective %.12g, report likelihood %.12g, absolute difference %.12g ",
      "(allowed %.12g). Refusing to stage this parameter file."),
      par_obj, report_obj, difference, objective_tolerance))
  }
  list(parameter_count = par_n, report_parameter_count = report_n,
    parameter_objective = par_obj, report_likelihood = report_obj,
    absolute_objective_difference = difference, objective_tolerance = objective_tolerance,
    parameter_file = normalizePath(parameter_file, winslash = "/"),
    report_file = normalizePath(report_file, winslash = "/"))
}

# Compact historical series for validation when r4ss cannot construct its annual
# convenience table for a forecast report. Uses the original SS3 timeseries rows
# and preserves fleet-specific F and dead-catch records for one-to-one checks.
forecast_validation_series <- function(model) {
  x <- model$timeseries
  if (!is.data.frame(x) || !nrow(x) || !all(c("Yr", "Era") %in% names(x)))
    stop("SS3 timeseries rows are unavailable for historical reproduction checks.")
  x <- x[x$Era %in% c("TIME", "FORE"), , drop = FALSE]
  dimensions <- intersect(c("Yr", "Area", "Seas"), names(x))
  row_key <- function(d) do.call(paste, c(lapply(d[dimensions], as.character), sep = "|"))
  is_fore <- x$Era == "FORE"
  time_keys <- unique(row_key(x[x$Era == "TIME", , drop = FALSE]))
  x <- x[!(is_fore & row_key(x) %in% time_keys), , drop = FALSE]
  x <- x[order(x$Yr, if ("Area" %in% names(x)) x$Area else 1,
    if ("Seas" %in% names(x)) x$Seas else 1), , drop = FALSE]
  out <- data.frame(year = as.integer(x$Yr), stringsAsFactors = FALSE)
  if ("Area" %in% names(x)) out$area <- as.integer(x$Area)
  if ("Seas" %in% names(x)) out$season <- as.integer(x$Seas)
  out$SSB <- as.numeric(x$SpawnBio)
  out$recruits <- as.numeric(x$Recruit_0)
  if ("Bio_all" %in% names(x)) out$total_biomass <- as.numeric(x$Bio_all)
  fcols <- grep("^F:_", names(x), value = TRUE)
  ccols <- grep("^dead\\(B\\):_", names(x), value = TRUE)
  hcols <- grep("^Hrate:_", names(x), value = TRUE)
  for (nm in fcols) out[[paste0("fleet_F_", sub("^F:_", "", nm))]] <- as.numeric(x[[nm]])
  for (nm in ccols) out[[paste0("fleet_dead_catch_", sub("^dead\\(B\\):_", "", nm))]] <- as.numeric(x[[nm]])
  for (nm in hcols) out[[paste0("fleet_harvest_rate_", sub("^Hrate:_", "", nm))]] <- as.numeric(x[[nm]])
  if (length(ccols)) out$total_dead_catch <- rowSums(as.data.frame(x[, ccols, drop = FALSE]), na.rm = TRUE)
  out
}

forecast_compare_saved_history <- function(saved, candidate, end_year, tolerance) {
  a <- forecast_validation_series(saved)
  b <- forecast_validation_series(candidate)
  keys <- intersect(c("year", "area", "season"), intersect(names(a), names(b)))
  make_key <- function(d) do.call(paste, c(lapply(d[keys], as.character), sep = "|"))
  ia <- which(a$year <= end_year); ib <- which(b$year <= end_year)
  ka <- make_key(a[ia, , drop = FALSE]); kb <- make_key(b[ib, , drop = FALSE])
  if (!length(ka) || !length(kb)) stop("No matching historical years were found in forecast output.")
  if (anyDuplicated(ka) || anyDuplicated(kb))
    stop("Historical SS3 annual series have duplicate year/area/season keys; refusing an ambiguous comparison.")
  match_b <- match(ka, kb)
  if (anyNA(match_b) || length(ka) != length(kb))
    stop("Saved and replayed SS3 historical year/area/season dimensions do not match.")
  if (!setequal(names(a), names(b))) stop("Forecast changed the historical dimensions or fields.")
  quantities <- setdiff(names(a), keys)
  if (!length(quantities)) stop("No shared historical quantities were found in forecast output.")
  rows <- do.call(rbind, lapply(quantities, function(nm) {
    av <- a[[nm]][ia]
    bv <- b[[nm]][ib[match_b]]
    both_missing <- !is.finite(av) & !is.finite(bv)
    missing_mismatch <- xor(is.finite(av), is.finite(bv))
    rel <- abs(av - bv) / pmax(abs(av), 1)
    rel[both_missing] <- NA_real_
    rel[missing_mismatch] <- Inf
    data.frame(a[ia, keys, drop = FALSE], quantity = nm, saved = av, forecast = bv,
      absolute_difference = abs(av - bv), relative_difference = rel,
      comparison_status = ifelse(both_missing, "both_missing", ifelse(missing_mismatch, "missing_mismatch", "compared")),
      stringsAsFactors = FALSE)
  }))
  if (any(rows$comparison_status == "missing_mismatch") ||
      (any(is.finite(rows$relative_difference)) && max(rows$relative_difference[is.finite(rows$relative_difference)]) > tolerance)) {
    stop("Forecast run did not reproduce saved historical series within the configured tolerance.")
  }
  rows
}

# Paired missing dimensions (for example unused seasons or areas) are valid
# only when both the saved and replayed records are missing. Those rows carry
# NA relative differences; infinite differences are reserved for a missing
# value on one side only and must fail reproduction.
forecast_reproduction_within_tolerance <- function(comparison, tolerance) {
  if (!is.data.frame(comparison) || !"relative_difference" %in% names(comparison))
    stop("Historical comparison must contain relative_difference values.")
  d <- as.numeric(comparison$relative_difference)
  if (any(is.infinite(d))) return(FALSE)
  finite <- is.finite(d)
  !any(finite) || max(d[finite]) <= tolerance
}

# Compare native fishing mortality-at-age over every available model dimension.
forecast_compare_saved_f_at_age <- function(saved, candidate, end_year, tolerance) {
  a <- saved$fatage; b <- candidate$fatage
  if (!is.data.frame(a) || !is.data.frame(b) || !nrow(a) || !nrow(b))
    stop("SS3 F-at-age records are unavailable for historical reproduction checks.")
  dims <- intersect(c("Area", "Fleet", "Sex", "Morph", "Yr", "Seas"), intersect(names(a), names(b)))
  ages <- intersect(grep("^\\d+$", names(a), value = TRUE), grep("^\\d+$", names(b), value = TRUE))
  if (!length(dims) || !length(ages)) stop("F-at-age dimensions or age columns do not match between saved and replayed outputs.")
  a <- a[a$Yr <= end_year, c(dims, ages), drop = FALSE]
  b <- b[b$Yr <= end_year, c(dims, ages), drop = FALSE]
  key <- function(d) do.call(paste, c(lapply(d[dims], as.character), sep = "|"))
  ka <- key(a); kb <- key(b)
  if (anyDuplicated(ka) || anyDuplicated(kb)) stop("F-at-age rows have duplicate spatial/biological keys.")
  ib <- match(ka, kb)
  if (anyNA(ib) || length(ka) != length(kb)) stop("Saved and replayed F-at-age model dimensions do not match.")
  values <- do.call(rbind, lapply(ages, function(age) {
    av <- as.numeric(a[[age]]); bv <- as.numeric(b[[age]][ib])
    both_missing <- !is.finite(av) & !is.finite(bv)
    mismatch <- xor(is.finite(av), is.finite(bv))
    rel <- abs(av - bv) / pmax(abs(av), 1)
    rel[both_missing] <- NA_real_; rel[mismatch] <- Inf
    data.frame(a[dims], age = as.integer(age), saved_F = av, replay_F = bv,
      absolute_difference = abs(av - bv), relative_difference = rel,
      comparison_status = ifelse(both_missing, "both_missing", ifelse(mismatch, "missing_mismatch", "compared")),
      stringsAsFactors = FALSE)
  }))
  if (any(values$comparison_status == "missing_mismatch") ||
      (any(is.finite(values$relative_difference)) &&
       max(values$relative_difference[is.finite(values$relative_difference)]) > tolerance))
    stop("Forecast run did not reproduce saved historical F-at-age values within the configured tolerance.")
  names(values)[names(values) == "Yr"] <- "year"
  values
}

forecast_inputs_equivalent <- function(path_a, path_b) {
  if (!file.exists(path_a) || !file.exists(path_b)) return(FALSE)
  normalize <- function(path) {
    x <- readLines(path, warn = FALSE)
    x <- x[!grepl("^\\s*#C file write time:", x)]
    x
  }
  identical(normalize(path_a), normalize(path_b))
}

forecast_extract_reported_F_ages <- function(starter_file) {
  starter <- r4ss::SS_readstarter(file = starter_file, verbose = FALSE)
  units <- suppressWarnings(as.integer(starter$F_std_units))
  if (length(units) == 1L && units %in% 1:3) return(NULL)
  ages <- suppressWarnings(as.integer(starter$F_age_range))
  if (length(ages) == 2L && all(is.finite(ages)) && ages[1L] <= ages[2L])
    return(ages)

  # SS_readstarter does not populate F_age_range for every valid SS3 starter
  # syntax/version. For options 4 and 5, read the conditional range following
  # the native F-report option without changing the model's definition.
  lines <- readLines(starter_file, warn = FALSE)
  option_line <- grep("F_report_units|Annual_F_units", lines,
    ignore.case = TRUE, value = FALSE)
  if (length(option_line)) {
    values <- suppressWarnings(as.integer(sub("^\\s*([-+]?\\d+).*$", "\\1", lines[option_line[1L]])))
    if (length(values) == 1L && values %in% 1:3) return(NULL)
    if (length(values) == 1L && values %in% 4:5) {
      following <- seq.int(option_line[1L] + 1L, min(length(lines), option_line[1L] + 3L))
      for (i in following) {
        candidate <- trimws(sub("#.*$", "", lines[i]))
        parsed <- suppressWarnings(as.integer(strsplit(candidate, "\\s+")[[1L]]))
        parsed <- parsed[is.finite(parsed)]
        if (length(parsed) >= 2L && parsed[1L] <= parsed[2L]) return(parsed[1:2])
      }
    }
  }
  stop("Could not identify the native F reporting definition or conditional age range.")
}

forecast_f_reporting_definition <- function(starter_file) {
  starter <- r4ss::SS_readstarter(file = starter_file, verbose = FALSE)
  units <- suppressWarnings(as.integer(starter$F_std_units))
  if (length(units) != 1L || is.na(units)) {
    lines <- readLines(starter_file, warn = FALSE)
    i <- grep("F_reporting_units|F_std_units|Annual_F_units", lines, ignore.case = TRUE)
    if (length(i) == 1L) units <- suppressWarnings(as.integer(sub("^\\s*([-+]?\\d+).*$", "\\1", lines[i])))
  }
  map <- c("not reported", "biomass exploitation rate", "numbers exploitation rate",
    "sum of fleet apical F", "true F averaged over the specified age range",
    "unweighted mean F over the specified age range")
  description <- if (length(units) == 1L && is.finite(units) && units %in% 0:5) map[units + 1L] else "unresolved SS3 F reporting option"
  unit <- if (length(units) == 1L && units %in% 1:2) "proportion" else if (length(units) == 1L && units %in% 3:5) "yr^-1" else "not resolved"
  ages <- forecast_extract_reported_F_ages(starter_file)
  list(option = units, description = description, unit = unit,
    age_range = if (is.null(ages)) NULL else ages)
}

forecast_input_scalar <- function(lines, label) {
  idx <- grep(paste0("#_?", label, "(?:\\s|$)"), lines, ignore.case = TRUE, perl = TRUE)
  if (length(idx) != 1L) return(NA_character_)
  current <- lines[idx]
  before_comment <- trimws(strsplit(current, "#", fixed = TRUE)[[1L]][1L])
  if (grepl("^[-+0-9.eE]+$", before_comment)) return(before_comment)
  if (idx > 1L) return(trimws(strsplit(lines[idx - 1L], "#", fixed = TRUE)[[1L]][1L]))
  NA_character_
}

forecast_annual_series <- function(model) {
  annual <- model$annual_time_series
  if (is.data.frame(annual) && all(c("year", "Era") %in% names(annual)))
    return(annual)
  native <- model$sprseries
  if (is.data.frame(native) && all(c("Yr", "Era") %in% names(native))) {
    native$year <- as.integer(native$Yr)
    return(native)
  }
  # The fitted end year remains available in several SS3 outputs even where
  # r4ss did not parse ANNUAL_TIME_SERIES. Do not synthesize annual quantities.
  stop("Saved SS3 output has neither parsed annual_time_series nor native annual sprseries rows.")
}

forecast_parameter_filename <- function(executable) {
  executable_name <- tolower(basename(as.character(executable[[1L]])))
  if (grepl("^ss3", executable_name)) "ss3.par" else "ss.par"
}

forecast_reference_values <- function(model, basis = "MSY", regulated = NULL) {
  basis <- toupper(basis)
  if (basis %in% c("REGULATED_F30", "REGULATED_B30")) {
    fields <- c("reported_F30", "apical_F30", "B30_value", "B0_value")
    values <- regulated[fields]
    if (length(values) != length(fields) || !all(vapply(values, function(x)
      is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0, logical(1))))
      stop("Regulated forecast references require a compatible saved F30/B30/B0 artifact.")
    return(list(F = regulated$reported_F30, apical_F = regulated$apical_F30,
      SSB = regulated$B30_value, F_name = "regulated_F30", SSB_name = "regulated_B30"))
  }
  q <- model$derived_quants
  f_name <- switch(toupper(basis), MSY = "annF_MSY", TARGET = "annF_Btgt", SPR = "annF_SPR",
                   stop("Reference basis must be MSY, TARGET, or SPR."))
  b_name <- switch(toupper(basis), MSY = "SSB_MSY", TARGET = "SSB_Btgt", SPR = "SSB_SPR",
                   stop("Reference basis must be MSY, TARGET, or SPR."))
  getq <- function(nm) {
    at <- which(q$Label == nm)
    if (length(at) != 1L || !is.finite(q$Value[at])) stop("Missing saved reference point: ", nm)
    as.numeric(q$Value[at])
  }
  list(F = getq(f_name), SSB = getq(b_name), F_name = f_name, SSB_name = b_name)
}

# Distinguish an independently calculated MSY reference from an SS3 target proxy.
forecast_msy_reference_status <- function(model) {
  q <- model$derived_quants
  msy <- q$Value[q$Label == "annF_MSY"]
  target <- q$Value[q$Label == "annF_Btgt"]
  if (length(msy) != 1L || length(target) != 1L || !is.finite(msy) || !is.finite(target))
    return("unverified")
  if (abs(msy - target) <= 1e-8 * max(1, abs(msy), abs(target))) "assessment_target_proxy" else "native_MSY"
}

forecast_terminal_fleet_allocation <- function(model, endyr, report_ages) {
  fish <- model$fleet_ID[model$IsFishFleet]
  if (!length(fish)) stop("No fishing fleets are available for forecast allocation.")
  fa <- model$fatage
  age_cols <- grep("^\\d+$", names(fa), value = TRUE)
  ages <- if (length(report_ages) == 2L && all(is.finite(report_ages)))
    as.character(seq.int(report_ages[1L], report_ages[2L])) else age_cols
  if (!length(ages)) stop("F-at-age output has no age columns for fleet allocation.")
  missing <- setdiff(ages, age_cols)
  if (length(missing)) stop("F-at-age output lacks reported ages: ", paste(missing, collapse = ", "))
  fa <- fa[fa$Yr == endyr & fa$Fleet %in% fish, , drop = FALSE]
  if (!nrow(fa)) stop("No terminal-year fleet F-at-age records were found.")
  # SS3 forecast inputs use apical F. Preserve saved area, season, sex and morph
  # dimensions when extracting terminal fleet selectivity; apply a common scenario
  # multiplier to the native fleet/season allocation.
  row_keys <- c("Area", "Fleet", "Sex", "Morph", "Yr", "Seas")
  fa$.apical <- apply(as.matrix(fa[, age_cols, drop = FALSE]), 1, max, na.rm = TRUE)
  ap <- aggregate(.apical ~ Fleet + Seas, fa, mean)
  durations <- model$seasdurations
  if (is.null(durations) || any(!is.finite(durations))) durations <- rep(1 / max(ap$Seas), max(ap$Seas))
  ap$duration <- durations[ap$Seas]
  split_apical <- split(ap$.apical * ap$duration, ap$Fleet)
  fleet <- sort(as.integer(names(split_apical)))
  native <- vapply(fleet, function(i) sum(split_apical[[as.character(i)]], na.rm = TRUE), numeric(1))
  ap$apical_terminal <- ap$.apical
  annual <- forecast_annual_series(model)
  year_col <- if ("year" %in% names(annual)) "year" else "Yr"
  fstd_rows <- annual[[year_col]] == endyr
  if ("Era" %in% names(annual)) fstd_rows <- fstd_rows & annual$Era == "TIME"
  fstd <- annual$F_std[fstd_rows]
  if (length(fstd) != 1L || !is.finite(fstd) || fstd <= 0) stop("Terminal reported F is unavailable or non-positive.")
  if (any(!is.finite(native)) || sum(native) <= 0)
    stop("Undefined fleet allocation: terminal fleet apical-F values are missing, nonfinite, or have a zero total; no allocation is substituted.")
  names(native) <- as.character(fleet)
  names(native) <- as.character(fleet)
  list(fleet_apical = native, apical_by_fleet_season = ap,
       terminal_reported_F = as.numeric(fstd),
       apical_per_reported_F = sum(native) / as.numeric(fstd), row_keys = row_keys)
}

forecast_terminal_catches <- function(model, endyr, total_tonnes = NULL, tonnes_per_native = NULL) {
  fish <- model$fleet_ID[model$IsFishFleet]
  x <- model$catch
  x <- x[x$Yr == endyr & x$Fleet %in% fish, , drop = FALSE]
  if (!nrow(x)) stop("No terminal-year fishing-fleet catch records were found.")
  if (any(!is.finite(x$Obs))) stop("Terminal catch observations are incomplete; no catch substitution is applied.")
  # Forecast input supports fleet and season records; SS3 applies the saved area allocation.
  rows <- aggregate(Obs ~ Fleet + Seas, x, sum)
  if (!is.null(total_tonnes)) {
    if (!is.numeric(total_tonnes) || length(total_tonnes) != 1L ||
        !is.finite(total_tonnes) || total_tonnes < 0)
      stop("intermediate_catch_tonnes must be a nonnegative finite total in tonnes.")
    units <- model$catch_units[rows$Fleet]
    if (length(units) != nrow(rows) || anyNA(units) ||
        any(as.character(units) != "1") || length(tonnes_per_native) != 1L ||
        !is.finite(tonnes_per_native) || tonnes_per_native <= 0)
      stop("Catch override requires verified catch units convertible to tonnes for every bridge fleet.")
    if (any(rows$Obs < 0) || (total_tonnes > 0 && sum(rows$Obs) <= 0))
      stop("Invalid terminal catch proportions for the intermediate-year override.")
    rows$Obs <- if (total_tonnes == 0) 0 else
      rows$Obs / sum(rows$Obs) * (total_tonnes / tonnes_per_native)
  }
  rows
}

# Annual shares allocate apical F. Seasonal rates retain each fleet's pattern.
forecast_allocate_fleet_F <- function(allocation, shares, f_method = 4L) {
  ap <- allocation$apical_by_fleet_season
  terminal <- tapply(ap$apical_terminal * if (f_method == 4L) ap$duration else 1, ap$Fleet, sum)
  if (!is.numeric(shares) || is.null(names(shares)) || anyDuplicated(names(shares)) ||
      !setequal(names(shares), names(terminal)) || any(!is.finite(shares) | shares < 0) ||
      abs(sum(shares) - 1) > 1e-8)
    stop("forecast_fleet_F_shares must name every fishing fleet by SS3 ID and sum to one.")
  if (any(shares[names(terminal)] > 0 & terminal <= 0))
    stop("A positive F share requires a nonzero terminal seasonal pattern for that fleet.")
  ids <- as.character(ap$Fleet)
  scale <- shares[ids] / ifelse(terminal[ids] > 0, terminal[ids], 1)
  ap$apical_terminal <- unname(ap$apical_terminal * scale)
  allocation$apical_by_fleet_season <- ap
  allocation
}

# Read the equilibrium apical multiplier independently of the starter F_std option.
forecast_native_reference_multiplier <- function(dir, basis) {
  path <- file.path(dir, "Forecast-report.sso")
  if (!file.exists(path)) stop("A native Forecast-report.sso is required for the apical F reference.")
  z <- trimws(readLines(path, warn = FALSE))
  anchor <- switch(toupper(basis), MSY = "^SPR@MSY ", TARGET = "^SPR@Btgt ", SPR = "^SPR_calc ",
    stop("Reference basis must be MSY, TARGET, or SPR."))
  i <- grep(anchor, z)
  if (length(i) != 1L || !startsWith(z[i+1L], "Fmult "))
    stop("Could not verify the native apical F multiplier for ", basis, ".")
  value <- as.numeric(sub("^Fmult +", "", z[i+1L]))
  if (!is.finite(value) || value <= 0) stop("Native apical F multiplier must be positive and finite.")
  value
}

# Pair the native equilibrium F multiplier with its own reported annual F.
# Only use SS3's relative-F shares when they represent the terminal pattern.
forecast_native_pattern <- function(dir, basis, reported, endyr, allocation) {
  path <- file.path(dir, "Forecast-report.sso")
  if (!file.exists(path)) return(NULL)
  z <- trimws(readLines(path, warn = FALSE))
  anchor <- switch(toupper(basis), MSY = "^SPR@MSY ", TARGET = "^SPR@Btgt ", SPR = "^SPR_calc ")
  i <- grep(anchor, z)
  j <- grep("^#_Relative_F_among_fleets", z)
  if (length(i) != 1L || !length(j)) return(NULL)
  j <- j[1L]
  years <- as.integer(regmatches(z[j+1L], gregexpr("[0-9]{4}",z[j+1L]))[[1L]])
  if (!identical(years, rep(as.integer(endyr),2L))) return(NULL)
  if (!startsWith(z[i+1L],"Fmult ") || !startsWith(z[i+2L],"ann_F ")) return(NULL)
  scalar <- as.numeric(sub("^Fmult +","",z[i+1L]))
  annual <- as.numeric(sub("^ann_F +","",z[i+2L]))
  if (!is.finite(scalar) || scalar <= 0 || !isTRUE(all.equal(annual, reported, tolerance=1e-5)))
    stop("Native Fmult and reported F reference do not match.")
  ap <- allocation$apical_by_fleet_season
  mat <- as.matrix(read.table(text = z[j+3L+seq_len(max(ap$Seas))], header=FALSE))
  if (ncol(mat) != length(unique(ap$Fleet)) + 2L || !all(mat[,1] == seq_len(nrow(mat))))
    stop("Cannot map native relative-F allocation to fleet/season records.")
  shares <- mat[cbind(ap$Seas, match(ap$Fleet, sort(unique(ap$Fleet)))+2L)]
  duration <- mat[ap$Seas,2L]
  if (any(!is.finite(shares) | shares < 0) || abs(sum(shares)-1)>1e-4 ||
      any(abs(duration-ap$duration)>1e-5)) stop("Invalid native relative-F allocation.")
  list(scalar=scalar, shares=shares)
}

forecast_scalar_status <- function(dir, requested) {
  z <- readLines(file.path(dir,"Forecast-report.sso"), warn=FALSE)
  line <- grep("^Annual_Forecast_Fmult:", trimws(z),value=TRUE)
  x <- if (requested == 0) 0 else if (length(line)==1L)
    as.numeric(sub("^.*: *","",line)) else NA_real_
  if (!is.finite(x)) stop("SS3 did not report an annual F multiplier.")
  ctrl <- readLines(file.path(dir,"control.ss_new"),warn=FALSE)
  limit <- grep("#\\s*_?max[ _]+F\\b",ctrl,value=TRUE,ignore.case=TRUE)
  limit <- if (length(limit)==1L) as.numeric(trimws(sub("#.*","",limit))) else NA_real_
  reduced <- x < requested - 1e-5 * max(1, requested)
  status <- if (!reduced) "Uncapped" else if (is.finite(limit) && abs(x-limit)<1e-5)
    "Capped" else "Reduced by SS3"
  data.frame(requested_apical_F=requested, realized_apical_F=x, maximum_F=limit, F_constraint=status)
}

forecast_native_f_method <- function(report_file) {
  lines <- readLines(report_file, warn = FALSE)
  row <- grep("F_Method:=", lines, fixed = TRUE, value = TRUE)
  method <- unique(as.integer(sub("^.*F_Method:= *([0-9]+).*$", "\\1", row)))
  if (length(method) != 1L || !method %in% 2:4)
    stop("No verified native basis-99 apical convention for the fitted SS3 F method.")
  method
}

# Method 4 applies duration inside SS3; methods 2 and 3 use season-long F.
forecast_apical_schedule <- function(allocation, reference, multiplier, f_method,
                                     native_pattern = NULL, zero_F_epsilon = 0) {
  ap <- allocation$apical_by_fleet_season
  if (!is.numeric(zero_F_epsilon) || length(zero_F_epsilon) != 1L ||
      !is.finite(zero_F_epsilon) || zero_F_epsilon < 0)
    stop("zero_F_epsilon must be one finite, nonnegative absolute native apical F value.")
  if (!f_method %in% 2:4 || length(reference) != 1L || !is.finite(reference) ||
      reference <= 0 || length(multiplier) != 1L || !is.finite(multiplier) || multiplier < 0 ||
      !nrow(ap) || anyDuplicated(ap[c("Fleet", "Seas")]) ||
      any(!is.finite(ap$duration) | ap$duration <= 0 | ap$duration > 1))
    stop("Invalid native apical reference, multiplier or fleet-season allocation.")
  weights <- if (is.null(native_pattern)) ap$apical_terminal else native_pattern$shares
  if (length(weights) != nrow(ap) || any(!is.finite(weights) | weights < 0) || sum(weights) <= 0)
    stop("Invalid apical fleet-season weights.")
  # Normalize on the basis-99 input scale before applying any season duration.
  shares <- weights / sum(weights)
  target <- if (multiplier == 0) zero_F_epsilon else reference * multiplier
  data.frame(fleet = ap$Fleet, season = ap$Seas, duration = ap$duration,
    reference = reference, multiplier = multiplier, f_method = f_method,
    native_share = shares, apical_F_input = target * shares,
    season_factor = if (f_method == 4L) ap$duration else 1)
}

forecast_build_input <- function(model, model_dir, output_file, endyr, multiplier,
                                 reference_F, allocation, terminal_catches,
                                 forecast_horizon = 2L,
                                 native_pattern = NULL, native_reference_F = NULL,
                                 precise_inputs = TRUE,
                                 f_method = forecast_native_f_method(file.path(model_dir, "Report.sso")),
                                 zero_F_epsilon = 0.001) {
  starter <- file.path(model_dir, "starter.ss")
  ages <- forecast_extract_reported_F_ages(starter)
  base <- r4ss::SS_readforecast(
    file.path(model_dir, "forecast.ss"), Nfleets = model$nfleets,
    Nareas = model$nareas, nseas = model$nseasons, version = "3.30",
    readAll = TRUE, verbose = FALSE
  )
  base$Forecast <- 5
  n_forecast_years <- as.integer(forecast_horizon)
  if (!is.finite(n_forecast_years) || n_forecast_years < 2L) stop("Saved forecast horizon must include an intermediate and scenario year.")
  base$Nforecastyrs <- n_forecast_years
  # Preserve all native recruitment and selectivity settings from the source forecast.ss.
  base$InputBasis <- -1
  # SS3 catch tuning starts from the forecast F scalar. A zero starting
  # value can leave positive fixed-catch inputs at zero under multiplicative
  # tuning. Explicit basis-99 rows still determine scenario F.
  if (is.finite(base$F_scalar) && base$F_scalar == 0 &&
      any(is.finite(terminal_catches$Obs) & terminal_catches$Obs > 0)) {
    base$F_scalar <- 1
  }
  catch_rows <- data.frame(
    year = endyr + 1L, seas = terminal_catches$Seas, fleet = terminal_catches$Fleet,
    catch_or_F = terminal_catches$Obs, basis = 2
  )
  apical <- forecast_apical_schedule(allocation, native_reference_F %||% native_pattern$scalar,
    multiplier, f_method, native_pattern, zero_F_epsilon)
  fleet_F <- stats::setNames(apical$apical_F_input, paste(apical$season, apical$fleet, sep = ":"))
  scenario_years <- seq.int(endyr + 2L, endyr + n_forecast_years)
  F_rows <- do.call(rbind, lapply(scenario_years, function(yr) data.frame(
    year = yr, seas = apical$season, fleet = apical$fleet,
    catch_or_F = as.numeric(fleet_F), basis = 99
  )))
  base$ForeCatch <- rbind(catch_rows, F_rows)
  r4ss::SS_writeforecast(base, file = basename(output_file), dir = dirname(output_file),
                         overwrite = TRUE, verbose = FALSE)
  if (precise_inputs) {
    # r4ss formats mixed-basis values to six significant digits. Preserve
    # user-specified totals and shares without changing any other native input.
    lines <- readLines(output_file, warn = FALSE)
    header <- grep("year\\s+seas\\s+fleet\\s+catch_or_F\\s+basis", lines)
    if (length(header) != 1L) stop("Could not locate mixed-basis forecast rows.")
    at <- header + seq_len(nrow(base$ForeCatch))
    expected <- base$ForeCatch
    if (!all(grepl("^\\s*[0-9]{4}\\s+", lines[at])))
      stop("Unexpected native forecast input layout; could not preserve input precision.")
    lines[at] <- with(expected, sprintf("%d %d %d %.16g %d", year, seas, fleet, catch_or_F, basis))
    writeLines(lines, output_file, useBytes = TRUE)
  }
  list(reported_age_range = ages, requested_reported_F = multiplier * reference_F,
       apical_schedule = merge(data.frame(year = scenario_years), apical, by = NULL),
       native_F_by_fleet = tapply(fleet_F, apical$fleet, sum),
       native_F_by_fleet_season = fleet_F, scenario_years = scenario_years,
       forecast_horizon = n_forecast_years)
}

# Scale only forecast rows whose native input basis is apical F (basis 99).
# This keeps fixed-catch rows, forecast structure and all other controls intact.
forecast_scale_apical_F_inputs <- function(input_file, output_file, scale) {
  if (length(scale) != 1L || !is.finite(scale) || scale <= 0) stop("scale must be positive and finite.")
  lines <- readLines(input_file, warn = FALSE)
  row_idx <- grep("^\\s*\\d{4}\\s+\\d+\\s+\\d+\\s+[-+0-9.eE]+\\s+99\\s*$", lines, perl = TRUE)
  if (!length(row_idx) && (scale != 1 || !any(grepl("#_F_scalar", lines, fixed=TRUE))))
    stop("Cannot rescale the native annual scalar as fleet rates.")
  for (i in row_idx) {
    fields <- strsplit(trimws(lines[i]), "\\s+")[[1L]]
    fields[4L] <- format(as.numeric(fields[4L]) * scale, digits = 12, scientific = FALSE, trim = TRUE)
    lines[i] <- paste(sprintf("%7s", fields[1L]), sprintf("%5s", fields[2L]),
      sprintf("%5s", fields[3L]), sprintf("%12s", fields[4L]), sprintf("%5s", fields[5L]))
  }
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, output_file, useBytes = TRUE)
  invisible(list(file = output_file, scaled_rows = length(row_idx), scale = scale))
}

forecast_extract_apical_F_inputs <- function(forecast_file, input_basis = 99L) {
  lines <- readLines(forecast_file, warn = FALSE)
  row_idx <- grep(paste0("^\\s*\\d{4}\\s+\\d+\\s+\\d+\\s+[-+0-9.eE]+\\s+", input_basis,
    "\\s*(#.*)?$"), lines, perl = TRUE)
  if (!length(row_idx)) stop("No native basis-", input_basis, " inputs were found in forecast.ss.")
  rows <- lapply(lines[row_idx], function(line) {
    x <- strsplit(trimws(line), "\\s+")[[1L]]
    data.frame(year = as.integer(x[1]), season = as.integer(x[2]), fleet = as.integer(x[3]),
      apical_F_input = as.numeric(x[4]), basis = as.integer(x[5]))
  })
  do.call(rbind, rows)
}

forecast_report_stage <- function(report_file, stage = c("catch_matching", "F_controlled"),
                                  seasonal = FALSE) {
  stage <- match.arg(stage)
  z <- readLines(report_file, warn = FALSE)
  sections <- grep("^\\s*FORECAST\\s*:", z, ignore.case = TRUE)
  labels <- gsub("[^a-z0-9]", "", tolower(z[sections]))
  prefix <- switch(stage, F_controlled = "forecastwithffabc",
    catch_matching = "forecastwithftomatchadjustedcatch")
  section <- sections[startsWith(labels, prefix)]
  if (length(section) != 1L)
    stop("Expected one native ", stage, " forecast section in ", report_file,
      "; found ", length(section), ".")
  end <- min(c(sections[sections > section], length(z) + 1L)) - 1L
  h <- section[1] + 1L
  if (h >= end) stop("Native ", stage, " forecast section is empty in ", report_file, ".")
  header <- strsplit(trimws(z[h]), "\\s+")[[1]]
  # SS3 may concatenate the short and expanded seasonal headers.
  starts <- which(header == "pop")
  if (length(starts) > 1L) header <- header[seq.int(tail(starts, 1L), length(header))]
  # ABC subloop 3 is the final output within each of these distinct stages.
  data_lines <- z[seq.int(h + 1L, end)]
  keep <- grepl("^\\s*\\d+\\s+\\d{4}\\s+3\\s+", data_lines)
  rows <- data_lines[keep]
  if (!length(rows)) stop("Native ", stage, " forecast section has no final subloop rows.")
  d <- read.table(text = rows, header = FALSE, fill = TRUE, stringsAsFactors = FALSE,
    na.strings = c("NA", "-"))
  if (ncol(d) != length(header)) stop("Forecast report table columns did not match its header.")
  names(d) <- make.unique(header)
  if (seasonal) {
    if (!"season" %in% names(d)) d$season <- 1L
    return(d)
  }
  if ("season" %in% names(d) && anyDuplicated(d$year)) {
    # SS3 repeats stock-level quantities for each population. Fleet columns
    # belong to their fleet/population and are summed across seasons and areas.
    d <- do.call(rbind, lapply(split(d, d$year), function(y) {
      y <- y[order(y$season, y$pop), , drop = FALSE]
      if (anyDuplicated(y[, c("pop", "season"), drop = FALSE])) stop("Duplicate area-season forecast records.")
      for (s in unique(y$season)) {
        z <- y[y$season == s, , drop = FALSE]
        for (nm in intersect(c("bio-Smry", "SpawnBio", "Depletion", "recruit-0"), names(z))) {
          v <- unique(z[[nm]][is.finite(z[[nm]])])
          if (length(v) > 1L) stop("Stock-level forecast quantity differs across populations: ", nm)
        }
      }
      first <- y[1L, , drop = FALSE]
      for (nm in intersect(c("Catch_Cap", "Total_Catch", "ann_F"), names(y))) {
        v <- y[[nm]][is.finite(y[[nm]])]
        first[[nm]] <- if (length(v)) tail(v, 1L) else NA_real_
      }
      if ("SpawnBio" %in% names(y)) {
        v <- unique(y$SpawnBio[is.finite(y$SpawnBio) & y$SpawnBio != 0])
        if (length(v) > 1L) stop("Multiple distinct seasonal spawning values require explicit timing support.")
        first$SpawnBio <- if (length(v)) v[1L] else 0
      }
      for (nm in names(y)[startsWith(names(y), "dead(B):_") |
                         startsWith(names(y), "retain(B):_") |
                         startsWith(names(y), "dead(N):_") |
                         startsWith(names(y), "retain(N):_") |
                         startsWith(names(y), "F:_")])
        first[[nm]] <- if (all(is.na(y[[nm]]))) NA_real_ else sum(as.numeric(y[[nm]]), na.rm = TRUE)
      first
    }))
    rownames(d) <- NULL
  }
  d
}

forecast_assert_same_input <- function(point, covariance) {
  hashes <- unname(tools::md5sum(c(point, covariance)))
  if (anyNA(hashes) || hashes[[1L]] != hashes[[2L]])
    stop("Point and covariance management inputs differ.")
  invisible(TRUE)
}

forecast_validate_apical_schedule <- function(input_file, schedule) {
  input <- forecast_extract_apical_F_inputs(input_file)
  key <- function(x) paste(x$year, x$season, x$fleet)
  at <- match(key(schedule), key(input))
  if (nrow(input) != nrow(schedule) || anyDuplicated(key(input)) || anyNA(at) ||
      any(abs(input$apical_F_input[at] - schedule$apical_F_input) >
        1e-12 * pmax(1, abs(schedule$apical_F_input))))
    stop("Basis-99 rows do not match the resolved apical multiplier and allocation: ", input_file)
  invisible(TRUE)
}

forecast_check_prescribed_apical_F <- function(report_file, schedule) {
  controlled <- forecast_report_stage(report_file, "F_controlled", seasonal = TRUE)
  catch_matching <- forecast_report_stage(report_file, "catch_matching", seasonal = TRUE)
  expected <- schedule$apical_F_input * schedule$season_factor
  seasonal_F <- function(native) {
    vapply(seq_len(nrow(schedule)), function(i) {
      column <- paste0("F:_", schedule$fleet[[i]])
      if (!column %in% names(native)) return(NA_real_)
      rows <- native$year == schedule$year[[i]] & native$season == schedule$season[[i]]
      values <- as.numeric(native[[column]][rows])
      values <- unique(values[is.finite(values)])
      if (length(values) == 1L) values else NA_real_
    }, numeric(1))
  }
  native_controlled <- seasonal_F(controlled)
  realised <- seasonal_F(catch_matching)
  # Native report columns are rounded to approximately six significant digits.
  accepted <- is.finite(native_controlled) &
    abs(native_controlled - expected) <= 5e-6 * abs(expected) &
    is.finite(realised) & (expected != 0 | realised == 0)
  data.frame(schedule, prescribed_seasonal_F = expected,
    native_F_controlled_seasonal_F = native_controlled,
    native_catch_matching_seasonal_F = realised,
    accepted = accepted)
}

forecast_check_reported_F <- function(reported, native, years, exact_zero, intermediate_year) {
  i <- match(years, reported$year)
  j <- match(years, native$year)
  if (anyNA(i) || anyNA(j) ||
      any(!is.finite(reported$F[i]) | !is.finite(native$ann_F[j])))
    stop("Annual reported F is missing or invalid for one or more forecast years.")
  f <- reported$F[i]
  ann_F <- native$ann_F[j]
  delta <- abs(f - ann_F)
  # SS3 can leave machine-scale signed residuals in annual Z minus M
  # with genuinely zero fleet F and catch. Keep the native value in the audit.
  structural_zero <- exact_zero & years > intermediate_year
  zero_ok <- structural_zero & is.finite(native$Total_Catch[j]) &
    native$Total_Catch[j] == 0 & f == 0 &
    abs(ann_F) <= 16 * .Machine$double.eps
  data.frame(year = years, reported_F = f, native_annual_F = ann_F,
    absolute_difference = delta, structural_zero_roundoff = zero_ok & ann_F != 0,
    accepted = ifelse(structural_zero, zero_ok, delta <= 5e-6 * abs(ann_F)))
}

forecast_effective_starter <- function(source_dir) {
  # Use the actual input pair for fitted-parameter replays. Generated snapshots
  # are only a fallback when the original starter is unavailable.
  original <- file.path(source_dir, "starter.ss")
  if (file.exists(original)) return(list(path = original, kind = "original starter.ss"))
  generated <- file.path(source_dir, "starter.ss_new")
  report <- file.path(source_dir, "Report.sso")
  control <- file.path(source_dir, "control.ss_new")
  if (!file.exists(generated) || !file.exists(report) || !file.exists(control)) {
    starter <- file.path(source_dir, "starter.ss")
    if (!file.exists(starter)) stop("Assessment starter.ss is missing.")
    return(list(path = starter, kind = "source starter.ss; no complete saved effective snapshot"))
  }
  version <- function(path) {
    line <- readLines(path, n = 8L, warn = FALSE)
    hit <- grep("^#V[0-9]", line, value = TRUE)
    if (!length(hit)) return(NA_character_)
    sub("[; ].*$", "", sub("^#", "", hit[[1L]]))
  }
  versions <- c(starter = version(generated), report = version(report), control = version(control))
  if (anyNA(versions) || length(unique(versions)) != 1L) {
    stop("Saved starter.ss_new, control.ss_new, and Report.sso do not identify one matching SS3 version: ",
      paste(names(versions), versions, sep = "=", collapse = "; "))
  }
  list(path = generated, kind = "saved effective starter.ss_new", ss3_version = unname(versions[[1L]]))
}

# Preserve the fitted parameter layout for a shorter reporting request.
# In SS3 versions with forecast-time recruitment/parameter blocks, shortening
# Nforecastyrs changes the parameter map even when only earlier forecast years
# are reported. The report horizon remains an analyst setting; this internal
# model horizon preserves the saved fitted parameter schema.
forecast_input_horizon <- function(path) {
  lines <- readLines(path, warn = FALSE)
  label <- grep("N[_ ]?forecast[_ ]?(?:yrs|years)", lines, ignore.case = TRUE, perl = TRUE)
  if (length(label) != 1L) return(NA_integer_)
  value_line <- if (grepl("^\\s*[-+]?\\d+", lines[label])) lines[label] else
    if (label > 1L) lines[label - 1L] else ""
  value <- suppressWarnings(as.integer(strsplit(trimws(sub("#.*$", "", value_line)), "\\s+")[[1L]][1L]))
  if (length(value) != 1L || !is.finite(value) || value < 1L) NA_integer_ else value
}

forecast_parameter_schema_horizon <- function(source_dir, requested_horizon) {
  requested_horizon <- as.integer(requested_horizon)
  if (length(requested_horizon) != 1L || is.na(requested_horizon) || requested_horizon < 1L)
    stop("Requested forecast horizon must be a positive integer.")
  candidates <- file.path(source_dir, c("forecast.ss_new", "forecast.ss"))
  candidates <- candidates[file.exists(candidates)]
  values <- vapply(candidates, forecast_input_horizon, integer(1))
  at <- which(!is.na(values))[1L]
  if (is.na(at)) {
    stop("Could not recover the saved SS3 Nforecastyrs needed to preserve the fitted parameter schema.")
  }
  native <- values[[at]]
  list(requested_horizon = requested_horizon, saved_parameter_schema_horizon = native,
    model_horizon = max(requested_horizon, native), source = basename(candidates[[at]]))
}

# Add starting values only for years absent from the source parameter file.
# Confirm the native saved forecast tail follows the fitted SR autocorrelation
# before using its conditional mean for the new forecast-only entries.
forecast_extend_recruitment_parameters <- function(parameter_lines, report_file, fitted_years, model_years) {
  empty <- list(lines = parameter_lines, values = numeric())
  if (model_years <= fitted_years) return(empty)
  block <- grep("^\\s*#\\s*Fcast_recruitments\\s*:", parameter_lines)
  if (!length(block)) return(empty)
  if (length(block) != 1L) stop("Ambiguous forecast recruitment parameter block.")
  end <- which(seq_along(parameter_lines) > block & grepl("^\\s*#", parameter_lines))[1L] - 1L
  if (is.na(end)) end <- length(parameter_lines)
  if (end <= block) return(empty)
  saved <- scan(text = parameter_lines[seq.int(block + 1L, end)], quiet = TRUE)
  if (!length(saved)) return(empty)
  terminal <- tail(saved, fitted_years)
  if (length(terminal) != fitted_years || any(!is.finite(terminal)))
    stop("Cannot verify the fitted forecast recruitment layout for horizon extension.")
  rho <- 0
  if (any(terminal != 0)) {
    report <- readLines(report_file, warn = FALSE)
    row <- grep("^\\s*#\\s*[0-9]+\\s+SR_autocorr\\s+[-+.0-9]", report, value = TRUE)
    if (length(row) != 1L)
      stop("Cannot map the fitted SR_autocorr parameter for forecast extension.")
    index <- sub("^\\s*#\\s*([0-9]+)\\s+.*$", "\\1", row)
    rho_at <- match(paste0("# SRparm[", index, "]:"), trimws(parameter_lines))
    if (is.na(rho_at)) stop("Missing fitted SR_autocorr in the saved parameter file.")
    rho <- scan(text = parameter_lines[[rho_at + 1L]], quiet = TRUE)
    if (length(rho) != 1L || !is.finite(rho) || abs(rho) > 1 ||
        length(terminal) < 2L ||
        any(abs(terminal[-1L] - rho * head(terminal, -1L)) >
          1e-10 * pmax(1, abs(terminal[-1L]))))
      stop("The native forecast recruitment tail does not verify the supported conditional continuation.")
  }
  added <- tail(terminal, 1L) * rho ^ seq_len(model_years - fitted_years)
  list(lines = append(parameter_lines, paste(sprintf("%.17g", added), collapse = " "), after = end),
    values = added, fitted_entries = length(saved), rho = rho)
}

forecast_stage_key <- function(source, par, exe, input) {
  starter <- forecast_effective_starter(source)$path
  x <- trimws(sub("#.*", "", readLines(starter, warn = FALSE)))
  files <- c(starter, file.path(source, c(x[nzchar(x)][1:2], "Report.sso")), par, exe, input)
  wt <- file.path(source, "wtatage.ss")
  if (file.exists(wt)) files <- c(files, wt)
  if (!all(file.exists(files))) stop("Missing replay source input.")
  horizon <- forecast_input_horizon(input)
  schema <- forecast_parameter_schema_horizon(source, horizon)
  key <- if (horizon > schema$saved_parameter_schema_horizon)
    "fixed-jitter0-maxfn0-extended-v1" else "fixed-jitter0-maxfn0-v1"
  c(key, unname(tools::md5sum(files)))
}

# SS3 profiles the base Q for fleets with Float=1 even in a zero-evaluation
# replay. Only a fixed-phase base Q mapped by the native control echo qualifies.
forecast_profiled_q <- function(path) {
  if (!file.exists(path)) return(character())
  x <- readLines(path, warn = FALSE)
  setup <- grep("^\\s*#_Q_setup\\b", x, perl = TRUE)
  params <- grep("^\\s*#_Q_parameters\\b", x, perl = TRUE)
  if (length(setup) != 1L || length(params) != 1L || setup >= params) return(character())
  rows <- function(z) z[grepl("^\\s*[-+.0-9]+\\s", z)]
  fields <- function(z) strsplit(trimws(sub("#.*$", "", z)), "\\s+")[[1L]]
  setup_rows <- lapply(rows(x[seq.int(setup + 1L, params - 1L)]), fields)
  floating <- vapply(Filter(function(z) length(z) == 6L &&
    grepl("^[1-9][0-9]*$", z[1L]) && identical(z[6L], "1"), setup_rows), "[", "", 1L)
  if (!length(floating)) return(character())
  tail_rows <- x[seq.int(params + 1L, length(x))]
  start <- which(grepl("^\\s*[-+.0-9]+\\s", tail_rows))[1L]
  if (is.na(start)) return(character())
  stop_at <- which(seq_along(tail_rows) > start & grepl("^\\s*#", tail_rows))[1L]
  if (is.na(stop_at)) return(character())
  q_rows <- rows(tail_rows[seq.int(start, stop_at - 1L)])
  out <- character()
  for (i in seq_along(q_rows)) {
    label <- trimws(sub("^[^#]*#", "", q_rows[i]))
    if (!grepl("^LnQ_base_.*\\([0-9]+\\)$", label)) next
    fleet <- sub("^.*\\(([0-9]+)\\)$", "\\1", label)
    v <- fields(q_rows[i])
    if (fleet %in% floating && length(v) >= 7L && as.numeric(v[7L]) < 0)
      out[paste0("Q_parm[", i, "]")] <- label
  }
  out
}

forecast_compare_replay_parameters <- function(before, after, source_q, replay_q) {
  parse <- function(lines) {
    labels <- grep("^\\s*#", lines)
    if (!length(labels)) stop("Missing named blocks in SS3 fitted parameter file.")
    ends <- c(labels[-1L] - 1L, length(lines))
    keys <- trimws(sub(":\\s*$", "", sub("^\\s*#\\s*", "", lines[labels])))
    values <- lapply(seq_along(labels), function(i) {
      if (labels[i] == ends[i]) return(numeric())
      scan(text = paste(lines[seq.int(labels[i] + 1L, ends[i])], collapse = "\n"),
           quiet = TRUE, comment.char = "#")
    })
    list(keys = keys, sizes = lengths(values), values = unlist(values, use.names = FALSE))
  }
  a <- parse(before)
  b <- parse(after)
  if (!identical(a$keys, b$keys) || !identical(a$sizes, b$sizes) ||
      !length(a$values) || any(!is.finite(c(a$values, b$values))))
    stop("SS3 replay changed the fitted parameter layout or returned non-finite values.")
  parameter <- rep(a$keys, a$sizes)
  delta <- abs(a$values - b$values)
  q_source <- unname(source_q[parameter])
  q_replay <- unname(replay_q[parameter])
  profiled <- !is.na(q_source) & !is.na(q_replay) & q_source == q_replay &
    (seq_along(parameter) %in% (cumsum(a$sizes) - a$sizes + 1L)[a$sizes == 1L])
  within_strict <- delta <= 1e-10 * pmax(1, abs(a$values))
  # A separate absolute bound applies only to proven, analytically profiled log Q.
  ok <- within_strict | (profiled & delta <= sqrt(.Machine$double.eps))
  data.frame(parameter = parameter, index = sequence(a$sizes), fitted = a$values,
    replay = b$values, abs_delta = delta, profiled_q = ifelse(profiled, q_source, NA_character_),
    within_strict = within_strict, accepted = ok)
}

forecast_stage_valid <- function(dir, source, par, exe, input) {
  f <- file.path(dir, "verified-stage.rds")
  if (!file.exists(f)) return(FALSE)
  proof <- tryCatch(readRDS(f), error = function(e) NULL)
  !is.null(proof) && identical(proof$key, forecast_stage_key(source, par, exe, input)) &&
    identical(unname(proof$outputs), unname(tools::md5sum(file.path(dir, names(proof$outputs)))))
}

forecast_prepare_run_dir <- function(source_dir, run_dir, forecast_file,
                                     parameter_file = NULL, fixed_parameters = FALSE,
                                     executable = NULL, fitted_control_file = NULL) {
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
  if (is.null(parameter_file) || !file.exists(parameter_file)) stop("A fitted parameter file is required.")
  forecast_validate_parameter_provenance(parameter_file, file.path(source_dir, "Report.sso"))
  starter_resolution <- forecast_effective_starter(source_dir)
  starter_file <- starter_resolution$path
  starter <- readLines(starter_file, warn = FALSE)
  dat_line <- grep("#_datfile\\b", starter, ignore.case = TRUE, perl = TRUE)
  ctl_line <- grep("#_ctlfile\\b", starter, ignore.case = TRUE, perl = TRUE)
  first_token <- function(line) strsplit(trimws(sub("#.*$", "", line)), "\\s+")[[1L]][1L]
  if (length(dat_line) == 1L && length(ctl_line) == 1L) {
    dat <- first_token(starter[[dat_line]])
    ctl <- first_token(starter[[ctl_line]])
  } else {
    parsed_starter <- tryCatch(r4ss::SS_readstarter(file = starter_file, verbose = FALSE),
      error = function(e) NULL)
    dat <- if (!is.null(parsed_starter$datfile)) as.character(parsed_starter$datfile[[1L]]) else NA_character_
    ctl <- if (!is.null(parsed_starter$ctlfile)) as.character(parsed_starter$ctlfile[[1L]]) else NA_character_
    if (is.na(dat) || !nzchar(dat) || is.na(ctl) || !nzchar(ctl)) {
      setup <- grep("setup of", starter, ignore.case = TRUE)[1L]
      if (is.na(setup)) stop("Could not locate the model data/control entries in starter.ss.")
      input_names <- vapply(starter[seq.int(setup + 1L, min(setup + 2L, length(starter)))], first_token, character(1))
      dat <- input_names[1L]
      ctl <- input_names[2L]
    }
  }
  names <- c(dat, ctl, "wtatage.ss")
  for (nm in names) {
    src <- file.path(source_dir, nm)
    if (file.exists(src)) file.copy(src, file.path(run_dir, nm), overwrite = TRUE)
  }
  if (!file.copy(starter_file, file.path(run_dir, "starter.ss"), overwrite = TRUE))
    stop("Could not stage the resolved effective starter file.")
  if (!is.null(fitted_control_file) &&
      !identical(unname(tools::md5sum(fitted_control_file)), unname(tools::md5sum(file.path(source_dir, ctl)))))
    stop("Use the original assessment control for parameter replay. Remove the conflicting fitted_control_file override.")
  exe_source <- if (!is.null(executable)) executable else file.path(source_dir, "ss3.exe")
  if (!file.exists(exe_source)) stop("The configured SS3 executable is unavailable: ", exe_source)
  if (!all(file.exists(file.path(run_dir, c(dat, ctl)))) ||
      !all(file.copy(c(exe_source, forecast_file, parameter_file),
        file.path(run_dir, c("ss3.exe", "forecast.ss", "ss3.par")), overwrite = TRUE)))
    stop("Incomplete isolated SS3 stage.")
  sp <- file.path(run_dir, "starter.ss")
  lines <- readLines(sp, warn = FALSE)
  idx <- grep("^[[:space:]]*[^#[:space:]]", lines)
  init <- grep("init_values_src|use ss3?\\.par", lines, ignore.case = TRUE, perl = TRUE)
  jitter <- grep("jitter", lines, ignore.case = TRUE)
  init <- intersect(init, idx); jitter <- intersect(jitter, idx)
  if (length(init) != 1L || length(jitter) != 1L) stop("Cannot identify unique starter initialization and jitter switches.")
  lines[c(init,jitter)] <- mapply(function(line, value) sub("^\\s*[-+.0-9eE]+", value, line),
    lines[c(init,jitter)], c("1","0"), USE.NAMES = FALSE)
  writeLines(lines, sp, useBytes = TRUE)
  fixed_parameters <- TRUE
  report_file <- file.path(source_dir, "Report.sso")
  horizon <- forecast_input_horizon(forecast_file)
  schema <- forecast_parameter_schema_horizon(source_dir, horizon)
  staged_par <- file.path(run_dir, "ss3.par")
  extension <- forecast_extend_recruitment_parameters(readLines(parameter_file, warn = FALSE),
    report_file, schema$saved_parameter_schema_horizon, horizon)
  if (length(extension$values)) {
    writeLines(extension$lines, staged_par, useBytes = TRUE)
    utils::write.csv(data.frame(
      block = "Fcast_recruitments",
      index = extension$fitted_entries + seq_along(extension$values),
      added_forecast_year_offset = schema$saved_parameter_schema_horizon + seq_along(extension$values),
      initial_log_deviation = extension$values, fitted_rho = extension$rho),
      file.path(run_dir, "forecast-recruitment-initialisation.csv"), row.names = FALSE)
  }
  saveRDS(list(par = extension$lines[-1L],
    staged_parameter_hash = unname(tools::md5sum(staged_par)),
    version = readLines(file.path(source_dir,"Report.sso"), n = 1L, warn = FALSE),
    profiled_q = forecast_profiled_q(file.path(source_dir, "control.ss_new")),
    key = forecast_stage_key(source_dir, parameter_file, exe_source, forecast_file)),
    file.path(run_dir, "fixed-input.rds"))
  utils::write.csv(data.frame(
    source_starter = normalizePath(starter_file, winslash = "/"),
    starter_selection = starter_resolution$kind,
    ss3_version = starter_resolution$ss3_version %||% NA_character_,
    staged_data = dat, staged_control = ctl,
    parameter_file = if (is.null(parameter_file)) NA_character_ else normalizePath(parameter_file, winslash = "/"),
    executable = normalizePath(exe_source, winslash = "/"),
    fixed_parameters = isTRUE(fixed_parameters), stringsAsFactors = FALSE
  ), file.path(run_dir, "forecast-stage-provenance.csv"), row.names = FALSE)
  invisible(run_dir)
}

forecast_execute_ss3 <- function(run_dir, hessian = FALSE) {
  exe <- file.path(run_dir, "ss3.exe")
  if (!file.exists(exe)) stop("Saved SS3 executable is unavailable in the isolated run directory.")
  old <- setwd(run_dir)
  on.exit(setwd(old), add = TRUE)
  proof <- readRDS("fixed-input.rds")
  if (!identical(unname(tools::md5sum("ss3.par")), proof$staged_parameter_hash %||% proof$key[6L]))
    stop("Verified staged parameter input changed before SS3 launch.")
  args <- c("-maxfn", "0", if (!isTRUE(hessian)) "-nohess")
  started <- proc.time()[["elapsed"]]
  started_at <- Sys.time()
  status <- system2(exe, args = args, stdout = "stockpilot-forecast-console.txt",
                    stderr = "stockpilot-forecast-console.err", wait = TRUE)
  elapsed <- unname(proc.time()[["elapsed"]] - started)
  utils::write.csv(data.frame(component = "ss3_executable_subprocess", item = basename(run_dir),
    status = if (identical(status, 0L)) "completed" else "failed", seconds = elapsed,
    worker_pid = Sys.getpid(),
    started_utc = format(started_at, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
    finished_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
    detail = "Wall time inside system2(wait=TRUE); excludes R file preparation and subsequent parsing."),
    "ss3-subprocess-timing.csv", row.names = FALSE)
  if (!identical(status, 0L) || !file.exists("Forecast-report.sso")) {
    stop("Isolated native SS3 forecast failed; inspect stockpilot-forecast-console.txt.")
  }
  header <- readLines("Report.sso", n = 30L, warn = FALSE)
  if (!any(grepl("Start_parm_values_from_SS3?\\.PAR", header, ignore.case = TRUE)) ||
      !identical(sub(";.*", "", header[1L]), sub(";.*", "", proof$version)))
    stop("SS3 version or parameter initialization could not be verified.")
  checks <- forecast_compare_replay_parameters(proof$par,
    readLines("ss3.par", warn = FALSE)[-1L], proof$profiled_q,
    forecast_profiled_q("control.ss_new"))
  utils::write.csv(checks[checks$abs_delta > 0, , drop = FALSE],
    "parameter-replay-check.csv", row.names = FALSE)
  if (any(!checks$accepted)) {
    first <- checks[which(!checks$accepted)[1L], ]
    stop("SS3 changed a protected parameter during fixed replay: ", first$parameter,
      "[", first$index, "] (absolute delta ", format(first$abs_delta, digits = 12),
      "). See parameter-replay-check.csv.")
  }
  files <- c("Report.sso", "Forecast-report.sso", "forecast.ss", "ss3.par", if (hessian) "covar.sso")
  if (!all(file.exists(files))) stop("Missing SS3 replay outputs.")
  saveRDS(list(key = proof$key, args = args, outputs = tools::md5sum(files),
    max_parameter_delta = max(checks$abs_delta), profiled_q = checks$profiled_q[!checks$within_strict]), "verified-stage.rds")
  invisible(list(status = status, elapsed_seconds = elapsed, worker_pid = Sys.getpid()))
}

forecast_execute_ss3_scenarios <- function(run_dirs, workers = 2L, hessian = TRUE) {
  workers <- as.integer(workers)
  if (length(workers) != 1L || is.na(workers) || workers < 1L)
    stop("forecast workers must be a positive integer.")
  run_dirs <- normalizePath(run_dirs, winslash = "/", mustWork = TRUE)
  if (!length(run_dirs) || anyDuplicated(tolower(run_dirs)))
    stop("Forecast scenario directories must be non-empty and unique.")
  for (run_dir in run_dirs) {
    if (!file.exists(file.path(run_dir, "ss3.exe")) ||
        !file.exists(file.path(run_dir, "forecast.ss")))
      stop("Each isolated forecast directory must contain ss3.exe and forecast.ss: ", run_dir)
  }
  actual_workers <- min(workers, length(run_dirs))
  started <- proc.time()[["elapsed"]]
  if (actual_workers <= 1L) {
    results <- lapply(run_dirs, forecast_execute_ss3, hessian = hessian)
  } else {
    cluster <- parallel::makeCluster(actual_workers)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    library_paths <- .libPaths()
    source_path <- normalizePath("ss3-wise/forecast/R/forecast_scenarios.R",
      winslash = "/", mustWork = TRUE)
    parallel::clusterCall(cluster, function(paths, source_file) {
      .libPaths(paths)
      sys.source(source_file, envir = .GlobalEnv)
      TRUE
    }, library_paths, source_path)
    results <- parallel::parLapply(cluster, run_dirs,
      function(run_dir, hessian) forecast_execute_ss3(run_dir, hessian = hessian),
      hessian = hessian)
  }
  list(results = results, workers_requested = workers,
    workers_used = actual_workers,
    elapsed_seconds = unname(proc.time()[["elapsed"]] - started))
}

# Rebase saved joint draws without resampling or changing any absolute quantity.
forecast_apply_fixed_references <- function(mv, fixed_references) {
  for (field in names(fixed_references)) {
    settings <- switch(field, Ftgt = c("F", "harvest", "F/Ftgt", "regulated_F30"),
      Btgt = c("SSB", "stock", "B/Btgt", "regulated_B30"))
    value <- fixed_references[[field]]
    if (length(settings) != 4L || length(value) != 1L || !is.finite(value) || value <= 0 ||
        is.null(mv$refpts.iter) || !field %in% rownames(mv$refpts.iter))
      stop("Cannot apply fixed regulated forecast reference: ", field)
    mv$refpts[field] <- value
    mv$refpts.iter[field, ] <- value
    mv$kb[[settings[2L]]] <- mv$kb[[settings[1L]]] / value
    mv$mle[[settings[2L]]] <- mv$mle[[settings[1L]]] / value
    mv$flqs[[settings[3L]]] <- mv$flqs[[settings[1L]]] / value
    mv$basis[[if (field == "Ftgt") "F" else "B"]] <- settings[4L]
  }
  if (length(fixed_references)) {
    attr(mv$flqs, "basis") <- mv$basis
    mv$fixed_references <- names(fixed_references)
  }
  mv
}

forecast_mvn_scenario_stocks <- function(scenario_reports, simulations = 1000L,
                                         seed = 1L, F_reference = "MSY",
                                         years = NULL, fixed_references = list()) {
  if (!requireNamespace("ss3diags2", quietly = TRUE) ||
      !requireNamespace("FLCore", quietly = TRUE)) {
    stop("ss3diags2 and FLCore are required for stochastic forecast draws.")
  }
  if (!length(scenario_reports) || is.null(names(scenario_reports)) ||
      any(!nzchar(names(scenario_reports)))) {
    stop("Stochastic forecast reports must be a named list of scenarios.")
  }
  simulations <- as.integer(simulations)
  seed <- as.integer(seed)
  if (length(simulations) != 1L || is.na(simulations) || simulations < 2L ||
      length(seed) != 1L || is.na(seed)) stop("Simulation count and seed must be valid integers.")
  if (!identical(F_reference, "MSY") && !identical(F_reference, "Btgt") &&
      !identical(F_reference, "SPR") && !identical(F_reference, "F01")) {
    stop("F_reference must be one of the ss3diags2 bases: MSY, Btgt, SPR, F01.")
  }
  out <- lapply(names(scenario_reports), function(nm) {
    report <- scenario_reports[[nm]]
    if (is.null(report$CoVar) || !nrow(report$CoVar)) {
      stop("Scenario ", nm, " has no SS3 covariance; read a Hessian-enabled run with covar=TRUE.")
    }
    mv <- ss3diags2::ss3mvln(
      report, mc = simulations, method = "joint", Fref = F_reference,
      years = years, fwd = TRUE, seed = seed
    )
    if (length(fixed_references)) mv <- forecast_apply_fixed_references(mv, fixed_references)
    stk <- ss3diags2::ss3stk(mv, output = "iters", name = nm)
    attr(stk, "endyr") <- report$endyr
    list(mvln = mv, stock = stk)
  })
  names(out) <- names(scenario_reports)
  stocks <- FLCore::FLStocks(lapply(out, `[[`, "stock"))
  attr(stocks, "endyr") <- scenario_reports[[1L]]$endyr
  attr(stocks, "seed") <- seed
  attr(stocks, "simulations") <- simulations
  list(stocks = stocks, mvln = lapply(out, `[[`, "mvln"), seed = seed,
       simulations = simulations, method = "ss3diags2 joint MVLN")
}

forecast_mvn_probability_table <- function(stocks, years, btrigger = 1) {
  if (!requireNamespace("ss3diags2", quietly = TRUE)) stop("Package ss3diags2 is required.")
  ss3diags2::ss3_fwdprobs(stocks, years = years, btrigger = btrigger, long = TRUE)
}

# Calculate risk directly from the paired MVLN iterations. Biomass thresholds
# use each iteration's own equilibrium B0 when that basis is selected.
forecast_mvn_configured_risk <- function(stochastic, reports, years,
                                         biomass_basis = "equilibrium_B0",
                                         blim_fraction = 0.15,
                                         btarget_fraction = 0.30,
                                         dynamic_B0_years = 3L,
                                         regulated_B0 = NULL,
                                         explicit_Blim = NULL,
                                         explicit_Btarget = NULL,
                                         f_reference_label = "selected F reference") {
  biomass_basis <- match.arg(biomass_basis, c("equilibrium_B0", "dynamic_B0",
    "regulated_dynamic_B0", "explicit"))
  if (!is.numeric(blim_fraction) || length(blim_fraction) != 1L || !is.finite(blim_fraction) || blim_fraction <= 0 ||
      !is.numeric(btarget_fraction) || length(btarget_fraction) != 1L || !is.finite(btarget_fraction) || btarget_fraction <= 0)
    stop("Blim and Btarget fractions must be positive finite scalars.")
  if (biomass_basis == "explicit" && (is.null(explicit_Blim) || is.null(explicit_Btarget) ||
      !is.finite(explicit_Blim) || !is.finite(explicit_Btarget) || explicit_Blim <= 0 || explicit_Btarget <= 0))
    stop("Explicit biomass basis requires positive explicit_Blim and explicit_Btarget values.")
  if (biomass_basis == "regulated_dynamic_B0" && (is.null(regulated_B0) ||
      length(regulated_B0) != 1L || !is.finite(regulated_B0) || regulated_B0 <= 0))
    stop("regulated_dynamic_B0 requires a positive saved Regulated Dynamic B0 value.")
  if (length(reports) != length(stochastic$mvln)) stop("A saved assessment report is required for every stochastic scenario.")
  rows <- list(); k <- 0L
  for (scenario in names(stochastic$mvln)) {
    mv <- stochastic$mvln[[scenario]]
    kb <- as.data.frame(mv$kb)
    if (!all(c("year", "iter", "SSB", "harvest") %in% names(kb))) stop("MVLN draws lack year, iteration, SSB, or F/reference fields.")
    b0 <- NULL; b0_source <- biomass_basis
    if (biomass_basis == "equilibrium_B0") {
      rp <- mv$refpts.iter
      if (is.null(rp) || !"B0" %in% rownames(rp)) stop("Joint MVLN equilibrium B0 draws are unavailable.")
      b0 <- as.numeric(rp["B0", ])
      names(b0) <- colnames(rp)
    } else if (biomass_basis == "dynamic_B0") {
      n_years <- as.integer(dynamic_B0_years)
      if (length(n_years) != 1L || is.na(n_years) || n_years < 1L) stop("dynamic_B0_years must be a positive integer.")
      dyn <- reports[[scenario]]$Dynamic_Bzero
      if (is.null(dyn) || !all(c("Yr", "SSB_nofishing") %in% names(dyn))) stop("Saved Dynamic_Bzero values are unavailable for scenario ", scenario, ".")
      fitted <- dyn[dyn$Yr <= reports[[scenario]]$endyr & is.finite(dyn$SSB_nofishing), , drop = FALSE]
      fitted <- fitted[order(fitted$Yr), , drop = FALSE]
      if (nrow(fitted) < n_years) stop("Not enough fitted years to calculate the requested dynamic B0.")
      b0 <- mean(tail(fitted$SSB_nofishing, n_years))
    } else if (biomass_basis == "regulated_dynamic_B0") {
      b0 <- as.numeric(regulated_B0)
    }
    for (yr in years) {
      d <- kb[kb$year == as.integer(yr), , drop = FALSE]
      if (!nrow(d)) next
      if (anyDuplicated(d$iter)) stop("MVLN year/iteration rows are not unique for ", scenario, " / ", yr, ".")
      if (biomass_basis == "equilibrium_B0") {
        aligned_b0 <- b0[match(as.character(d$iter), names(b0))]
        if (anyNA(aligned_b0)) stop("Could not align stochastic SSB and B0 iterations for ", scenario, " / ", yr, ".")
        b0_limits <- as.numeric(stats::quantile(aligned_b0, c(0.025, 0.5, 0.975), na.rm = TRUE, names = FALSE, type = 8))
        lim <- blim_fraction * aligned_b0
        target <- btarget_fraction * aligned_b0
        lim_label <- paste0("Blim = ", 100 * blim_fraction, "% of equilibrium B0; joint draw")
        target_label <- paste0("Btarget = ", 100 * btarget_fraction, "% of equilibrium B0; joint draw")
      } else if (biomass_basis == "dynamic_B0") {
        b0_limits <- rep(b0, 3L)
        lim <- rep(blim_fraction * b0, nrow(d)); target <- rep(btarget_fraction * b0, nrow(d))
        lim_label <- paste0("Blim = ", 100 * blim_fraction, "% of dynamic B0 (fixed; mean last ", dynamic_B0_years, " fitted years)")
        target_label <- paste0("Btarget = ", 100 * btarget_fraction, "% of dynamic B0 (fixed; mean last ", dynamic_B0_years, " fitted years)")
      } else if (biomass_basis == "regulated_dynamic_B0") {
        b0_limits <- rep(b0, 3L)
        lim <- rep(blim_fraction * b0, nrow(d)); target <- rep(btarget_fraction * b0, nrow(d))
        lim_label <- paste0("Blim = ", 100 * blim_fraction,
          "% of Regulated Dynamic B0 (experimental; fixed threshold)")
        target_label <- paste0("Btarget = ", 100 * btarget_fraction,
          "% of Regulated Dynamic B0 (experimental; fixed threshold)")
      } else {
        b0_limits <- rep(NA_real_, 3L)
        lim <- rep(explicit_Blim, nrow(d)); target <- rep(explicit_Btarget, nrow(d))
        lim_label <- "Explicit fixed Blim"; target_label <- "Explicit fixed Btarget"
      }
      k <- k + 1L
      rows[[k]] <- data.frame(scenario = scenario, year = as.integer(yr),
        p_ssb_below_blim = mean(d$SSB < lim, na.rm = TRUE),
        p_ssb_above_btarget = mean(d$SSB > target, na.rm = TRUE),
        p_f_above_reference = mean(d$harvest > 1, na.rm = TRUE),
        Blim_value_median = stats::median(lim, na.rm = TRUE),
        Btarget_value_median = stats::median(target, na.rm = TRUE),
        B0_reference_lower = b0_limits[1], B0_reference_median = b0_limits[2],
        B0_reference_upper = b0_limits[3],
        biomass_basis = biomass_basis, Blim_definition = lim_label,
        Btarget_definition = target_label, F_reference = f_reference_label,
        F_reference_treatment = if ("Ftgt" %in% mv$fixed_references)
          "Fixed regulated F30; uncertainty in the reference is not propagated" else
          "Selected F reference is paired through MVLN harvest ratio; threshold is harvest > 1",
        stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  out$P_SSB_below_Blim_percent <- 100 * out$p_ssb_below_blim
  out$P_SSB_above_Btarget_percent <- 100 * out$p_ssb_above_btarget
  out$P_F_above_reference_percent <- 100 * out$p_f_above_reference
  long <- rbind(
    data.frame(scenario = out$scenario, year = out$year, risk = out$p_ssb_below_blim, event = "SSB below Blim"),
    data.frame(scenario = out$scenario, year = out$year, risk = out$p_ssb_above_btarget, event = "SSB above Btarget"),
    data.frame(scenario = out$scenario, year = out$year, risk = out$p_f_above_reference, event = "F above selected reference")
  )
  long$risk_percent <- 100 * long$risk
  attr(long, "configuration_results") <- out
  long
}

forecast_mvn_risk_data <- function(probabilities, btrigger = 1) {
  if (!is.data.frame(probabilities) || !nrow(probabilities)) return(data.frame())
  rows <- list(
    data.frame(scenario = probabilities$scenario, year = probabilities$year,
      risk = 1 - probabilities[["SSB>Btgt"]], event = "SSB below selected biomass target"),
    data.frame(scenario = probabilities$scenario, year = probabilities$year,
      risk = 1 - probabilities[["F<Ftgt"]], event = "F above selected fishing mortality target")
  )
  if ("SSB>Blim" %in% names(probabilities) && any(is.finite(probabilities[["SSB>Blim"]]))) {
    rows[[length(rows) + 1L]] <- data.frame(scenario = probabilities$scenario,
      year = probabilities$year, risk = 1 - probabilities[["SSB>Blim"]],
      event = "SSB below Blim")
  }
  if (is.finite(btrigger) && btrigger > 0 && abs(btrigger - 1) > 1e-8 &&
      "SSB>Btrigger" %in% names(probabilities) && any(is.finite(probabilities[["SSB>Btrigger"]]))) {
    rows[[length(rows) + 1L]] <- data.frame(scenario = probabilities$scenario,
      year = probabilities$year, risk = 1 - probabilities[["SSB>Btrigger"]],
      event = paste0("SSB below Btrigger (", format(btrigger), " × Btgt)"))
  }
  out <- do.call(rbind, rows)
  out <- out[is.finite(out$risk), , drop = FALSE]
  out$risk_percent <- 100 * out$risk
  out
}

forecast_mvn_risk_plot <- function(risk_data, scenario_colours, scenario_labels = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Package ggplot2 is required.")
  if (!nrow(risk_data)) return(NULL)
  if (is.null(scenario_labels)) scenario_labels <- stats::setNames(names(scenario_colours), names(scenario_colours))
  risk_data$scenario_label <- unname(scenario_labels[risk_data$scenario])
  risk_data$scenario_label <- factor(risk_data$scenario_label, levels = unname(scenario_labels))
  scenario_colours <- stats::setNames(unname(scenario_colours[names(scenario_labels)]),
    unname(scenario_labels[names(scenario_colours)]))
  details <- attr(risk_data, "configuration_results")
  threshold_caption <- if (is.data.frame(details) && nrow(details)) {
    paste(unique(c(details$Blim_definition, details$Btarget_definition)), collapse = "; ")
  } else "Configured biomass thresholds"
  subtitle_text <- paste0(threshold_caption,
    ". Paired MVLN iterations; no process-error or implementation-error draws.")
  ggplot2::ggplot(risk_data, ggplot2::aes(x = year, y = risk_percent,
    colour = scenario_label, group = scenario_label)) +
    ggplot2::geom_line(linewidth = 0.65) + ggplot2::geom_point(size = 1.5) +
    ggplot2::facet_wrap(~event, ncol = 1) +
    ggplot2::scale_colour_manual(values = scenario_colours, name = "F scenario") +
    ggplot2::scale_x_continuous(breaks = sort(unique(risk_data$year))) +
    ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
    ggplot2::labs(x = "Forecast year", y = "Simulation probability (%)",
      subtitle = paste(strwrap(subtitle_text, width = 95), collapse = "\n")) +
    ss3_forecast_theme()
}

forecast_mvn_trajectory_figures <- function(stochastic, start_year, end_year,
                                            intermediate_year, reference_F_label,
                                            reference_SSB_label, f_units,
                                            ssb_units, catch_units,
                                            recruitment_units,
                                            recruitment_scale = 1,
                                            probs = c(0.025, 0.975)) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Package ggplot2 is required.")
  stocks <- stochastic$stocks
  palette <- forecast_scenario_palette(names(stocks))
  draw_probs <- c(probs[1], 0.25, 0.5, 0.75, probs[2])
  absolute <- ss3diags2::ss3plot_fwd(
    stocks, type = c("SSB", "Rec", "F", "Catch"), start = start_year,
    end = end_year, ci = TRUE, colours = palette, refnames = character(),
    probs = draw_probs, ncol = 2, text = FALSE
  )
  if (recruitment_scale != 1) {
    scale_layer <- function(d) {
      if (is.data.frame(d) && "quant" %in% names(d)) {
        idx <- as.character(d$quant) == "Rec"
        for (nm in intersect(c("est", "lci", "uci", "lo1", "hi1"), names(d)))
          d[[nm]][idx] <- d[[nm]][idx] / recruitment_scale
      }
      d
    }
    absolute$data <- scale_layer(absolute$data)
    for (i in seq_along(absolute$layers)) {
      if (is.data.frame(absolute$layers[[i]]$data)) absolute$layers[[i]]$data <- scale_layer(absolute$layers[[i]]$data)
    }
  }
  absolute$facet$params$labeller <- ggplot2::as_labeller(c(
    SSB = paste0("SSB (", ssb_units, ")"),
    Rec = paste0("Recruitment (", recruitment_units, ")"),
    F = paste0("Reported F (", f_units, ")"),
    Catch = paste0("Catch (", catch_units, ")")
  ))
  absolute <- absolute +
    ggplot2::geom_vline(ggplot2::aes(xintercept = intermediate_year,
      linetype = "Fixed-catch intermediate year"), colour = "#B7791F", linewidth = 0.55) +
    ggplot2::scale_linetype_manual(name = NULL,
      values = c("Fixed-catch intermediate year" = 2)) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 4, byrow = TRUE),
      linetype = ggplot2::guide_legend(order = 2,
        override.aes = list(colour = "#B7791F"))) +
    ggplot2::labs(subtitle = paste0("Black: fitted history; coloured: stochastic scenario medians; shaded: central ",
      round(100 * (probs[2] - probs[1])), "% MVLN intervals; amber: fixed-catch ", intermediate_year, "."))
  relative <- ss3diags2::ss3plot_fwd(
    stocks, type = c("B/Btgt", "F/Ftgt"), start = start_year,
    end = end_year, ci = TRUE, colours = palette, refnames = character(),
    probs = draw_probs, ncol = 1, text = FALSE
  )
  relative$facet$params$labeller <- ggplot2::as_labeller(c(
    `B/Btgt` = paste0("SSB / ", reference_SSB_label),
    `F/Ftgt` = paste0("Reported F / ", reference_F_label)
  ))
  relative <- relative +
    ggplot2::geom_hline(yintercept = 1, colour = "grey45", linetype = 3, linewidth = 0.45) +
    ggplot2::geom_vline(ggplot2::aes(xintercept = intermediate_year,
      linetype = "Fixed-catch intermediate year"), colour = "#B7791F", linewidth = 0.55) +
    ggplot2::scale_linetype_manual(name = NULL,
      values = c("Fixed-catch intermediate year" = 2)) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 4, byrow = TRUE),
      linetype = ggplot2::guide_legend(order = 2,
        override.aes = list(colour = "#B7791F"))) +
    ggplot2::labs(subtitle = paste0("Joint MVLN scenario medians and central ",
      round(100 * (probs[2] - probs[1])), "% intervals; ratios use each draw's saved reference points."))
  list(four_panel = absolute, relative = relative)
}

forecast_scenario_palette <- function(scenario_names) {
  colours <- grDevices::hcl.colors(length(scenario_names), palette = "Viridis")
  stats::setNames(colours, scenario_names)
}

forecast_native_figures <- function(scenario_reports, historical_report, forecast_rows,
                                    reference_F, reference_SSB, reference_F_label,
                                    reference_SSB_label, start_year, end_year,
                                    intermediate_year, f_units, ssb_units,
                                    catch_units, recruitment_units,
                                    recruitment_scale = 1, scenario_labels = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Package ggplot2 is required.")
  if (!requireNamespace("FLCore", quietly = TRUE)) stop("Package FLCore is required.")
  ss3diags <- loadNamespace("ss3diags2")
  palette <- forecast_scenario_palette(names(scenario_reports))
  selected_refs <- FLCore::FLPar(c(Btgt = reference_SSB, Ftgt = reference_F))
  stocks <- ss3diags2::ss3_fwd(scenario_reports, refpts = selected_refs)
  historical <- ss3diags2::ss3_fwd(list(Assessment = historical_report),
                                   refpts = selected_refs)[[1L]]
  if (!is.finite(recruitment_scale) || recruitment_scale <= 0) stop("Recruitment display scale must be positive.")

  p_absolute <- ss3diags2::ss3plot_fwd(
    stocks, stk = historical, type = c("SSB", "Rec", "F", "Catch"),
    start = start_year, end = end_year, ci = TRUE, colours = palette,
    refnames = character(), ncol = 2, text = FALSE
  )
  if (recruitment_scale != 1) {
    scale_recruitment_layer <- function(d) {
      if (is.data.frame(d) && "quant" %in% names(d)) {
        idx <- as.character(d$quant) == "Rec"
        for (nm in intersect(c("est", "lci", "uci", "lo1", "hi1"), names(d))) {
          d[[nm]][idx] <- d[[nm]][idx] / recruitment_scale
        }
      }
      d
    }
    p_absolute$data <- scale_recruitment_layer(p_absolute$data)
    for (i in seq_along(p_absolute$layers)) {
      if (is.data.frame(p_absolute$layers[[i]]$data)) {
        p_absolute$layers[[i]]$data <- scale_recruitment_layer(p_absolute$layers[[i]]$data)
      }
    }
  }
  absolute_labels <- c(
    SSB = paste0("SSB (", ssb_units, ")"),
    Rec = paste0("Recruitment (", recruitment_units, ")"),
    F = paste0("Reported F (", f_units, ")"),
    Catch = paste0("Catch (", catch_units, ")")
  )
  p_absolute$facet$params$labeller <- ggplot2::as_labeller(absolute_labels)
  p_absolute <- p_absolute +
    ggplot2::geom_vline(xintercept = intermediate_year, colour = "#B7791F",
                        linetype = 2, linewidth = 0.55) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 4, byrow = TRUE)) +
    ggplot2::labs(subtitle = paste0(
      "Black: assessment history; coloured: deterministic scenarios; amber: fixed-catch intermediate year ",
      intermediate_year, ". Historical uncertainty shown where available."
    ))

  p_relative <- ss3diags2::ss3plot_fwd(
    stocks, stk = historical, type = c("B/Btgt", "F/Ftgt"),
    start = start_year, end = end_year, ci = TRUE, colours = palette,
    refnames = character(), ncol = 1, text = FALSE
  )
  p_relative$facet$params$labeller <- ggplot2::as_labeller(c(
    `B/Btgt` = paste0("SSB / ", reference_SSB_label),
    `F/Ftgt` = paste0("Reported F / ", reference_F_label)
  ))
  p_relative <- p_relative +
    ggplot2::geom_hline(yintercept = 1, colour = "grey45", linetype = 3,
                        linewidth = 0.45) +
    ggplot2::geom_vline(xintercept = intermediate_year, colour = "#B7791F",
                        linetype = 2, linewidth = 0.55) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 4, byrow = TRUE)) +
    ggplot2::labs(subtitle = paste0(
      "Black: assessment history; coloured: deterministic scenarios; amber: fixed-catch intermediate year ",
      intermediate_year, ". Ratios use the selected saved reference points."
    ))

  kobe <- ss3diags2::ss3plot_kobe(
    stocks[[1L]], year = intermediate_year - 1L, lag = 1, contours = FALSE,
    style = "points", labels = 0, text = FALSE
  )
  historic_F <- forecast_annual_series(historical_report)
  historic_year_col <- if ("year" %in% names(historic_F)) "year" else "Yr"
  historic_F <- historic_F[historic_F[[historic_year_col]] == intermediate_year - 1L &
    historic_F$Era == "TIME", , drop = FALSE]
  historic_SSB <- forecast_rows[forecast_rows$year == intermediate_year, , drop = FALSE]
  bridge_F <- forecast_rows[forecast_rows$year == intermediate_year, c("scenario", "ann_F"), drop = FALSE]
  bridge_SSB <- forecast_rows[forecast_rows$year == intermediate_year + 1L, c("scenario", "SpawnBio"), drop = FALSE]
  end_F <- forecast_rows[forecast_rows$year == intermediate_year + 1L,
                         c("scenario", "multiplier", "ann_F"), drop = FALSE]
  end_SSB <- forecast_rows[forecast_rows$year == intermediate_year + 2L, c("scenario", "SpawnBio"), drop = FALSE]
  if (!nrow(historic_F) || !nrow(historic_SSB) || !nrow(bridge_F) ||
      !nrow(bridge_SSB) || !nrow(end_F) || !nrow(end_SSB)) {
    stop("Forecast rows lack the years needed for the lag-one Kobe plot.")
  }
  bridge <- merge(bridge_F, bridge_SSB, by = "scenario", suffixes = c("_F", "_SSB"))
  endpoints <- merge(end_F, end_SSB, by = "scenario", suffixes = c("_F", "_SSB"))
  bridge_point <- data.frame(
    stock = mean(bridge$SpawnBio, na.rm = TRUE) / reference_SSB,
    harvest = mean(bridge$ann_F, na.rm = TRUE) / reference_F
  )
  historic_endpoint <- data.frame(
    stock = mean(historic_SSB$SpawnBio, na.rm = TRUE) / reference_SSB,
    harvest = mean(historic_F$F_std, na.rm = TRUE) / reference_F
  )
  intermediate_segment <- data.frame(
    x = historic_endpoint$stock, y = historic_endpoint$harvest,
    xend = bridge_point$stock, yend = bridge_point$harvest
  )
  if (is.null(scenario_labels)) scenario_labels <- stats::setNames(names(scenario_reports),
    vapply(strsplit(names(scenario_reports), " ", fixed = TRUE), `[`, character(1), 3L))
  label_multipliers <- suppressWarnings(as.numeric(names(scenario_labels)))
  label_index <- vapply(endpoints$multiplier, function(value) {
    which.min(abs(label_multipliers - value))
  }, integer(1))
  label_match <- abs(label_multipliers[label_index] - endpoints$multiplier) <= 1e-8
  endpoints$scenario_label <- unname(scenario_labels[label_index])
  if (any(!label_match) || anyNA(endpoints$scenario_label))
    stop("A scenario label could not be matched to the Kobe forecast rows.")
  endpoints$stock <- endpoints$SpawnBio / reference_SSB
  endpoints$harvest <- endpoints$ann_F / reference_F
  endpoints <- endpoints[order(match(endpoints$scenario_label, names(palette))), , drop = FALSE]
  segments <- data.frame(
    x = bridge_point$stock, y = bridge_point$harvest,
    xend = endpoints$stock, yend = endpoints$harvest,
    scenario_label = endpoints$scenario_label
  )
  p_kobe <- kobe +
    ggplot2::geom_segment(data = intermediate_segment, ggplot2::aes(x = x, y = y,
      xend = xend, yend = yend), inherit.aes = FALSE,
      colour = "#B7791F", linetype = 2, linewidth = 0.8, show.legend = FALSE) +
    ggplot2::geom_segment(data = segments, ggplot2::aes(x = x, y = y, xend = xend,
      yend = yend, colour = scenario_label), inherit.aes = FALSE,
      linewidth = 0.85, show.legend = TRUE) +
    ggplot2::geom_point(data = endpoints, ggplot2::aes(x = stock, y = harvest,
      colour = scenario_label), inherit.aes = FALSE, size = 2.8) +
    ggplot2::geom_point(data = bridge_point, ggplot2::aes(x = stock, y = harvest),
      inherit.aes = FALSE, shape = 23, size = 3.4, fill = "#B7791F", colour = "black") +
    ggplot2::scale_colour_manual(values = palette, name = "F scenario") +
    ggplot2::labs(
      x = paste0("SSB / ", reference_SSB_label),
      y = paste0("Reported F / ", reference_F_label),
      subtitle = paste0("Lag one year: F(y) vs SSB(y+1); amber = ", intermediate_year,
                        " bridge; colours = scenario paths.")
    )

  list(stocks = stocks, historical_stock = historical, palette = palette,
       four_panel = p_absolute, relative = p_relative, kobe = p_kobe)
}

forecast_mvn_scenario_summary <- function(stochastic, scenario_comparison,
                                          reference_SSB_label,
                                          catch_units = "tonnes",
                                          ssb_units = "tonnes",
                                          f_units = "annual rate",
                                          probs = c(0.025, 0.975),
                                          advice_year = 2027L) {
  if (!requireNamespace("data.table", quietly = TRUE)) stop("Package data.table is required.")
  if (!requireNamespace("ss3diags2", quietly = TRUE)) stop("Package ss3diags2 is required.")
  probs <- sort(as.numeric(probs))
  intermediate_year <- as.integer(advice_year) - 1L
  subsequent_year <- as.integer(advice_year) + 1L
  if (length(probs) != 2L || any(!is.finite(probs)) || probs[1] < 0 || probs[2] > 1 || probs[1] >= probs[2]) {
    stop("probs must contain two increasing probabilities between zero and one.")
  }
  mvln <- stochastic$mvln
  native <- ss3diags2::ss3_fwdtable(stochastic$stocks, year = advice_year)
  q <- function(x) as.numeric(stats::quantile(x, c(probs[1], 0.5, probs[2]),
    na.rm = TRUE, names = FALSE, type = 8))
  summaries <- lapply(names(mvln), function(nm) {
    d <- data.table::as.data.table(mvln[[nm]]$kb)
    d <- d[d$year %in% c(advice_year - 1L, advice_year, advice_year + 1L)]
    w <- data.table::dcast(d, iter ~ year, value.var = c("Catch", "F", "SSB", "stock"))
    getcol <- function(prefix, yr) w[[paste(prefix, yr, sep = "_")]]
    f <- q(getcol("F", advice_year))
    c_intermediate <- getcol("Catch", intermediate_year)
    c_advice <- getcol("Catch", advice_year)
    b_advice <- getcol("SSB", advice_year)
    b_subsequent <- getcol("SSB", subsequent_year)
    rel_subsequent <- getcol("stock", subsequent_year)
    # The intermediate year is fixed-catch and is already recorded in the
    # deterministic scenario comparison. Prefer that saved SS3 quantity over
    # the MVLN draw, which may omit the fixed-catch year in some cached bundles.
    comparison_row <- match(nm, scenario_comparison$scenario_label)
    saved_catch <- if (!is.na(comparison_row) && "catch_intermediate" %in% names(scenario_comparison)) {
      as.numeric(scenario_comparison$catch_intermediate[comparison_row])
    } else NA_real_
    catch_denominator <- if (length(saved_catch) == 1L && is.finite(saved_catch) && saved_catch > 0) {
      rep(saved_catch, length(c_advice))
    } else c_intermediate
    catch_change_result <- forecast_percent_change_checked(c_advice, catch_denominator)
    ssb_change_result <- forecast_percent_change_checked(b_subsequent, b_advice)
    data.frame(
      scenario_label = nm,
      F_median = f[2], F_lower = f[1], F_upper = f[3],
      Catch_advice = q(c_advice)[2],
      Catch_advice_lower = q(c_advice)[1], Catch_advice_upper = q(c_advice)[3],
      SSB_advice_median = q(b_advice)[2], SSB_advice_lower = q(b_advice)[1], SSB_advice_upper = q(b_advice)[3],
      SSB_subsequent_median = q(b_subsequent)[2], SSB_subsequent_lower = q(b_subsequent)[1], SSB_subsequent_upper = q(b_subsequent)[3],
      Relative_SSB_subsequent_median = q(rel_subsequent)[2],
      Relative_SSB_subsequent_lower = q(rel_subsequent)[1], Relative_SSB_subsequent_upper = q(rel_subsequent)[3],
      Catch_change_percent = q(catch_change_result$value)[2],
      Catch_change_status = if (all(catch_change_result$status == "defined")) "defined" else
        paste(unique(catch_change_result$status[catch_change_result$status != "defined"]), collapse = "; "),
      SSB_change_percent = q(ssb_change_result$value)[2],
      SSB_change_status = if (all(ssb_change_result$status == "defined")) "defined" else
        paste(unique(ssb_change_result$status[ssb_change_result$status != "defined"]), collapse = "; "),
      check.names = FALSE
    )
  })
  out <- do.call(rbind, summaries)
  out <- merge(scenario_comparison[, c("scenario", "scenario_label", "multiplier",
    "requested_reported_F", "applied_native_F_total", "realized_reported_F_advice",
    "intermediate_year", "advice_year", "subsequent_year", "catch_intermediate"),
    drop = FALSE], out, by = "scenario_label", all.y = TRUE, sort = FALSE)
  out <- out[order(out$multiplier), , drop = FALSE]
  # Retain ss3diags2's native advice summary as a separately auditable table.
  attr(out, "ss3diags2_native_table") <- as.data.frame(native)
  names(out)[names(out) == "multiplier"] <- "F_multiplier"
  names(out)[names(out) == "requested_reported_F"] <- paste0("Reported reference times apical multiplier (", f_units, ")")
  names(out)[names(out) == "applied_native_F_total"] <- "Sum of seasonal apical-F inputs (not annual F)"
  names(out)[names(out) == "realized_reported_F_advice"] <- paste0("Realized reported F ", advice_year, " (", f_units, ")")
  names(out)[names(out) == "F_median"] <- paste0("Reported F ", advice_year, " median (", f_units, ")")
  names(out)[names(out) == "F_lower"] <- paste0("Reported F ", advice_year, " lower quantile (", f_units, ")")
  names(out)[names(out) == "F_upper"] <- paste0("Reported F ", advice_year, " upper quantile (", f_units, ")")
  names(out)[names(out) == "catch_intermediate"] <- paste0("Catch ", intermediate_year, " (", catch_units, ")")
  names(out)[names(out) == "Catch_advice"] <- paste0("Catch ", advice_year, " (", catch_units, ")")
  names(out)[names(out) == "Catch_advice_lower"] <- paste0("Catch ", advice_year, " lower quantile (", catch_units, ")")
  names(out)[names(out) == "Catch_advice_upper"] <- paste0("Catch ", advice_year, " upper quantile (", catch_units, ")")
  names(out)[names(out) == "SSB_advice_median"] <- paste0("SSB ", advice_year, " median (", ssb_units, ")")
  names(out)[names(out) == "SSB_advice_lower"] <- paste0("SSB ", advice_year, " lower quantile (", ssb_units, ")")
  names(out)[names(out) == "SSB_advice_upper"] <- paste0("SSB ", advice_year, " upper quantile (", ssb_units, ")")
  names(out)[names(out) == "SSB_subsequent_median"] <- paste0("SSB ", subsequent_year, " median (", ssb_units, ")")
  names(out)[names(out) == "SSB_subsequent_lower"] <- paste0("SSB ", subsequent_year, " lower quantile (", ssb_units, ")")
  names(out)[names(out) == "SSB_subsequent_upper"] <- paste0("SSB ", subsequent_year, " upper quantile (", ssb_units, ")")
  # ss3diags2's `stock` field is SSB/Btgt and retains paired denominator draws.
  names(out)[names(out) == "Relative_SSB_subsequent_median"] <- paste0("Relative SSB ", subsequent_year, " median (SSB / assessment Btarget)")
  names(out)[names(out) == "Relative_SSB_subsequent_lower"] <- paste0("Relative SSB ", subsequent_year, " lower quantile (SSB / assessment Btarget)")
  names(out)[names(out) == "Relative_SSB_subsequent_upper"] <- paste0("Relative SSB ", subsequent_year, " upper quantile (SSB / assessment Btarget)")
  names(out)[names(out) == "Catch_change_percent"] <- paste0("Catch change ", intermediate_year, " to ", advice_year, " (%)")
  names(out)[names(out) == "SSB_change_percent"] <- paste0("SSB change ", advice_year, " to ", subsequent_year, " (%)")
  names(out)[names(out) == "Catch_change_status"] <- "Catch change status"
  names(out)[names(out) == "SSB_change_status"] <- "SSB change status"
  attr(out, "interval_probabilities") <- probs
  out
}

forecast_mvn_kobe_figure <- function(stochastic, intermediate_year,
                                     scenario_labels = NULL,
                                     reference_F_label = "selected F reference",
                                     reference_SSB_label = "assessment Btarget",
                                     probs = c(0.025, 0.975),
                                     historical_stock = NULL,
                                     reference_SSB_value = NULL,
                                     reference_F_value = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE) ||
      !requireNamespace("data.table", quietly = TRUE)) stop("ggplot2 and data.table are required.")
  stocks <- stochastic$stocks
  mvs <- stochastic$mvln
  palette <- forecast_scenario_palette(names(mvs))
  advice_year <- intermediate_year + 1L
  kobe_stock <- if (is.null(historical_stock)) stocks[[1L]] else historical_stock
  if (length(reference_SSB_value) == 1L && is.finite(reference_SSB_value) &&
      reference_SSB_value > 0 && length(reference_F_value) == 1L &&
      is.finite(reference_F_value) && reference_F_value > 0) {
    rp <- FLCore::refpts(kobe_stock)
    if (all(c("Btgt", "Ftgt") %in% rownames(rp))) {
      rp["Btgt", ] <- as.numeric(reference_SSB_value)
      rp["Ftgt", ] <- as.numeric(reference_F_value)
      FLCore::refpts(kobe_stock) <- rp
      basis <- attr(kobe_stock, "basis")
      basis$B <- reference_SSB_label
      basis$F <- reference_F_label
      attr(kobe_stock, "basis") <- basis
    }
  }
  historical_years <- suppressWarnings(as.numeric(dimnames(kobe_stock)$year))
  historical_years <- historical_years[is.finite(historical_years)]
  historical_span <- if (length(historical_years)) paste0(
    if (!is.null(historical_stock)) "Full saved assessment trajectory " else "Saved historical window ",
    min(historical_years), " to ", intermediate_year - 1L) else
      paste0("Historical path through ", intermediate_year - 1L)
  kobe <- ss3diags2::ss3plot_kobe(
    kobe_stock, year = intermediate_year - 1L, lag = 0,
    contours = c(0.5, 0.8, 0.95), style = "contours", labels = 0,
    text = FALSE
  )
  # Retain the native ss3diags2 quadrant and contour calculation, while
  # increasing only the contour stroke contrast in this StockPilot wrapper.
  contour_layers <- which(vapply(kobe$layers, function(layer) {
    inherits(layer$geom, "GeomPath") && is.null(layer$mapping$colour) &&
      is.null(layer$mapping$color)
  }, logical(1)))
  for (i in contour_layers) {
    kobe$layers[[i]]$aes_params$colour <- "#243746"
    kobe$layers[[i]]$aes_params$linewidth <- 0.95
  }
  q <- function(x) as.numeric(stats::quantile(x, probs = c(probs[1], 0.5, probs[2]),
    na.rm = TRUE, names = FALSE, type = 8))
  get_year <- function(mv, yr) data.table::as.data.table(mv$kb)[year == yr]
  bridge <- get_year(mvs[[1L]], intermediate_year)
  bridge <- data.frame(x = q(bridge$stock)[2], y = q(bridge$harvest)[2],
    xlo = q(bridge$stock)[1], xhi = q(bridge$stock)[3],
    ylo = q(bridge$harvest)[1], yhi = q(bridge$harvest)[3])
  prior <- get_year(mvs[[1L]], intermediate_year - 1L)
  prior <- data.frame(x = q(prior$stock)[2], y = q(prior$harvest)[2])
  ends <- do.call(rbind, lapply(names(mvs), function(nm) {
    d <- get_year(mvs[[nm]], advice_year)
    xx <- q(d$stock); yy <- q(d$harvest)
    data.frame(scenario = nm, xlo = xx[1], x = xx[2], xhi = xx[3],
      ylo = yy[1], y = yy[2], yhi = yy[3])
  }))
  if (is.null(scenario_labels)) scenario_labels <- stats::setNames(names(mvs), names(mvs))
  palette <- stats::setNames(unname(palette[names(mvs)]), unname(scenario_labels[names(mvs)]))
  intermediate_label <- paste0("Fixed-catch ", intermediate_year)
  palette <- c(palette, stats::setNames("#B7791F", intermediate_label))
  ends$scenario_label <- unname(scenario_labels[ends$scenario])
  if (anyNA(ends$scenario_label)) stop("Scenario labels do not match stochastic Kobe draws.")
  ends <- ends[order(match(ends$scenario, names(palette))), , drop = FALSE]
  bridge_segments <- data.frame(x = bridge$x, y = bridge$y, xend = ends$x, yend = ends$y,
    scenario_label = ends$scenario_label)
  whisker_data <- function(d, label) {
    rbind(data.frame(x = d$xlo, xend = d$xhi, y = d$y, yend = d$y,
      scenario_label = label),
      data.frame(x = d$x, xend = d$x, y = d$ylo, yend = d$yhi,
      scenario_label = label))
  }
  whiskers <- do.call(rbind, lapply(seq_len(nrow(ends)), function(i) {
    whisker_data(ends[i, , drop = FALSE], ends$scenario_label[i])
  }))
  p <- kobe +
    ggplot2::geom_segment(data = data.frame(x = prior$x, y = prior$y,
      xend = bridge$x, yend = bridge$y), ggplot2::aes(x = x, y = y,
      xend = xend, yend = yend), inherit.aes = FALSE, colour = "grey25", linewidth = 1.15) +
    ggplot2::geom_segment(data = data.frame(x = bridge$xlo, xend = bridge$xhi,
      y = bridge$y, yend = bridge$y), ggplot2::aes(x = x, y = y, xend = xend,
      yend = yend), inherit.aes = FALSE, colour = "#B7791F", linewidth = 1.2) +
    ggplot2::geom_segment(data = data.frame(x = bridge$x, xend = bridge$x,
      y = bridge$ylo, yend = bridge$yhi), ggplot2::aes(x = x, y = y, xend = xend,
      yend = yend), inherit.aes = FALSE, colour = "#B7791F", linewidth = 1.2) +
    ggplot2::geom_segment(data = bridge_segments, ggplot2::aes(x = x, y = y,
      xend = xend, yend = yend, colour = scenario_label), inherit.aes = FALSE,
      linewidth = 1.25) +
    ggplot2::geom_segment(data = whiskers, ggplot2::aes(x = x, y = y,
      xend = xend, yend = yend, colour = scenario_label), inherit.aes = FALSE,
      linewidth = 1.1) +
    ggplot2::geom_point(data = ends, ggplot2::aes(x = x, y = y,
      colour = scenario_label), inherit.aes = FALSE, size = 3.8) +
    ggplot2::geom_point(data = transform(bridge, scenario_label = intermediate_label),
      ggplot2::aes(x = x, y = y, colour = scenario_label), inherit.aes = FALSE,
      shape = 23, size = 4.5, fill = "#B7791F", colour = "#5A3A08", stroke = 1.1) +
    ggplot2::scale_colour_manual(values = palette, name = "F scenario") +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 4.5, linewidth = 1.5))) +
    ggplot2::labs(x = paste0("SSB / ", reference_SSB_label),
      y = paste0("F / ", reference_F_label),
      subtitle = paste(strwrap(paste0("Conventional same-year Kobe coordinates. ", historical_span,
        "; coloured endpoints show ", advice_year, " alternatives. Amber marks the fixed-catch ",
        intermediate_year, " year. Central ", round(100 * (probs[2] - probs[1])),
        "% intervals from paired MVLN iterations."), width = 96), collapse = "\n"))
  p <- p + ss3_forecast_theme() + ggplot2::theme(
    axis.title = ggplot2::element_text(size = 15),
    axis.text = ggplot2::element_text(size = 13),
    plot.subtitle = ggplot2::element_text(size = 14, lineheight = 1.08),
    legend.title = ggplot2::element_text(size = 16, face = "bold"),
    legend.text = ggplot2::element_text(size = 15),
    legend.key.width = grid::unit(1.35, "cm"),
    legend.key.height = grid::unit(0.8, "cm"),
    legend.spacing.x = grid::unit(0.3, "cm")
  )
  p
}

forecast_mvn_comparison_figures <- function(stochastic, scenario_comparison,
                                            reference_F, reference_SSB,
                                            reference_F_label, reference_SSB_label,
                                            intermediate_year = 2026L,
                                            catch_units = "tonnes",
                                            ssb_units = "tonnes",
                                            scenario_labels = NULL,
                                            probs = c(0.025, 0.975)) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Package ggplot2 is required.")
  mvs <- stochastic$mvln
  palette <- forecast_scenario_palette(names(mvs))
  q <- function(x) as.numeric(stats::quantile(x, probs = c(probs[1], 0.5, probs[2]),
    na.rm = TRUE, names = FALSE, type = 8))
  advice_year <- as.integer(intermediate_year) + 1L
  subsequent_year <- as.integer(intermediate_year) + 2L
  draw_row <- function(mv, year) {
    kb <- as.data.frame(mv$kb)
    year_value <- as.integer(year)
    d <- kb[kb$year == year_value, , drop = FALSE]
    f <- q(d$F); fr <- q(d$harvest); c <- q(d$Catch); b <- q(d$SSB); br <- q(d$stock)
    data.frame(F = f[2], F_lo = f[1], F_hi = f[3], F_ratio = fr[2],
      F_ratio_lo = fr[1], F_ratio_hi = fr[3], Catch = c[2], Catch_lo = c[1],
      Catch_hi = c[3], SSB = b[2], SSB_lo = b[1], SSB_hi = b[3],
      SSB_ratio = br[2], SSB_ratio_lo = br[1], SSB_ratio_hi = br[3])
  }
  d <- do.call(rbind, lapply(names(mvs), function(nm) {
    a <- draw_row(mvs[[nm]], intermediate_year)
    b <- draw_row(mvs[[nm]], intermediate_year + 1L)
    c <- draw_row(mvs[[nm]], intermediate_year + 2L)
    data.frame(scenario = nm, scenario_label = nm, F_ratio = b$F_ratio,
      F_ratio_lo = b$F_ratio_lo, F_ratio_hi = b$F_ratio_hi,
      Catch_advice = b$Catch, Catch_lo = b$Catch_lo, Catch_hi = b$Catch_hi,
      SSB_subsequent = c$SSB, SSB_lo = c$SSB_lo, SSB_hi = c$SSB_hi,
      SSB_ratio_subsequent = c$SSB_ratio, SSB_ratio_lo = c$SSB_ratio_lo,
      SSB_ratio_hi = c$SSB_ratio_hi, F_intermediate_ratio = a$F_ratio,
      F_intermediate_ratio_lo = a$F_ratio_lo, F_intermediate_ratio_hi = a$F_ratio_hi,
      Catch_intermediate = a$Catch, Catch_intermediate_lo = a$Catch_lo, Catch_intermediate_hi = a$Catch_hi,
      SSB_advice = b$SSB, SSB_advice_lo = b$SSB_lo,
      SSB_advice_hi = b$SSB_hi, SSB_advice_ratio = b$SSB_ratio)
  }))
  if (is.null(scenario_labels)) scenario_labels <- stats::setNames(names(palette), names(palette))
  d$scenario_label <- unname(scenario_labels[d$scenario])
  if (anyNA(d$scenario_label)) stop("A scenario label could not be matched to the forecast draws.")
  # Use the saved deterministic intermediate catch for the fixed-catch marker.
  # The marker is omitted if scenario inputs do not define one valid common catch.
  if ("catch_intermediate" %in% names(scenario_comparison)) {
    intermediate_catches <- as.numeric(scenario_comparison$catch_intermediate)
    intermediate_catches <- intermediate_catches[is.finite(intermediate_catches) & intermediate_catches > 0]
    if (length(intermediate_catches) &&
        max(intermediate_catches) - min(intermediate_catches) <= 1e-8 * max(intermediate_catches)) {
      d$Catch_intermediate <- mean(intermediate_catches)
      d$Catch_intermediate_lo <- d$Catch_intermediate
      d$Catch_intermediate_hi <- d$Catch_intermediate
    } else {
      d$Catch_intermediate <- NA_real_
      d$Catch_intermediate_lo <- NA_real_
      d$Catch_intermediate_hi <- NA_real_
    }
  }
  intermediate_marker <- d[0, , drop = FALSE]
  valid_marker <- which(is.finite(d$Catch_intermediate))
  if (length(valid_marker)) intermediate_marker <- d[valid_marker[1L], , drop = FALSE]
  palette <- stats::setNames(unname(palette[match(names(scenario_labels), names(palette))]),
    unname(scenario_labels[names(palette)]))
  d$scenario_label <- factor(d$scenario_label, levels = unname(scenario_labels))
  intermediate_label <- paste0("Fixed-catch ", intermediate_year)
  palette <- c(palette, stats::setNames("#B7791F", intermediate_label))
  e <- function(x, xmin, xmax, y, colour, horizontal = TRUE) {
    if (horizontal) ggplot2::geom_segment(data = x, ggplot2::aes(x = .data[[xmin]],
      xend = .data[[xmax]], y = .data[[y]], yend = .data[[y]], colour = .data[[colour]]),
      inherit.aes = FALSE, linewidth = 0.65)
    else ggplot2::geom_segment(data = x, ggplot2::aes(x = .data[[y]],
      xend = .data[[y]], y = .data[[xmin]], yend = .data[[xmax]], colour = .data[[colour]]),
      inherit.aes = FALSE, linewidth = 0.65)
  }
  base_theme <- ss3_forecast_theme()
  catch_plot <- ggplot2::ggplot(d, ggplot2::aes(F_ratio, Catch_advice,
    colour = scenario_label)) +
    ggplot2::geom_line(ggplot2::aes(group = 1), colour = "grey55", linewidth = 0.5) +
    e(d, "F_ratio_lo", "F_ratio_hi", "Catch_advice", "scenario_label") +
    e(d, "Catch_lo", "Catch_hi", "F_ratio", "scenario_label", horizontal = FALSE) +
    ggplot2::geom_segment(data = intermediate_marker, ggplot2::aes(x = F_intermediate_ratio_lo,
      xend = F_intermediate_ratio_hi, y = Catch_intermediate, yend = Catch_intermediate), inherit.aes = FALSE,
      colour = "#B7791F", linewidth = 0.8) +
    ggplot2::geom_point(data = intermediate_marker, ggplot2::aes(F_intermediate_ratio,
      Catch_intermediate, colour = intermediate_label), inherit.aes = FALSE,
      shape = 23, size = 3.2, fill = "#B7791F") +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_colour_manual(values = palette, name = "F scenario") +
    ggplot2::labs(x = paste0("Reported F / ", reference_F_label),
      y = paste0("Catch ", advice_year, " (", catch_units, ")"),
      subtitle = paste(strwrap(paste0("Coloured: ", advice_year, " alternatives; amber diamond: fixed-catch ", intermediate_year,
        " intermediate year. Horizontal bars show F uncertainty. Catch intervals are unavailable from the native MVLN sampler."), width = 90), collapse = "\n")) + base_theme
  ssb_plot <- ggplot2::ggplot(d, ggplot2::aes(F_ratio, SSB_subsequent,
    colour = scenario_label)) +
    ggplot2::geom_line(ggplot2::aes(group = 1), colour = "grey55", linewidth = 0.5) +
    e(d, "F_ratio_lo", "F_ratio_hi", "SSB_subsequent", "scenario_label") +
    e(d, "SSB_lo", "SSB_hi", "F_ratio", "scenario_label", horizontal = FALSE) +
    ggplot2::geom_segment(data = d[1, , drop = FALSE], ggplot2::aes(x = F_intermediate_ratio_lo,
      xend = F_intermediate_ratio_hi, y = SSB_advice, yend = SSB_advice), inherit.aes = FALSE,
      colour = "#B7791F", linewidth = 0.75) +
    ggplot2::geom_segment(data = d[1, , drop = FALSE], ggplot2::aes(x = F_intermediate_ratio,
      xend = F_intermediate_ratio, y = SSB_advice_lo, yend = SSB_advice_hi), inherit.aes = FALSE,
      colour = "#B7791F", linewidth = 0.75) +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::geom_point(data = d[1, , drop = FALSE], ggplot2::aes(F_intermediate_ratio,
      SSB_advice, colour = intermediate_label), inherit.aes = FALSE,
      shape = 23, size = 3.2, fill = "#B7791F") +
    ggplot2::scale_colour_manual(values = palette, name = "F scenario") +
    ggplot2::labs(x = paste0("Reported F / ", reference_F_label),
      y = paste0("SSB (", ssb_units, ")"),
      subtitle = paste(strwrap(paste0("Lagged comparison: coloured ", advice_year,
        " F vs ", subsequent_year, " SSB; amber diamond: fixed-catch ",
        intermediate_year, " F vs ", advice_year,
        " SSB before fishing. Bars: central prediction intervals."), width = 90), collapse = "\n")) + base_theme
  list(catch_vs_F = catch_plot, subsequent_SSB_vs_F = ssb_plot, draws = d)
}

forecast_working_group_table <- function(scenario_rows, native_table, reference_SSB,
                                         reference_SSB_label, catch_units, ssb_units, f_units,
                                         intermediate_year = NULL, advice_year = NULL,
                                         subsequent_year = NULL) {
  intermediate_year <- as.integer(intermediate_year %||% unique(scenario_rows$intermediate_year)[1L])
  advice_year <- as.integer(advice_year %||% unique(scenario_rows$advice_year)[1L])
  subsequent_year <- as.integer(subsequent_year %||% unique(scenario_rows$subsequent_year)[1L])
  required <- c("scenario", "multiplier", "requested_reported_F",
                "realized_reported_F_advice", "catch_intermediate", "catch_advice",
                "SSB_advice", "SSB_subsequent")
  missing <- setdiff(required, names(scenario_rows))
  if (length(missing)) stop("Scenario summary lacks: ", paste(missing, collapse = ", "))
  nt <- as.data.frame(native_table)
  names(nt)[names(nt) == "Basis"] <- "scenario_label"
  out <- merge(scenario_rows, nt[, intersect(c("scenario_label", "SSB_change"), names(nt)), drop = FALSE],
               by = "scenario_label", all.x = TRUE, sort = FALSE)
  out <- out[order(out$multiplier), , drop = FALSE]
  catch_change <- forecast_percent_change_checked(out$catch_advice, out$catch_intermediate)
  ssb_change <- forecast_percent_change_checked(out$SSB_subsequent, out$SSB_advice)
  nominal_zero <- out$multiplier == 0
  result <- data.frame(
    out$scenario_label,
    out$multiplier,
    ifelse(nominal_zero, out$realized_reported_F_advice, round(out$realized_reported_F_advice, 4)),
    ifelse(nominal_zero, out$catch_advice, round(out$catch_advice, 1)),
    round(out$SSB_advice, 0),
    round(out$SSB_subsequent, 0),
    round(out$SSB_subsequent / reference_SSB, 3),
    round(catch_change$value, 1),
    round(ssb_change$value, 1),
    catch_change$status,
    ssb_change$status,
    check.names = FALSE
  )
  names(result) <- c("Scenario", "F multiplier", paste0("Reported F ", advice_year, " (", f_units, ")"),
    paste0("Catch ", advice_year, " (", catch_units, ")"), paste0("SSB ", advice_year, " (", ssb_units, ")"),
    paste0("SSB ", subsequent_year, " (", ssb_units, ")"),
    paste0("Relative SSB ", subsequent_year, " (SSB / ", reference_SSB_label, ")"),
    paste0("Catch change ", intermediate_year, " to ", advice_year, " (%)"),
    paste0("SSB change ", advice_year, " to ", subsequent_year, " (%)"),
    "Catch change status", "SSB change status")
  result
}

forecast_scenario_comparison_figures <- function(scenario_table, reference_F,
                                                  f_reference_label, f_units,
                                                  catch_units, ssb_units,
                                                  intermediate_F, intermediate_catch,
                                                  intermediate_SSB,
                                                  intermediate_year = NULL,
                                                  advice_year = NULL,
                                                  subsequent_year = NULL) {
  intermediate_year <- as.integer(intermediate_year %||% unique(scenario_table$intermediate_year)[1L])
  advice_year <- as.integer(advice_year %||% unique(scenario_table$advice_year)[1L])
  subsequent_year <- as.integer(subsequent_year %||% unique(scenario_table$subsequent_year)[1L])
  labels <- as.character(scenario_table$scenario_label)
  palette <- forecast_scenario_palette(labels)
  x <- scenario_table$realized_reported_F_advice / reference_F
  names(x) <- NULL
  d <- data.frame(
    scenario_label = factor(labels, levels = labels),
    F_ratio = x,
    Catch_advice = scenario_table$catch_advice,
    SSB_subsequent = scenario_table$SSB_subsequent
  )
  intermediate_x <- intermediate_F / reference_F
  catch_plot <- ggplot2::ggplot(d, ggplot2::aes(F_ratio, Catch_advice,
    colour = scenario_label)) +
    ggplot2::geom_line(ggplot2::aes(group = 1), colour = "grey55", linewidth = 0.55) +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_point(data = data.frame(F_ratio = intermediate_x,
      Catch_advice = intermediate_catch), ggplot2::aes(F_ratio, Catch_advice),
      inherit.aes = FALSE, shape = 23, size = 3.5, fill = "black", colour = "black") +
    ggplot2::scale_colour_manual(values = palette, name = "F scenario") +
    ggplot2::labs(x = paste0("Realized F / ", f_reference_label),
      y = paste0("Catch ", advice_year, " (", catch_units, ")"),
      subtitle = paste0("Black diamond: ", intermediate_year,
                        " fixed-catch intermediate year; coloured points: ", advice_year, " scenarios.")) +
    ss3_forecast_theme()
  ssb_plot <- ggplot2::ggplot(d, ggplot2::aes(F_ratio, SSB_subsequent,
    colour = scenario_label)) +
    ggplot2::geom_line(ggplot2::aes(group = 1), colour = "grey55", linewidth = 0.55) +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_point(data = data.frame(F_ratio = intermediate_x,
      SSB_subsequent = intermediate_SSB), ggplot2::aes(F_ratio, SSB_subsequent),
      inherit.aes = FALSE, shape = 23, size = 3.5, fill = "black", colour = "black") +
    ggplot2::scale_colour_manual(values = palette, name = "F scenario") +
    ggplot2::labs(x = paste0("Realized F / ", f_reference_label),
      y = paste0("SSB ", subsequent_year, " (", ssb_units, ")"),
      subtitle = paste(strwrap(paste0("Scenario F is applied in ", advice_year,
        " and plotted against ", subsequent_year, " SSB. Black diamond: fixed-catch ",
        intermediate_year, " F with ", advice_year, " SSB before fishing."), width = 90),
        collapse = "\n")) +
    ss3_forecast_theme()
  list(catch_vs_F = catch_plot, subsequent_SSB_vs_F = ssb_plot)
}

ss3_forecast_theme <- function() {
  theme_fun <- get("theme_ss3", envir = asNamespace("ss3diags2"))
  theme_fun(legend.position = "bottom") +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}
