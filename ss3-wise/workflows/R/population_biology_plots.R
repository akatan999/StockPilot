# Inventory native saved-output biological plots without running Stock Synthesis.

ss3_biology_parameter_title <- function(filename) {
  stem <- tools::file_path_sans_ext(basename(filename))
  match <- regexec("NatM_break_([0-9]+)_(Fem|Mal)_GP_([0-9]+)", stem)
  values <- regmatches(stem, match)[[1L]]
  if (length(values)) {
    sex <- if (values[3L] == "Fem") "female" else "male"
    return(paste0("Annual natural mortality at age breakpoint ", values[2L],
      " (", sex, ", growth pattern ", values[4L], ")"))
  }
  paste("Time-varying biological parameter", gsub("_+", " ", stem))
}

# Select a compact, scientifically defined set for the report and presentation.
# The full native plot inventory remains in the technical archive.
ss3_hermaphroditism_info <- function(parsed, plot_table = NULL) {
  unavailable <- function(reason) list(status = "applicable_but_unavailable", enabled = NA,
    reason = reason, parameters = data.frame())
  input_dir <- parsed$inputs$dir %||% ""
  control_file <- parsed$Control_File %||% ""
  control_path <- file.path(input_dir, control_file)
  control <- if (nzchar(input_dir) && nzchar(control_file) && file.exists(control_path) &&
      requireNamespace("r4ss", quietly = TRUE))
    tryCatch(r4ss::SS_readctl(file = control_path, verbose = FALSE), error = function(e) NULL) else NULL
  option <- suppressWarnings(as.integer(control$hermaphroditism_option))
  source <- "SS3 control file"
  if (length(option) != 1L || is.na(option)) {
    # Native r4ss subplots 31 and 32 use the saved endgrowth schedules.
    # Herma_Trans is populated for the originating sex. Zero is a valid rate.
    growth <- parsed$endgrowth
    if (!is.data.frame(growth) || !nrow(growth))
      return(unavailable("Neither the original control file nor the saved endgrowth schedule establishes sex-transition applicability."))
    if (!"Herma_Trans" %in% names(growth))
      return(list(status = "not_applicable", enabled = FALSE,
        reason = "The saved SS3 endgrowth schedule contains no sex-transition field.", parameters = data.frame()))
    rates <- suppressWarnings(as.numeric(growth$Herma_Trans))
    contributing_sexes <- unique(growth$Sex[is.finite(rates) & rates >= 0 & rates <= 1])
    if (length(contributing_sexes) != 1L || !isTRUE(contributing_sexes %in% c(1L, 2L)))
      return(unavailable("The saved endgrowth schedule does not identify a unique originating sex."))
    option <- if (contributing_sexes == 1L) 1L else -1L
    source <- "SS3 endgrowth Herma_Trans and Sex"
  }
  if (option == 0L) return(list(status = "not_applicable", enabled = FALSE,
    reason = "The saved SS3 control file specifies no sex transition.", parameters = data.frame()))
  if (!option %in% c(-1L, 1L)) return(unavailable("The saved SS3 control file contains an unsupported hermaphroditism option."))
  season_age <- suppressWarnings(as.numeric(control$Herm_season))
  season_known <- length(season_age) == 1L && is.finite(season_age)
  season_code <- if (season_known) trunc(season_age) else NA_integer_
  season <- if (!season_known) "not recorded in the saved schedule" else
    if (season_code == -1L) "all seasons" else as.character(season_code)
  first_age <- if (season_known) as.integer(round(abs(season_age - season_code) * 10)) else NA_integer_
  p <- parsed$parameters
  wanted <- c("Herm_Infl_age", "Herm_stdev", "Herm_asymptote")
  parameter_names <- c(Herm_Infl_age = "Transition inflection age",
    Herm_stdev = "Transition spread", Herm_asymptote = "Transition asymptote")
  parameters <- data.frame(parameter = character(), value = numeric(), status = character(),
    standard_error = numeric(), lower_95 = numeric(), upper_95 = numeric(), stringsAsFactors = FALSE)
  if (is.data.frame(p) && "Label" %in% names(p)) {
    for (name in wanted) {
      row <- p[as.character(p$Label) == name, , drop = FALSE]
      if (!nrow(row)) next
      phase <- suppressWarnings(as.numeric(row$Phase[[1L]]))
      se <- if ("Parm_StDev" %in% names(row)) suppressWarnings(as.numeric(row$Parm_StDev[[1L]])) else NA_real_
      lo <- if ("Value-1.96*SD" %in% names(row)) suppressWarnings(as.numeric(row[["Value-1.96*SD"]][[1L]])) else NA_real_
      hi <- if ("Value+1.96*SD" %in% names(row)) suppressWarnings(as.numeric(row[["Value+1.96*SD"]][[1L]])) else NA_real_
      parameters <- rbind(parameters, data.frame(parameter = unname(parameter_names[[name]]),
        value = suppressWarnings(as.numeric(row$Value[[1L]])),
        status = if (is.finite(phase) && phase < 0) "fixed" else if (is.finite(phase) && phase > 0) "estimated" else "status not recorded",
        standard_error = se, lower_95 = lo, upper_95 = hi, stringsAsFactors = FALSE))
    }
  }
  subplot_ok <- is.data.frame(plot_table) && any(plot_table$native_function == "r4ss::SSplotBiology" &
    plot_table$subplot == "31")
  direction <- if (option == -1L) "male-to-female" else "female-to-male"
  if (!subplot_ok) return(list(status = "applicable_but_unavailable", enabled = TRUE,
    reason = paste0("Sex transition is configured (", direction,
      "), but the native r4ss transition curve is absent from saved output."), direction = direction,
    scale = "age", season = season, configuration_source = source,
    first_age = first_age, parameters = parameters))
  list(status = "available", enabled = TRUE, reason = "Native r4ss sex-transition curve is available.",
    direction = direction, scale = "age", season = season, configuration_source = source,
    first_age = first_age, parameters = parameters,
    male_spawning_output_fraction = suppressWarnings(as.numeric(control$Herm_MalesInSSB %||% NA_real_)))
}

ss3_select_population_biology_figures <- function(plots, hermaphroditism = NULL) {
  if (is.null(plots) || !is.data.frame(plots) || !nrow(plots)) return(plots)
  selected <- rep(FALSE, nrow(plots))
  reason <- rep(NA_character_, nrow(plots))
  add <- function(index, why) {
    index <- which(index %in% TRUE)
    selected[index] <<- TRUE
    reason[index] <<- why
  }
  native_numbers <- plots$native_function == "r4ss::SSplotNumbers"
  add(native_numbers & plots$subplot == "1" & grepl("beginning of season", plots$title, ignore.case = TRUE),
    "Beginning-of-season population age structure")
  add(native_numbers & plots$subplot == "6" & grepl("beginning of season", plots$title, ignore.case = TRUE),
    "Beginning-of-season population length structure")
  add(native_numbers & plots$subplot == "6" & grepl("middle of season", plots$title, ignore.case = TRUE),
    "Middle-of-season population length structure")
  add(native_numbers & plots$subplot == "5", "Ageing imprecision")
  if (is.list(hermaphroditism) && isTRUE(hermaphroditism$enabled) &&
      identical(hermaphroditism$status, "available")) {
    add(plots$native_function == "r4ss::SSplotBiology" & plots$subplot == "31",
      "Native sex-transition curve")
    add(plots$native_function == "r4ss::SSplotBiology" & plots$subplot == "32",
      "Native cumulative sex composition by area")
  }
  add(plots$component %in% c("growth", "growth_variability"), "Growth and growth variability")
  add(plots$component %in% c("weight_at_age", "length_weight"), "Weight and length relationship")
  if (any(plots$component == "spawning_output")) {
    add(plots$component == "spawning_output", "Age- or length-specific spawning output")
  } else if (any(plots$component == "fecundity")) {
    add(plots$component == "fecundity", "Fecundity relationship")
  } else {
    add(plots$component == "maturity", "Maturity relationship")
  }
  add(plots$component %in% c("natural_mortality", "time_varying"),
    "Natural mortality and available time-varying biological series")
  # Native subplot 3 includes weight at age as well as size and maturity.
  # A length–weight relationship alone does not display weight at age.
  combined <- plots$native_function == "r4ss::SSplotBiology" & plots$subplot == "3"
  add(plots$native_function == "r4ss::SSplotBiology" & plots$subplot == "6",
    "Native maturity relationship")
  add(plots$native_function == "r4ss::SSplotBiology" & plots$subplot == "8",
    "Native fecundity by weight")
  for (component in c("growth", "growth_variability", "stock_recruit", "recruitment_variability", "time_varying")) {
    native <- which(plots$component == component & grepl("^ss3diags2::", plots$native_function))
    if (length(native)) {
      selected[plots$component == component] <- FALSE
      reason[plots$component == component] <- NA_character_
      add(seq_len(nrow(plots)) %in% native,
        paste("Native ss3diags2", gsub("_", " ", component), "plot"))
    }
  }
  if (any(plots$component == "growth" & grepl("^ss3diags2::", plots$native_function))) {
    selected[plots$component == "growth_variability"] <- FALSE
    reason[plots$component == "growth_variability"] <- NA_character_
  }
  stock_recruit <- which(plots$component == "stock_recruit")
  if (length(stock_recruit)) {
    # Keep the approved ss3diags2 rendering when it is available. The r4ss
    # subplot is a fallback for assessments where the saved-output plotter did
    # not produce a stock–recruit figure.
    preferred <- stock_recruit[grepl("^ss3diags2::", plots$native_function[stock_recruit])]
    if (!length(preferred)) preferred <- stock_recruit[plots$subplot[stock_recruit] == "1"]
    add(seq_len(nrow(plots)) %in% if (length(preferred)) preferred[1L] else stock_recruit[1L],
      "Stock-recruit relationship")
  }
  recruitment <- which(plots$component == "recruitment_variability")
  if (length(recruitment)) {
    preferred <- recruitment[plots$subplot[recruitment] == "2"]
    add(seq_len(nrow(plots)) %in% if (length(preferred)) preferred[1L] else recruitment[1L],
      "Recruitment deviations with uncertainty where available")
  }
  if (!any(plots$component == "weight_at_age")) {
    add(combined, "Native combined size, weight at age and maturity panel")
  }
  plots$presentation_selected <- selected
  plots$selection_reason <- reason
  plots
}

# Apply the final shared report/presentation figure selection. When the saved
# inventory contains both a combined spawning-output display and an
# age-specific display of the same quantity, retain the native plot whose
# caption explicitly describes the age-specific quantity. The technical
# inventory still contains both source figures.
ss3_final_population_biology_selection <- function(plots) {
  if (is.null(plots) || !is.data.frame(plots) || !nrow(plots)) return(plots)
  required <- c("component", "title", "native_caption")
  if (!all(required %in% names(plots))) return(plots)
  duplicate_age_output <- plots$component == "spawning_output" &
    grepl("spawning output by age", plots$title, ignore.case = TRUE) &
    grepl("spawning output at age", plots$native_caption, ignore.case = TRUE)
  plots$presentation_selected[duplicate_age_output] <- FALSE
  if ("selection_reason" %in% names(plots)) {
    plots$selection_reason[duplicate_age_output] <- NA_character_
  }
  plots
}

# Restore generic semantic fields when consuming earlier cached inventories
# that predate the current shared selector schema.
ss3_complete_biology_inventory <- function(plots) {
  if (is.null(plots) || !is.data.frame(plots) || !nrow(plots)) return(plots)
  if (!"component" %in% names(plots)) {
    process <- if ("biological_process" %in% names(plots)) as.character(plots$biological_process) else rep("", nrow(plots))
    title <- if ("title" %in% names(plots)) as.character(plots$title) else rep("", nrow(plots))
    simplify <- function(z) tolower(iconv(z, from = "UTF-8", to = "ASCII//TRANSLIT", sub = ""))
    process_key <- simplify(process)
    title_key <- simplify(title)
    plots$component <- ifelse(grepl("length.weight", process_key) | grepl("length.weight relationship", title_key), "length_weight",
      ifelse(grepl("recruitment variability", process_key), "recruitment_variability",
      ifelse(grepl("stock.recruit", process_key) | grepl("stock.recruit", title_key), "stock_recruit",
      ifelse(grepl("growth|length.at.age", process_key), "growth",
      ifelse(grepl("time.varying", process_key), "time_varying",
      ifelse(grepl("spawning output", process_key), "spawning_output",
      ifelse(grepl("natural mortality", process_key), "natural_mortality",
      ifelse(grepl("weight.at.age", process_key), "weight_at_age",
      ifelse(grepl("fecundity", process_key), "fecundity",
      ifelse(grepl("maturity", process_key), "maturity", "population_structure"))))))))))
  }
  if (!"description" %in% names(plots)) {
    descriptions <- c(
      population_structure = "Population abundance by age or length; bubble size represents abundance and the red line shows mean age or length through time.",
      growth = "Length-at-age is represented by the saved model growth parameters.",
      growth_variability = "Modelled growth variability from the saved assessment output.",
      weight_at_age = "Empirical population weight-at-age from the saved assessment output.",
      length_weight = "Model-derived relationship between length and individual weight.",
      maturity = "Maturity-at-age or maturity-at-length schedule from the saved assessment output.",
      fecundity = "Fecundity-at-age or fecundity-at-length schedule from the saved assessment output.",
      spawning_output = "Saved spawning output by age or length, using the assessment's defined quantity.",
      natural_mortality = "Age-specific natural mortality from the saved assessment output.",
      stock_recruit = "Fitted stock–recruit relationship or saved recruitment deviations.",
      recruitment_variability = "Recruitment deviations and associated uncertainty from saved output.",
      time_varying = "Saved time-varying biological parameter series.")
    plots$description <- unname(descriptions[plots$component])
    plots$description[is.na(plots$description)] <- "Native biological plot generated from the saved assessment output."
  }
  plots
}

ss3_biology_nonempty_png <- function(path) {
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size < 2048) return(FALSE)
  if (!requireNamespace("png", quietly = TRUE)) return(TRUE)
  image <- tryCatch(png::readPNG(path, native = TRUE), error = function(e) NULL)
  if (is.null(image)) return(TRUE)
  pixels <- as.vector(image)
  if (!length(pixels)) return(FALSE)
  sample_at <- unique(round(seq(1, length(pixels), length.out = min(5000L, length(pixels)))))
  length(unique(pixels[sample_at])) > 1L
}

ss3_biology_plot_metadata <- function(path, source, parsed, period_override = NULL) {
  file <- basename(path)
  stem <- tools::file_path_sans_ext(file)
  subplot <- NA_character_
  component <- "population_structure"
  process <- "Population structure"
  title <- gsub("_+", " ", stem)

  if (grepl("^bio[0-9]+_", file)) {
    subplot <- sub("^bio([0-9]+)_.*$", "\\1", file)
    code <- as.integer(subplot)
    empirical_wtatage <- isTRUE(parsed$wtatage_switch)
    if (code %in% c(1L, 2L, 3L)) {
      component <- if (code == 2L) "growth_variability" else "growth"
      process <- "Growth and length-at-age"
      title <- c("Length-at-age", "Growth variability", "Length-at-age, weight and maturity")[code]
    } else if (code == 5L) {
      component <- if (empirical_wtatage) "weight_at_age" else "length_weight"
      process <- if (empirical_wtatage) "Empirical weight-at-age" else "Length–weight relationship"
      title <- if (empirical_wtatage) "Empirical population weight-at-age" else "Length–weight relationship"
    } else if (code == 6L) {
      component <- if (empirical_wtatage) "spawning_output" else "maturity"
      process <- if (empirical_wtatage) "Spawning output" else "Maturity"
      title <- if (empirical_wtatage) "Spawning output by age" else "Maturity at age or length"
    } else if (code %in% 7:9) {
      component <- "fecundity"
      process <- "Fecundity"
      title <- c(`7` = "Fecundity relationship", `8` = "Fecundity as a function of weight",
        `9` = "Fecundity as a function of length")[as.character(code)]
    } else if (code %in% 10:11) {
      component <- "spawning_output"
      process <- "Spawning output"
      title <- if (code == 10L) "Spawning output by length" else "Spawning output by age"
    } else if (code == 21L) {
      component <- "natural_mortality"
      process <- "Natural mortality"
      title <- "Natural mortality by age"
    } else if (code %in% 22:24) {
      component <- "time_varying"
      process <- "Time-varying biology"
      title <- ss3_biology_parameter_title(file)
    } else if (code %in% 31:32) {
      component <- "population_structure"
      process <- "Sex and population structure"
      title <- if (code == 31L) "Hermaphrodite transition rate" else "Cumulative hermaphrodite transition"
    } else if (code %in% 101:102) {
      component <- "growth"
      process <- "Growth parameterization"
      title <- if (code == 101L) "Growth parameter illustration" else
        "Growth parameter illustration with sex offsets"
    } else if (code %in% 103:106) {
      component <- "growth_variability"
      process <- "Growth variability parameterization"
      title <- c(`103` = "Growth variability parameter illustration",
        `104` = "Growth variability illustration with sex offsets",
        `105` = "Growth variability illustration for offset type 3",
        `106` = "Growth variability illustration with sex offsets")[as.character(code)]
    }
  } else if (grepl("^(ALK|age.?length|Age.?Length)", file, ignore.case = TRUE)) {
    subplot <- "4"
    component <- "population_structure"
    process <- "Age–length key"
    title <- "Age–length key matrices"
  } else if (grepl("^numbers", file)) {
    code <- as.integer(sub("^numbers([0-9]+)_.*$", "\\1", file))
    subplot <- as.character(code)
    period <- if (!is.null(period_override) && length(period_override) == 1L && nzchar(period_override)) {
      period_override
    } else if (grepl("_mid\\.png$", file) || grepl("/M/", path, ignore.case = TRUE)) {
      "middle"
    } else if (grepl("_end\\.png$", file) || grepl("/E/", path, ignore.case = TRUE)) {
      "end"
    } else "beginning"
    if (code %in% c(1L, 6L)) {
      sex <- sub(".*_sex([0-9]+).*", "\\1", file)
      area_match <- regmatches(file, regexec("_area([^_]+)_sex", file))[[1L]]
      group <- paste0(" (sex category ", sex,
        if (length(area_match)) paste0(", area ", area_match[2L]) else "", ")")
      title <- paste0(if (code == 1L) "Population numbers by age, " else
        "Population numbers by length, ", period, " of season", group)
      process <- if (code == 1L) "Population age structure" else "Population length structure"
    } else if (code == 4L) {
      title <- "Equilibrium age distribution"
      process <- "Equilibrium population age structure"
    } else if (code == 5L) {
      title <- "Ageing imprecision in observed age"
      process <- "Age observation error"
    } else if (code == 10L) {
      title <- "Observed age distribution by true age"
      process <- "Age observation error"
    }
  } else if (grepl("^SR_", file)) {
    subplot <- if (identical(file, "SR_curve.png")) "1" else if (identical(file, "SR_curve2.png")) "2" else "3"
    component <- "stock_recruit"
    process <- "Stock–recruit relationship"
    title <- c("Stock–recruit relationship", "Stock–recruit curve with key years labelled",
      "Deviations around the stock–recruit curve")[as.integer(subplot)]
  } else if (grepl("^recdevs", file)) {
    subplot <- sub("^recdevs([0-9]+)_.*$", "\\1", file)
    component <- "recruitment_variability"
    process <- "Recruitment variability"
    title <- c(`1` = "Recruitment deviations", `2` = "Recruitment deviations with 95% intervals",
      `3` = "Recruitment-deviation variance check")[subplot]
  } else if (grepl("^ss3diags2-growth", file)) {
    component <- "growth"
    process <- "Growth and length-at-age"
    title <- "Length-at-age and growth variability"
  } else if (grepl("^ss3diags2-stock-recruit-deviations", file)) {
    component <- "recruitment_variability"
    process <- "Recruitment variability"
    title <- "Recruitment deviations around the stock–recruit relationship"
  } else if (grepl("^ss3diags2-stock-recruit", file)) {
    component <- "stock_recruit"
    process <- "Stock–recruit relationship"
    title <- "Stock–recruit relationship"
  } else if (grepl("^ss3diags2-time-varying", file)) {
    component <- "time_varying"
    process <- "Time-varying biology"
    title <- "Saved time-varying biological deviations"
  }

  description <- switch(component,
    population_structure = "Population abundance by age or length; bubble size represents abundance and the red line shows mean age or length through time.",
    growth = "Length-at-age is represented by the saved model growth parameters.",
    growth_variability = "Modelled growth variability from the saved assessment output.",
    weight_at_age = "Empirical population weight-at-age from the saved assessment output.",
    length_weight = "Model-derived relationship between length and individual weight.",
    maturity = "Maturity-at-age or maturity-at-length schedule from the saved assessment output.",
    fecundity = "Fecundity-at-age or fecundity-at-length schedule from the saved assessment output.",
    spawning_output = "Saved spawning output by age or length, using the assessment's defined quantity.",
    natural_mortality = "Age-specific natural mortality from the saved assessment output.",
    stock_recruit = "Fitted stock–recruit relationship or saved recruitment deviations.",
    recruitment_variability = "Recruitment deviations and associated uncertainty from saved output.",
    time_varying = "Saved time-varying biological parameter series.",
    "Native r4ss plot generated from saved assessment output.")
  if (grepl("^numbers1_", file)) description <- paste(description,
    "Bubble size represents the plotted number scale; the red line shows mean age through time.")
  if (grepl("^numbers6_", file)) description <- paste(description,
    "Bubble size represents the plotted number scale; the red line shows mean length through time where available.")
  if (grepl("^numbers4_", file)) description <- "Native r4ss equilibrium age-distribution plot from saved population numbers."
  if (grepl("^numbers5_", file)) description <- "The plot shows the saved standard deviation of observed age by true age for the indicated ageing method."
  if (grepl("^numbers10_", file)) description <- "The plot shows the saved distribution of observed age conditional on true age for the indicated ageing-error type."
  data.frame(component = component, biological_process = process, title = title,
    description = description, native_function = source, subplot = subplot,
    native_caption = NA_character_, output_filename = file,
    plot_data_signature = NA_character_, stringsAsFactors = FALSE)
}

# Fingerprint the data actually passed to the plotting layers. This lets
# presentation regression checks distinguish scientifically different plots
# that happen to share titles, captions, or raster dimensions.
ss3_plot_data_signature <- function(plot) {
  if (is.null(plot) || !requireNamespace("ggplot2", quietly = TRUE)) return(NA_character_)
  built <- tryCatch(ggplot2::ggplot_build(plot), error = function(e) NULL)
  if (is.null(built) || is.null(built$data)) return(NA_character_)
  file <- tempfile("ss3-plot-data-", fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  saveRDS(built$data, file, version = 2)
  unname(tools::md5sum(file))
}

# ggplot objects returned by some installed ss3diags2/ggplot2 combinations can
# be built for data inspection but fail during gtable rendering. Preserve the
# native ss3diags2 data and layers, and adapt only the display object when that
# compatibility failure is detected.
ss3_renderable_stock_recruit_plot <- function(plot) {
  if (is.null(plot) || !requireNamespace("ggplot2", quietly = TRUE)) return(plot)
  built <- tryCatch(ggplot2::ggplot_build(plot), error = function(e) NULL)
  if (is.null(built) || length(built$data) < 3L || is.null(plot$data) ||
      !all(c("SpawnBio", "pred_recr", "Yr") %in% names(plot$data))) return(plot)
  curve <- built$data[[1L]]
  path <- built$data[[2L]]
  points <- plot$data
  if (nrow(points) != nrow(built$data[[3L]]) || !"fill" %in% names(built$data[[3L]])) return(plot)
  points$.stockpilot_year_colour <- built$data[[3L]]$fill
  year_range <- range(as.numeric(points$Yr), na.rm = TRUE)
  legend_years <- unique(as.numeric(round(seq(year_range[[1L]], year_range[[2L]], length.out = 5L))))
  legend_rows <- vapply(legend_years, function(y) which.min(abs(as.numeric(points$Yr) - y)), integer(1))
  legend_breaks <- points$.stockpilot_year_colour[legend_rows]
  adapted <- ggplot2::ggplot() +
    ggplot2::geom_line(data = curve, ggplot2::aes(x = x, y = y), colour = "black", linewidth = 0.8) +
    ggplot2::geom_path(data = path, ggplot2::aes(x = x, y = y), colour = "grey70") +
    ggplot2::geom_point(data = points,
      ggplot2::aes(x = SpawnBio, y = pred_recr, fill = .stockpilot_year_colour),
      shape = 21, size = 2.5) +
    ggplot2::scale_fill_identity(name = "Year", breaks = legend_breaks,
      labels = as.character(as.integer(round(as.numeric(points$Yr[legend_rows])))),
      guide = "legend") +
    ggplot2::expand_limits(x = 0, y = 0) +
    ggplot2::labs(x = as.character(plot$labels$x %||% "Spawning output"),
      y = as.character(plot$labels$y %||% "Recruitment"), fill = "Year") +
    ggplot2::theme_bw() + ggplot2::theme(legend.title = ggplot2::element_text())
  adapted
}

ss3_prepare_population_biology <- function(parsed, ss3_version, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  plots <- list()
  unavailable <- character()
  seen_hashes <- character()
  display_plot_index <- 0L
  herm_axis_corrected <- FALSE

  add_pngs <- function(paths, source, metadata_filenames = NULL, periods = NULL) {
    keep <- vapply(paths, ss3_biology_nonempty_png, logical(1))
    paths <- paths[keep]
    if (!is.null(metadata_filenames)) metadata_filenames <- metadata_filenames[keep]
    for (i in seq_along(paths)) {
      path <- paths[[i]]
      hash <- unname(tools::md5sum(path))
      if (hash %in% seen_hashes) next
      seen_hashes <<- c(seen_hashes, hash)
      metadata_file <- if (is.null(metadata_filenames)) path else metadata_filenames[[i]]
      period <- if (is.null(periods)) NULL else periods[[i]]
      info <- ss3_biology_plot_metadata(metadata_file, source, parsed,
        period_override = period)
      info$path <- normalizePath(path, winslash = "/")
      plots[[length(plots) + 1L]] <<- info
    }
    invisible(NULL)
  }

  copy_staged_pngs <- function(paths, asset_dir, prefix, source, keep_names = NULL,
      periods = NULL) {
    if (!length(paths)) return(invisible(character()))
    dir.create(asset_dir, recursive = TRUE, showWarnings = FALSE)
    source_names <- if (is.null(keep_names)) basename(paths) else keep_names
    targets <- file.path(asset_dir, paste0(prefix, sprintf("%03d", seq_along(paths)), ".png"))
    ss3_assert_safe_path(targets, "Population biology figure path")
    copied <- file.copy(paths, targets, overwrite = TRUE)
    if (!all(copied)) {
      unavailable <<- c(unavailable,
        paste0(source, ": one or more figures could not be copied from short-path staging."))
      targets <- targets[copied]
      source_names <- source_names[copied]
    }
    if (length(targets)) add_pngs(targets, source, source_names, periods)
    invisible(targets)
  }

  add_native_ss3diags2 <- function(filename, component, process, title, native_function, plot,
                                   width = 8, height = 5.5) {
    if (is.null(plot) || !requireNamespace("ggplot2", quietly = TRUE)) return(invisible(NULL))
    data_signature <- ss3_plot_data_signature(plot)
    render_plot <- if (identical(component, "stock_recruit"))
      ss3_renderable_stock_recruit_plot(plot) else plot
    if (identical(component, "growth")) {
      # Keep the model-reference legend before growth-parameter guides, matching
      # the approved ordering while leaving every plotted layer unchanged.
      render_plot <- render_plot + ggplot2::guides(
        fill = ggplot2::guide_legend(order = 1L),
        colour = ggplot2::guide_legend(order = 1L),
        linetype = ggplot2::guide_legend(order = 2L))
    }
    display_plot_index <<- display_plot_index + 1L
    path <- ss3_resolve_artifact_path(output_dir, filename,
      paste0("d-", sprintf("%02d", display_plot_index), ".png"))$path
    tryCatch(ggplot2::ggsave(path, plot = render_plot, width = width, height = height, dpi = 240),
      error = function(e) unavailable <<- c(unavailable,
        paste0("ss3diags2 ", title, ": ", conditionMessage(e))))
    if (ss3_biology_nonempty_png(path)) {
      add_pngs(path, native_function, filename)
      idx <- length(plots)
      info <- plots[[idx]]
      info$component <- component
      info$biological_process <- process
      info$title <- title
      info$description <- "Native ss3diags2 plot generated from the saved parsed assessment output."
      info$subplot <- NA_character_
      info$plot_data_signature <- data_signature
      plots[[idx]] <<- info
    }
    invisible(NULL)
  }

  if (requireNamespace("ss3diags2", quietly = TRUE)) {
    growth <- tryCatch(ss3diags2::ss3plot_growth(parsed), error = function(e) NULL)
    if (!is.null(growth)) add_native_ss3diags2("ss3diags2-growth.png", "growth",
      "Growth and length-at-age", "Length-at-age and growth variability",
      "ss3diags2::ss3plot_growth", growth)
    sr <- tryCatch(ss3diags2::ss3plot_sr(parsed, type = "sr"), error = function(e) NULL)
    if (!is.null(sr)) add_native_ss3diags2("ss3diags2-stock-recruit.png", "stock_recruit",
      "Stock–recruit relationship", "Stock–recruit relationship",
      "ss3diags2::ss3plot_sr", sr)
    sr_dev <- tryCatch(ss3diags2::ss3plot_sr(parsed, type = "devs"), error = function(e) NULL)
    if (!is.null(sr_dev)) add_native_ss3diags2("ss3diags2-stock-recruit-deviations.png",
      "recruitment_variability", "Recruitment variability",
      "Recruitment deviations around the stock–recruit relationship",
      "ss3diags2::ss3plot_sr", sr_dev)
    tv <- tryCatch(ss3diags2::ss3_tvdevs(parsed), error = function(e) NULL)
    if (is.data.frame(tv) && nrow(tv) && "component" %in% names(tv)) {
      tv_components <- unique(as.character(tv$component))
      if (exists("ss3_natural_order", mode = "function"))
        tv_components <- tv_components[ss3_natural_order(tv_components)]
      recruit_component <- "Recruitment deviation"
      has_recruitment_plot <- any(vapply(plots, function(z)
        z$component[[1L]] == "recruitment_variability", logical(1)))
      groups <- list()
      if ("Natural mortality" %in% tv_components) {
        groups[["natural-mortality"]] <- "Natural mortality"
      }
      other <- setdiff(tv_components, c("Natural mortality", recruit_component))
      # Keep recruitment in its dedicated stock-recruit/recruitment section when
      # that native plot exists; this avoids repeating the same saved series.
      if (recruit_component %in% tv_components && !has_recruitment_plot) {
        groups[["recruitment"]] <- recruit_component
      }
      if (length(other)) {
        batches <- split(other, ceiling(seq_along(other) / 4L))
        for (i in seq_along(batches)) {
          groups[[paste0("biology-", i)]] <- batches[[i]]
        }
      }
      for (key in names(groups)) {
        selected <- groups[[key]]
        title <- if (identical(key, "natural-mortality")) {
          "Time-varying natural mortality"
        } else if (identical(key, "recruitment")) {
          "Recruitment deviations"
        } else if (length(other) > 4L) {
          paste0("Time-varying biological parameters (", sub("biology-", "", key),
            " of ", length(batches), ")")
        } else {
          "Time-varying biological parameters"
        }
        tv_plot <- tryCatch(ss3diags2::ss3plot_tvdevs(tv,
          components = selected, stars = FALSE, ncol = 1L), error = function(e) NULL)
        if (inherits(tv_plot, "ggplot")) {
          tv_plot <- tv_plot + ggplot2::theme(
            axis.text = ggplot2::element_text(size = 10),
            strip.text = ggplot2::element_text(size = 11))
        }
        process <- if (identical(key, "natural-mortality")) "Natural mortality" else
          if (identical(key, "recruitment")) "Recruitment variability" else
            "Time-varying biology"
        filename <- paste0("ss3diags2-time-varying-", key, ".png")
        add_native_ss3diags2(filename, "time_varying", process, title,
          "ss3diags2::ss3plot_tvdevs", tv_plot, width = 11, height = 7)
      }
    }
  }

  # SSplotBiology writes every applicable native panel and returns the
  # package's own captions in plotinfo. Generate under a short temporary path:
  # descriptive native filenames can exceed Windows path limits when the
  # isolated run directory is nested. Copy to compact asset names while
  # retaining the original source filenames for metadata and captions.
  biology_dir <- file.path(output_dir, "b")
  biology_staging_dir <- ss3_short_staging_dir("spbio-")
  on.exit(unlink(biology_staging_dir, recursive = TRUE, force = TRUE), add = TRUE)
  hermaphroditism <- ss3_hermaphroditism_info(parsed)
  biology_info <- tryCatch(r4ss::SSplotBiology(parsed, subplots = c(1:32, 101:106), plot = FALSE, print = TRUE,
    plotdir = biology_staging_dir, mainTitle = FALSE, verbose = FALSE),
    error = function(e) {
      unavailable <<- c(unavailable, paste0("Native biological panels: ", conditionMessage(e)))
      NULL
    })
  if (is.null(biology_info)) {
    # A failure in one native subplot must not discard the other valid panels.
    # Keep the original error in the technical availability record.
    pieces <- lapply(c(1:32, 101:106), function(i) {
      tryCatch(r4ss::SSplotBiology(parsed, subplots = i, plot = FALSE, print = TRUE,
        plotdir = biology_staging_dir, mainTitle = FALSE, verbose = FALSE),
        error = function(e) {
          unavailable <<- c(unavailable, paste0("Native biological subplot ", i, ": ", conditionMessage(e)))
          NULL
        })
    })
    pieces <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, pieces)
    if (length(pieces)) biology_info <- do.call(rbind, pieces)
  }
  # r4ss 1.49 labels this native transition curve's x-axis as "Year", but the
  # plotted coordinate is Age_Beg. Reuse its native plotter with the correct
  # age label for this panel only.
  if (isTRUE(hermaphroditism$enabled)) {
    native_labels <- tryCatch(eval(formals(r4ss::SSplotBiology)$labels,
      envir = list(replist = parsed)), error = function(e) NULL)
    if (length(native_labels) >= 13L) {
      native_labels[[12L]] <- "Age (yr)"
      corrected <- tryCatch(r4ss::SSplotBiology(parsed, subplots = 31L, plot = FALSE,
        print = TRUE, plotdir = biology_staging_dir, mainTitle = FALSE,
        verbose = FALSE, labels = native_labels), error = identity)
      if (inherits(corrected, "error") ||
          !file.exists(file.path(biology_staging_dir, "bio31_hermaphrodite_transition.png"))) {
        unavailable <<- c(unavailable,
          "Sex-transition curve: native r4ss rerender with the age-axis label failed; the curve is withheld to avoid a misleading axis.")
      } else herm_axis_corrected <- TRUE
    }
  }
  biology_sources <- list.files(biology_staging_dir, pattern = "\\.png$", recursive = TRUE,
    full.names = TRUE)
  biology_source_names <- basename(biology_sources)
  biology_targets <- copy_staged_pngs(biology_sources, biology_dir, "b-",
    "r4ss::SSplotBiology", biology_source_names)
  if (is.data.frame(biology_info) && nrow(biology_info) && length(plots)) {
    for (i in seq_along(plots)) {
      if (!identical(plots[[i]]$native_function[[1L]], "r4ss::SSplotBiology")) next
      matched <- match(plots[[i]]$output_filename[[1L]], biology_info$file)
      if (is.na(matched)) next
      caption <- biology_info$caption[[matched]]
      if (!is.na(caption) && nzchar(caption)) plots[[i]]$native_caption <- caption
      if (identical(plots[[i]]$subplot[[1L]], "4")) plots[[i]]$description <- caption
    }
  }

  has_growth <- any(vapply(plots, function(z) z$component[[1L]] %in% c("growth", "growth_variability"), logical(1)))
  if (!has_growth && !is.null(parsed$Growth_Parameters) && NROW(parsed$Growth_Parameters) > 0L &&
      requireNamespace("ss3diags2", quietly = TRUE)) {
    growth_plot <- tryCatch(ss3diags2::ss3plot_growth(parsed), error = function(e) {
      unavailable <<- c(unavailable, paste0("Saved growth plot: ", conditionMessage(e)))
      NULL
    })
    if (!is.null(growth_plot)) {
      path <- ss3_resolve_artifact_path(output_dir, "length-at-age-and-variability.png",
        "bio-growth.png")$path
      tryCatch(ggplot2::ggsave(path, plot = growth_plot, width = 8, height = 6, dpi = 240),
        error = function(e) unavailable <<- c(unavailable,
          paste0("Saved growth plot: ", conditionMessage(e))))
      if (file.exists(path)) {
        add_pngs(path, "ss3diags2::ss3plot_growth")
        if (length(plots)) {
          plots[[length(plots)]]$component <- "growth"
          plots[[length(plots)]]$biological_process <- "Growth and length-at-age"
          plots[[length(plots)]]$title <- "Length-at-age and growth variability"
          plots[[length(plots)]]$description <- paste(
            "The saved growth-parameter plot includes its package-provided variability band where available.",
            "The band is not an observation interval.")
          plots[[length(plots)]]$subplot <- NA_character_
        }
      }
    }
  }

  # Population structure, observation-ageing panels, and season timing are
  # generated for every saved period supported by native r4ss.
  number_dir <- file.path(output_dir, "n")
  for (period in c("B", "M", "E")) {
    stage_dir <- ss3_short_staging_dir("spnum-")
    tryCatch(r4ss::SSplotNumbers(parsed, subplots = 1:10, plot = FALSE, print = TRUE,
      period = period, plotdir = stage_dir, verbose = FALSE),
      error = function(e) unavailable <<- c(unavailable, if (period == "E") {
        "End-of-season population-number panels: no corresponding saved series is available."
      } else {
        paste0("Population number panels for period ", period,
          " could not be generated from the saved output: ", conditionMessage(e))
      }))
    files <- list.files(stage_dir, pattern = "\\.png$", recursive = TRUE, full.names = TRUE)
    period_label <- switch(period, B = "beginning", M = "middle", E = "end")
    copy_staged_pngs(files, number_dir, paste0(tolower(period), "-"),
      "r4ss::SSplotNumbers", periods = rep(period_label, length(files)))
    unlink(stage_dir, recursive = TRUE, force = TRUE)
  }

  run_native_family <- function(name, source, call) {
    prefix <- if (identical(name, "native-stock-recruit")) "sr-" else "rd-"
    folder <- ss3_short_staging_dir("spbio-")
    tryCatch(call(folder), error = function(e) unavailable <<- c(unavailable,
      paste0(name, ": ", conditionMessage(e))))
    files <- list.files(folder, pattern = "\\.png$", recursive = TRUE, full.names = TRUE)
    copy_staged_pngs(files, file.path(output_dir, "b"), prefix, source)
    unlink(folder, recursive = TRUE, force = TRUE)
  }
  run_native_family("native-stock-recruit", "r4ss::SSplotSpawnrecruit", function(folder)
    r4ss::SSplotSpawnrecruit(parsed, subplots = 1:3, plot = FALSE, print = TRUE,
      plotdir = folder, verbose = FALSE))
  run_native_family("native-recruitment-deviations", "r4ss::SSplotRecdevs", function(folder)
    r4ss::SSplotRecdevs(parsed, subplots = 1:3, uncertainty = TRUE, plot = FALSE,
      print = TRUE, plotdir = folder, verbose = FALSE))

  empirical_wtatage <- isTRUE(parsed$wtatage_switch)
  if (empirical_wtatage) unavailable <- c(unavailable,
    "Separate length–weight relationship: not represented by empirical population weight-at-age.",
    "Separate maturity curve: not shown by r4ss for this empirical weight-at-age configuration; its subplot 6 displays combined age-specific spawning output.",
    "Separate fecundity curve: the saved age-specific spawning-output input does not provide a separate fecundity curve.")
  if (!any(vapply(plots, function(z) z$component[[1L]] %in% c("growth", "growth_variability"), logical(1)))) {
    unavailable <- c(unavailable, "Length-at-age and growth variability: no supported saved-output figure is available.")
  }
  if (!any(vapply(plots, function(z) z$component[[1L]] == "time_varying", logical(1)))) {
    unavailable <- c(unavailable, "Time-varying biological parameters: no supported native series is available in the saved report.")
  }
  if (length(parsed$nsexes) && suppressWarnings(as.numeric(parsed$nsexes[[1L]])) < 2) {
    unavailable <- c(unavailable, "Sex-specific comparison plots: the saved model contains one sex category.")
  }
  if (length(parsed$nareas) && suppressWarnings(as.numeric(parsed$nareas[[1L]])) < 2) {
    unavailable <- c(unavailable, "Spatial comparison plots: the saved model contains one area.")
  }
  available_components <- if (length(plots)) vapply(plots,
    function(z) z$component[[1L]], character(1)) else character()
  component_notes <- c(
    population_structure = "Population age/length structure: no supported native plot is available in the saved output.",
    natural_mortality = "Natural mortality by age: no supported native plot is available in the saved output.",
    stock_recruit = "Stock–recruit relationship: no supported native plot is available in the saved output.",
    recruitment_variability = "Recruitment variability: no supported native plot is available in the saved output.",
    spawning_output = "Spawning output: no supported native plot is available in the saved output.")
  for (component in names(component_notes)) {
    if (!component %in% available_components) unavailable <- c(unavailable, component_notes[[component]])
  }
  if (!empirical_wtatage) {
    for (component in c("length_weight", "maturity", "fecundity")) {
      if (!component %in% available_components) {
        unavailable <- c(unavailable, paste0(tools::toTitleCase(gsub("_", " ", component)),
          ": no supported native plot is available in the saved output."))
      }
    }
  }

  if (length(unavailable)) {
    reason <- unique(unavailable)
    status <- ifelse(grepl("not represented|not shown|contains one sex|contains one area|not applicable|not used by this input",
      reason, ignore.case = TRUE), "not_applicable", ifelse(
        grepl("error|could not be generated|failed|unable to", reason, ignore.case = TRUE),
        "calculation_error", "applicable_but_unavailable"))
    availability <- data.frame(component = sub(":.*$", "", reason), status = status,
      reason = reason, stringsAsFactors = FALSE)
  } else {
    availability <- data.frame(component = character(), status = character(), reason = character())
  }
  plot_table <- if (length(plots)) do.call(rbind, plots) else data.frame()
  hermaphroditism <- ss3_hermaphroditism_info(parsed, plot_table)
  if (isTRUE(hermaphroditism$enabled) && !herm_axis_corrected) {
    hermaphroditism$status <- "calculation_error"
    hermaphroditism$reason <- "Sex transition is applicable, but rendering the native plot with its age axis failed."
  }
  if (isTRUE(hermaphroditism$enabled) && identical(hermaphroditism$status, "available")) {
    transition <- plot_table$native_function == "r4ss::SSplotBiology" & plot_table$subplot == "31"
    cumulative <- plot_table$native_function == "r4ss::SSplotBiology" & plot_table$subplot == "32"
    plot_table$title[transition] <- paste0(hermaphroditism$direction,
      " transition probability by age")
    plot_table$description[transition] <- paste0("Native r4ss sex-transition probability by age; direction is ",
      hermaphroditism$direction, ". The x-axis is age in years and the y-axis is a proportion.")
    plot_table$biological_process[transition] <- "Sex transition"
    plot_table$native_caption[transition] <- paste0("Sex-transition probability (",
      hermaphroditism$direction, ") by age")
    plot_table$title[cumulative] <- "Female fraction by age in the terminal year, by area"
    plot_table$description[cumulative] <- "Native r4ss output showing the female fraction by age in the terminal assessment year, with areas kept separate."
    plot_table$biological_process[cumulative] <- "Sex and spatial population structure"
  } else if (isTRUE(hermaphroditism$enabled)) {
    unavailable <- c(unavailable, hermaphroditism$reason)
  }
  # Finalize availability only after native biological panels have been
  # generated and inventoried. A configured transition is not unavailable
  # merely because its plot had not yet been rendered at the initial check.
  availability <- rbind(availability, data.frame(component = "sex_transition",
    status = hermaphroditism$status, reason = hermaphroditism$reason,
    stringsAsFactors = FALSE))
  utils::write.csv(availability,
    file.path(output_dir, "av.csv"),
    row.names = FALSE, na = "")
  if (nrow(plot_table)) plot_table <- ss3_select_population_biology_figures(plot_table,
    hermaphroditism = hermaphroditism)
  if (nrow(plot_table)) {
    plot_table <- plot_table[order(match(plot_table$native_function,
      c("ss3diags2::ss3plot_growth", "ss3diags2::ss3plot_sr",
        "ss3diags2::ss3plot_tvdevs", "r4ss::SSplotNumbers",
        "r4ss::SSplotBiology", "r4ss::SSplotSpawnrecruit", "r4ss::SSplotRecdevs")),
      suppressWarnings(as.numeric(plot_table$subplot)), plot_table$output_filename), , drop = FALSE]
    utils::write.csv(plot_table[, c("native_function", "subplot", "component", "biological_process",
      "title", "description", "native_caption", "output_filename", "path", "plot_data_signature", "presentation_selected",
      "selection_reason"), drop = FALSE],
      file.path(output_dir, "fig.csv"), row.names = FALSE, na = "")
  } else {
    utils::write.csv(data.frame(native_function = character(), subplot = character(),
      component = character(), biological_process = character(), title = character(), description = character(), native_caption = character(), output_filename = character(),
      path = character(), presentation_selected = logical(), selection_reason = character()),
      file.path(output_dir, "fig.csv"),
      row.names = FALSE, na = "")
  }
  list(plots = plot_table,
    presentation_plots = if (nrow(plot_table)) plot_table[plot_table$presentation_selected, , drop = FALSE] else plot_table,
    unavailable = unique(unavailable),
    options = ss3_biology_option_summary(parsed, ss3_version))
}

ss3_population_biology_markdown <- function(parsed, ss3_version, plot_table,
                                            unavailable, from_dir, image_width = NULL,
                                            presentation = FALSE, unit_labels = NULL) {
  section_heading <- if (presentation) "##" else "###"
  figure_heading <- if (presentation) "##" else "####"
  narrative <- ss3_biology_narrative(parsed, ss3_version)
  relative_path <- function(path) {
    target <- strsplit(normalizePath(path, winslash = "/"), "/", fixed = TRUE)[[1L]]
    origin <- strsplit(normalizePath(from_dir, winslash = "/"), "/", fixed = TRUE)[[1L]]
    common <- 0L
    for (i in seq_len(min(length(target), length(origin)))) {
      if (!identical(tolower(target[[i]]), tolower(origin[[i]]))) break
      common <- i
    }
    if (!common || !identical(tolower(target[[1L]]), tolower(origin[[1L]]))) {
      return(normalizePath(path, winslash = "/"))
    }
    paste(c(rep("..", length(origin) - common), target[(common + 1L):length(target)]),
      collapse = "/")
  }
  description_for <- function(figure) {
    component <- figure$component[[1L]]
    if (component == "population_structure") {
      description <- figure$description[[1L]]
      if (grepl("population component indicated by its title", description, ignore.case = TRUE)) {
        dimension <- if (grepl("by length", figure$title[[1L]], ignore.case = TRUE)) "length" else "age"
        return(paste0("Bubble size represents estimated abundance; the red line shows mean ",
          dimension, " through time where available."))
      }
      return(description)
    }
    if (component == "growth") {
      status <- if (identical(figure$native_function[[1L]], "ss3diags2::ss3plot_growth")) {
        "The native ss3diags2 growth plot uses the saved model growth parameters. Its shaded variability band, where shown, is modelled growth variability and not an observation interval."
      } else {
        narrative$growth_variability
      }
      return(paste(narrative$growth, status))
    }
    if (component == "natural_mortality") return(narrative$mortality)
    if (component == "stock_recruit") return(narrative$stock_recruit)
    if (component == "recruitment_variability") {
      return("Log-scale recruitment deviations from the fitted stock–recruit relationship; values are dimensionless.")
    }
    if (component == "time_varying") {
      if (grepl("natural mortality", figure$biological_process[[1L]], ignore.case = TRUE)) {
        description <- narrative$mortality
        if (presentation) description <- sub(
          " The native age-specific panel is included only when the saved report provides it\\.$", "", description)
        return(description)
      }
      # The native figure title and numbered caption identify these saved series;
      # the generic source-provenance sentence adds no scientific information.
      return("")
    }
    figure$description[[1L]]
  }
  units_for <- function(figure) {
    if (presentation || is.null(unit_labels) || !length(unit_labels)) return(character())
    title <- tolower(figure$title[[1L]])
    component <- figure$component[[1L]]
    take <- function(key) {
      value <- unit_labels[[key]]
      if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) character() else
        paste0(switch(key, length = "Length", weight = "weight", biomass = "spawning biomass",
          recruitment = "recruitment", fishing_mortality = "fishing mortality", key),
          " (", value, ")")
    }
    if (component == "growth") return(take("length"))
    if (component %in% c("length_weight", "weight_at_age")) {
      return(unique(c(if (component == "length_weight") take("length") else character(), take("weight"))))
    }
    if (component == "population_structure" && grepl("by length", title)) return(take("length"))
    if (component == "stock_recruit") return(c(take("biomass"), take("recruitment")))
    # Recruitment deviations are log-scale multipliers, not recruitment counts.
    if (component == "recruitment_variability") return(character())
    if (component == "natural_mortality") {
      value <- unit_labels[["fishing_mortality"]]
      return(if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) character() else
        paste0("Natural mortality (", value, ")"))
    }
    if (component == "spawning_output") return(take("biomass"))
    character()
  }
  report_caption_text <- function(description, units) {
    text <- if (is.null(description) || !length(description)) "" else
      as.character(description[[1L]])
    text <- gsub("\\s*Estimated in phases?\\s+-?[0-9]+(\\s*,\\s*-?[0-9]+)*\\.?",
      "", text, ignore.case = TRUE, perl = TRUE)
    text <- gsub("\\s*Fixed/not estimated\\s*\\(saved parameter phase values:[^)]+\\)",
      "", text, ignore.case = TRUE, perl = TRUE)
    text <- gsub("Recruitment variability parameters:?\\s*\\.?\\s*$", "", text,
      ignore.case = TRUE, perl = TRUE)
    text <- gsub("\\s+([,.;:])", "\\1", text, perl = TRUE)
    text <- gsub("\\.\\s*\\.", ".", text, perl = TRUE)
    text <- trimws(gsub("\\s{2,}", " ", text, perl = TRUE))
    text <- sub("[,;:.]+$", "", text)
    if (length(units)) text <- paste0(text, if (nzchar(text)) ". " else "",
      "Units: ", paste(units, collapse = "; "), ".")
    text
  }
  lines <- c(paste(section_heading, "Population Biology {data-section=\"Population Biology\"}"), "",
    "The figures and descriptions below are generated from the selected assessment's saved output. Native ss3diags2 plots are preferred; native r4ss plots fill documented gaps or are used when ss3diags2 cannot represent the saved values. Each figure is shown separately so labels and detail remain visible; only empty or byte-identical duplicate plots are filtered. Model-option codes are translated only for documented SS3 versions. Fixed versus estimated status is reported when saved parameter phases support it. No FLR conversion is used.",
    "", narrative$structure, "",
    "The text reports recorded model structure and assumptions; it does not interpret stock status or evaluate the assessment.", "")
  for (i in seq_len(nrow(plot_table))) {
    figure <- plot_table[i, , drop = FALSE]
    caption <- paste0(figure$title[[1L]],
      if (length(units_for(figure))) paste0(". Units: ", paste(units_for(figure), collapse = "; ")) else "",
      ".")
    image_class <- if (identical(figure$component[[1L]], "time_varying"))
      ".biology-figure .time-varying-figure" else ".biology-figure"
    image_attributes <- paste(c(paste0("#fig-biology-", i), image_class,
      if (is.null(image_width)) NULL else paste0("width=", image_width),
      paste0('fig-cap=\"', gsub('\\\"', "'", caption), '\"')),
      collapse = " ")
    description <- description_for(figure)
    if (identical(as.character(figure$subplot[[1L]]), "31") &&
        identical(as.character(figure$native_function[[1L]]), "r4ss::SSplotBiology")) {
      info <- ss3_hermaphroditism_info(parsed, plot_table)
      if (identical(info$status, "available")) {
        parameter_text <- if (is.data.frame(info$parameters) && nrow(info$parameters)) {
          paste(vapply(seq_len(nrow(info$parameters)), function(j) {
            row <- info$parameters[j, , drop = FALSE]
            uncertainty <- if (all(is.finite(c(row$standard_error, row$lower_95, row$upper_95))))
              paste0("; SE ", signif(row$standard_error, 3), "; 95% interval ",
                signif(row$lower_95, 4), " to ", signif(row$upper_95, 4)) else
                  "; uncertainty unavailable"
            paste0(row$parameter, " = ", signif(row$value, 4), " (", row$status, uncertainty, ")")
          }, character(1)), collapse = "; ")
        } else "Transition parameters were not available in the saved parameter table."
        male_fraction <- info$male_spawning_output_fraction
        onset <- if (is.finite(info$first_age))
          paste0("Transition is applied from age ", info$first_age, " in ", info$season, ".") else
          "The onset age and season are unavailable in the saved schedule."
        details <- paste0(onset, " The model has ", parsed$nareas, " areas and ", parsed$N_bio_patterns,
          " biological pattern(s); the native transition curve is the configured age schedule. ",
          "The accompanying female-fraction panel is for the terminal assessment year and keeps areas separate. ",
          "Parameters: ", parameter_text,
          if (length(male_fraction) == 1L && is.finite(male_fraction))
            paste0(". Male spawning-output fraction included in total SSB: ", signif(male_fraction, 4), ".") else ".")
        description <- paste(description, details)
      }
    }
    if (!presentation) description <- report_caption_text(description, units_for(figure))
    alt_text <- if (nzchar(description)) description else figure$title[[1L]]
    image_line <- paste0("![", gsub("[\\[\\]]", "", alt_text), "](<",
      relative_path(figure$path[[1L]]), ">){", image_attributes, "}")
    if (presentation) {
      # The heading and explanatory paragraph already describe the image.
      image_line <- paste0("![](<", relative_path(figure$path[[1L]]),
        ">){", image_class, ' fig-alt="', gsub('"', "'", alt_text, fixed = TRUE), '"}')
      lines <- c(lines, paste0(figure_heading, " ", figure$title[[1L]]), "",
        description, "", image_line, "")
    } else {
      # Keep explanatory prose outside the Quarto figure block. Otherwise it can
      # become part of the figure caption and repeat parameter-phase details.
      lines <- c(lines, paste0(figure_heading, " ", figure$title[[1L]]), "",
        image_line, "", description, "")
    }
  }
  paste(lines, collapse = "\n")
}
