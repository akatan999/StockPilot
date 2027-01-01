# Shared render-only forecast content for assessment reports and presentations.
# Inputs are the validated, saved stochastic forecast outputs; this module does
# not execute SS3 or recalculate simulations.

# Concise, shared forecast view for review documents and both presentation modes.
# Source tables and saved forecast draws remain untouched; this only selects,
# formats, and labels existing values.
ss3_forecast_assessment_warning <- function(bundle) {
  convergence <- bundle$convergence
  if (!is.data.frame(convergence) || !all(c("metric", "report_text_value") %in% names(convergence))) return("")
  gradient <- suppressWarnings(as.numeric(convergence$report_text_value[convergence$metric == "convergence_level"][1L]))
  starter <- file.path(bundle$assessment_dir %||% "", "starter.ss")
  if (!is.finite(gradient)) return("")
  if (is.finite(bundle$settings$convergence_criterion %||% NA_real_)) {
    tolerance <- bundle$settings$convergence_criterion
  } else {
    if (!file.exists(starter)) return("")
    line <- grep("final convergence criteria|converge_criterion", readLines(starter, warn = FALSE),
      value = TRUE, ignore.case = TRUE)
    if (!length(line)) return("")
    tolerance <- suppressWarnings(as.numeric(sub("^\\s*([-+0-9.eE]+).*$", "\\1", line[[1L]])))
  }
  if (!is.finite(tolerance) || gradient <= tolerance) return("")
  paste0("Saved assessment convergence level ", format(gradient, scientific = TRUE, digits = 6),
    " exceeds the configured final criterion ", format(tolerance, scientific = TRUE),
    ". Forecasts use the saved assessment; this warning remains unresolved.")
}

ss3_forecast_saved_year_roles <- function(forecast_output_dir, end_year = NA_integer_) {
  files <- if (!is.null(forecast_output_dir) && dir.exists(forecast_output_dir))
    list.files(forecast_output_dir, pattern = "^forecast\\.ss$", recursive = TRUE,
      full.names = TRUE, ignore.case = TRUE) else character()
  if (length(files)) {
    preferred <- files[grepl("scenario_FMSY_x1_0", files, fixed = TRUE)]
    file <- if (length(preferred)) preferred[[1L]] else files[[1L]]
    lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
    header <- grep("year\\s+seas\\s+fleet\\s+catch_or_F\\s+basis", lines,
      ignore.case = TRUE, perl = TRUE)
    if (length(header)) {
      rows <- lines[seq.int(header[[1L]] + 1L, length(lines))]
      rows <- rows[grepl("^\\s*[0-9]{4}\\s+[0-9]+\\s+[0-9]+\\s+[-+0-9.eE]+\\s+[0-9]+\\s*$", rows, perl = TRUE)]
      if (length(rows)) {
        z <- tryCatch(utils::read.table(text = paste(rows, collapse = "\n"),
          col.names = c("year", "season", "fleet", "input", "basis")),
          error = function(e) NULL)
        if (is.data.frame(z) && nrow(z)) {
          fixed <- sort(unique(as.integer(z$year[z$basis == 2L])))
          f_years <- sort(unique(as.integer(z$year[z$basis == 99L])))
          if (length(fixed) && length(f_years)) return(list(
            intermediate_years = fixed, scenario_F_years = f_years,
            source = normalizePath(file, winslash = "/")))
        }
      }
    }
  }
  if (length(end_year) == 1L && is.finite(end_year)) return(list(
    intermediate_years = as.integer(end_year) + 1L,
    scenario_F_years = seq.int(as.integer(end_year) + 2L,
      as.integer(end_year) + 3L), source = "derived from saved assessment end year; forecast.ss unavailable"))
  list(intermediate_years = integer(), scenario_F_years = integer(), source = "unavailable")
}

ss3_forecast_display_years <- function(table, end_year, biomass_reference = NULL,
    forecast_output_dir = NULL) {
  if (length(end_year) != 1L || !is.finite(end_year)) return(table)
  roles <- ss3_forecast_saved_year_roles(forecast_output_dir, end_year)
  intermediate <- if (length(roles$intermediate_years)) roles$intermediate_years[[1L]] else as.integer(end_year) + 1L
  advice <- if (length(roles$scenario_F_years)) roles$scenario_F_years[[1L]] else intermediate + 1L
  subsequent <- advice + 1L
  # Older scenario exports named first-year F, catch and SSB as 2027, with the
  # following-year SSB as 2028. Translate those legacy headings to actual
  # calendar years from forecast.ss, without changing any saved values.
  legacy <- any(grepl("^(Realized reported F|Reported F|Catch|SSB) 2027 ", names(table))) &&
    any(grepl("^(Relative SSB|SSB) 2028 ", names(table)))
  if (legacy) {
  for (i in seq_along(names(table))) {
    n <- names(table)[i]
    if (grepl("^(Realized reported F|Reported F|Catch|SSB) 2027 ", n))
      n <- sub("2027", advice, n, fixed = TRUE)
    else if (grepl("^(Relative SSB|SSB) 2028 ", n))
      n <- sub("2028", subsequent, n, fixed = TRUE)
    else if (startsWith(n, "Catch change 2026 to 2027"))
      n <- sub("2026 to 2027", paste(intermediate, "to", advice), n, fixed = TRUE)
    else if (startsWith(n, "SSB change 2027 to 2028"))
      n <- sub("2027 to 2028", paste(advice, "to", subsequent), n, fixed = TRUE)
    names(table)[i] <- n
  }
  }
  table
}

ss3_forecast_reporting_prepare <- function(forecast_output_dir, output_dir,
    format = c("presentation", "report"), forecast_options = NULL,
    unit_labels = NULL, unit_spec = NULL, historical_parsed = NULL) {
  format <- match.arg(format)
  required <- c("stochastic_catch_scenario_table.csv", "technical_summary.txt")
  if (is.null(forecast_output_dir) || !dir.exists(forecast_output_dir))
    return(list(status = "unavailable", reason = "Saved forecast output directory is unavailable.", markdown = ""))
  missing <- required[!file.exists(file.path(forecast_output_dir, required))]
  if (length(missing))
    return(list(status = "unavailable", reason = paste(missing, collapse = " "), markdown = ""))
  if (is.null(forecast_options)) forecast_options <- list()
  if (is.null(forecast_options$probability_plot)) forecast_options$probability_plot <- TRUE
  plot_files <- c(
    historical_projected_four_panel = "fc-01.png",
    relative_biomass_fishing_mortality = "fc-02.png",
    catch_vs_F_over_reference = "fc-03.png",
    subsequent_SSB_vs_F_over_reference = "fc-04.png",
    historical_projected_kobe = "fc-05.png",
    forecast_kobe_density = "fc-06.png",
    probability_of_risk = "fc-07.png")
  saved_plot_names <- c(
    historical_projected_four_panel = "historical_projected_four_panel.png",
    relative_biomass_fishing_mortality = "relative_biomass_fishing_mortality.png",
    catch_vs_F_over_reference = "catch_vs_F_over_reference.png",
    subsequent_SSB_vs_F_over_reference = "subsequent_SSB_vs_F_over_reference.png",
    historical_projected_kobe = "historical_projected_kobe.png",
    forecast_kobe_density = "forecast_kobe_density.png",
    probability_of_risk = "probability_of_risk.png")
  # Stage render-only assets beside the generated report. The saved forecast
  # bundle remains immutable; missing plot products are recovered from its
  # saved draws using the existing ss3diags2-based plotting functions.
  plots_dir <- file.path(output_dir, "f")
  dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)
  source_plots_dir <- file.path(forecast_output_dir, "plots")
  for (i in seq_along(plot_files)) {
    key <- names(plot_files)[[i]]
    candidates <- c(file.path(source_plots_dir, unname(plot_files[[i]])),
      file.path(source_plots_dir, unname(saved_plot_names[[key]])),
      file.path(forecast_output_dir, unname(saved_plot_names[[key]])))
    existing <- candidates[file.exists(candidates)]
    src <- if (length(existing)) existing[[1L]] else candidates[[1L]]
    dest <- file.path(plots_dir, unname(plot_files[[i]]))
    # The validated forecast directory is authoritative. Replace a previously
    # staged image when a run switches to a different saved forecast bundle.
    if (file.exists(src)) file.copy(src, dest, overwrite = TRUE)
  }
  saved_draws_path <- file.path(forecast_output_dir, "stochastic_forecast_draws.rds")
  saved_reports_path <- file.path(forecast_output_dir, "hessian_forecast_reports.rds")
  saved_scenario_path <- file.path(forecast_output_dir, "stochastic_catch_scenario_table.csv")
  saved_draws <- if (file.exists(saved_draws_path)) readRDS(saved_draws_path) else NULL
  saved_reports <- if (file.exists(saved_reports_path)) readRDS(saved_reports_path) else
    if (length(historical_parsed$endyr)) list(list(endyr = historical_parsed$endyr)) else NULL
  saved_scenarios <- if (file.exists(saved_scenario_path))
    utils::read.csv(saved_scenario_path, stringsAsFactors = FALSE, check.names = FALSE) else NULL
  technical_lines <- readLines(file.path(forecast_output_dir, "technical_summary.txt"),
    warn = FALSE, encoding = "UTF-8")
  technical_line <- function(prefix) {
    hit <- grep(paste0("^", prefix), technical_lines, value = TRUE)
    if (length(hit)) hit[[1L]] else ""
  }
  technical_reference_value <- function(line) {
    hit <- regexec("=\\s*([-+0-9.eE]+)", line, perl = TRUE)
    parts <- regmatches(line, hit)[[1L]]
    if (length(parts) < 2L) return(NA_real_)
    suppressWarnings(as.numeric(parts[[2L]]))
  }
  selected_F_line <- technical_line("Selected F reference:")
  if (!nzchar(selected_F_line)) selected_F_line <- technical_line("Selected F reference point:")
  f_unit <- if (grepl("proportion|exploitation|dimensionless", selected_F_line, ignore.case = TRUE))
    "proportion" else if (grepl("yr|year", selected_F_line, ignore.case = TRUE)) "yr^-1" else ""
  f_unit_suffix <- if (nzchar(f_unit)) paste0(" (", f_unit, ")") else ""
  selected_SSB_line <- technical_line("Selected SSB denominator:")
  selected_F_value <- technical_reference_value(selected_F_line)
  selected_SSB_value <- technical_reference_value(selected_SSB_line)
  selected_reference_field <- function(line, fallback) {
    field <- sub("^.*[[:space:]]([^[:space:]=]+)[[:space:]]*=.*$", "\\1", line, perl = TRUE)
    if (!nzchar(line) || identical(field, line) || !nzchar(field)) fallback else field
  }
  selected_F_field <- selected_reference_field(selected_F_line, "selected fishing reference")
  selected_SSB_field <- selected_reference_field(selected_SSB_line, "selected biomass reference")
  if (length(saved_draws$mvln)) {
    forecast_inputs <- list.files(forecast_output_dir, pattern = "^forecast[.]ss$",
      recursive = TRUE, full.names = TRUE)
    aliases <- if (length(forecast_inputs))
      forecast_msy_aliases(forecast_inputs[[1L]], historical_parsed) else NULL
    if (length(aliases)) saved_draws$mvln <- lapply(saved_draws$mvln, function(mv) {
      mv$reference_aliases <- aliases
      mv
    })
  }
  forecast_year_roles <- if (length(saved_reports))
    ss3_forecast_saved_year_roles(forecast_output_dir, saved_reports[[1L]]$endyr) else
      ss3_forecast_saved_year_roles(forecast_output_dir)
  if (length(forecast_year_roles$intermediate_years) || length(forecast_year_roles$scenario_F_years)) {
    calendar_rows <- rbind(
      if (length(forecast_year_roles$intermediate_years)) data.frame(role = "Fixed-catch bridge",
        year = forecast_year_roles$intermediate_years, stringsAsFactors = FALSE) else NULL,
      if (length(forecast_year_roles$scenario_F_years)) data.frame(role = "F-controlled scenario",
        year = forecast_year_roles$scenario_F_years, stringsAsFactors = FALSE) else NULL)
    calendar_rows$source <- forecast_year_roles$source
    utils::write.csv(calendar_rows, file.path(output_dir, "forecast-calendar-validation.csv"),
      row.names = FALSE, fileEncoding = "UTF-8")
  }

  reference_changes <- FALSE
  corrected_summary <- NULL
  if (length(saved_draws$mvln) && length(forecast_year_roles$intermediate_years) &&
      all(is.finite(c(selected_F_value, selected_SSB_value)))) {
    b <- list(SSB = selected_SSB_value, SSB_name = selected_SSB_field)
    f <- list(F = selected_F_value, F_name = selected_F_field)
    original <- saved_draws$mvln
    saved_draws$mvln <- lapply(original, forecast_configure_mv_references, reference_B = b, reference_F = f)
    reference_changes <- any(vapply(names(original), function(nm) {
      a <- original[[nm]]$kb
      z <- saved_draws$mvln[[nm]]$kb
      !isTRUE(all.equal(a$stock, z$stock)) || !isTRUE(all.equal(a$harvest, z$harvest))
    }, logical(1)))
    if (reference_changes) {
      endyr <- forecast_year_roles$intermediate_years[1L] - 1L
      final <- max(vapply(saved_draws$mvln, function(mv) max(mv$kb$year), numeric(1)))
      first <- min(vapply(saved_draws$mvln, function(mv) min(mv$kb$year), numeric(1)))
      all_stocks <- lapply(names(original), function(nm) {
        st <- ss3diags2::ss3stk(saved_draws$mvln[[nm]], output = "iters", name = nm)
        attr(st, "endyr") <- endyr
        st
      })
      saved_draws$stocks <- FLCore::FLStocks(stats::setNames(all_stocks, names(original)))
      attr(saved_draws$stocks, "endyr") <- endyr
      resolved <- c(file.path(forecast_output_dir, "resolved-forecast-config.R"),
        file.path(dirname(forecast_output_dir), "resolved-forecast-config.R"))
      resolved <- resolved[file.exists(resolved)]
      forecast_config <- if (length(resolved)) dget(resolved[1L]) else list()
      probs <- forecast_config$stochastic_interval %||% c(.025, .975)
      relative <- forecast_mvn_trajectory_figures(saved_draws, first, final, endyr + 1L,
        selected_F_field, selected_SSB_field,
        f_units = forecast_config$f_units %||% f_unit,
        ssb_units = forecast_config$ssb_units %||% unit_labels$spawning_output,
        catch_units = forecast_config$catch_units %||% unit_labels$catch,
        recruitment_units = forecast_config$recruitment_units %||% unit_labels$recruitment,
        recruitment_scale = forecast_config$recruitment_scale %||% unit_labels$recruitment_scale %||% 1,
        probs = probs)$relative
      scenarios <- data.frame(scenario_label = saved_scenarios$Scenario,
        multiplier = as.numeric(saved_scenarios[["F multiplier"]]))
      comparisons <- forecast_mvn_comparison_figures(saved_draws, scenarios,
        selected_F_value, selected_SSB_value, selected_F_field, selected_SSB_field,
        intermediate_year = endyr + 1L)
      plots <- list(relative_biomass_fishing_mortality = relative,
        catch_vs_F_over_reference = comparisons$catch_vs_F,
        subsequent_SSB_vs_F_over_reference = comparisons$subsequent_SSB_vs_F)
      for (nm in names(plots)) ggplot2::ggsave(file.path(plots_dir, plot_files[[nm]]),
        plots[[nm]], width = 9, height = 6.5, dpi = 180, bg = "white")
      corrected_summary <- lapply(saved_draws$mvln, function(mv) {
        d <- as.data.frame(mv$kb)
        list(b = stats::quantile(d$stock[d$year == endyr + 3L], c(probs[1L], .5, probs[2L]),
          type = 8, na.rm = TRUE), f = 100 * mean(d$harvest[d$year == endyr + 2L] > 1, na.rm = TRUE))
      })
      risk_file <- file.path(forecast_output_dir, "probability_of_risk.csv")
      if (file.exists(risk_file) && isTRUE(forecast_options$probability_plot)) {
        risk <- utils::read.csv(risk_file)
        is_f <- risk$event == "F above selected reference"
        for (i in which(is_f)) {
          d <- saved_draws$mvln[[risk$scenario[i]]]$kb
          if (is.null(d)) stop("No saved draws for the forecast risk scenario.")
          risk$risk[i] <- mean(d$harvest[d$year == risk$year[i]] > 1, na.rm = TRUE)
          risk$risk_percent[i] <- risk$risk[i] * 100
        }
        colors <- forecast_scenario_palette(names(original))
        risk_plot <- forecast_mvn_risk_plot(risk, colors)
        if (!is.null(risk_plot)) ggplot2::ggsave(file.path(plots_dir, plot_files[["probability_of_risk"]]),
          risk_plot, width = 10, height = 8, dpi = 180, bg = "white")
      }
    }
  }

  # ss3diags2's stochastic FLStockR object may only contain the configured
  # forecast-history display window. Rebuild the Kobe path from the full saved
  # assessment output whenever it is available; this changes no forecast draw.
  historical_kobe <- file.path(plots_dir, plot_files[["historical_projected_kobe"]])
  if (!is.null(historical_parsed) && !is.null(saved_draws) &&
      !is.null(saved_draws$stocks) && length(saved_draws$stocks) &&
      requireNamespace("ss3diags2", quietly = TRUE) &&
      requireNamespace("FLCore", quietly = TRUE) &&
      exists("forecast_mvn_kobe_figure", mode = "function")) {
    forecast_stock <- saved_draws$stocks[[1L]]
    history_ref <- switch(selected_F_field, annF_Btgt = "Btgt", annF_SPR = "SPR",
      annF_MSY = "MSY", NULL)
    history_stock <- ss3diags2::ss3stk(historical_parsed, output = "mle",
      source = "derived", fwd = FALSE, Fref = history_ref)
    FLCore::refpts(history_stock) <- FLCore::refpts(forecast_stock)
    attr(history_stock, "basis") <- attr(forecast_stock, "basis")
    intermediate_year <- if (length(forecast_year_roles$intermediate_years))
      as.integer(forecast_year_roles$intermediate_years[[1L]]) else
        as.integer(saved_reports[[1L]]$endyr) + 1L
    kobe_plot <- forecast_mvn_kobe_figure(saved_draws, intermediate_year,
      historical_stock = history_stock, reference_SSB_label = selected_SSB_field,
      reference_F_label = selected_F_field,
      reference_SSB_value = selected_SSB_value,
      reference_F_value = selected_F_value)
    ggplot2::ggsave(historical_kobe, kobe_plot, width = 10.5, height = 7.5,
      dpi = 180, bg = "white")
  }

  # The pilot has saved joint draws but not always the derived density plot or
  # quadrant table. Recreate these presentation artifacts from the same saved
  # draws; no forecast calculation or SS3 execution is performed here.
  density_path <- file.path(plots_dir, plot_files[["forecast_kobe_density"]])
  quadrant_path <- file.path(output_dir, "forecast_kobe_quadrant_probabilities.csv")
  if (file.exists(file.path(forecast_output_dir, "forecast_kobe_quadrant_probabilities.csv")) &&
      !file.exists(quadrant_path))
    file.copy(file.path(forecast_output_dir, "forecast_kobe_quadrant_probabilities.csv"), quadrant_path)
  if (!is.null(saved_draws) && !is.null(saved_reports) &&
      is.data.frame(saved_scenarios) && all(c("Scenario", "F multiplier") %in% names(saved_scenarios)) &&
      exists("ss3_forecast_kobe_density_from_saved_draws", mode = "function")) {
    comparison <- data.frame(multiplier = as.numeric(saved_scenarios[["F multiplier"]]),
      scenario_label = as.character(saved_scenarios$Scenario), stringsAsFactors = FALSE)
    ss3_forecast_kobe_density_from_saved_draws(saved_draws, saved_reports, comparison,
      output_png = density_path, output_probabilities = quadrant_path,
      reference_SSB_label = selected_SSB_field, reference_F_label = selected_F_field,
      reference_SSB_value = selected_SSB_value, reference_F_value = selected_F_value)
  }
  available_plots <- plot_files[file.exists(file.path(plots_dir, plot_files))]
  if (identical(forecast_options$probability_plot, FALSE))
    available_plots <- available_plots[names(available_plots) != "probability_of_risk"]
  if (!length(available_plots))
    return(list(status = "unavailable", reason = "No applicable forecast figures are available.", markdown = ""))

  markdown_table <- function(x, highlight_reference = FALSE) {
    cells <- function(row) paste0("| ", paste(gsub("\\|", "\\\\|", row), collapse = " | "), " |")
    rows <- vapply(seq_len(nrow(x)), function(i) {
      values <- unlist(x[i, , drop = FALSE], use.names = FALSE)
      if (highlight_reference && identical(names(x)[[1L]], "F/Fref") &&
          isTRUE(all.equal(suppressWarnings(as.numeric(values[[1L]])), 1.0)))
        values[[1L]] <- paste0("**", values[[1L]], "**")
      cells(values)
    }, character(1))
    paste(c(cells(names(x)), cells(rep("---", ncol(x))), rows), collapse = "\n")
  }
  table <- utils::read.csv(file.path(forecast_output_dir, required[[1L]]),
    stringsAsFactors = FALSE, check.names = FALSE)
  denominator <- grep("^Selected SSB denominator:", readLines(file.path(forecast_output_dir, "technical_summary.txt"),
    warn = FALSE), value = TRUE)
  denominator <- if (length(denominator)) sub("^Selected SSB denominator: ([^ ]+).*$", "\\1", denominator[[1L]]) else NULL
  if (!is.null(corrected_summary)) {
    b <- grep("^Relative SSB ", names(table), value = TRUE)
    fish_risk <- grep("^P\\(F ", names(table), value = TRUE)
    for (i in seq_len(nrow(table))) {
      row <- corrected_summary[[as.character(table$Scenario[i])]]
      if (is.null(row)) stop("Forecast table scenario does not match the saved draws.")
      for (nm in b) {
        at <- if (grepl("lower", nm)) 1L else if (grepl("upper", nm)) 3L else 2L
        table[[nm]][i] <- row$b[at]
      }
      for (nm in fish_risk) table[[nm]][i] <- row$f
    }
    names(table)[match(b, names(table))] <- sub("\\(SSB / .*\\)",
      paste0("(SSB / ", selected_SSB_field, ")"), b)
  }
  if (length(saved_reports)) table <- ss3_forecast_display_years(table,
    saved_reports[[1L]]$endyr, denominator, forecast_output_dir)
  if (!nrow(table) || !all(c("Scenario", "F multiplier") %in% names(table)))
    return(list(status = "calculation_error", reason = "Saved forecast scenario table has an unsupported structure.", markdown = ""))
  summary_lines <- readLines(file.path(forecast_output_dir, "technical_summary.txt"),
    warn = FALSE, encoding = "UTF-8")
  if (length(saved_reports)) {
    end_year <- as.integer(saved_reports[[1L]]$endyr)
    roles <- ss3_forecast_saved_year_roles(forecast_output_dir, end_year)
    fixed_text <- if (length(roles$intermediate_years)) paste(roles$intermediate_years, collapse = ", ") else "unavailable"
    f_text <- if (length(roles$scenario_F_years)) paste(roles$scenario_F_years, collapse = ", ") else "unavailable"
    summary_lines[grepl("fixed-catch intermediate year|F scenarios use the approved deterministic forecast", summary_lines, ignore.case = TRUE)] <-
      paste0("Saved forecast.ss inputs specify fixed-catch year(s) ", fixed_text,
        " and F-controlled year(s) ", f_text, ". The scenario figures and risk probabilities use these saved calendar years.")
  }
  config_text <- ""
  saved_config <- file.path(dirname(forecast_output_dir), "resolved-forecast-config.R")
  if (file.exists(saved_config)) config_text <- paste(readLines(saved_config,
    warn = FALSE, encoding = "UTF-8"), collapse = " ")
  config_value <- function(name, pattern) {
    if (!nzchar(config_text)) return(NA_character_)
    hit <- regexec(paste0("(?:^|[(, ])", name, "\\s*=\\s*", pattern), config_text,
      perl = TRUE)
    parts <- regmatches(config_text, hit)[[1L]]
    if (length(parts) >= 2L) parts[[2L]] else NA_character_
  }
  risk_basis <- config_value("biomass_threshold_basis", '"([^\"]+)"')
  blim_fraction <- suppressWarnings(as.numeric(config_value("blim_fraction", "([-+0-9.eE]+)")))
  btarget_fraction <- suppressWarnings(as.numeric(config_value("btarget_fraction", "([-+0-9.eE]+)")))
  risk_basis_label <- switch(risk_basis,
    equilibrium_B0 = "equilibrium B0",
    dynamic_B0 = paste0("dynamic B0 (mean last ", config_value("dynamic_B0_years", "([0-9]+)"), " fitted years)"),
    regulated_dynamic_B0 = "experimental Regulated Dynamic B0",
    explicit = "explicit biomass thresholds",
    NA_character_)
  risk_blim_label <- if (is.finite(blim_fraction) && !is.na(risk_basis_label))
    paste0("Blim (", format(100 * blim_fraction, trim = TRUE), "% ", risk_basis_label, ")") else "Blim"
  risk_btarget_label <- if (is.finite(btarget_fraction) && !is.na(risk_basis_label))
    paste0("Btarget (", format(100 * btarget_fraction, trim = TRUE), "% ", risk_basis_label, ")") else "Btarget"
  col <- function(pattern) {
    at <- grep(pattern, names(table), ignore.case = TRUE, perl = TRUE)
    if (length(at)) names(table)[at[[1L]]] else NULL
  }
  year_of <- function(name) {
    if (is.null(name) || !length(name) || is.na(name) || !nzchar(name)) return("")
    value <- regmatches(name, regexpr("[0-9]{4}", name, perl = TRUE))
    if (length(value) && nzchar(value)) value else ""
  }
  number_from <- function(x) {
    x <- sub("\\s*\\[.*$", "", gsub(",", "", as.character(x), fixed = TRUE))
    suppressWarnings(as.numeric(x))
  }
  unit_of <- function(name, fallback) {
    if (is.null(name) || !length(name) || is.na(name)) return(fallback)
    z <- regmatches(name, regexpr("\\([^()]+\\)$", name))
    if (!length(z) || !nzchar(z)) return(fallback)
    gsub("^\\(|\\)$", "", z)
  }
  display_factor <- function(name) {
    if (!is.null(unit_spec$display_factors[[name]]))
      return(as.numeric(unit_spec$display_factors[[name]]))
    1
  }
  display_label <- function(name, fallback) {
    value <- if (is.list(unit_labels)) unit_labels[[name]] else NULL
    if (length(value) == 1L && !is.na(value) && nzchar(as.character(value)))
      return(as.character(value))
    fallback
  }
  fmt <- function(x, digits = 0L, factor = 1) {
    value <- number_from(x) * factor
    ifelse(is.na(value), "-", format(round(value, digits), big.mark = ",",
      nsmall = digits, trim = TRUE, scientific = FALSE))
  }
  f_name <- col("^Reported F [0-9]{4}")
  scenario <- if ("Scenario" %in% names(table)) as.character(table$Scenario) else rep("", nrow(table))
  negligible <- !is.na(scenario) & startsWith(scenario, "Negligible fishing (F = ")
  zero_scenario <- negligible | (!is.na(scenario) & scenario == "Exact zero (F = 0)")
  scenario_display <- fmt(table[["F multiplier"]], 1L)
  scenario_display[zero_scenario] <- scenario[zero_scenario]
  fmt_small <- function(x, digits, factor = 1) {
    result <- fmt(x, digits, factor)
    value <- number_from(x) * factor
    keep <- negligible & is.finite(value)
    result[keep] <- format(signif(value[keep], 4L), trim = TRUE, scientific = FALSE, big.mark = ",")
    result
  }
  advice_year <- year_of(f_name)
  next_year <- if (nzchar(advice_year)) as.character(as.integer(advice_year) + 1L) else ""
  catch_names <- grep("^Catch [0-9]{4}(?: median)?(?: \\(|$)", names(table),
    value = TRUE, perl = TRUE)
  catch_for_year <- function(year) {
    hit <- catch_names[vapply(catch_names, year_of, character(1)) == year]
    if (length(hit)) hit[[1L]] else NULL
  }
  intermediate_year <- if ("intermediate_year" %in% names(table) &&
      length(unique(table$intermediate_year)) == 1L)
    as.character(table$intermediate_year[[1L]]) else if (length(forecast_year_roles$intermediate_years))
      as.character(forecast_year_roles$intermediate_years[[1L]]) else ""
  catch_name <- catch_for_year(advice_year)
  catch_year <- advice_year
  intermediate_catch <- catch_for_year(intermediate_year)
  subsequent_catch <- catch_for_year(next_year)
  # Older exports omit later catch columns. Read those quantities from the
  # saved native draws, matching the scenario and calendar year explicitly.
  catch_values <- function(year, column) {
    if (!is.null(column)) return(fmt_small(table[[column]], 0L, display_factor("catch")))
    if (!nzchar(year) || is.null(saved_draws$mvln)) return(rep("-", nrow(table)))
    vapply(seq_len(nrow(table)), function(i) {
      obj <- saved_draws$mvln[[scenario[[i]]]]
      kb <- if (is.list(obj)) obj$kb else NULL
      if (!is.data.frame(kb) || !all(c("year", "Catch") %in% names(kb))) return("-")
      values <- kb$Catch[as.character(kb$year) == year]
      values <- values[is.finite(values)]
      if (!length(values)) return("-")
      value <- stats::median(values)
      if (negligible[[i]]) format(signif(value * display_factor("catch"), 4L),
        trim = TRUE, scientific = FALSE, big.mark = ",") else fmt(value, factor = display_factor("catch"))
    }, character(1))
  }
  ssb_names <- grep("^SSB [0-9]{4} ", names(table), value = TRUE)
  next_ssb <- ssb_names[vapply(ssb_names, year_of, character(1)) == next_year]
  if (!length(next_ssb) && length(ssb_names)) {
    later <- ssb_names[as.integer(vapply(ssb_names, year_of, character(1))) >
      suppressWarnings(as.integer(advice_year))]
    if (length(later)) {
      next_ssb <- later[[1L]]
      next_year <- year_of(next_ssb)
    }
  }
  catch_unit <- display_label("catch", unit_of(catch_name, "tonnes"))
  biomass_unit <- display_label("spawning_output", unit_of(
    if (length(next_ssb)) next_ssb[[1L]] else NULL, "tonnes"))
  catch_change_name <- col("^Catch change")
  ssb_change_name <- col("^SSB change")
  catch_change_status_name <- col("^Catch change status$")
  ssb_change_status_name <- col("^SSB change status$")
  catch_change_years <- if (!is.null(catch_change_name))
    regmatches(catch_change_name, gregexpr("[0-9]{4}", catch_change_name, perl = TRUE))[[1L]] else character()
  p_below <- col("^P\\(SSB .*below Blim")
  p_above <- col("^P\\(SSB .*above .*Btarget")
  risk_year <- function(column) {
    yr <- year_of(column)
    if (nzchar(yr)) yr else next_year
  }
  bridge_audit_file <- file.path(forecast_output_dir, "intermediate-catch-validation.csv")
  bridge_audit <- if (file.exists(bridge_audit_file))
    utils::read.csv(bridge_audit_file, stringsAsFactors = FALSE) else NULL
  p_f <- col("^P\\(F ")
  p_f_year <- year_of(p_f)
  p_f_reference <- if (!is.null(p_f)) {
    ref <- sub("^P\\(F [0-9]{4} above ([^,\\)]+).*$", "\\1", p_f, perl = TRUE)
    if (identical(ref, p_f) || identical(ref, "selected fishing reference")) selected_F_field else ref
  } else selected_F_field
  catch_change_values <- if (!is.null(catch_change_name)) fmt(table[[catch_change_name]], 1L) else rep("-", nrow(table))
  if (!is.null(catch_change_status_name)) {
    st <- as.character(table[[catch_change_status_name]])
    catch_change_values[!is.na(st) & st != "defined"] <- sub("^undefined: ", "Undefined: ",
      st[!is.na(st) & st != "defined"], ignore.case = TRUE)
  }
  ssb_change_values <- if (!is.null(ssb_change_name)) fmt(table[[ssb_change_name]], 1L) else rep("-", nrow(table))
  if (!is.null(ssb_change_status_name)) {
    st <- as.character(table[[ssb_change_status_name]])
    ssb_change_values[!is.na(st) & st != "defined"] <- sub("^undefined: ", "Undefined: ",
      st[!is.na(st) & st != "defined"], ignore.case = TRUE)
  }
  fields <- list(
    f_ratio = list(label = "Scenario / requested apical F multiplier", values = scenario_display),
    reported_f = list(label = paste0("Reported F ", advice_year, f_unit_suffix), values = if (!is.null(f_name)) fmt_small(table[[f_name]], 3L) else rep("-", nrow(table))),
    catch_intermediate_year = list(label = paste0(
      if (is.null(bridge_audit)) "Fixed catch " else "Realised bridge catch ",
      intermediate_year, " (", catch_unit, ")"), values = catch_values(intermediate_year, intermediate_catch)),
    catch_advice_year = list(label = paste0("Catch ", advice_year, " (", catch_unit, ")"), values = catch_values(advice_year, catch_name)),
    catch_subsequent_year = list(label = paste0("Catch ", next_year, " (", catch_unit, ")"), values = catch_values(next_year, subsequent_catch)),
    ssb_subsequent_year = list(label = paste0("SSB ", next_year, " (", biomass_unit, ")"), values = if (length(next_ssb)) fmt(table[[next_ssb[[1L]]]], factor = display_factor("spawning_output")) else rep("-", nrow(table))),
    catch_change = list(label = paste0("Catch change vs ", if (length(catch_change_years)) catch_change_years[[1L]] else "intermediate year", " (%)"), values = catch_change_values),
    ssb_change = list(label = paste0("SSB change ", advice_year, " to ", next_year, " (%)"), values = ssb_change_values),
    p_below_blim = list(label = paste0("P(SSB < ", risk_blim_label, " ", risk_year(p_below), ") (%)"), values = if (!is.null(p_below)) fmt(table[[p_below]], 1L) else rep("-", nrow(table))),
    p_above_btarget = list(label = paste0("P(SSB > ", risk_btarget_label, " ", risk_year(p_above), ") (%)"), values = if (!is.null(p_above)) fmt(table[[p_above]], 1L) else rep("-", nrow(table))),
    ssb_advice_year = list(label = paste0("SSB ", advice_year, " (", biomass_unit, ")"), values = {nm <- ssb_names[vapply(ssb_names, year_of, character(1)) == advice_year]; if (length(nm)) fmt(table[[nm[[1L]]]], factor = display_factor("spawning_output")) else rep("-", nrow(table))}),
    relative_ssb_subsequent_year = list(label = paste0("Relative SSB ", next_year), values = {nm <- col(paste0("^Relative SSB ", next_year)); if (!is.null(nm)) fmt(table[[nm]], 3L) else rep("-", nrow(table))}),
    catch_interval = list(label = paste0("Catch ", catch_year, " 95% PI"), values = {nm <- col(paste0("^Catch ", catch_year, " 95% PI$")); if (!is.null(nm)) gsub("unavailable from the native ss3diags2 MVLN catch field", "-", as.character(table[[nm]]), ignore.case = TRUE) else rep("-", nrow(table))}),
    reported_f_interval = list(label = paste0("Reported F ", advice_year, " (median [95% PI])"), values = if (!is.null(f_name)) as.character(table[[f_name]]) else rep("-", nrow(table))),
    p_f_above_reference = list(label = paste0("P(F ", if (nzchar(p_f_year)) p_f_year else advice_year,
      " > ", p_f_reference, ") (%)"), values = if (!is.null(p_f)) fmt(table[[p_f]], 1L) else rep("-", nrow(table))))
  default_columns <- c("f_ratio", "reported_f", "catch_intermediate_year", "catch_advice_year",
    "catch_subsequent_year", "ssb_subsequent_year",
    "catch_change", "ssb_change", "p_f_above_reference", "p_below_blim", "p_above_btarget")
  selected <- forecast_options$scenario_table_columns
  if (is.null(selected)) selected <- default_columns
  selected <- unique(as.character(selected))
  has_native_F <- all(c("Requested apical F","Realized apical F","SS3 restriction") %in% names(table))
  if (has_native_F) {
    fields$apical <- list(label="Apical F requested / realized", values=paste0(
      fmt(table[["Requested apical F"]],3L)," / ",fmt(table[["Realized apical F"]],3L),
      ifelse(table[["SS3 restriction"]]=="Uncapped","",paste0(" (",table[["SS3 restriction"]],")"))))
    selected <- unique(append(selected, "apical", after=1L))
  }
  unknown <- setdiff(selected, names(fields))
  if (length(unknown))
    return(list(status = "calculation_error", reason = paste("Unknown forecast table column key(s):", paste(unknown, collapse = ", ")), markdown = ""))
  selected <- selected[vapply(selected, function(key) {
    values <- fields[[key]]$values
    length(values) == nrow(table) && any(!is.na(values) & nzchar(as.character(values)) & as.character(values) != "-")
  }, logical(1))]
  if (!length(selected))
    return(list(status = "unavailable", reason = "No configured forecast scenario table columns are available.", markdown = ""))
  concise <- as.data.frame(stats::setNames(lapply(selected, function(key) fields[[key]]$values),
    vapply(selected, function(key) fields[[key]]$label, character(1))),
    stringsAsFactors = FALSE, check.names = FALSE)
  utils::write.csv(concise, file.path(output_dir, "working-group-stochastic-scenario-table.csv"),
    row.names = FALSE, na = "-", fileEncoding = "UTF-8")

  line_value <- function(prefix) {
    value <- grep(paste0("^", prefix), summary_lines, value = TRUE)
    if (length(value)) trimws(sub(paste0("^", prefix), "", value[[1L]])) else ""
  }
  threshold <- gsub(";?\\s*joint draw", "", line_value("Risk thresholds:"), perl = TRUE)
  threshold <- gsub("\\s*;\\s*", "; ", trimws(threshold), perl = TRUE)
  basis <- trimws(gsub("_", " ", sub("\\s*\\|.*$", "", line_value("Biomass threshold basis:")), fixed = TRUE))
  if (!nzchar(threshold) && !is.na(risk_basis_label) &&
      is.finite(blim_fraction) && is.finite(btarget_fraction)) {
    threshold <- paste0("Blim = ", format(100 * blim_fraction, trim = TRUE), "% of ",
      risk_basis_label, "; Btarget = ", format(100 * btarget_fraction, trim = TRUE),
      "% of ", risk_basis_label)
    basis <- gsub("_", " ", risk_basis, fixed = TRUE)
  }
  simulation_count <- sub("^.*?:\\s*", "", line_value("Simulations per scenario:"))
  selected_f <- line_value("Selected F reference:")
  selected_ssb <- line_value("Selected SSB denominator:")
  selected_reference_field <- function(value, fallback) {
    field <- sub("^.*?:\\s*([^[:space:]=]+)\\s*=.*$", "\\1", value, perl = TRUE)
    if (!nzchar(value) || identical(field, value) || !nzchar(field)) fallback else field
  }
  selected_f_field <- selected_reference_field(selected_f, "selected fishing reference")
  selected_ssb_field <- selected_reference_field(selected_ssb, "selected biomass reference")
  selected_ssb <- gsub("assessment biomass units", biomass_unit, selected_ssb,
    fixed = TRUE)
  threshold <- gsub("assessment biomass units", biomass_unit, threshold,
    fixed = TRUE)
  proxy_line <- grep("assessment metadata identifies", summary_lines,
    value = TRUE, ignore.case = TRUE)
  proxy <- if (length(proxy_line)) sub(
    "^.*?assessment metadata identifies\\s*", "", proxy_line[[1L]],
    ignore.case = TRUE, perl = TRUE) else ""
  compact_reference <- function(value, digits) {
    if (!nzchar(value)) return("")
    match <- regexec("^(.+?=\\s*)([-+]?[0-9]+(?:\\.[0-9]+)?)(.*)$", value, perl = TRUE)
    parts <- regmatches(value, match)[[1L]]
    if (length(parts) != 4L) return(value)
    number <- suppressWarnings(as.numeric(parts[[3L]]))
    if (is.na(number)) return(value)
    paste0(parts[[2L]], format(round(number, digits), big.mark = ",",
      nsmall = digits, trim = TRUE, scientific = FALSE), parts[[4L]])
  }
  selected_f <- compact_reference(selected_f, 3L)
  selected_ssb <- compact_reference(selected_ssb, 0L)
  inputs_path <- file.path(forecast_output_dir, "technical", "technical_scenario_inputs.csv")
  if (!file.exists(inputs_path)) inputs_path <- file.path(forecast_output_dir, "technical_scenario_inputs.csv")
  inputs <- if (file.exists(inputs_path)) utils::read.csv(inputs_path, stringsAsFactors = FALSE, check.names = FALSE) else data.frame()
  intermediate <- ""
  if (nrow(inputs)) {
    catch_cols <- grep("^catch_[0-9]{4}$", names(inputs), value = TRUE)
    fixed <- catch_cols[vapply(catch_cols, function(nm) length(unique(stats::na.omit(inputs[[nm]]))) == 1L, logical(1))]
    if (length(fixed)) {
      intermediate_year <- if (length(forecast_year_roles$intermediate_years))
        forecast_year_roles$intermediate_years[[1L]] else year_of(fixed[[1L]])
      intermediate <- paste0(intermediate_year, " fixed catch ",
        format(round(unique(stats::na.omit(inputs[[fixed[[1L]]]]))[1L] * display_factor("catch")), big.mark = ",", trim = TRUE, scientific = FALSE),
        " ", catch_unit)
    }
  }
  if (!is.null(bridge_audit)) {
    requested <- unique(bridge_audit$requested_tonnes)
    realised <- range(bridge_audit$realised_tonnes)
    if (length(requested) == 1L && all(is.finite(c(requested, realised))))
      intermediate <- paste0(intermediate_year, " requested ", fmt(requested),
        " tonnes; realised ", paste(unique(fmt(realised)), collapse = " to "), " tonnes")
  }
  multipliers <- sort(unique(suppressWarnings(as.numeric(table[["F multiplier"]]))))
  fleet_path <- file.path(forecast_output_dir, "technical", "fleet_scenario_details.csv")
  if (!file.exists(fleet_path)) fleet_path <- file.path(forecast_output_dir, "fleet_scenario_details.csv")
  fleet_count <- if (file.exists(fleet_path)) {
    ftab <- utils::read.csv(fleet_path, stringsAsFactors = FALSE)
    if ("fleet" %in% names(ftab)) length(unique(ftab$fleet)) else NA_integer_
  } else NA_integer_
  fleet_text <- if (is.na(fleet_count)) "saved assessment fleet allocation" else {
    ftab <- utils::read.csv(fleet_path, stringsAsFactors = FALSE)
    fleet_catch_cols <- grep("^catch_[0-9]{4}$", names(ftab), value = TRUE)
    fixed_fleet_cols <- fleet_catch_cols[vapply(fleet_catch_cols, function(nm) {
      by_fleet <- split(ftab[[nm]], ftab$fleet)
      all(vapply(by_fleet, function(v) length(unique(stats::na.omit(v))) <= 1L, logical(1)))
    }, logical(1))]
    if (length(fixed_fleet_cols) && fleet_count > 0L) {
      allocation <- aggregate(ftab[[fixed_fleet_cols[[1L]]]], list(fleet = ftab$fleet), sum, na.rm = TRUE)
      total_allocation <- sum(allocation$x[is.finite(allocation$x)], na.rm = TRUE)
      if (is.finite(total_allocation) && total_allocation > 0) {
        allocation$share <- 100 * allocation$x / total_allocation
        paste(paste0("Fleet ", allocation$fleet, " ",
          format(round(allocation$share), trim = TRUE), "%"), collapse = "; ")
      } else "unavailable in saved forecast inputs"
    } else paste0("saved allocation across ", fleet_count, " fleet",
      if (fleet_count == 1L) "" else "s")
  }
  scenario_year_text <- if (length(forecast_year_roles$scenario_F_years))
    paste(forecast_year_roles$scenario_F_years, collapse = ", ") else
      paste(if (nzchar(advice_year)) advice_year else catch_year, "to", next_year)
  assumptions <- c(
    paste0("**Intermediate:** ", if (nzchar(intermediate)) intermediate else "saved intermediate-year catch",
      "  |  **F-controlled years:** ", scenario_year_text),
    paste0("**F scenarios:** ", length(multipliers), " (", paste(format(multipliers, trim = TRUE, scientific = FALSE), collapse = ", "),
      ") x Fref  |  **Fleet allocation:** ", fleet_text),
    paste0("**Simulations:** ", if (nzchar(simulation_count)) simulation_count else "saved setting",
      " per scenario", if (nzchar(selected_f)) paste0("  |  **Fref:** ", selected_f) else "",
      if (nzchar(selected_ssb)) paste0("  |  **SSB reference:** ", selected_ssb) else ""),
    if (nzchar(proxy)) paste0("**Reference-point note:** ", proxy),
    if (nzchar(threshold)) paste0("**Biomass thresholds:** ", threshold,
      if (nzchar(basis)) paste0("  |  **B0 basis:** ", basis) else ""))
  if (has_native_F && any(table[["SS3 restriction"]] != "Uncapped"))
    assumptions <- c(assumptions, paste0("**SS3 restriction:** The annual apical multiplier was limited to ",
      max(table[["Realized apical F"]]), ". Higher requests can give identical outcomes. Reported F follows the assessment definition."))
  assumptions_md <- paste(assumptions, collapse = "  \n")
  uncertainty_md <- paste(
    "*Uncertainty limitation:* The native joint MVLN propagates saved covariance in fitted and derived quantities, including predicted recruitment and paired reference points.",
    "Additional future recruitment process and implementation error are not simulated.",
    "Catch is fixed at the saved scenario value in these draws, so a catch prediction interval is not available from this sampler.",
    "Zero observed events do not establish zero underlying risk.")
  if (length(forecast_options$assessment_warning) && nzchar(forecast_options$assessment_warning))
    uncertainty_md <- paste(uncertainty_md, paste0("**Assessment warning:** ", forecast_options$assessment_warning), sep = "\n\n")
  summary_md <- paste(assumptions_md, uncertainty_md, sep = "\n\n")
  threshold_note <- if (nzchar(threshold)) paste0(threshold,
    if (nzchar(basis)) paste0(". Selected B0 basis: ", basis, ".") else ".") else ""
  f_note <- if (nzchar(selected_f)) paste0(" Selected F reference: ", selected_f, ".") else ""
  history_years <- if (is.data.frame(historical_parsed$timeseries) &&
      "Yr" %in% names(historical_parsed$timeseries)) {
    ts <- historical_parsed$timeseries
    keep <- if ("Era" %in% names(ts)) as.character(ts$Era) == "TIME" else rep(TRUE, nrow(ts))
    sort(unique(as.integer(floor(suppressWarnings(as.numeric(ts$Yr[keep]))))))
  } else integer()
  history_years <- history_years[is.finite(history_years) & history_years <=
    if (length(saved_reports)) as.integer(saved_reports[[1L]]$endyr) else Inf]
  if (!length(history_years) && length(saved_draws$simulation_years))
    history_years <- as.integer(saved_draws$simulation_years)
  history_caption <- if (length(history_years)) paste0("Historical Kobe segment covers ",
    min(history_years), "–", max(history_years), "; saved intermediate and forecast scenarios follow through the forecast horizon.") else
      "Saved historical Kobe segment and projected scenarios; full fitted-history coverage is not available in the saved artifacts."
  kobe_refs <- if (file.exists(quadrant_path)) utils::read.csv(quadrant_path, stringsAsFactors = FALSE) else data.frame()
  kobe_reference_note <- if ("reference_treatment" %in% names(kobe_refs)) {
    if (any(grepl("fixed fallback", kobe_refs$reference_treatment, fixed = TRUE)))
      "A fixed configured reference is used for any axis without verified compatible paired draws. Reference treatment and excluded draws are recorded in the quadrant export."
    else if (any(grepl("fixed", kobe_refs$reference_treatment, ignore.case = TRUE)))
      "Fixed references remain constant across draws. Reference treatment and excluded draws are recorded in the quadrant export."
    else "Contours and quadrants use paired reference draws. Excluded draws are recorded in the quadrant export."
  } else "Reference treatment is recorded in the quadrant export."
  density_period <- if (length(saved_reports)) paste0(
    "Terminal ", saved_reports[[1L]]$endyr, ", intermediate ", fixed_text,
    ", F-controlled ", f_text, ". ") else ""
  captions <- c(
    historical_projected_four_panel = "Historical and stochastic forecast trajectories for spawning biomass, recruitment, fishing mortality and catch.",
    relative_biomass_fishing_mortality = "Historical and stochastic forecast trajectories relative to the selected biomass and fishing-mortality reference points.",
    catch_vs_F_over_reference = "Forecast catch against fishing mortality relative to the selected reference point.",
    subsequent_SSB_vs_F_over_reference = "Fishing mortality in one year against spawning biomass in the subsequent year, preserving the lagged comparison.",
    historical_projected_kobe = history_caption,
    forecast_kobe_density = paste0(density_period, "Kobe coordinates use ",
      selected_ssb, " and ", selected_f,
      ". ", kobe_reference_note),
    probability_of_risk = "Saved stochastic probabilities relative to configured biomass thresholds and the selected fishing-mortality reference point.")
  labels <- c(historical_projected_four_panel = "Historical and projected trajectories",
    relative_biomass_fishing_mortality = "Relative biomass and fishing mortality",
    catch_vs_F_over_reference = "Catch versus F/reference",
    subsequent_SSB_vs_F_over_reference = "Subsequent-year SSB versus F/reference",
    historical_projected_kobe = "Historical and projected Kobe plot",
    forecast_kobe_density = "Forecast Kobe density contours", probability_of_risk = "Risk probabilities")
  image_md <- function(key) paste0("![", captions[[key]], "](<",
    normalizePath(file.path(plots_dir, plot_files[[key]]), winslash = "/"),
    ">){fig-cap=\"", captions[[key]], "\" .native-presentation-figure}")

  quadrant <- if (file.exists(quadrant_path)) utils::read.csv(quadrant_path, stringsAsFactors = FALSE, check.names = FALSE) else data.frame()
  quadrant_md <- ""
  if (nrow(quadrant)) {
    cols <- intersect(c("year", "scenario", "multiplier", "P_green_percent", "P_yellow_percent", "P_orange_percent", "P_red_percent"), names(quadrant))
    qview <- quadrant[, cols, drop = FALSE]
    names(qview) <- c("Year", "Scenario", "F multiplier", "Green (%)", "Yellow (%)", "Orange (%)", "Red (%)")[seq_len(ncol(qview))]
    for (nm in intersect(c("Green (%)", "Yellow (%)", "Orange (%)", "Red (%)"), names(qview)))
      qview[[nm]] <- format(round(as.numeric(qview[[nm]]), 1), nsmall = 1, trim = TRUE)
    quadrant_md <- markdown_table(qview)
  }
  ordered <- names(available_plots)
  if (format == "presentation") {
    # Keep the scenario table readable at presentation scale.
    performance_keys <- intersect(selected, c("f_ratio", "reported_f", "reported_f_interval",
      "catch_intermediate_year", "catch_advice_year", "catch_subsequent_year",
      "ssb_advice_year", "ssb_subsequent_year", "relative_ssb_subsequent_year"))
    split_table <- length(selected) > 7L
    performance_keys <- if (split_table) unique(c(intersect("f_ratio", selected), performance_keys)) else selected
    detail_keys <- if (split_table) unique(c(intersect("f_ratio", selected), setdiff(selected, performance_keys))) else character()
    view_for <- function(keys) concise[, vapply(keys, function(k) fields[[k]]$label, character(1)), drop = FALSE]
    sections <- c("## Forecast assumptions {#forecast-configuration data-section=\"Forecasts\"}",
      summary_md,
      paste0("## Short-term catch scenarios {#forecast-scenario-table .table-figure data-section=\"Forecasts\"}\n\n",
        markdown_table(view_for(performance_keys), TRUE), "\n\n", threshold_note, f_note))
    if (split_table && length(setdiff(detail_keys, "f_ratio")))
      sections <- c(sections, paste0("## Scenario changes and risks {#forecast-scenario-risks .table-figure data-section=\"Forecasts\"}\n\n",
        markdown_table(view_for(detail_keys), TRUE), "\n\n", threshold_note, f_note))
    for (key in ordered) {
      sections <- c(sections, paste0("## ", labels[[key]], " {#forecast-", key,
        " .full-figure data-section=\"Forecasts\"}\n\n", image_md(key)))
      if (key == "forecast_kobe_density" && nzchar(quadrant_md))
        sections <- c(sections, paste0("## Kobe quadrant probabilities {#forecast-kobe-quadrant-probabilities .table-figure data-section=\"Forecasts\"}\n\n",
          "Probabilities use the same normalized draws as the density contours. ", kobe_reference_note, "\n\n", quadrant_md))
    }
  } else {
    sections <- c("## Forecasts {#forecasts}", "### Assumptions", summary_md,
      "### Short-term catch scenarios", markdown_table(concise, TRUE),
      paste(threshold_note, f_note))
    for (key in ordered) {
      sections <- c(sections, paste0("### ", labels[[key]], "\n\n", image_md(key)))
      if (key == "forecast_kobe_density" && nzchar(quadrant_md))
        sections <- c(sections, paste0("### Kobe quadrant probabilities\n\n",
          "Probabilities use the same normalized draws as the density contours. ", kobe_reference_note, "\n\n", quadrant_md))
    }
  }
  list(status = "available", reason = NA_character_, markdown = paste(sections, collapse = "\n\n"),
    table = concise, figure_keys = ordered, scenario_table_columns = selected,
    source_files = c(file.path(forecast_output_dir, required),
      file.path(plots_dir, unname(plot_files[ordered]))))
}

# Normalize saved draws once for both the contours and quadrant probabilities.
# Reference columns are indexed by the native iteration identifiers, never by row order.
ss3_forecast_kobe_normalize <- function(mv, year, reference_SSB_value,
                                         reference_F_value, reference_SSB_field,
                                         reference_F_field) {
  d <- as.data.frame(mv$kb)
  if (!all(c("year", "iter", "SSB", "F") %in% names(d)))
    stop("Kobe draws require year, iteration, SSB and reported F.")
  d <- d[d$year == year, , drop = FALSE]
  if (!nrow(d) || anyNA(d$iter) || anyDuplicated(d$iter))
    stop("Missing or duplicate Kobe iterations in year ", year, ".")
  b <- forecast_reference_axis(mv, "B", reference_SSB_field, reference_SSB_value, d$iter)
  f <- forecast_reference_axis(mv, "F", reference_F_field, reference_F_value, d$iter)
  valid <- is.finite(d$SSB) & d$SSB >= 0 & is.finite(d$F) & d$F >= 0 &
    is.finite(b$value) & b$value > 0 & is.finite(f$value) & f$value > 0
  if (!any(valid)) stop("No valid Kobe draws for year ", year, ".")
  data.frame(iter = d$iter[valid], stock = d$SSB[valid] / b$value[valid],
    harvest = d$F[valid] / f$value[valid],
    reference_treatment = paste("Biomass:", b$treatment, "| F:", f$treatment),
    biomass_reference = reference_SSB_field, fishing_reference = reference_F_field,
    total_draws = nrow(d), excluded_draws = sum(!valid), stringsAsFactors = FALSE)
}

ss3_forecast_kobe_probability_row <- function(p) {
  green <- p$stock >= 1 & p$harvest <= 1
  yellow <- p$stock < 1 & p$harvest <= 1
  orange <- p$stock >= 1 & p$harvest > 1
  red <- p$stock < 1 & p$harvest > 1
  result <- 100 * vapply(list(green = green, yellow = yellow, orange = orange, red = red), mean, numeric(1))
  if (any(!is.finite(result)) || abs(sum(result) - 100) > 1e-10)
    stop("Kobe quadrant probabilities do not sum to 100%.")
  stats::setNames(as.list(result), paste0("P_", names(result), "_percent"))
}

# Add joint same-year Kobe HDR contours from already saved ss3diags2 MVLN draws.
# The native ss3diags2 plot supplies its validated quadrant geometry, while its
# existing .kobe_hdr helper computes the highest-density contour layers.
ss3_forecast_kobe_density_from_saved_draws <- function(stochastic, reports,
    comparison, years = NULL, scenarios = c(0.6, 1, 1.4), levels = c(0.5, 0.8, 0.95),
    output_png, output_probabilities, reference_SSB_label = NULL,
    reference_F_label = NULL, reference_SSB_value = NULL,
    reference_F_value = NULL) {
  if (!is.list(stochastic$mvln) || !length(stochastic$mvln) ||
      !is.list(stochastic$stocks) || !length(stochastic$stocks))
    stop("Saved ss3diags2 joint MVLN draws are required for the Kobe density figure.")
  endyr <- as.integer(reports[[1L]]$endyr)
  max_year <- max(vapply(stochastic$mvln, function(mv) max(as.numeric(mv$kb$year), na.rm = TRUE), numeric(1)))
  if (is.null(years)) years <- seq.int(endyr, max_year)
  years <- sort(unique(as.integer(years)))
  years <- years[years >= endyr & years <= max_year]
  if (!length(years)) stop("No configured density year is available in the saved forecast draws.")
  if (!is.data.frame(comparison) || !all(c("multiplier", "scenario_label") %in% names(comparison)))
    stop("Saved forecast scenario-to-multiplier mapping is required.")
  find_key <- function(label) {
    if (label %in% names(stochastic$mvln)) return(label)
    i <- match(label, names(stochastic$stocks))
    if (!is.na(i)) names(stochastic$mvln)[[i]] else NA_character_
  }
  scenario_rows <- lapply(scenarios, function(multiplier) {
    at <- which.min(abs(as.numeric(comparison$multiplier) - multiplier))
    if (!length(at) || abs(as.numeric(comparison$multiplier[at]) - multiplier) > 1e-8) return(NULL)
    label <- as.character(comparison$scenario_label[at])
    key <- find_key(label)
    if (is.na(key)) return(NULL)
    data.frame(multiplier = multiplier, key = key, label = label, stringsAsFactors = FALSE)
  })
  scenario_rows <- Filter(Negate(is.null), scenario_rows)
  scenario_rows <- if (length(scenario_rows)) do.call(rbind, scenario_rows) else data.frame()
  if (!nrow(scenario_rows)) stop("None of the configured density scenarios exist in the saved draws.")
  baseline_at <- which(abs(as.numeric(comparison$multiplier) - 1) <= 1e-8)
  if (length(baseline_at) != 1L) stop("Exactly one saved 1.0 scenario is required.")
  baseline_key <- find_key(as.character(comparison$scenario_label[baseline_at]))
  if (is.na(baseline_key)) stop("A saved 1.0 scenario is required for terminal and intermediate years.")
  rows <- list(); k <- 0L
  for (yr in years) {
    selected <- if (yr <= endyr + 1L) {
      data.frame(key = baseline_key,
        label = if (yr == endyr) paste("Terminal", yr) else paste("Intermediate", yr),
        multiplier = NA_real_, color_group = if (yr == endyr) "terminal" else "intermediate",
        stringsAsFactors = FALSE)
    } else {
      z <- scenario_rows; z$color_group <- z$key; z
    }
    for (j in seq_len(nrow(selected))) {
      mv <- stochastic$mvln[[selected$key[j]]]
      pts <- ss3_forecast_kobe_normalize(mv, yr, reference_SSB_value, reference_F_value,
        reference_SSB_label, reference_F_label)
      if (!nrow(pts)) next
      k <- k + 1L
      pts$year <- factor(yr, levels = years)
      pts$scenario <- selected$label[j]
      pts$scenario_key <- selected$key[j]
      pts$multiplier <- selected$multiplier[j]
      pts$color_group <- selected$color_group[j]
      rows[[k]] <- pts
    }
  }
  points <- if (length(rows)) do.call(rbind, rows) else data.frame()
  if (!nrow(points)) stop("No paired same-year Kobe draws were found for configured years.")
  probability_rows <- lapply(split(points, interaction(points$year, points$scenario, drop = TRUE)), function(p) {
    data.frame(year = as.integer(as.character(p$year[1L])), scenario = p$scenario[1L],
      multiplier = p$multiplier[1L], n = nrow(p),
      biomass_reference = p$biomass_reference[1L], fishing_reference = p$fishing_reference[1L],
      reference_treatment = p$reference_treatment[1L], total_draws = p$total_draws[1L],
      excluded_draws = p$excluded_draws[1L],
      ss3_forecast_kobe_probability_row(p), stringsAsFactors = FALSE)
  })
  probability_table <- do.call(rbind, probability_rows)
  utils::write.csv(probability_table, output_probabilities, row.names = FALSE, na = "")

  baseline_stock <- stochastic$stocks[[baseline_key]]
  native <- ss3diags2::ss3plot_kobe(baseline_stock, year = endyr, lag = 0,
    contours = FALSE, style = "points", labels = 0, text = FALSE)
  background <- native$layers[[1L]]
  quad <- as.data.frame(background$data)
  background$data <- do.call(rbind, lapply(years, function(yr) {
    z <- quad; z$year <- factor(yr, levels = years); z
  }))
  background$inherit.aes <- FALSE
  hdr <- getFromNamespace(".kobe_hdr", "ss3diags2")
  palette <- if (exists("forecast_scenario_palette", mode = "function"))
    forecast_scenario_palette(names(stochastic$mvln)) else
    stats::setNames(grDevices::hcl.colors(length(stochastic$mvln), "Dark 3"), names(stochastic$mvln))
  series_colors <- c(terminal = "#777777", intermediate = "#E69F00", palette)
  contour_layers <- list()
  groups <- unique(points[c("year", "scenario_key", "color_group")])
  for (i in seq_len(nrow(groups))) {
    z <- points[points$year == groups$year[i] & points$scenario_key == groups$scenario_key[i], , drop = FALSE]
    if (nrow(z) < 50L || stats::sd(z$stock) <= sqrt(.Machine$double.eps) ||
        stats::sd(z$harvest) <= sqrt(.Machine$double.eps)) next
    layer <- hdr(z[, c("stock", "harvest"), drop = FALSE], probs = levels, filled = FALSE)
    if (is.null(layer)) next
    layer$data$year <- factor(as.integer(as.character(groups$year[i])), levels = years)
    layer$data$color_group <- groups$color_group[i]
    layer$aes_params$colour <- unname(series_colors[groups$color_group[i]])
    # Draw a dark edge beneath each scenario-colored contour. This keeps the
    # established scenario palette while making contours legible over all four
    # bright Kobe quadrants.
    # ggplot layers are mutable ggproto objects. Create a separate contour
    # layer from the native grid and breaks for the dark edge.
    outline <- ggplot2::geom_contour(data = layer$data, mapping = layer$mapping,
      breaks = layer$stat_params$breaks, colour = "#18232D", linewidth = 1.35)
    contour_layers[[length(contour_layers) + 1L]] <- outline
    layer$aes_params$linewidth <- 0.8
    contour_layers[[length(contour_layers) + 1L]] <- layer
  }
  b <- attr(baseline_stock, "basis")
  b_name <- if (!is.null(b$B) && nzchar(b$B)) b$B else "selected biomass reference"
  f_name <- if (!is.null(b$F) && nzchar(b$F)) b$F else "selected fishing reference"
  if (length(reference_SSB_label) == 1L && !is.na(reference_SSB_label) && nzchar(reference_SSB_label))
    b_name <- reference_SSB_label
  if (length(reference_F_label) == 1L && !is.na(reference_F_label) && nzchar(reference_F_label))
    f_name <- reference_F_label
  # Include every saved draw in the panel bounds. Percentile-based limits can
  # clip legitimate outer HDR contours when a few draws occupy the tails.
  x_max <- max(2, max(points$stock, na.rm = TRUE) * 1.03)
  y_max <- max(2, max(points$harvest, na.rm = TRUE) * 1.03)
  legend_breaks <- unique(as.character(points$color_group))
  legend_labels <- c(terminal = paste("Terminal", endyr),
    intermediate = paste("Intermediate", endyr + 1L))
  for (i in seq_len(nrow(scenario_rows))) legend_labels[scenario_rows$key[i]] <-
    paste0(format(scenario_rows$multiplier[i], trim = TRUE), "x Fref")
  p <- ggplot2::ggplot(points, ggplot2::aes(x = stock, y = harvest, colour = color_group)) +
    background + native$scales$scales[[1L]] +
    ggplot2::geom_point(alpha = 0.15, size = 0.55) +
    ggplot2::scale_colour_manual(values = series_colors,
      breaks = legend_breaks,
      labels = unname(legend_labels[legend_breaks]),
      name = NULL) +
    ggplot2::guides(fill = "none", colour = ggplot2::guide_legend(nrow = 2, byrow = TRUE,
      override.aes = list(alpha = 1, size = 3.2, shape = 16))) +
    ggplot2::coord_cartesian(xlim = c(0, x_max), ylim = c(0, y_max), expand = FALSE) +
    ggplot2::facet_wrap(~year, ncol = 2, labeller = ggplot2::as_labeller(stats::setNames(
      ifelse(years == endyr, paste("Terminal assessment", years),
        ifelse(years == endyr + 1L, paste("Intermediate", years),
          paste0("F-controlled forecast ", years, " (year ", years - endyr - 1L, ")"))),
      as.character(years)))) +
    ggplot2::labs(x = paste0("SSB / ", b_name), y = paste0("F / ", f_name),
      subtitle = paste0("Joint HDR contours: ",
        paste(round(levels * 100), "%", collapse = ", "),
        " (outermost). Degenerate groups use 95% intervals.")) +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(8, 24, 8, 24),
      axis.title = ggplot2::element_text(size = 16),
      axis.text = ggplot2::element_text(size = 13, colour = "#202832"),
      strip.text = ggplot2::element_text(size = 16, face = "bold"),
      legend.text = ggplot2::element_text(size = 14),
      legend.key.width = grid::unit(1.6, "cm"),
      legend.key.height = grid::unit(0.7, "cm"),
      plot.subtitle = ggplot2::element_text(size = 13),
      panel.spacing.x = grid::unit(1.5, "lines"))
  for (layer in contour_layers) p <- p + layer
  degenerate <- do.call(rbind, lapply(split(points, interaction(points$year, points$scenario_key, drop = TRUE)), function(z) {
    if (stats::sd(z$stock) <= sqrt(.Machine$double.eps) || stats::sd(z$harvest) <= sqrt(.Machine$double.eps)) {
      data.frame(year = z$year[1L], x = stats::median(z$stock), y = stats::median(z$harvest),
        xmin = unname(stats::quantile(z$stock, 0.025)), xmax = unname(stats::quantile(z$stock, 0.975)),
        ymin = unname(stats::quantile(z$harvest, 0.025)), ymax = unname(stats::quantile(z$harvest, 0.975)),
        color_group = z$color_group[1L])
    } else NULL
  }))
  if (!is.null(degenerate) && nrow(degenerate)) {
    x_degenerate <- abs(degenerate$xmax - degenerate$xmin) <= sqrt(.Machine$double.eps)
    if (any(!x_degenerate)) p <- p + ggplot2::geom_segment(data = degenerate[!x_degenerate, ],
      ggplot2::aes(x = xmin, xend = xmax, y = y, yend = y, colour = color_group), linewidth = 0.8)
    if (any(x_degenerate)) p <- p + ggplot2::geom_segment(data = degenerate[x_degenerate, ],
      ggplot2::aes(x = x, xend = x, y = ymin, yend = ymax, colour = color_group), linewidth = 0.8)
  }
  ggplot2::ggsave(output_png, p, width = 13, height = 9.5, dpi = 220)
  list(plot = p, probabilities = probability_table, years = years,
    scenarios = scenario_rows, basis = b, status = "available")
}
