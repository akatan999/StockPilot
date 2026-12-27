# Reference-point slides derived from the saved process screen and reference artifact.
# No assessment, screening or reference-point calculation is performed here.
source("ss3-wise/presentation/image_validation.R", local = TRUE)

ss3_reference_process_image_is_valid <- function(raw) {
  if (!is.raw(raw) || !length(raw)) return(FALSE)
  isTRUE(ss3_validate_image_raw(raw)$valid)
}

ss3_reference_process_data <- function(bundle) {
  process <- bundle$process_error
  if (!is.list(process)) process <- list()
  rows <- process$process_deviations
  parsed <- bundle$saved$parsed
  if (!is.data.frame(rows) && !is.null(parsed) &&
      !identical(parsed$SpawnOutputUnits, "numbers") &&
      requireNamespace("ss3diags2", quietly = TRUE)) {
    rows <- tryCatch(ss3diags2::ss3_procdev(parsed), error = function(e) NULL)
  }
  process$process_deviations <- rows
  if (!is.list(process$figures)) process$figures <- list()
  process
}

# Reuse a process-screen cache only when its input, configuration, source code,
# and installed package versions still reproduce the cache fingerprint. This
# lets presentation-only runs retain applicable reference-window slides after
# a process-error run without trusting an unrelated or stale output folder.
ss3_load_valid_process_error_cache <- function(cache_dir, assessment_dir) {
  component_dir <- file.path(cache_dir, "process-error")
  if (!dir.exists(component_dir) || !dir.exists(assessment_dir)) return(NULL)
  files <- list.files(component_dir, pattern = "^[[:xdigit:]]{32}\\.rds$",
    full.names = TRUE)
  if (!length(files)) return(NULL)
  valid <- lapply(files, function(path) {
    object <- tryCatch(readRDS(path), error = function(e) NULL)
    if (!is.list(object) || is.null(object$value$config) ||
        !identical(object$key, tools::file_path_sans_ext(basename(path))) ||
        is.null(object$fingerprint$configuration)) return(NULL)
    current <- tryCatch(ss3_cache_fingerprint(assessment_dir,
      configuration = object$fingerprint$configuration,
      code_files = c("ss3-wise/workflows/R/process_error.R",
        "ss3-wise/workflows/R/regime_screen.R")), error = function(e) NULL)
    if (is.null(current) || !identical(current$key, object$key)) return(NULL)
    object
  })
  valid <- Filter(Negate(is.null), valid)
  if (!length(valid)) return(NULL)
  valid[[which.max(vapply(valid, function(x) as.numeric(as.POSIXct(x$created_utc,
    tz = "UTC")), numeric(1)))]]$value
}

ss3_reference_presentation_requirements <- function(bundle, reference,
    process_figure_file = NULL) {
  p <- ss3_reference_process_data(bundle)
  process_figure_available <- ss3_reference_process_image_is_valid(p$figures$process) ||
    (is.data.frame(p$process_deviations) &&
      all(c("year", "B", "SP", "d") %in% names(p$process_deviations)))
  # A separate PNG can only stand in for the bundle image when its bytes match
  # the assessment-bound figure. Existence alone must never permit a figure
  # from another assessment to enter this presentation.
  if (!process_figure_available && length(process_figure_file) == 1L &&
      !is.na(process_figure_file) && file.exists(process_figure_file)) {
    check <- ss3_validate_image_file(process_figure_file)
    process_figure_available <- isTRUE(check$valid) && is.raw(p$figures$process) &&
      length(p$figures$process) > 0L && {
        path <- tempfile("process-provenance-", fileext = ".png")
        on.exit(unlink(path), add = TRUE)
        writeBin(p$figures$process, path)
        identical(unname(tools::md5sum(path)), unname(tools::md5sum(process_figure_file)))
      }
  }
  c(reference_methods = !is.null(reference) && is.data.frame(reference$trajectory),
    native_trajectory = !is.null(bundle$native_dynamic_b0$data) && is.null(reference),
    configuration = !is.null(bundle$reference_options),
    process_figure = process_figure_available,
    recruitment_figure = is.raw(p$figures$recruitment) && length(p$figures$recruitment) > 0L,
    recruitment_screen = any(vapply(Filter(Negate(is.null), p$screens),
      function(x) identical(as.character(x$domain[[1L]]), "recruitment"), logical(1))))
}

ss3_reference_presentation_slides <- function(bundle, reference, output_dir, configuration = NULL,
    paired_recruitment_results_dir = NULL, paired_recruitment_assessment = NULL,
    process_figure_file = NULL) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  esc <- ss3_reporting_escape
  slide <- function(id, title, body) paste0(
    '<section id="', id, '" class="slide stockpilot-reference-slide" data-section="Reference points">',
    style, '<h2>', title, '</h2>', body, '</section>')
  style <- paste0('<style>.stockpilot-reference-slide .rp-note{font-size:21px;text-align:left;color:#536c79}',
    '.stockpilot-reference-slide .rp-flow{display:flex;align-items:stretch;gap:12px;margin:32px 0;text-align:left}',
    '.stockpilot-reference-slide .rp-step{flex:1;background:#e8f0f3;border:1px solid #c5d5dc;border-radius:10px;padding:18px;font-size:23px}',
    '.stockpilot-reference-slide .rp-arrow{align-self:center;color:#006b85;font-size:30px}',
    '.stockpilot-reference-slide .rp-figure{width:100%;height:520px;object-fit:contain;display:block;margin:auto}',
    '.stockpilot-reference-slide table{width:100%;font-size:22px;border-collapse:collapse}',
    '.stockpilot-reference-slide td,.stockpilot-reference-slide th{padding:7px;border-bottom:1px solid #cbd9df;text-align:left}',
    '.stockpilot-reference-slide .rp-config{max-height:520px;overflow:auto}</style>')
  image_index <- 0L
  image <- function(name, bytes, caption) {
    if (!is.raw(bytes) || !length(bytes)) return(NULL)
    image_index <<- image_index + 1L
    path <- ss3_resolve_artifact_path(output_dir, paste0(name, ".png"),
      paste0("rp-", sprintf("%02d", image_index), ".png"))$path
    writeBin(bytes, path)
    paste0('<img class="rp-figure" src="', esc(normalizePath(path, winslash = "/")),
      '" alt="', esc(caption), '"><p class="rp-note">', esc(caption), '</p>')
  }
  flow <- function(steps) paste0('<div class="rp-flow">',
    paste(paste0('<div class="rp-step">', steps, '</div>'),
      collapse = '<span class="rp-arrow" aria-hidden="true">&rarr;</span>'), '</div>')
  slides <- character()
  process <- ss3_reference_process_data(bundle)
  paired_recruitment <- NULL
  if (!is.null(paired_recruitment_results_dir) && dir.exists(paired_recruitment_results_dir)) {
    screen_file <- file.path(paired_recruitment_results_dir, "recruitment_process_screens.csv")
    if (file.exists(screen_file)) {
      saved_screens <- tryCatch(utils::read.csv(screen_file, stringsAsFactors = FALSE,
        check.names = FALSE), error = function(e) NULL)
      required_screen_fields <- c("series", "years", "candidate_years",
        "lag1_autocorrelation", "AR1_null_frequency", "screen_alpha", "screen_pass")
      if (is.data.frame(saved_screens) && all(required_screen_fields %in% names(saved_screens))) {
        assessment_keys <- if ("assessment" %in% names(saved_screens))
          unique(stats::na.omit(as.character(saved_screens$assessment))) else character()
        if (length(assessment_keys) > 1L && length(paired_recruitment_assessment) == 1L &&
            nzchar(paired_recruitment_assessment)) {
          saved_screens <- saved_screens[
            as.character(saved_screens$assessment) == as.character(paired_recruitment_assessment), , drop = FALSE]
          assessment_keys <- unique(stats::na.omit(as.character(saved_screens$assessment)))
        }
        one_assessment <- !length(assessment_keys) || length(assessment_keys) == 1L
        recdev_files <- list.files(paired_recruitment_results_dir,
          pattern = "recruitment_recdev_STARS\\.png$", full.names = TRUE)
        logq_files <- list.files(paired_recruitment_results_dir,
          pattern = "recruitment_q_STARS\\.png$", full.names = TRUE)
        if (one_assessment && nrow(saved_screens) && length(recdev_files) == 1L && length(logq_files) == 1L) {
          paired_recruitment <- list(screens = saved_screens,
            recdev = recdev_files[[1L]], logq = logq_files[[1L]])
        }
      }
    }
  }
  context <- reference %||% list(configuration = bundle$reference_options,
    trajectory = ss3_saved_time_years(bundle$saved$parsed))
  if (!is.null(process)) {
    process_plot <- raw()
    parsed_for_process <- bundle$saved$parsed
    process_rows <- process$process_deviations
    # Re-extract the native process rows from this assessment's saved parsed
    # object when available. Cached image bytes alone do not prove assessment
    # provenance and older caches may contain a plot produced from another
    # artifact. This is extraction only; no SS3 process is rerun.
    if (!is.null(parsed_for_process) && requireNamespace("ss3diags2", quietly = TRUE)) {
      process_rows <- tryCatch(ss3diags2::ss3_procdev(parsed_for_process),
        error = function(e) NULL)
    }
    if (is.data.frame(process_rows) && !is.null(parsed_for_process)) {
      process_plot <- tryCatch(ss3_process_deviation_png(process_rows,
        parsed_for_process), error = function(e) raw())
    }
    fig <- image("population-process", process_plot,
      "Population process deviations from this assessment's saved SS3 outputs.")
    if (length(fig)) slides <- c(slides, slide("production-process-error", "Process deviations", fig))
    recdev_plot <- if (!is.null(paired_recruitment))
      readBin(paired_recruitment$recdev, "raw", n = file.info(paired_recruitment$recdev)$size) else
        process$figures$recruitment
    recdev_screen_rows <- if (!is.null(paired_recruitment))
      paired_recruitment$screens[grepl("recdev|deviation", paired_recruitment$screens$series, ignore.case = TRUE), , drop = FALSE] else NULL
    recdev_null_text <- if (!is.null(recdev_screen_rows) && nrow(recdev_screen_rows) == 1L &&
        is.finite(suppressWarnings(as.numeric(recdev_screen_rows$AR1_null_frequency[[1L]]))))
      paste0(" The paired screen table reports an AR(1) null frequency of ",
        sprintf("%.3f", as.numeric(recdev_screen_rows$AR1_null_frequency[[1L]])), " for this series.") else
      " See the paired screen table for the series-specific AR(1) null frequency."
    fig <- image("recruitment-process", recdev_plot,
      if (!is.null(paired_recruitment))
        paste0("Saved ss3diags2 STARS plot for fitted recruitment deviations.", recdev_null_text,
          " The paired table gives the screen coverage and candidate years.")
      else "Native ss3diags2 STARS screen of fitted Main recruitment deviations.")
    if (length(fig)) slides <- c(slides, slide("recruitment-recdev-regime-screen",
      "Recruitment process error", fig))
    if (!is.null(paired_recruitment)) {
      logq_plot <- readBin(paired_recruitment$logq, "raw", n = file.info(paired_recruitment$logq)$size)
      qfig <- image("recruitment-productivity-q", logq_plot,
        "Previously validated ss3diags2 STARS plot applied to log(q), where q is the unsmoothed saved SS3 bias-adjusted predicted-to-expected recruitment ratio.")
      slides <- c(slides, slide("recruitment-q-regime-screen", "Recruitment productivity multiplier q",
        paste0(qfig, '<p class="rp-note">q is formed from the saved bias-adjusted predicted recruitment divided by expected recruitment. Fitted recdev and log(q) are paired views of the same recruitment history, not independent evidence.</p>')))
      s <- paired_recruitment$screens
      s <- s[grepl("Original fitted Main|Original unregulated", s$series), , drop = FALSE]
      screen_interpretation <- if (nrow(s) && all(!s$screen_pass))
        "Neither series passes the saved AR(1)-null screen. No regime is confirmed and the configured recruitment window remains applied." else if (nrow(s) && any(s$screen_pass))
          "At least one series passes the saved AR(1)-null screen; candidate years remain screening evidence, not a confirmed regime or automatic window change." else
            "The saved screen status is incomplete; no regime or window change is inferred."
      alpha_text <- if (nrow(s)) format(s$screen_alpha[[1L]], trim = TRUE) else "configured"
      display <- data.frame(
        Series = ifelse(grepl("deviation", s$series, ignore.case = TRUE), "Fitted recruitment deviations", "log(q)"),
        `Fitted years` = s$years,
        `STARS candidate years` = ifelse(s$candidate_years %in% c("none", ""), "None", gsub(";", ", ", s$candidate_years, fixed = TRUE)),
        `Lag-one autocorrelation` = sprintf("%.3f", s$lag1_autocorrelation),
        `AR(1) null frequency` = sprintf("%.3f; %s", s$AR1_null_frequency,
          ifelse(s$screen_pass, paste0("passes ", alpha_text, " screen"), paste0("does not pass ", alpha_text, " screen"))),
        check.names = FALSE, stringsAsFactors = FALSE)
      paired_recruitment_summary <- paste0(ss3_reporting_html_table(display),
        '<p class="rp-note">STARS settings: cut-off length ',
        esc(process$config$regime_switch$screening$stars_L %||% 10L),
        ' and native significance setting ', esc(process$config$regime_switch$screening$stars_p %||% 0.10),
          '. The AR(1) null frequency is a separate simulated screening statistic, not the native STARS significance level or a conventional p-value. STARS candidate years are screening signals only. ',
          esc(screen_interpretation), ' A change additionally requires at least five supported consecutive years, current-regime relevance and robustness to leaving out individual cohorts; no window changes automatically.</p>')
    }
    screens <- Filter(Negate(is.null), process$screens)
    if (length(screens)) {
      rec <- Filter(function(x) identical(as.character(x$domain[[1L]]), "recruitment"), screens)
      if (length(rec) && !is.null(context$configuration)) {
        r <- rec[[1L]]; st <- attr(r, "native_stars")
        native_p <- process$config$regime_switch$screening$stars_p
        years <- sort(unique(context$trajectory$year))
        terminal <- tail(years, context$configuration$dynamic_B0_years)
        width <- context$configuration$recruitment_window_years
        fixed <- isTRUE(process$fixed_biology)
        bio <- if (fixed) rep("Not applicable (fixed biology)", length(terminal)) else
          vapply(terminal, function(y) paste(range(years[years <= y & years >= y -
            context$configuration$biology_window_years + 1L]), collapse = "-"), character(1))
        timing <- ss3_reference_recruitment_timing(bundle$saved$parsed)
        rec_period <- if (identical(timing$status, "verified"))
          vapply(terminal, function(y) {
            ends <- y - timing$lag_years
            selected <- years[years <= ends & years >= ends - width + 1L]
            if (!length(selected)) "No fitted years" else paste(range(selected), collapse = "-")
          }, character(1)) else rep("Not resolved from saved timing", length(terminal))
        calendar <- data.frame("Biomass year" = terminal, "Biology window" = bio,
          "Recruitment window" = rec_period, check.names = FALSE)
        recdev_screen <- if (!is.null(paired_recruitment)) {
          z <- paired_recruitment$screens[
            paired_recruitment$screens$series == "Original fitted Main recruitment deviations", , drop = FALSE]
          if (nrow(z)) z$AR1_null_frequency[[1L]] else NA_real_
        } else r$p_ar1_null[[1L]]
        note <- paste0("Native STARS significance setting: ", native_p,
          ". AR(1) null frequency for fitted recruitment deviations: ",
          if (is.finite(recdev_screen)) signif(recdev_screen, 4) else "not available",
          ". Screening status: ", r$status[[1L]],
          ". Configured windows remain applied unless the analyst approves a change.")
        screen_content <- if (exists("paired_recruitment_summary", inherits = FALSE))
          paste0('<h3>Parallel recruitment screens</h3>', paired_recruitment_summary) else ""
        slides <- c(slides, slide("productivity-regime-assessment",
          "Productivity regime assessment and selection of reference periods",
          paste0('<p class="rp-note">', esc(note), '</p>', screen_content,
          '<h3>Applied calendar periods</h3>', ss3_reporting_html_table(calendar),
          '<p class="rp-note">Biological schedules use the listed terminal biomass year. Recruitment windows are the trailing productivity-estimation periods for the cohort entering the population before the listed biomass year. ',
            if (identical(timing$status, "verified")) esc(timing$detail) else esc(timing$detail), ' ',
            if (fixed) "The biological default is configured but does not apply to fixed biology." else
              "Biology and recruitment use their separately configured windows.",
            ' The reference-point calculations are unchanged; these labels report their saved timing and estimator periods.</p>')))
      }
    }
  }
  if (!is.null(reference) && is.data.frame(reference$trajectory)) {
    cfg <- reference$configuration
    slides <- c(slides,
      slide("regulated-dynamic-b0-method", "Method: Regulated Dynamic B&#8320;",
        paste0('<p class="rp-note">Experimental reference point</p>',
          flow(c("Saved biological schedules", "Trailing recruitment productivity",
            "Historical no-fishing trajectory", "Terminal mean B&#8320;")),
          '<p class="rp-note">Apply the configured biological and recruitment windows. ',
          'Average annual unfished spawning biomass over the terminal period.</p>')),
      slide("regulated-dynamic-f30-method", "Method: matched historical F30%",
        paste0('<p class="rp-note">Experimental historical counterfactual</p>',
          flow(c("Matched biology and recruitment", "Constant apical F",
            "Search for terminal biomass target", "Convert to reported F")),
          '<p class="rp-note">Use saved fleet allocation and selectivity. Report apical F separately from the SS3 reporting measure.</p>')))
    tr <- reference$trajectory
    dq <- bundle$saved$parsed$derived_quants
    units <- ss3_resolve_units(bundle$saved$parsed, bundle = bundle)
    unit <- units$labels$spawning_output
    scale <- as.numeric(units$display_factors[["spawning_output"]])
    if (!is.finite(scale) || scale <= 0) stop("Unresolved spawning-output display conversion.")
    get_b <- function(label) {
      v <- as.numeric(dq$Value[match(label, dq$Label)])
      if (length(v) == 1L && is.finite(v)) v else NA_real_
    }
    virgin <- get_b("SSB_Virgin") * scale; equilibrium <- get_b("SSB_unfished") * scale
    path <- ss3_resolve_artifact_path(output_dir, "historical-unfished.png",
      "rp-b0.png")$path
    grDevices::png(path, width = 1800, height = 950, res = 150)
    tryCatch({
      native <- tr$native_dynamic_B0 * scale
      regulated <- tr$regulated_dynamic_B0 * scale
      ylim <- range(c(native, regulated, virgin, equilibrium), finite = TRUE)
      graphics::par(mar = c(5, 7.5, 1.5, 1.5), mgp = c(3, 1.3, 0), las = 1,
        cex.axis = 1.35, cex.lab = 1.4, col.axis = "#173042", col.lab = "#173042")
      graphics::plot(tr$year, native, type = "n", ylim = ylim,
        xlab = "", ylab = "")
      graphics::mtext("Year", side = 1, line = 3.1, cex = 1.3, col = "#173042")
      graphics::mtext(paste0("Unfished spawning output (", unit, ")"), side = 2,
        line = 5.2, las = 0, cex = 1.3, col = "#173042")
      terminal <- tail(tr$year, cfg$dynamic_B0_years)
      graphics::rect(min(terminal) - .5, ylim[1], max(terminal) + .5, ylim[2],
        col = "#dce9ef", border = NA)
      graphics::grid(col = "#e3e8eb")
      graphics::lines(tr$year, native, col = "#173042", lwd = 2)
      graphics::lines(tr$year, regulated, col = "#007b90", lwd = 2)
      if (is.finite(virgin)) graphics::abline(h = virgin, col = "#966c32", lty = 2, lwd = 2)
      if (is.finite(equilibrium)) graphics::abline(h = equilibrium, col = "#856298", lty = 3, lwd = 2)
      graphics::legend("topleft", c("Native dynamic B0", "Regulated dynamic B0",
        if (is.finite(virgin)) "Virgin B0", if (is.finite(equilibrium)) "Current equilibrium B0",
        "Terminal averaging period"), col = c("#173042", "#007b90",
        if (is.finite(virgin)) "#966c32", if (is.finite(equilibrium)) "#856298", "#dce9ef"),
        lty = c(1, 1, if (is.finite(virgin)) 2, if (is.finite(equilibrium)) 3, NA),
        pch = c(rep(NA, 2 + is.finite(virgin) + is.finite(equilibrium)), 15),
        bty = "n", cex = 1.15)
    }, finally = grDevices::dev.off())
    slides <- c(slides, slide("historical-unfished-b0-alternatives",
      "Historical unfished spawning biomass: alternative B&#8320; definitions",
      paste0('<img class="rp-figure" src="', esc(normalizePath(path, winslash = "/")),
        '" alt="Annual unfished spawning biomass trajectories"><p class="rp-note">',
        'Saved native and experimental trajectories. Shading marks terminal B0 averaging years.</p>')))
  }
  if (is.null(reference) && is.data.frame(bundle$native_dynamic_b0$data)) {
    native <- bundle$native_dynamic_b0$data
    native <- native[native$Era == "TIME", , drop = FALSE]
    if (nrow(native) && all(is.finite(native$SSB_nofishing))) {
      path <- ss3_resolve_artifact_path(output_dir, "historical-native-unfished.png",
        "rp-b0.png")$path
      units <- ss3_resolve_units(bundle$saved$parsed, bundle = bundle)
      scale <- as.numeric(units$display_factors[["spawning_output"]])
      grDevices::png(path, width = 1800, height = 950, res = 150)
      tryCatch({
        graphics::par(mar = c(5, 7, 2, 2), col.axis = "#173042", col.lab = "#173042")
        graphics::plot(native$Yr, native$SSB_nofishing * scale, type = "l", lwd = 2,
          col = "#173042", xlab = "Year", ylab = paste0("Unfished spawning output (",
            units$labels$spawning_output, ")"))
      }, finally = grDevices::dev.off())
      slides <- c(slides, slide("historical-unfished-b0-alternatives",
        "Historical unfished spawning biomass: alternative B&#8320; definitions",
        paste0('<img class="rp-figure" src="', esc(normalizePath(path, winslash = "/")),
          '" alt="Native unfished spawning biomass"><p class="rp-note">',
          'Saved native trajectory. Experimental reference points are unavailable.</p>')))
    }
  }
  if (!is.null(context$configuration)) {
    if (is.null(configuration)) configuration <- ss3_diagnostic_config("standard")
    calendar <- ss3_reference_calendar(context,
      fixed_biology = isTRUE(bundle$process_error$fixed_biology),
      parsed = bundle$saved$parsed)
    configuration <- list(reference_points = configuration$reference_points,
      regime_switch = configuration$regime_switch,
      reporting = list(life_history = bundle$life_history,
        configuration_calendar = calendar))
    cfg <- context$configuration
    applied <- list(reference_points = list(
      regulated_biology_window_years = cfg$biology_window_years,
      regulated_recruitment_window_years = cfg$recruitment_window_years,
      regulated_recruitment_estimator = cfg$estimator,
      regulated_dynamic_B0_years = cfg$dynamic_B0_years,
      regulated_biomass_target_fraction = cfg$target_fraction))
    tab <- ss3_standard_configuration_table(configuration, applied, calendar)
    slides <- c(slides, slide("stockpilot-standard-configuration", "StockPilot reference-point configuration",
      paste0('<div class="rp-config">', ss3_reporting_html_table(tab),
        '</div><p class="rp-note">Regime-based window changes require analyst approval.</p>')))
  }
  path <- file.path(output_dir, "reference-slides.html")
  # Saved UTF-8 artifacts may carry valid UTF-8 bytes with an "unknown" R
  # encoding mark on Windows. enc2utf8() can transliterate those bytes under a
  # non-UTF-8 process locale; write the validated UTF-8 bytes unchanged.
  writeLines(c('<!doctype html><meta charset="utf-8">', style, slides), path, useBytes = TRUE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}
