# Shared reporting views of configuration and native r4ss diagnostic tables.
# These helpers never execute an assessment or calculate reference points.

ss3_standard_configuration_table <- function(config = NULL, applied = NULL, calendar = NULL,
                                             explicit = character()) {
  defaults <- ss3_workflow_options()
  configured <- if (is.null(config)) defaults else config
  paths <- c("reference_points.regulated_biology_window_years",
    "reference_points.regulated_recruitment_window_years",
    "reference_points.regulated_dynamic_B0_years",
    "regime_switch.minimum_persistence_years", "regime_switch.stars_L",
    "regime_switch.stars_p", "reference_points.regulated_recruitment_estimator",
    "reference_points.regulated_biomass_target_fraction", "regime_switch.window_changes")
  labels <- c("Biological averaging (years)", "Recruitment productivity (years)",
    "Terminal dynamic B0 (years)", "Minimum regime persistence (years)",
    "STARS cut-off length", "STARS significance", "Recruitment estimator",
    "Regulated biomass target", "Regime window changes")
  value <- function(x, path) {
    parts <- strsplit(path, ".", fixed = TRUE)[[1L]]
    for (p in parts) { if (is.null(x)) return(NULL); x <- x[[p]] }
    x
  }
  format_value <- function(x, path) {
    if (is.null(x) || !length(x) || is.na(x[[1L]])) return("Not recorded")
    if (grepl("target_fraction$", path)) return(paste0(format(100 * as.numeric(x), trim = TRUE), "% B0"))
    if (grepl("stars_p$", path)) return(sprintf("%.2f", as.numeric(x)))
    as.character(x[[1L]])
  }
  get_values <- function(x) vapply(paths, function(p) format_value(value(x, p), p), character(1))
  default_values <- get_values(defaults)
  configured_values <- get_values(configured)
  out <- data.frame(Setting = labels, Default = default_values,
    Configured = configured_values, Applied = get_values(applied),
    Override = ifelse(paths %in% explicit, "Yes", ifelse(configured_values != default_values,
      "Non-default setting", "No recorded override")),
    check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(calendar) && is.data.frame(calendar) && nrow(calendar)) {
    if (grepl("fixed biology", as.character(calendar$actual_years_used[[1L]]), ignore.case = TRUE))
      out$Applied[[1L]] <- "Not applicable (fixed biology)"
    out[["Calendar periods"]] <- rep("", nrow(out))
    for (i in seq_len(min(3L, nrow(out)))) {
      if (i <= nrow(calendar)) out[["Calendar periods"]][i] <- as.character(calendar$actual_years_used[[i]])
    }
  }
  life <- config$reporting$life_history
  if (!is.null(life)) {
    details <- c("Life-history classification" = life$classification,
      "Nages longevity proxy (years)" = if (length(life$maximum_age) == 1L && is.finite(life$maximum_age))
        as.character(life$maximum_age) else "Not recorded",
      "Longevity source" = life$source, "Longevity analyst override" = as.character(life$analyst_override),
      "Retrospective rho limits" = if (length(life$rho_range)) paste(life$rho_range, collapse = " to ") else "Unresolved; not scored")
    extra <- out[rep(1L, length(details)), , drop = FALSE]
    extra[] <- ""
    extra$Setting <- names(details); extra$Applied <- unname(details)
    out <- rbind(out, extra)
  }
  out
}

# Let r4ss determine fields, ordering, thresholds and cell colours. The native
# function also writes a low-correlation table, which is not displayed.
ss3_native_diagnostic_tables <- function(parsed, gradmax = 0.001, ncor = 50L,
                                         cormax = 0.95, cormin = 0.01) {
  unavailable <- function(reason) list(status = "unavailable", reason = reason, html = NULL)
  empty <- list(parameters = unavailable("Estimated non-deviation parameters are unavailable."),
    correlations = unavailable("Covariance information is unavailable; parameter correlations cannot be reported."))
  if (is.null(parsed) || !is.data.frame(parsed$estimated_non_dev_parameters) ||
      !nrow(parsed$estimated_non_dev_parameters)) return(empty)
  folder <- tempfile("stockpilot-native-tables-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  result <- tryCatch(r4ss::SS_makeHTMLdiagnostictable(parsed, plotdir = folder,
    gradmax = gradmax, ncor = ncor, cormax = cormax, cormin = cormin), error = identity)
  if (inherits(result, "error")) {
    empty$parameters <- list(status = "error", reason = conditionMessage(result), html = NULL)
    if (!is.null(parsed$CoVar)) empty$correlations <- empty$parameters
    return(empty)
  }
  read_table <- function(file, fallback) {
    path <- file.path(folder, file)
    if (!file %in% result$file || !file.exists(path)) return(fallback)
    list(status = "available", reason = "", html = paste(readLines(path, warn = FALSE,
      encoding = "UTF-8"), collapse = "\n"))
  }
  list(parameters = read_table("parameterchecks.html", empty$parameters),
    correlations = read_table("correlationcheck.html", empty$correlations))
}

ss3_reporting_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}

ss3_reporting_html_table <- function(data) {
  row <- function(x, tag) paste0("<tr>", paste0("<", tag, ">", ss3_reporting_escape(x),
    "</", tag, ">", collapse = ""), "</tr>")
  paste0("<table class='stockpilot-config-table'><thead>", row(names(data), "th"),
    "</thead><tbody>", paste(apply(data, 1L, row, tag = "td"), collapse = ""),
    "</tbody></table>")
}

ss3_reporting_table_views <- function(parsed, config, reference_content = NULL,
                                      applied = NULL, calendar = NULL, explicit = character()) {
  if (is.null(applied)) applied <- config$reporting$configuration_applied
  if (is.null(calendar)) calendar <- config$reporting$configuration_calendar
  if (!length(explicit)) explicit <- config$reporting$explicit_settings
  # Applied values must come from the saved calculation or its ledger.
  settings <- reference_content$configuration$regulated_settings
  if (is.null(applied) && length(settings) && !is.na(settings[[1L]])) {
    parts <- strsplit(as.character(settings[[1L]]), ";", fixed = TRUE)[[1L]]
    if (length(parts) == 5L) applied <- list(reference_points = list(
      regulated_biology_window_years = suppressWarnings(as.numeric(parts[[1L]])),
      regulated_recruitment_window_years = suppressWarnings(as.numeric(parts[[2L]])),
      regulated_recruitment_estimator = parts[[3L]],
      regulated_dynamic_B0_years = suppressWarnings(as.numeric(parts[[4L]])),
      regulated_biomass_target_fraction = suppressWarnings(as.numeric(parts[[5L]]))))
  }
  list(configuration = ss3_standard_configuration_table(config, applied, calendar, explicit),
    native = ss3_native_diagnostic_tables(parsed))
}

ss3_quality_slide_fragments <- function(views) {
  slide <- function(id, section, title, body) paste0("<section id=\"", id,
    "\" class=\"slide stockpilot-quality-table\" data-section=\"", section, "\"><h2>",
    title, "</h2>", body, "</section>")
  style <- paste0("<style>.stockpilot-quality-table .quality-scroll{max-height:590px;overflow:auto;",
    "width:100%;text-align:left;font-size:23px;line-height:1.2}",
    ".stockpilot-quality-table .quality-scroll>div{height:auto!important;overflow:visible!important;border:0!important}",
    ".stockpilot-quality-table table{border-collapse:collapse;font-size:23px!important;min-width:100%;width:max-content!important}",
    ".stockpilot-quality-table th,.stockpilot-quality-table td{font-size:23px!important;padding:5px 8px;border-bottom:1px solid #d5dfe3;",
    "text-align:left;white-space:nowrap}.stockpilot-quality-table th{background:#e8eef1;color:#173042}",
    ".stockpilot-quality-table table.stockpilot-config-table{width:100%!important}",
    ".stockpilot-quality-table .stockpilot-config-table th,.stockpilot-quality-table .stockpilot-config-table td{white-space:normal}",
    ".stockpilot-quality-table .quality-note{font-size:19px;text-align:left;color:#536c79;margin:12px 0}",
    ".stockpilot-quality-table .table-scroll-box{height:auto!important;max-height:none!important;overflow:visible!important}</style>")
  native_slide <- function(item, id, title, note) {
    body <- if (identical(item$status, "available")) paste0("<div class='quality-scroll'>", item$html, "</div>") else
      paste0("<p class='quality-note'>", ss3_reporting_escape(item$reason), "</p>")
    slide(id, "Results", title, paste0(style, body, "<p class='quality-note'>", note, "</p>"))
  }
  c(slide("stockpilot-standard-configuration", "Reference points", "StockPilot reference-point configuration",
      paste0(style, "<div class='quality-scroll'>", ss3_reporting_html_table(views$configuration),
        "</div><p class='quality-note'>Regime window changes require analyst approval.</p>")),
    native_slide(views$native$parameters, "native-estimated-parameters", "Estimated parameters (excluding deviations)",
      "Native r4ss table. Red marks gradients above 0.001 in absolute value, bounds or status warnings."),
    native_slide(views$native$correlations, "native-highly-correlated-parameters", "Highly correlated parameter pairs",
      "Native r4ss ordering by absolute correlation. Red marks absolute correlations above 0.95."))
}

# Convert the native HTML cells to an editable Word table, retaining red warnings.
ss3_native_table_word <- function(table, caption) {
  if (!identical(table$status, "available")) return(NULL)
  doc <- xml2::read_html(table$html)
  rows <- xml2::xml_find_all(doc, "//table[1]//tr")
  cells <- lapply(rows, function(r) xml2::xml_find_all(r, "./th|./td"))
  if (length(cells) < 2L) return(NULL)
  headers <- xml2::xml_text(cells[[1L]])
  if (anyDuplicated(headers) || any(!nzchar(headers))) return(NULL)
  values <- lapply(cells[-1L], xml2::xml_text)
  if (any(lengths(values) != length(headers))) return(NULL)
  df <- as.data.frame(do.call(rbind, values), stringsAsFactors = FALSE)
  names(df) <- headers
  ft <- flextable::flextable(df)
  for (i in seq_along(values)) for (j in seq_along(headers)) {
    markup <- as.character(cells[[i + 1L]][[j]])
    if (grepl("darkred", markup, fixed = TRUE)) ft <- flextable::color(ft, i = i, j = j, color = "darkred")
  }
  ft <- flextable::set_caption(ft, caption = caption)
  ft <- flextable::fontsize(ft, size = 8, part = "all")
  flextable::set_table_properties(flextable::autofit(ft), layout = "autofit", width = 1)
}
