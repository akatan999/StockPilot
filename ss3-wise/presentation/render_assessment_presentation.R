# Render a native wise-presentations RevealJS deck from one saved analytical bundle.
# No assessment directory is read and Stock Synthesis is never executed.
source("ss3-wise/presentation/saved_diagnostic_views.R", local = TRUE)
source("ss3-wise/workflows/R/path_management.R", local = TRUE)
source("ss3-wise/presentation/image_validation.R", local = TRUE)
source("ss3-wise/workflows/R/quarto_discovery.R", local = TRUE)
if (!exists("ss3_fishing_impact_markdown", mode = "function"))
  source("ss3-wise/workflows/R/fishing_impact.R", local = TRUE)

ss3_osa_fleet_sections <- function(bundle, component, composition, plot_type,
                                   include_tests = TRUE) {
  item <- bundle$diagnostics[[component]]
  if (!is.list(item) || !identical(item$status, "available") ||
      is.null(item$value) || !length(names(item$value))) {
    label <- if (composition == "age") "Age" else "Length"
    detail <- if (plot_type == "qq") " Q-Q" else ""
    return("")
  }
  test_component <- switch(component, osa_age = "osa_test", osa_length = "osa_test_length",
    osa_caal = "osa_test_caal")
  groups <- ss3_saved_osa_panels(item, bundle$diagnostics[[test_component]], 6L)
  sections <- vapply(seq_along(groups), function(i) {
    composition_key <- gsub("[^A-Za-z0-9]+", "-", composition)
    panel_code <- paste(capture.output(dput(as.character(groups[[i]]))), collapse = "")
    detail <- if (plot_type == "qq") " Q-Q" else ""
    group_label <- if (length(groups) > 1L) paste0(" - group ", i) else ""
    id_suffix <- if (plot_type == "qq") "-qq" else ""
    heading <- paste0("## OSA ", composition, detail, " residuals",
      group_label, " {#osa-", composition_key, id_suffix, "-group-", i,
      " .full-figure data-section=\"Residuals\"}")
    code <- paste0(
      "```{r}\n#| label: plot-osa-", composition_key, id_suffix, "-group-", i,
      "\n#| fig-width: 13\n#| fig-height: 6.3\n#| out-width: 100%\n",
      "show_plot(ss3_saved_osa_plot(d$", component, "$value, d$", test_component,
      "$value, type = ", encodeString(plot_type, quote = '"'), ", panels = ", panel_code,
      ", lhpar = lh, show_tests = ", if (isTRUE(include_tests)) "TRUE" else "FALSE", "))\n```"
    )
    paste(heading, code, sep = "\n\n")
  }, character(1))
  paste(sections, collapse = "\n\n")
}

ss3_presentation_plotinfo <- function(result) {
  if (is.data.frame(result)) return(result)
  if (is.list(result) && is.data.frame(result$plotinfo)) return(result$plotinfo)
  data.frame()
}

ss3_export_native_plotter <- function(fun, args, plot_dir) {
  dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
  # r4ss derives descriptive PNG filenames from plot captions. Deep isolated
  # output directories can push those paths beyond Windows' legacy MAX_PATH
  # limit. Generate in the short system temp directory, then copy to the
  # presentation asset folder under compact names while retaining captions.
  staging_dir <- ss3_short_staging_dir("spplot-")
  on.exit(unlink(staging_dir, recursive = TRUE, force = TRUE), add = TRUE)
  args$plot <- FALSE
  args$print <- TRUE
  args$plotdir <- staging_dir
  result <- tryCatch(do.call(fun, args), error = function(e) e)
  if (inherits(result, "error")) return(list(plots = data.frame(), error = conditionMessage(result)))
  plots <- ss3_presentation_plotinfo(result)
  if (!nrow(plots) || !"file" %in% names(plots)) {
    # Some native r4ss plotters, including SSplotCatch, write their image but
    # return matrices instead of plotinfo. Retain those native plots when the
    # staging directory proves that a non-empty image was produced.
    generated <- list.files(staging_dir, pattern = "\\.(png|jpe?g)$",
      recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if (!length(generated)) return(list(plots = data.frame(), error = NA_character_))
    checks <- lapply(generated, ss3_validate_image_file)
    readable <- file.exists(generated) & vapply(checks, function(x) isTRUE(x$valid), logical(1))
    generated <- generated[readable]
    if (!length(generated)) return(list(plots = data.frame(),
      error = "Native plotter wrote no content-valid image; blank, corrupt, and placeholder-like exports are rejected."))
    relative <- substring(generated, nchar(staging_dir) + 2L)
    plots <- data.frame(file = relative,
      caption = tools::file_path_sans_ext(basename(relative)),
      stringsAsFactors = FALSE)
  }
  source_paths <- file.path(staging_dir, plots$file)
  source_checks <- lapply(source_paths, ss3_validate_image_file)
  available <- file.exists(source_paths) & vapply(source_checks, function(x) isTRUE(x$valid), logical(1))
  available[is.na(available)] <- FALSE
  if (!any(available)) return(list(plots = data.frame(),
    error = "Native plotter did not write a content-valid image in the short staging directory; blank, corrupt, and placeholder-like exports are rejected."))
  plots <- plots[available, , drop = FALSE]
  source_paths <- source_paths[available]
  extensions <- tools::file_ext(plots$file)
  compact_names <- paste0("plot-", sprintf("%02d", seq_along(source_paths)),
    ifelse(nzchar(extensions), paste0(".", extensions), ".png"))
  target_paths <- file.path(plot_dir, compact_names)
  copied <- file.copy(source_paths, target_paths, overwrite = TRUE)
  if (!all(copied)) return(list(plots = data.frame(),
    error = "Could not copy one or more native plots into the presentation asset directory."))
  plots$source_file <- plots$file
  plots$file <- compact_names
  plots$path <- target_paths
  target_checks <- lapply(target_paths, ss3_validate_image_file)
  plots$available <- file.exists(target_paths) &
    vapply(target_checks, function(x) isTRUE(x$valid), logical(1))
  plots$available[is.na(plots$available)] <- FALSE
  list(plots = plots[plots$available, , drop = FALSE],
    error = if (any(!plots$available)) "One or more copied native plot files are unreadable." else NA_character_)
}

ss3_export_index_plots <- function(parsed, plot_dir) {
  cpue <- parsed$cpue
  if (!is.data.frame(cpue) || !nrow(cpue) || !all(c("Fleet", "Area") %in% names(cpue))) {
    return(list(plots = data.frame(), error = "Saved index fleet/area rows are unavailable."))
  }
  groups <- unique(cpue[c("Fleet", "Area")])
  outputs <- vector("list", nrow(groups))
  errors <- character()
  for (i in seq_len(nrow(groups))) {
    fleet <- groups$Fleet[[i]]
    area <- groups$Area[[i]]
    keep <- cpue$Fleet == fleet
    if (is.finite(suppressWarnings(as.numeric(area)))) keep <- keep & cpue$Area == area
    else keep <- keep & is.na(cpue$Area)
    area_label <- if (is.finite(suppressWarnings(as.numeric(area))))
      paste("Area", as.character(area)) else "Area not recorded"
    fleet_label <- as.character(cpue$Fleet_name[match(fleet, cpue$Fleet)])
    if (is.na(fleet_label) || !nzchar(fleet_label)) fleet_label <- paste("Fleet", fleet)
    replist <- parsed
    replist$cpue <- cpue[keep, , drop = FALSE]
    group_dir <- file.path(plot_dir, paste0("fleet-", fleet, "-area-",
      gsub("[^A-Za-z0-9_-]+", "_", as.character(area))))
    outputs[[i]] <- ss3_export_native_plotter(r4ss::SSplotIndices,
      list(replist = replist, subplots = 2:3, fleets = as.integer(fleet),
        verbose = FALSE), group_dir)
    if (nrow(outputs[[i]]$plots)) {
      outputs[[i]]$plots$caption <- paste0(outputs[[i]]$plots$caption,
        "<br>Fleet: ", fleet_label, "; model area: ", area_label, ".")
      outputs[[i]]$plots$alt_text <- gsub("<br\\s*/?>", "; ",
        outputs[[i]]$plots$caption, ignore.case = TRUE)
    }
    if (!is.na(outputs[[i]]$error)) errors <- c(errors, paste(fleet_label,
      area_label, outputs[[i]]$error, sep = ": "))
  }
  plots <- lapply(outputs, `[[`, "plots")
  plots <- plots[vapply(plots, nrow, integer(1)) > 0L]
  list(plots = if (length(plots)) do.call(rbind, plots) else data.frame(),
    error = if (length(errors)) paste(errors, collapse = " | ") else NA_character_)
}

ss3_humanize_plot_label <- function(x) {
  x <- as.character(x %||% "")
  if (grepl("_", x, fixed = TRUE)) {
    x <- gsub("_+", " ", x)
    x <- gsub("\\s+", " ", trimws(x))
    if (nzchar(x)) substr(x, 1L, 1L) <- toupper(substr(x, 1L, 1L))
  }
  x
}

ss3_native_plot_slides <- function(plots, title, id_prefix, from_dir) {
  if (!is.data.frame(plots) || !nrow(plots)) return("")
  slides <- vapply(seq_len(nrow(plots)), function(i) {
    caption <- if ("caption" %in% names(plots) && !is.na(plots$caption[[i]]) && nzchar(plots$caption[[i]]))
      ss3_humanize_plot_label(gsub("\\s+", " ", plots$caption[[i]])) else title
    alt <- if ("alt_text" %in% names(plots) && !is.na(plots$alt_text[[i]]) && nzchar(plots$alt_text[[i]]))
      ss3_humanize_plot_label(plots$alt_text[[i]]) else caption
    image_path <- ss3_relative_asset_path(plots$path[[i]], from_dir)
    paste0("## ", title, if (nrow(plots) > 1L) paste0(" ", i, " of ", nrow(plots)) else "",
      " {#", id_prefix, "-", i, " .full-figure data-section=\"Model fit\"}\n\n",
      "![", gsub("[\\[\\]]", "", alt), "](<", image_path,
      ">){.native-presentation-figure}")
  }, character(1))
  paste(slides, collapse = "\n\n")
}

ss3_native_plot_slide_groups <- function(plots, title, id_prefix, from_dir,
                                         group_size = 4L) {
  if (!is.data.frame(plots) || !nrow(plots)) return("")
  group_size <- as.integer(group_size)
  if (length(group_size) != 1L || is.na(group_size) || group_size < 1L)
    stop("group_size must be one positive integer.")
  groups <- split(seq_len(nrow(plots)), ceiling(seq_len(nrow(plots)) / group_size))
  vapply(seq_along(groups), function(g) {
    idx <- groups[[g]]
    figures <- vapply(idx, function(i) {
      caption <- if ("caption" %in% names(plots) && !is.na(plots$caption[[i]]) &&
          nzchar(plots$caption[[i]])) ss3_humanize_plot_label(
            gsub("\\s+", " ", plots$caption[[i]])) else title
      alt <- if ("alt_text" %in% names(plots) && !is.na(plots$alt_text[[i]]) &&
          nzchar(plots$alt_text[[i]])) ss3_humanize_plot_label(plots$alt_text[[i]]) else caption
      image_path <- ss3_relative_asset_path(plots$path[[i]], from_dir)
      paste0("<figure style=\"display:flex;flex-direction:column;align-items:center;justify-content:center;min-width:0;min-height:0;margin:0;\"><img src=\"",
        image_path, "\" alt=\"", gsub("[\\\"<>]", "", alt),
        "\" style=\"max-width:100%;max-height:32vh;width:auto;height:auto;object-fit:contain;\"><figcaption style=\"margin-top:.15rem;font-size:.42em;line-height:1.15;\">",
        gsub("[<>]", "", caption), "</figcaption></figure>")
    }, character(1))
    paste0("## ", title, if (length(groups) > 1L) paste0(" (", min(idx), " to ", max(idx),
      " of ", nrow(plots), ")") else "", " {#", id_prefix, "-group-", g,
      " .full-figure data-section=\"Model fit\"}\n\n",
      "<div class=\"native-plot-grid\" style=\"display:grid;grid-template-columns:repeat(2,minmax(0,1fr));grid-template-rows:repeat(2,minmax(0,1fr));gap:.4rem .7rem;align-content:stretch;height:72vh;width:100%;overflow:hidden;\">\n",
      paste(figures, collapse = "\n"),
      "\n</div>")
  }, character(1)) |> paste(collapse = "\n\n")
}

ss3_plot_chunk_slide <- function(title, id, label, expression, note = NULL) {
  paste0("## ", title, " {#", id, " .full-figure data-section=\"Model fit\"}\n\n",
    "```{r}\n#| label: ", label,
    "\n#| fig-width: 12\n#| fig-height: 6\n#| out-width: 100%\n",
    expression, "\n```", if (!is.null(note) && nzchar(note)) paste0("\n\n*", note, "*") else "")
}

ss3_osa_result_sections <- function(bundle, group_size = 8L) {
  rows <- list()
  for (component in c("osa_test", "osa_test_length", "osa_test_caal")) {
    item <- bundle$diagnostics[[component]]
    if (!is.list(item) || !identical(item$status, "available") ||
        is.null(item$value) || !NROW(item$value)) next
    value <- as.data.frame(item$value)
    value$Composition <- switch(component, osa_test = "Age", osa_test_length = "Length",
      osa_test_caal = "Conditional age-at-length")
    rows[[length(rows) + 1L]] <- value
  }
  if (!length(rows)) return("")
  osa_table <- do.call(rbind, rows)
  osa_display <- if ("panel" %in% names(osa_table)) {
    z <- osa_table[, intersect(c("Composition", "panel", "N", "AD", "p", "result"),
      names(osa_table)), drop = FALSE]
    names(z) <- c("Composition", "Panel", "Sample size", "AD statistic", "p-value",
      "Screen result")[seq_len(ncol(z))]
    z$`Screen result` <- as.character(osa_table$result)
    z
  } else osa_table
  count <- nrow(osa_display)
  groups <- split(seq_len(count), ceiling(seq_len(count) / group_size))
  vapply(seq_along(groups), function(i) {
    idx <- paste(groups[[i]], collapse = ",")
    suffix <- if (length(groups) == 1L) "" else paste0(" - panels ", min(groups[[i]]),
      " to ", max(groups[[i]]), " of ", count)
    id <- if (length(groups) == 1L) "osa-results" else paste0("osa-results-group-", i)
    intro <- if (i == 1L) paste0(
      "The Anderson-Darling test screens OSA residuals against a standard normal reference using the validated 0.05 p-value threshold. These composition-specific results are reported separately from the diagnostic scorecard.") else
      "Continued OSA Anderson-Darling results; the existing screening definition and threshold are unchanged."
    paste0("## OSA Anderson-Darling results", suffix, " {#", id,
      " .table-figure data-section=\"Residuals\"}\n\n", intro,
      "\n\n```{r}\n#| label: tbl-osa-results-", i,
      "\nosa_slide_table <- osa_display[c(", idx, "), , drop = FALSE]\n",
      "if (\"Screening result\" %in% names(osa_slide_table)) {\n",
      "  osa_slide_table[[\"Screening result\"]] <- vapply(as.character(osa_slide_table[[\"Screening result\"]]), status_badge, character(1))\n}\n",
      "knitr::kable(osa_slide_table, format = \"html\", escape = FALSE, row.names = FALSE, caption = \"OSA Anderson-Darling results by available composition panel\")\n```")
  }, character(1)) |> paste(collapse = "\n\n")
}

ss3_prepare_presentation_sections <- function(parsed, bundle, output_dir, from_dir,
                                               index_fit) {
  records <- list()
  # Keep native figure paths short enough for Windows when r4ss emits long
  # descriptive filenames (for example catch-fit panels).
  assets <- ss3_short_staging_dir("p-")
  result <- list(assets = assets)
  add_record <- function(component, status, count = 0L, detail = NA_character_) {
    records[[length(records) + 1L]] <<- data.frame(component = component, status = status,
      figure_count = as.integer(count), detail = detail, stringsAsFactors = FALSE)
  }
  input_row_count <- function(field) {
    coverage <- bundle$input_coverage
    if (!is.data.frame(coverage) || !field %in% names(coverage) || !nrow(coverage)) return(NA_real_)
    suppressWarnings(as.numeric(coverage[[field]][[1L]]))
  }
  for (component in c("age_composition_fit", "length_composition_fit")) {
    field <- if (component == "age_composition_fit") "agedbase" else "lendbase"
    summary_field <- if (component == "age_composition_fit") "age_comp_fit_table" else "Length_Comp_Fit_Summary"
    coverage_field <- if (component == "age_composition_fit") "age_composition_rows" else "length_composition_rows"
    observed <- if (is.list(parsed) && is.data.frame(parsed[[field]])) nrow(parsed[[field]]) else 0L
    saved_summary <- if (is.list(parsed) && is.data.frame(parsed[[summary_field]])) nrow(parsed[[summary_field]]) else 0L
    input_count <- input_row_count(coverage_field)
    if (observed > 0L || saved_summary > 0L) {
      add_record(component, "available", observed,
        paste("Parsed fitted composition rows:", observed, "; saved composition fit summary rows:", saved_summary,
          if (observed > 0L) "" else "; underlying annual observation/prediction arrays unavailable"))
    } else if (is.finite(input_count) && input_count > 0) {
      add_record(component, "unavailable", 0L, paste0(
        "Input coverage reports ", input_count,
        " rows, but fitted composition rows are absent from the saved parsed SS3 output."))
    } else {
      add_record(component, "not_applicable", 0L,
        "No fitted composition rows are present in saved parsed output or input coverage.")
    }
  }
  conditional_age_rows <- if (is.data.frame(parsed$condbase)) nrow(parsed$condbase) else 0L
  add_record("conditional_age_at_length", if (conditional_age_rows > 0L) "available" else "not_applicable",
    conditional_age_rows, if (conditional_age_rows > 0L)
      paste("Saved conditional age-at-length records:", conditional_age_rows,
        "; distinct from marginal age compositions") else "No conditional age-at-length records in saved parsed output.")

  selectivity <- tryCatch(ss3_plot_selectivity(parsed), error = function(e) list(package = NA_character_, plot = NULL))
  selectivity_sections <- character()
  if (identical(selectivity$package, "ss3diags2") && !is.null(selectivity$plot)) {
    selectivity_sections <- c(selectivity_sections,
      ss3_plot_chunk_slide("Length-based selectivity", "selectivity-length", "plot-selectivity-length",
        "show_plot(ss3_plot_selectivity(parsed)$plot)",
        "Native ss3diags2 plot from saved length-selectivity output."))
    add_record("length_selectivity", "available", 1L, "ss3diags2 native selectivity plot")
  } else {
    exported <- ss3_export_native_plotter(r4ss::SSplotSelex,
      list(replist = parsed, verbose = FALSE), file.path(assets, "selectivity"))
    if (nrow(exported$plots)) {
      selectivity_sections <- c(selectivity_sections,
        ss3_native_plot_slides(exported$plots, "Native selectivity", "selectivity-native", from_dir))
      add_record("selectivity", "available", nrow(exported$plots), "r4ss::SSplotSelex")
    } else add_record("selectivity", "unavailable", 0L, exported$error)
  }
  # ss3diags2's current selectivity summary reports size-based curves. When
  # fitted age selectivity is also present, add figures from the saved r4ss
  # ageselex vectors so both model dimensions are represented without deriving
  # new selectivity estimates.
  age_sel <- parsed$ageselex
  age_factors <- if (is.data.frame(age_sel) && nrow(age_sel) && "Factor" %in% names(age_sel))
    unique(as.character(age_sel$Factor[grepl("^Asel(2)?$", as.character(age_sel$Factor))])) else character()
  age_sel_count <- 0L
  age_factor_equivalence <- tryCatch(ss3_selectivity_factors_equivalent(parsed),
    error = function(e) list(equivalent = FALSE, status = "comparison error", matched_rows = 0L))
  age_factor_order <- c("Asel", "Asel2")
  age_factors <- age_factor_order[age_factor_order %in% age_factors]
  for (factor_name in age_factors) {
    if (identical(factor_name, "Asel2") && isTRUE(age_factor_equivalence$equivalent)) next
    factor_label <- if (factor_name == "Asel2")
      "Age-equivalent selectivity derived from length-based selectivity" else
        "Direct age-based selectivity"
    make_expr <- function(facets, overview = FALSE) {
      facet_expr <- paste0("c(", paste(encodeString(facets, quote = "\""), collapse = ", "), ")")
      paste0("show_plot(ss3_selectivity_curve_plot(parsed, dimension = \"age\", factor = ",
        encodeString(factor_name, quote = "\""), ", overview = ",
        if (overview) "TRUE" else "FALSE", ", facet_values = ", facet_expr, "))")
    }
    overview <- tryCatch(ss3_selectivity_curve_plot(parsed, "age", factor = factor_name,
      overview = TRUE), error = function(e) NULL)
    if (!is.null(overview)) {
      facets <- as.character(unique(overview$data$facet))
      groups <- split(facets, ceiling(seq_along(facets) / 6L))
      for (page in seq_along(groups)) {
        id <- paste0("selectivity-age-overview-", tolower(factor_name),
          if (page == 1L) "" else sprintf("-%02d", page))
        selectivity_sections <- c(selectivity_sections,
          ss3_plot_chunk_slide(paste0(factor_label, " overview", if (length(groups) > 1L)
            paste0(" (", page, "/", length(groups), ")") else ""), id,
            paste0("plot-", id), make_expr(groups[[page]], overview = TRUE),
            paste0("Latest saved fitted curve for each displayed fleet and model context; season, sex, morph and other saved dimensions are identified in the legend.",
              if (identical(factor_name, "Asel") && isTRUE(age_factor_equivalence$equivalent))
                paste0(" Asel2 is numerically equivalent across ", age_factor_equivalence$matched_rows,
                  " matched saved rows and is not plotted again.") else "")))
        age_sel_count <- age_sel_count + 1L
      }
    }
    detailed <- tryCatch(ss3_selectivity_curve_plot(parsed, "age", factor = factor_name),
      error = function(e) NULL)
    if (!is.null(detailed)) {
      facets <- as.character(unique(detailed$data$facet))
      groups <- split(facets, ceiling(seq_along(facets) / 9L))
      for (page in seq_along(groups)) {
        id <- paste0("selectivity-age-summary-", tolower(factor_name),
          if (page == 1L) "" else sprintf("-detail-%02d", page))
        selectivity_sections <- c(selectivity_sections,
          ss3_plot_chunk_slide(paste0(factor_label, " fitted history", if (length(groups) > 1L)
            paste0(" (", page, "/", length(groups), ")") else ""), id,
            paste0("plot-", id), make_expr(groups[[page]], overview = FALSE),
            paste0("Fitted historical schedules only; benchmark and post-assessment records are excluded. Fleet names and saved sex, season, area and morph dimensions are retained; colours show compact historical time blocks and identify the terminal year.",
              if (identical(factor_name, "Asel") && isTRUE(age_factor_equivalence$equivalent))
                paste0(" Asel2 is numerically equivalent across ", age_factor_equivalence$matched_rows,
                  " matched saved rows and is not plotted again.") else "")))
        age_sel_count <- age_sel_count + 1L
      }
    }
  }
  result$selectivity <- paste(selectivity_sections, collapse = "\n\n")
  add_record("selectivity", if (nzchar(result$selectivity)) "available" else "unavailable",
    length(selectivity_sections), if (nzchar(result$selectivity))
      "Native ss3diags2 length plot and/or saved-output dimension-specific selectivity curves." else
        "No native selectivity figure or saved selectivity vectors were available.")
  add_record("age_selectivity", if (age_sel_count) "available" else "not_applicable",
    age_sel_count, if (age_sel_count) "Saved SS_output ageselex vectors by fleet, sex, and year." else
      "No age-based selectivity vectors were present in saved parsed output.")

  # Parameter estimates already have a dedicated native SSplotPars display in
  # the approved linear template's estimation section. A second exported copy
  # would duplicate that information, and the template has no separate slot.
  result$parameter_distributions <- ""
  add_record("parameter_distributions", "not_applicable", 0L,
    "Displayed once in the template's parameter-estimation section.")

  if (!is.null(parsed) && is.data.frame(parsed$cpue) && nrow(parsed$cpue)) {
    if (identical(index_fit$package, "ss3diags2") && !is.null(index_fit$plot)) {
      result$indices <- ss3_plot_chunk_slide("Abundance-index fits", "indices", "plot-index-fit",
        "show_plot(index_fit$plot)",
        "Native ss3diags2 plot of the saved abundance-index fit.")
      add_record("abundance_index_fit", "available", 1L, "ss3diags2 native plot")
    } else {
      exported <- ss3_export_index_plots(parsed, file.path(assets, "indices"))
      result$indices <- ss3_native_plot_slides(exported$plots, "Abundance-index fits",
        "indices", from_dir)
      route_note <- if (!is.null(index_fit$reason)) index_fit$reason else "Native r4ss index plots."
      add_record("abundance_index_fit", if (nrow(exported$plots)) "available" else "unavailable",
        nrow(exported$plots), paste(route_note, exported$error, sep = " "))
    }
  } else {
    result$indices <- ""
    add_record("abundance_index_fit", "not_applicable")
  }

  catch_config <- tryCatch(ss3_catch_fit_configuration(parsed), error = function(e)
    list(status = "unavailable", reason = conditionMessage(e),
      catchasnumbers = NA, unit = NA_character_, fleets = integer()))
  if (identical(catch_config$status, "available")) {
    catch_labels <- c("Harvest rate/year", "Continuous F", "Landings", "Total catch",
      "Predicted discards", "Discard fraction", "(tonnes)",
      "(thousands of individuals)", "Observed and expected", "aggregated across seasons")
    catch <- ss3_export_native_plotter(r4ss::SSplotCatch,
      list(replist = parsed, subplots = 3, verbose = FALSE,
        catchasnumbers = catch_config$catchasnumbers, labels = catch_labels),
      file.path(assets, "catch-fit"))
    catch_source <- "native r4ss observed-versus-expected landings subplot"
    if (!nrow(catch$plots)) {
      pair_plot <- tryCatch(ss3_catch_pair_plot(parsed, catch_config), error = function(e) e)
      if (!inherits(pair_plot, "error")) {
        pair_path <- file.path(assets, "catch-fit", "catch-paired-annual.png")
        dir.create(dirname(pair_path), recursive = TRUE, showWarnings = FALSE)
        ggplot2::ggsave(pair_path, pair_plot, width = 11, height = 6.5, dpi = 180, bg = "white")
        pair_check <- ss3_validate_image_file(pair_path)
        if (isTRUE(pair_check$valid)) {
          catch$plots <- data.frame(file = basename(pair_path),
            caption = "Annual total observed and expected catch", path = pair_path,
            available = TRUE, stringsAsFactors = FALSE)
          catch$error <- paste(catch$error %||% "Native r4ss subplot contained no plotted difference.",
            "Paired annual totals were drawn from the saved SS3 catch rows.")
          catch_source <- "saved SS3 catch rows; annual paired totals"
        } else catch$error <- paste(catch$error, pair_check$reason)
      } else catch$error <- paste(catch$error, conditionMessage(pair_plot))
    }
    if (nrow(catch$plots)) {
      catch_caption <- paste0("Observed and expected catch. Both series are in ",
        catch_config$unit, ". Source: ", catch_source, ".")
      catch$plots$caption <- catch_caption
      catch$plots$alt_text <- catch_caption
      result$catch <- ss3_native_plot_slides(catch$plots, "Catch fits", "catch-fit", from_dir)
      add_record("catch_fit", "available", nrow(catch$plots), catch_config$reason)
    } else {
      result$catch <- ""
      add_record("catch_fit", "error", 0L,
        paste(catch_config$reason, catch$error %||% "Native catch plot was not produced."))
    }
  } else {
    result$catch <- ""
    add_record("catch_fit", "unavailable", 0L, catch_config$reason)
  }

  alk <- ss3_export_native_plotter(r4ss::SSplotAgeMatrix,
    list(replist = parsed, option = 1), file.path(assets, "length-at-age"))
  result$alk <- ss3_native_plot_slide_groups(alk$plots, "Length-at-age distributions",
    "length-at-age", from_dir, group_size = 4L)
  add_record("length_at_age", if (nrow(alk$plots)) "available" else "unavailable",
    nrow(alk$plots), alk$error)

  hindcast_sections <- character()
  hindcast <- bundle$diagnostics$hindcast
  if (is.list(hindcast)) {
    for (i in seq_along(hindcast)) {
      item <- hindcast[[i]]
      if (!is.list(item) || !identical(item$status, "available")) next
      plot <- tryCatch(ss3diags2::ss3plot_hcxval(item$value), error = function(e) NULL)
      if (is.null(plot) || !inherits(plot, "ggplot")) next
      key <- names(hindcast)[[i]]
      if (is.null(key) || !nzchar(key)) key <- as.character(i)
      path <- ss3_resolve_artifact_path(assets, paste0("hindcast-", i, ".png"),
        paste0("h-", sprintf("%02d", i), ".png"))$path
      tryCatch(ggplot2::ggsave(path, plot = plot, width = 12, height = 6, dpi = 180),
        error = function(e) NULL)
      if (!file.exists(path) || file.info(path)$size <= 2048) next
      one <- data.frame(path = path, caption = paste("Saved hindcast performance:", key),
        alt_text = paste("Saved hindcast diagnostic for", key), stringsAsFactors = FALSE)
    quantity <- switch(key, cpue = "Abundance-index", len = "Length-composition",
      age = "Marginal age-composition", con = "Conditional age-at-length", key)
    slide <- ss3_native_plot_slides(one, paste(quantity, "hindcast performance"),
      paste0("hindcast-", i), from_dir)
    hindcast_sections <- c(hindcast_sections,
      gsub('data-section="Model fit"', 'data-section="Diagnostics"', slide, fixed = TRUE))
    }
  }
  result$hindcast <- paste(hindcast_sections, collapse = "\n\n")
  add_record("hindcast_plots", if (length(hindcast_sections)) "available" else "unavailable",
    length(hindcast_sections))

  utils::write.csv(do.call(rbind, records), file.path(output_dir,
    "presentation-slide-availability.csv"), row.names = FALSE, na = "")
  result
}

ss3_forecast_markdown_for_presentation <- function(forecast_content,
                                                  forecast_selected = FALSE) {
  if (!isTRUE(forecast_selected)) return("")
  markdown <- if (is.list(forecast_content) && !is.null(forecast_content$markdown))
    forecast_content$markdown else ""
  if (length(markdown) != 1L || is.na(markdown)) return("")
  as.character(markdown)
}

ss3_render_assessment_presentation <- function(data_file, output_dir,
                                               assessment_label = NULL,
                                               diagnostic_output_dir = NULL,
                                               introduction_asset_dir = NULL,
                                               quarto_bin = NULL,
                                               presentation_mode = c("standard", "extended"),
                                               navigation_layout = "linear",
                                               scorecard_file = NULL,
                                               stock_name = NULL,
                                               distribution_map_path = NULL,
                                               distribution_map_id = NULL,
                                               distribution_map_caption = NULL,
                                               biology_cache_dir = NULL,
                                               diagnostic_config = NULL,
                                               unit_labels = NULL,
                                               presenter_name = "Prof. Massimiliano Cardinale",
                                               presenter_affiliation = "Swedish University of Agricultural Sciences (SLU)",
                                               presenter_logo_path = NULL,
                                               database_repository_url = "https://github.com/akatan999/ss3-worldwide",
                                               stockpilot_repository_url = "https://github.com/akatan999/StockPilot",
                                               forecast_output_dir = NULL,
                                               regulated_reference_point_file = NULL,
                                               process_deviation_figure_file = NULL) {
  renderer_started <- proc.time()[["elapsed"]]
  presentation_mode <- match.arg(presentation_mode)
  if (!identical(navigation_layout, "linear")) {
    stop("Hierarchical bundle rendering is disabled after the Phase 7B.2 rejection. Use the approved linear workflow or the separate frozen-HTML pilot.")
  }
  if (!file.exists(data_file)) stop("Validated output bundle not found: ", data_file)
  quarto_bin <- ss3_resolve_quarto_path(quarto_bin, required = TRUE, verify = TRUE)
  # Rendering is performed by the configured Quarto CLI in ss3_quarto_render();
  # the separate quarto R package is not required by this shared pathway.

  data_file <- normalizePath(data_file, winslash = "/", mustWork = TRUE)
  original_bundle_path <- data_file
  original_bundle_md5 <- unname(tools::md5sum(original_bundle_path))
  if (!is.null(regulated_reference_point_file)) {
    if (!file.exists(regulated_reference_point_file)) stop("Regulated reference-point artifact not found: ", regulated_reference_point_file)
    regulated_reference_point_file <- normalizePath(regulated_reference_point_file, winslash = "/", mustWork = TRUE)
  }
  forecast_output_dir_issue <- NULL
  if (!is.null(forecast_output_dir)) {
    if (!dir.exists(forecast_output_dir)) {
      forecast_output_dir_issue <- paste0("Configured forecast output directory is missing: ", forecast_output_dir)
      forecast_output_dir <- NULL
    } else forecast_output_dir <- normalizePath(forecast_output_dir, winslash = "/", mustWork = TRUE)
  } else {
    forecast_output_dir_issue <- NULL
  }
  if (!is.null(diagnostic_output_dir) && dir.exists(diagnostic_output_dir)) {
    diagnostic_output_dir <- normalizePath(diagnostic_output_dir, winslash = "/", mustWork = TRUE)
  } else {
    diagnostic_output_dir <- NULL
  }
  if (!is.null(process_deviation_figure_file)) {
    if (!file.exists(process_deviation_figure_file))
      stop("Population process-deviation figure not found: ", process_deviation_figure_file)
    process_deviation_figure_file <- normalizePath(process_deviation_figure_file,
      winslash = "/", mustWork = TRUE)
  }
  if (!is.null(introduction_asset_dir)) {
    if (!dir.exists(introduction_asset_dir)) stop("Introduction asset directory not found: ", introduction_asset_dir)
    introduction_asset_dir <- normalizePath(introduction_asset_dir, winslash = "/", mustWork = TRUE)
  }
  if (!is.null(scorecard_file)) scorecard_file <- normalizePath(scorecard_file, winslash = "/", mustWork = TRUE)
  if (!is.null(distribution_map_path) && file.exists(distribution_map_path)) {
    distribution_map_path <- normalizePath(distribution_map_path, winslash = "/", mustWork = TRUE)
  } else {
    distribution_map_path <- NULL
  }
  if (!is.null(biology_cache_dir) && !dir.exists(biology_cache_dir)) {
    stop("Configured biological figure cache not found: ", biology_cache_dir)
  }
  if (!is.null(biology_cache_dir)) {
    biology_cache_dir <- normalizePath(biology_cache_dir, winslash = "/", mustWork = TRUE)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
  biology_plot_dir <- file.path(output_dir, "biology-assets")
  dir.create(biology_plot_dir, recursive = TRUE, showWarnings = FALSE)
  template_dir <- normalizePath(file.path("ss3-wise", "presentation"), winslash = "/", mustWork = TRUE)
  if (is.null(presenter_logo_path) || !nzchar(presenter_logo_path)) {
    presenter_logo_path <- file.path(template_dir, "assets", "slu-logo-colour.png")
  }
  if (!file.exists(presenter_logo_path)) stop("Presentation branding logo not found: ", presenter_logo_path)
  presenter_logo_path <- normalizePath(presenter_logo_path, winslash = "/", mustWork = TRUE)
  if (!is.character(presenter_name) || length(presenter_name) != 1L || is.na(presenter_name) ||
      !nzchar(trimws(presenter_name))) stop("A non-empty presenter name is required.")
  if (!is.character(presenter_affiliation) || length(presenter_affiliation) != 1L ||
      is.na(presenter_affiliation) || !nzchar(trimws(presenter_affiliation))) {
    stop("A non-empty presenter affiliation is required.")
  }
  valid_repository_url <- function(x) is.character(x) && length(x) == 1L && !is.na(x) &&
    (!nzchar(x) || grepl("^https?://", x, ignore.case = TRUE))
  if (!valid_repository_url(database_repository_url) || !valid_repository_url(stockpilot_repository_url)) {
    stop("Repository links must be blank or valid HTTP(S) URLs.")
  }
  source_file <- file.path(template_dir, "assessment-presentation.qmd")
  bundle_md5_before <- unname(tools::md5sum(data_file))
  bundle <- readRDS(data_file)
  source(file.path(template_dir, "..", "workflows", "R", "units.R"))
  parsed_for_units <- ss3_extract_saved_parsed(bundle)
  resolved_units <- ss3_resolve_units(parsed_for_units, overrides = unit_labels, bundle = bundle)
  unit_labels <- ss3_units_for_legacy_labels(resolved_units)
  utils::write.csv(ss3_unit_provenance_table(resolved_units),
    file.path(output_dir, "unit-provenance.csv"), row.names = FALSE, na = "")
  source(file.path(template_dir, "..", "workflows", "R", "diagnostic_config.R"))
  diagnostic_config <- ss3_resolve_diagnostic_config(diagnostic_config,
    preset = presentation_mode)
  if (!exists("ss3_apply_mohn_rho_screen", mode = "function")) {
    source(file.path(template_dir, "..", "workflows", "R", "multimodel.R"))
  }
  if (!exists("ss3_capture_diagnostic", mode = "function")) {
    source(file.path(template_dir, "..", "workflows", "R", "diagnostics.R"))
  }
  scorecard_source <- if (is.null(scorecard_file)) bundle$scorecard else
    utils::read.csv(scorecard_file, stringsAsFactors = FALSE, check.names = FALSE)
  # Rendering must preserve the resolved longevity screen, including unresolved cases.
  rho_range <- if (!is.null(bundle$life_history)) bundle$life_history$rho_range else NULL
  diagnostic_bundle <- bundle$diagnostics
  if (is.list(diagnostic_bundle) &&
      identical(diagnostic_bundle$retrospective$status, "available") &&
      !is.null(diagnostic_bundle$retrospective$value)) {
    if (is.data.frame(diagnostic_bundle$mohn_reference_audit) &&
        is.list(diagnostic_bundle$mohn) && !is.null(diagnostic_bundle$mohn$value)) {
      mohn_corrected <- list(value = diagnostic_bundle$mohn$value,
        reference_audit = diagnostic_bundle$mohn_reference_audit)
    } else {
      mohn_corrected <- ss3_mohn_with_peel_reference_points(
        diagnostic_bundle$retrospective$value)
    }
    diagnostic_bundle$mohn <- ss3_capture_diagnostic(mohn_corrected$value)
    diagnostic_bundle$mohn_reference_audit <- mohn_corrected$reference_audit
    bundle$diagnostics <- diagnostic_bundle
    scorecard_source <- ss3_update_scorecard_mohn(scorecard_source,
      mohn_corrected$value, rho_range = rho_range)
    corrected_bundle_path <- file.path(output_dir,
      "assessment-review-data-reference-corrected.rds")
    saveRDS(bundle, corrected_bundle_path, version = 3L)
    data_file <- normalizePath(corrected_bundle_path, winslash = "/", mustWork = TRUE)
    bundle_md5_before <- unname(tools::md5sum(data_file))
    utils::write.csv(mohn_corrected$reference_audit,
      file.path(output_dir, "mohn-reference-point-audit.csv"),
      row.names = FALSE, na = "")
  }
  scorecard_source <- ss3_apply_mohn_rho_screen(scorecard_source, rho_range)
  selected_scorecard <- ss3_filter_diagnostic_scorecard(scorecard_source, diagnostic_config)
  selected_scorecard_path <- file.path(output_dir, "diagnostic-scorecard-selected.csv")
  utils::write.csv(selected_scorecard, selected_scorecard_path, row.names = FALSE, na = "")
  scorecard_file <- normalizePath(selected_scorecard_path, winslash = "/")
  config_table <- data.frame(preset = diagnostic_config$preset,
    module = names(diagnostic_config$switches), enabled = unlist(diagnostic_config$switches),
    stringsAsFactors = FALSE)
  config_path <- file.path(output_dir, "diagnostic-configuration.csv")
  utils::write.csv(config_table, config_path, row.names = FALSE, na = "")
  reference_point_config_path <- file.path(output_dir, "reference-point-configuration.csv")
  auxiliary_status <- list()
  if (!is.null(diagnostic_output_dir)) {
    cache_status <- function(file, value_file = NULL) {
      path <- file.path(diagnostic_output_dir, file)
      if (file.exists(path)) {
        z <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE), error = function(e) NULL)
        if (is.data.frame(z) && nrow(z)) {
          if ("status" %in% names(z)) return(as.character(z$status[[1L]]))
          return("available")
        }
      }
      if (!is.null(value_file) && file.exists(file.path(diagnostic_output_dir, value_file))) return("available")
      NA_character_
    }
    auxiliary_status$process_error_residuals <- cache_status("process-deviation-status.csv",
      "process-deviation-figure.png")
    auxiliary_status$recruitment_deviations <- cache_status("time-varying-deviations.csv")
    auxiliary_status$francis_composition_weights <- cache_status("francis-composition-weights.csv")
  }
  assessment_id <- if (!is.null(bundle$assessment_id) && nzchar(bundle$assessment_id))
    bundle$assessment_id else basename(dirname(data_file))
  stem <- gsub("[^A-Za-z0-9_-]+", "_", assessment_id)
  requested_output_file <- paste0(stem, "_", presentation_mode, "_", navigation_layout,
    "_assessment_presentation.html")
  resolved_output <- ss3_resolve_artifact_path(output_dir, requested_output_file,
    "assessment-presentation.html")
  output_file <- basename(resolved_output$path)
  output_path <- resolved_output$path
  ss3_assert_safe_path(output_path, "Final presentation destination")

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(template_dir)
  Sys.setenv(QUARTO_PATH = quarto_bin)
  Sys.setenv(PATH = paste(R.home("bin"), Sys.getenv("PATH"), sep = .Platform$path.sep))
  Sys.setenv(R_LIBS_USER = paste(.libPaths(), collapse = .Platform$path.sep))
  source(file.path(template_dir, "..", "workflows", "R", "biology_descriptions.R"))
  source(file.path(template_dir, "..", "workflows", "R", "diagnostic_config.R"))
  source(file.path(template_dir, "..", "workflows", "R", "rendering_helpers.R"))
  source(file.path(template_dir, "..", "workflows", "R", "plotting.R"))
  source(file.path(template_dir, "..", "workflows", "R", "population_biology_plots.R"))
  source(file.path(template_dir, "..", "workflows", "R", "presentation_assets.R"))
  source(file.path(template_dir, "..", "forecast", "R", "forecast_scenarios.R"))
  source(file.path(template_dir, "..", "forecast", "R", "forecast_reporting.R"))
  source(file.path(template_dir, "..", "workflows", "R", "spatial_results.R"))
  parsed <- parsed_for_units
  if (!is.null(bundle$native_dynamic_b0$data)) parsed$Dynamic_Bzero <- bundle$native_dynamic_b0$data
  spatial_results <- tryCatch(ss3_spatial_results_prepare(parsed,
    file.path(output_dir, "spatial"), unit_spec = resolved_units), error = function(e) {
      spatial_dir <- file.path(output_dir, "spatial")
      dir.create(spatial_dir, recursive = TRUE, showWarnings = FALSE)
      status <- data.frame(component = "spatial_window", status = "calculation_error",
        figure_count = 0L, detail = conditionMessage(e), stringsAsFactors = FALSE)
      utils::write.csv(status, file.path(spatial_dir, "spatial-results-availability.csv"),
        row.names = FALSE, na = "")
      writeLines(conditionMessage(e), file.path(spatial_dir, "spatial-results-error.txt"), useBytes = TRUE)
      list(status = "calculation_error", slides = character(), availability = status,
        error = conditionMessage(e))
    })
  reference_point_content <- ss3_reference_point_content(parsed, unit_labels,
    enabled = isTRUE(diagnostic_config$switches$reference_point_trajectories),
    basis = diagnostic_config$reference_point_basis)
  rp_options <- diagnostic_config$reference_points
  regulated_options <- list(biology_window_years = rp_options$regulated_biology_window_years,
    recruitment_window_years = rp_options$regulated_recruitment_window_years,
    estimator = rp_options$regulated_recruitment_estimator,
    dynamic_B0_years = rp_options$regulated_dynamic_B0_years,
    target_fraction = rp_options$regulated_biomass_target_fraction)
  regulated_reference <- if (isTRUE(rp_options$regulated_dynamic_enabled))
    ss3_read_regulated_dynamic_reference(regulated_reference_point_file, regulated_options,
      parsed = parsed) else NULL
  reference_point_content <- ss3_attach_regulated_reference(reference_point_content,
    regulated_reference, unit_labels)
  regulated_status <- ss3_regulated_reference_status(bundle$regulated_reference_status)
  if (is.null(regulated_reference) && is.null(regulated_status)) {
    regulated_status <- list(status = "not_selected",
      reason = "No regulated-reference artifact or calculation status was supplied in the saved bundle. Presentation-only rendering does not calculate reference points.")
  }
  if (is.null(regulated_reference) && is.list(regulated_status) &&
      regulated_status$status %in% c("unavailable", "not_selected")) {
    unavailable_row <- data.frame(`SS3 reference quantity` = "Regulated Dynamic B0 and matched F30 (experimental)",
      `Saved value` = NA_real_, `Saved SD` = NA_real_, Units = "B0: tonnes; F30: yr^-1",
      Status = paste(if (regulated_status$status == "not_selected") "Not calculated in this run:" else "Unavailable:", regulated_status$reason),
      stringsAsFactors = FALSE, check.names = FALSE)
    reference_point_content$table <- rbind(reference_point_content$table, unavailable_row)
    reference_point_content$basis_note <- paste(trimws(reference_point_content$basis_note),
      "Experimental Regulated Dynamic B0 and matched F30:",
      regulated_status$reason)
  }
  reference_point_content$configuration$regulated_reference_status <-
    if (is.null(regulated_reference)) regulated_status$status %||% "unavailable" else "available"
  if (is.null(regulated_reference) && !is.null(regulated_status$reason))
    reference_point_content$configuration$reason <- regulated_status$reason
  reference_point_content$configuration$regulated_reference_file <-
    if (is.null(regulated_reference_point_file)) NA_character_ else regulated_reference_point_file
  if (!is.null(regulated_reference)) {
    reference_point_content$configuration$regulated_B0_tonnes <- regulated_reference$summary$B0_value %||% regulated_reference$summary$B0_tonnes
    reference_point_content$configuration$regulated_B30_tonnes <- regulated_reference$summary$B30_value %||% regulated_reference$summary$B30_tonnes
    reference_point_content$configuration$regulated_apical_F30 <- regulated_reference$summary$apical_F30
    reference_point_content$configuration$regulated_reported_F30_option5 <- regulated_reference$summary$reported_F30
    reference_point_content$configuration$regulated_settings <- paste(
      regulated_options$biology_window_years, regulated_options$recruitment_window_years,
      regulated_options$estimator, regulated_options$dynamic_B0_years,
      regulated_options$target_fraction, sep = ";")
  }
  reference_point_comparison <- ss3_reference_point_comparison_plot(parsed, unit_labels,
    enabled = isTRUE(diagnostic_config$switches$reference_point_trajectories),
    selected_content = reference_point_content,
    regulated_reference = regulated_reference)
  reference_point_content$plots$comparison <- reference_point_comparison$plot
  reference_point_content$captions$comparison <- reference_point_comparison$caption
  utils::write.csv(reference_point_content$configuration, reference_point_config_path,
    row.names = FALSE, na = "")
  utils::write.csv(data.frame(status = reference_point_comparison$status,
    detail = reference_point_comparison$detail,
    bases = paste(reference_point_comparison$bases, collapse = ";"),
    regulated_reference_status = if (is.null(regulated_reference)) "unavailable" else "available",
    stringsAsFactors = FALSE),
    file.path(output_dir, "reference-point-comparison-availability.csv"), row.names = FALSE, na = "")
  auxiliary_status$reference_point_trajectories <- reference_point_content$configuration$status
  diagnostic_coverage <- ss3_diagnostic_coverage(bundle, diagnostic_config, auxiliary_status)
  diagnostic_coverage_path <- file.path(output_dir, "diagnostic-module-coverage.csv")
  utils::write.csv(diagnostic_coverage, diagnostic_coverage_path, row.names = FALSE, na = "")
  reference_point_content_path <- file.path(output_dir, "reference-point-content.rds")
  saveRDS(reference_point_content, reference_point_content_path)
  index_fit <- if (!is.null(parsed)) ss3_plot_index_fit(parsed) else
    list(plot = NULL, package = NA_character_, reason = "No saved parsed output")
  stock_title <- ss3_stock_title(stock_name, assessment_label, bundle$assessment_id)
  ss3_version <- if (is.data.frame(bundle$model_set$metadata) && nrow(bundle$model_set$metadata) &&
      "ss3_version" %in% names(bundle$model_set$metadata)) {
    as.character(bundle$model_set$metadata$ss3_version[[1L]])
  } else "Not recorded"
  if (!is.null(biology_cache_dir)) {
    inventory_file <- file.path(biology_cache_dir, "biological-figure-inventory.csv")
    availability_file <- file.path(biology_cache_dir, "biological-component-availability.csv")
    if (!file.exists(inventory_file) || !file.exists(availability_file)) {
      stop("Configured biology cache is missing its inventory files.")
    }
    cached_plots <- utils::read.csv(inventory_file, stringsAsFactors = FALSE,
      check.names = FALSE)
    cached_plots <- ss3_complete_biology_inventory(cached_plots)
    if (nrow(cached_plots) && (!"path" %in% names(cached_plots) ||
        !all(file.exists(cached_plots$path)))) {
      stop("Configured biology cache has missing figure files.")
    }
    cached_availability <- utils::read.csv(availability_file, stringsAsFactors = FALSE)
    biology <- list(plots = cached_plots,
      unavailable = if ("reason" %in% names(cached_availability))
        unique(cached_availability$reason) else character())
  } else {
    biology <- ss3_prepare_population_biology(parsed, ss3_version, biology_plot_dir)
  }
  file.copy(file.path(biology_plot_dir, "fig.csv"),
    file.path(output_dir, "biological-figure-inventory.csv"), overwrite = TRUE)
  file.copy(file.path(biology_plot_dir, "av.csv"),
    file.path(output_dir, "biological-component-availability.csv"), overwrite = TRUE)
  biology$plots <- ss3_final_population_biology_selection(biology$plots)
  # Availability metadata may have been cached before native biological
  # panels were rendered. Resolve sex-transition availability from the final
  # figure inventory so cached figures and the reported status cannot diverge.
  hermaphroditism <- biology$hermaphroditism %||% ss3_hermaphroditism_info(parsed, biology$plots)
  biology$unavailable <- biology$unavailable[
    !grepl("^(Sex transition is configured|Hermaphroditism configuration)",
      biology$unavailable, ignore.case = TRUE)]
  if (isTRUE(hermaphroditism$enabled) &&
      !identical(hermaphroditism$status, "available")) {
    biology$unavailable <- unique(c(biology$unavailable, hermaphroditism$reason))
  }
  availability <- utils::read.csv(file.path(output_dir,
    "biological-component-availability.csv"), stringsAsFactors = FALSE)
  availability <- availability[availability$component != "sex_transition", , drop = FALSE]
  availability <- rbind(availability, data.frame(component = "sex_transition",
    status = hermaphroditism$status, reason = hermaphroditism$reason,
    stringsAsFactors = FALSE))
  utils::write.csv(availability, file.path(output_dir,
    "biological-component-availability.csv"), row.names = FALSE, na = "")
  utils::write.csv(biology$plots,
    file.path(biology_plot_dir, "fig.csv"),
    row.names = FALSE, na = "")
  file.copy(file.path(biology_plot_dir, "fig.csv"),
    file.path(output_dir, "biological-figure-inventory.csv"), overwrite = TRUE)
  presentation_biology <- if (is.data.frame(biology$plots) && nrow(biology$plots))
    biology$plots[biology$plots$presentation_selected, , drop = FALSE] else biology$plots
  biology_markdown <- ss3_population_biology_markdown(parsed, ss3_version,
    presentation_biology, biology$unavailable, template_dir,
    presentation = TRUE)
  template_lines <- readLines(source_file, warn = FALSE, encoding = "UTF-8")
  introduction_markdown <- ss3_model_architecture_markdown(introduction_asset_dir,
    template_dir, presentation = TRUE, presentation_output_dir = output_dir)
  assembled_lines <- ss3_insert_markdown_section(template_lines,
    "<!-- SS3_INTRODUCTION_SECTION -->", introduction_markdown)
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- POPULATION_BIOLOGY_SECTION -->", biology_markdown)
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- SS3_OSA_AD_RESULTS -->",
    if (isTRUE(diagnostic_config$switches$osa_statistical_tests))
      ss3_osa_result_sections(bundle) else "")
  map_label <- if (!is.null(distribution_map_caption) && nzchar(distribution_map_caption))
    distribution_map_caption else "Verified assessment stock area."
  map_markdown <- if (!is.null(distribution_map_path)) paste0(
    "## Stock distribution {#stock-distribution .full-figure data-section=\"Data\"}\n\n",
    "![Verified assessment-area polygon](<", distribution_map_path,
    ">){.native-presentation-figure}\n\n*", map_label, "*\n") else ""
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- STOCK_DISTRIBUTION_MAP -->", map_markdown)
  caal_pearson <- if (isTRUE(diagnostic_config$switches$composition_residuals) &&
      identical(bundle$diagnostics$pearson_caal$status, "available"))
    paste0("## Pearson conditional age-at-length residuals {#pearson-caal .full-figure data-section=\"Residuals\"}\n\n",
      "```{r}\n#| label: plot-pearson-caal\n#| fig-width: 13\n#| fig-height: 7\n",
      "show_plot(ss3diags2::ss3plot_resid(d$pearson_caal$value, type = \"bubble\"))\n```\n") else ""
  assembled_lines <- ss3_insert_markdown_section(assembled_lines, "<!-- SS3_CAAL_PEARSON -->", caal_pearson)
  osa_markers <- list(
    list(marker = "<!-- OSA_AGE_RESIDUALS -->", component = "osa_age", composition = "age", plot_type = "bubble"),
    list(marker = "<!-- OSA_AGE_QQ -->", component = "osa_age", composition = "age", plot_type = "qq"),
    list(marker = "<!-- OSA_LENGTH_RESIDUALS -->", component = "osa_length", composition = "length", plot_type = "bubble"),
    list(marker = "<!-- OSA_LENGTH_QQ -->", component = "osa_length", composition = "length", plot_type = "qq"),
    list(marker = "<!-- OSA_CAAL_RESIDUALS -->", component = "osa_caal", composition = "conditional age-at-length", plot_type = "bubble"),
    list(marker = "<!-- OSA_CAAL_QQ -->", component = "osa_caal", composition = "conditional age-at-length", plot_type = "qq")
  )
  for (spec in osa_markers) {
    if (!isTRUE(diagnostic_config$switches$osa_residuals)) {
      assembled_lines <- ss3_insert_markdown_section(assembled_lines, spec$marker, "")
      next
    }
    assembled_lines <- ss3_insert_markdown_section(assembled_lines, spec$marker,
      ss3_osa_fleet_sections(bundle, spec$component, spec$composition, spec$plot_type,
        include_tests = isTRUE(diagnostic_config$switches$osa_statistical_tests)))
  }
  conditions <- ss3_assessment_content_conditions(bundle, parsed, diagnostic_config,
    reference_point_content)
  process_file <- if (is.null(diagnostic_output_dir)) "" else file.path(diagnostic_output_dir, "process-deviation-screen.csv")
  tvdev_file <- if (is.null(diagnostic_output_dir)) "" else file.path(diagnostic_output_dir, "time-varying-deviations.csv")
  conditions$has_process <- isTRUE(diagnostic_config$switches$process_error_residuals) &&
    nzchar(process_file) && file.exists(process_file) && nrow(utils::read.csv(process_file)) > 0L
  conditions$has_tvdev <- isTRUE(diagnostic_config$switches$recruitment_deviations) &&
    nzchar(tvdev_file) && file.exists(tvdev_file) && nrow(utils::read.csv(tvdev_file)) > 0L
  conditions$has_process_or_tvdev <- conditions$has_process || conditions$has_tvdev
  conditions$has_regime <- isTRUE(diagnostic_config$switches$process_error_residuals) &&
    !is.null(diagnostic_output_dir) && file.exists(file.path(diagnostic_output_dir, "regime-screen.csv")) &&
    nrow(utils::read.csv(file.path(diagnostic_output_dir, "regime-screen.csv"))) > 0L
  conditions$has_regime_plot <- conditions$has_regime &&
    file.exists(file.path(diagnostic_output_dir, "recruitment-regime-figure.png"))
  conditions$has_process_figure <- conditions$has_process &&
    file.exists(file.path(diagnostic_output_dir, "process-deviation-figure.png"))
  francis_file <- tempfile("francis-display-", tmpdir = output_dir, fileext = ".rds")
  francis <- if (isTRUE(diagnostic_config$switches$francis_composition_weights) &&
      !is.null(parsed) && (conditions$has_age_composition || conditions$has_length_composition))
    tryCatch(ss3diags2::ss3_francis(parsed, boot = 1000, seed = 1), error = function(e) NULL) else NULL
  saveRDS(francis, francis_file)
  conditions$has_francis <- !is.null(francis) && NROW(francis) > 0L
  presentation_sections <- ss3_prepare_presentation_sections(parsed, bundle, output_dir,
    template_dir, index_fit)
  conditions$show_parameter_plot_inline <-
    is.data.frame(parsed$parameters) && nrow(parsed$parameters) > 0L &&
      isTRUE(diagnostic_config$switches$parameter_estimates)
  conditions$has_parameter_estimates <- conditions$show_parameter_plot_inline
  conditions$has_parameter_uncertainty <- conditions$has_parameter_uncertainty &&
    isTRUE(diagnostic_config$switches$parameter_correlations_uncertainty)
  conditions$has_likelihood_components <- is.data.frame(parsed$likelihoods_used) &&
    nrow(parsed$likelihoods_used) > 0L && isTRUE(diagnostic_config$switches$likelihood_components)
  conditions$has_parameter_detail <- conditions$has_parameter_estimates ||
    conditions$has_parameter_uncertainty || conditions$has_likelihood_components
  availability_path <- file.path(output_dir, "presentation-slide-availability.csv")
  availability <- utils::read.csv(availability_path, stringsAsFactors = FALSE)
  if (is.data.frame(spatial_results$availability) && nrow(spatial_results$availability)) {
    availability <- availability[!availability$component %in% spatial_results$availability$component, , drop = FALSE]
    availability <- rbind(availability, spatial_results$availability)
  }
  availability <- rbind(availability, data.frame(component = "francis_composition_weight",
    status = if (conditions$has_francis) "available" else "unavailable",
    figure_count = if (conditions$has_francis) 1L else 0L,
    detail = "ss3diags2::ss3_francis; boot = 1000; seed = 1", stringsAsFactors = FALSE))
  fishing_impact <- bundle$fishing_impact
  availability <- rbind(availability, data.frame(component = "process_tables",
    status = if (conditions$has_process_or_tvdev) "available" else "unavailable",
    figure_count = 0L, detail = "Saved process screen or time-varying series table.",
    stringsAsFactors = FALSE))
  fishing_status <- if (is.list(fishing_impact)) as.character(fishing_impact$status %||% "unavailable") else "not_selected"
  fishing_available <- identical(fishing_status, "available") &&
    (is.character(fishing_impact$plot_paths) || is.list(fishing_impact$plot_paths)) &&
    length(fishing_impact$plot_paths) > 0L &&
    all(file.exists(unlist(fishing_impact$plot_paths)))
  availability <- rbind(availability, data.frame(component = "fishing_impact",
    status = if (fishing_available) "available" else fishing_status,
    figure_count = if (fishing_available) length(fishing_impact$plot_paths) else 0L,
    detail = if (fishing_available) paste(fishing_impact$method,
      "cache", fishing_impact$cache_key, fishing_impact$assumptions) else
        "Native ss3diags2 fishing-impact results were not attached to the saved analytical bundle.",
    stringsAsFactors = FALSE))
  utils::write.csv(availability, availability_path, row.names = FALSE, na = "")
  fishing_impact_markdown <- if (fishing_available)
    ss3_fishing_impact_markdown(fishing_impact, presentation_mode) else ""
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- STOCKPILOT_FISHING_IMPACT -->", fishing_impact_markdown)
  conditions$has_scorecard <- nrow(selected_scorecard) > 0L &&
    isTRUE(diagnostic_config$switches$scorecard)
  for (component in c("selectivity", "indices", "catch", "alk", "hindcast")) {
    marker <- switch(component,
      selectivity = "<!-- SS3_SELECTIVITY_SECTION -->",
      indices = "<!-- SS3_INDEX_SECTION -->",
      catch = "<!-- SS3_CATCH_SECTION -->",
      alk = "<!-- SS3_ALK_SECTION -->",
      hindcast = "<!-- SS3_HINDCAST_PLOTS -->")
    if (component == "parameter_distributions") marker <- "<!-- SS3_PARAMETER_DISTRIBUTIONS -->"
    assembled_lines <- ss3_insert_markdown_section(assembled_lines, marker,
      presentation_sections[[component]])
  }
  assembled_lines <- ss3_filter_optional_blocks(assembled_lines, conditions)
  forecast_selected <- isTRUE(diagnostic_config$outputs$forecasts)
  if (!forecast_selected) {
    forecast_content <- list(status = "not_selected", markdown = "",
      reason = "Forecast reporting was not selected in the resolved configuration.")
  } else if (!is.null(forecast_output_dir_issue) || is.null(forecast_output_dir)) {
    forecast_content <- list(status = "unavailable", markdown = "",
      reason = forecast_output_dir_issue %||% "Forecast reporting was selected, but no saved forecast output directory was supplied.")
  } else {
    forecast_reporting_options <- diagnostic_config$forecasts
    forecast_reporting_options$assessment_warning <- ss3_forecast_assessment_warning(bundle)
    forecast_content <- tryCatch(ss3_forecast_reporting_prepare(forecast_output_dir, output_dir,
      format = "presentation", forecast_options = forecast_reporting_options,
      unit_labels = unit_labels, unit_spec = resolved_units,
      historical_parsed = parsed), error = function(e) list(status = "failed",
        markdown = "", reason = conditionMessage(e)))
  }
  if (forecast_selected && !identical(forecast_content$status, "available")) {
    forecast_reason <- gsub("[\r\n]+", " ", as.character(forecast_content$reason %||% "No reason recorded."))
    forecast_content$markdown <- paste0("## Forecast availability {#forecast-availability data-section=\"Forecasts\"}\n\n",
      "Forecast reporting status: **", toupper(forecast_content$status), "**.\n\n",
      "Reason: ", forecast_reason, "\n\n",
      "No forecast results are presented as available. This status distinguishes an unavailable or failed output from a forecast module that was not selected.")
  }
  availability <- rbind(availability, data.frame(component = "forecast_module",
    status = forecast_content$status, figure_count = if (identical(forecast_content$status, "available"))
      length(forecast_content$figure_keys) + 3L else 0L,
    detail = as.character(forecast_content$reason %||% ""), stringsAsFactors = FALSE))
  utils::write.csv(availability, availability_path, row.names = FALSE, na = "")
  assembled_lines <- ss3_insert_markdown_section(assembled_lines,
    "<!-- STOCKPILOT_FORECAST_SECTION -->",
    paste0("\n\n", ss3_forecast_markdown_for_presentation(
      forecast_content, forecast_selected), "\n\n"))
  assembled_lines <- sub("navigation-mode: vertical", "navigation-mode: linear",
    assembled_lines, fixed = TRUE)
  assembled_lines <- sub('^title: ".*"$', paste0("title: '", gsub("'", "''", stock_title, fixed = TRUE), "'"),
    assembled_lines)
  render_file <- tempfile("ss3-wise-presentation-", tmpdir = template_dir, fileext = ".qmd")
  writeLines(assembled_lines, render_file, useBytes = TRUE)
  on.exit(unlink(render_file), add = TRUE)
  started <- proc.time()[["elapsed"]]
  message("Rendering ", presentation_mode, " presentation for ", stock_title, "...")
  ss3_quarto_render(
    quarto_bin = quarto_bin, input = render_file,
    output_format = "revealjs", output_file = output_file, output_dir = output_dir,
    execute_params = list(data_file = data_file,
      diagnostic_output_dir = diagnostic_output_dir,
      biology_plot_dir = biology_plot_dir,
      introduction_asset_dir = introduction_asset_dir,
      assessment_label = assessment_label,
      stock_name = stock_title,
      distribution_map_path = if (is.null(distribution_map_path)) "" else distribution_map_path,
      distribution_map_id = if (is.null(distribution_map_id)) "" else distribution_map_id,
      presentation_mode = presentation_mode,
      navigation_layout = navigation_layout,
      scorecard_file = scorecard_file,
      francis_file = francis_file,
      diagnostic_switches = diagnostic_config$switches,
      diagnostic_preset = diagnostic_config$preset,
      diagnostic_coverage_path = diagnostic_coverage_path,
      standard_configuration = list(reference_points = diagnostic_config$reference_points,
        regime_switch = diagnostic_config$regime_switch, reporting = modifyList(diagnostic_config$reporting,
          list(life_history = bundle$life_history, configuration_calendar = bundle$reference_calendar))),
      reference_point_content_file = normalizePath(reference_point_content_path, winslash = "/"),
      unit_labels = unit_labels),
    profile = presentation_mode
  )
  elapsed <- proc.time()[["elapsed"]] - started
  presentation_path <- output_path
  if (!file.exists(presentation_path)) stop("Quarto did not create ", presentation_path)
  html_size <- file.info(presentation_path)$size
  html <- rawToChar(readBin(presentation_path, what = "raw", n = html_size))
  html <- ss3_split_runs_slide(html)
  navigation <- "linear"
  initializer <- regexpr("Reveal\\.initialize\\(\\{", html, perl = TRUE)
  if (initializer[[1L]] < 0L) {
    stop("Quarto did not emit the expected RevealJS navigation setting.")
  }
  config_start <- initializer[[1L]] + attr(initializer, "match.length")
  config_text <- substr(html, config_start, nchar(html, type = "chars"))
  navigation_pattern <- "navigationMode\\s*:\\s*'[^']*'"
  navigation_match <- regexpr(navigation_pattern, config_text, perl = TRUE)
  if (navigation_match[[1L]] < 0L) {
    stop("Quarto RevealJS initializer does not contain its default navigationMode setting.")
  }
  config_text <- sub(navigation_pattern,
    paste0("navigationMode: '", navigation, "'"), config_text, perl = TRUE)
  html <- paste0(substr(html, 1L, config_start - 1L), config_text)
  escape_html <- function(value) {
    value <- gsub("&", "&amp;", value, fixed = TRUE)
    value <- gsub("<", "&lt;", value, fixed = TRUE)
    value <- gsub(">", "&gt;", value, fixed = TRUE)
    value <- gsub("\"", "&quot;", value, fixed = TRUE)
    gsub("'", "&#39;", value, fixed = TRUE)
  }
  brand_links <- c(
    if (nzchar(database_repository_url)) paste0('<a href="', escape_html(database_repository_url),
      '" target="_blank" rel="noopener">Global SS3 Database</a>'),
    if (nzchar(stockpilot_repository_url)) paste0('<a href="', escape_html(stockpilot_repository_url),
      '" target="_blank" rel="noopener">StockPilot GitHub</a>')
  )
  brand_html <- paste0(
    '<div class="presentation-branding" aria-label="Presenter and affiliation">',
    '<img class="presentation-branding-logo" src="', knitr::image_uri(presenter_logo_path),
    '" alt="SLU logo">',
    '<div class="presentation-branding-text"><span class="presentation-branding-name">',
    escape_html(presenter_name), '</span><span class="presentation-branding-affiliation">',
    escape_html(presenter_affiliation), '</span></div></div>',
    if (length(brand_links)) paste0('<nav class="presentation-repository-links" aria-label="Project repositories">',
      paste(brand_links, collapse = ""), '</nav>') else ""
  )
  title_start <- regexpr('<section[^>]*id="title-slide"[^>]*>', html, perl = TRUE)
  if (title_start[[1L]] < 0L) stop("Quarto output did not contain its title slide.")
  title_close <- regexpr("</section>", substr(html, title_start[[1L]], nchar(html)), perl = TRUE)
  if (title_close[[1L]] < 0L) stop("Could not locate the end of the presentation title slide.")
  insert_at <- title_start[[1L]] + title_close[[1L]] - 1L
  html <- paste0(substr(html, 1L, insert_at - 1L), brand_html,
    substr(html, insert_at, nchar(html)))
  writeBin(charToRaw(html), presentation_path)
  rm(html)
  bundle_md5_after <- unname(tools::md5sum(data_file))
  if (!identical(bundle_md5_before, bundle_md5_after)) {
    stop("Validated source bundle changed during presentation rendering.")
  }
  unlink(presentation_sections$assets, recursive = TRUE, force = TRUE)
  unlink(francis_file, force = TRUE)
  manifest <- data.frame(
    assessment_id = assessment_id,
    assessment_label = if (is.null(assessment_label)) assessment_id else assessment_label,
    stock_name = stock_title,
    bundle_path = data_file, bundle_md5_before = bundle_md5_before,
    bundle_md5_after = bundle_md5_after,
    source_bundle_path = original_bundle_path,
    source_bundle_md5 = original_bundle_md5,
    diagnostic_output_dir = if (is.null(diagnostic_output_dir)) NA_character_ else diagnostic_output_dir,
    presentation_mode = presentation_mode,
    navigation_layout = navigation_layout,
    distribution_map_id = if (is.null(distribution_map_id)) NA_character_ else distribution_map_id,
    distribution_map_path = if (is.null(distribution_map_path)) NA_character_ else distribution_map_path,
    scorecard_path = if (is.null(scorecard_file)) NA_character_ else scorecard_file,
    diagnostic_preset = diagnostic_config$preset,
    presenter_name = presenter_name, presenter_affiliation = presenter_affiliation,
    presenter_logo_path = presenter_logo_path,
    presenter_logo_md5 = unname(tools::md5sum(presenter_logo_path)),
    database_repository_url = database_repository_url,
    stockpilot_repository_url = stockpilot_repository_url,
    diagnostic_configuration_path = normalizePath(config_path, winslash = "/"),
    forecast_status = forecast_content$status,
    forecast_reason = as.character(forecast_content$reason %||% ""),
    forecast_selected = forecast_selected,
    forecast_output_dir = if (identical(forecast_content$status, "available")) forecast_output_dir else NA_character_,
    forecast_figure_keys = if (identical(forecast_content$status, "available")) paste(forecast_content$figure_keys, collapse = ";") else NA_character_,
    forecast_scenario_table_columns = if (identical(forecast_content$status, "available")) paste(forecast_content$scenario_table_columns, collapse = ";") else NA_character_,
    forecast_probability_plot = if (identical(forecast_content$status, "available")) isTRUE(diagnostic_config$forecasts$probability_plot) else NA,
    reference_point_basis = diagnostic_config$reference_point_basis,
    regulated_reference_point_file = if (is.null(regulated_reference_point_file)) NA_character_ else regulated_reference_point_file,
    regulated_reference_point_md5 = if (is.null(regulated_reference_point_file)) NA_character_ else unname(tools::md5sum(regulated_reference_point_file)),
    reference_point_configuration_path = normalizePath(reference_point_config_path, winslash = "/"),
    diagnostic_coverage_path = normalizePath(diagnostic_coverage_path, winslash = "/"),
    diagnostic_switches = paste(names(diagnostic_config$switches),
      unlist(diagnostic_config$switches), sep = "=", collapse = ";"),
    requested_presentation_filename = requested_output_file,
    presentation_filename_compacted = resolved_output$compacted,
    windows_path_budget = resolved_output$max_characters,
    scorecard_md5 = if (is.null(scorecard_file)) NA_character_ else unname(tools::md5sum(scorecard_file)),
    presentation_path = normalizePath(presentation_path, winslash = "/"),
    presentation_md5 = unname(tools::md5sum(presentation_path)),
    presentation_bytes = file.info(presentation_path)$size,
    render_seconds = elapsed, status = "rendered", R = R.version.string,
    quarto = as.character(quarto::quarto_version()),
    quarto_R_package = utils::packageDescription("quarto")$Version,
    stringsAsFactors = FALSE
  )
  manifest_path <- file.path(output_dir, "presentation-manifest.csv")
  if (file.exists(manifest_path)) {
    prior <- tryCatch(utils::read.csv(manifest_path, stringsAsFactors = FALSE),
      error = function(e) NULL)
    if (!is.null(prior) && all(c("assessment_id", "presentation_mode") %in% names(prior))) {
      if (!"navigation_layout" %in% names(prior)) prior$navigation_layout <- "linear"
      prior <- prior[!(prior$assessment_id == assessment_id &
        prior$presentation_mode == presentation_mode &
        prior$navigation_layout == navigation_layout), , drop = FALSE]
      for (column in setdiff(names(manifest), names(prior)))
        prior[[column]] <- rep(NA, nrow(prior))
      prior <- prior[, names(manifest), drop = FALSE]
      manifest <- rbind(prior, manifest)
    }
  }
  utils::write.csv(manifest, manifest_path, row.names = FALSE, na = "")
  render_timing <- data.frame(
    component = c("presentation_preparation", "presentation_quarto_figures_tables_and_render",
      "presentation_html_finalization_and_manifest", "presentation_total_inclusive"),
    item = c(stock_title, basename(presentation_path), basename(presentation_path), stock_title),
    elapsed_seconds = c(max(0, started - renderer_started), elapsed,
      max(0, unname(proc.time()[["elapsed"]] - started - elapsed)),
      unname(proc.time()[["elapsed"]] - renderer_started)),
    status = c("executed", "executed", "executed", "inclusive"),
    detail = c("Configuration, saved bundle, figures/tables and cached asset preparation before Quarto.",
      "Quarto execution includes figure and table chunk work plus HTML rendering.",
      "RevealJS branding, validation, hashes and manifest writing outside Quarto.",
      "Inclusive end-to-end renderer time; do not add to component rows."),
    stringsAsFactors = FALSE)
  utils::write.csv(render_timing, file.path(output_dir, "presentation-component-timing.csv"),
    row.names = FALSE, na = "")
  message("Presentation complete in ", round(elapsed, 1), " seconds: ", presentation_path)
  invisible(manifest)
}
