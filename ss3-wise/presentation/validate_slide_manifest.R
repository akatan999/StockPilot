# Lightweight completeness check for an assembled hierarchical inventory.
source("ss3-wise/presentation/image_validation.R", local = TRUE)
ss3_compare_slide_inventories <- function(current_file, baseline_file,
    allowed_missing_ids = character(), current_html_file = NULL,
    baseline_html_file = NULL, change_justifications = NULL,
    strict_changes = FALSE, stock_id = NULL) {
  read_inventory <- function(path) {
    if (!file.exists(path)) stop("Slide inventory not found: ", path)
    x <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
    id <- intersect(c("slide_id", "id"), names(x))[1L]
    topic <- intersect(c("topic_key", "topic"), names(x))[1L]
    if (is.na(id) || is.na(topic)) stop("Slide inventory needs slide ID and topic columns: ", path)
    title_col <- intersect(c("title", "slide_title"), names(x))[1L]
    horizontal_col <- intersect(c("horizontal", "h"), names(x))[1L]
    vertical_col <- intersect(c("vertical", "v"), names(x))[1L]
    out <- data.frame(slide_id = as.character(x[[id]]),
      topic = as.character(x[[topic]]),
      title = if (is.na(title_col)) NA_character_ else as.character(x[[title_col]]),
      horizontal = if (is.na(horizontal_col)) NA_integer_ else suppressWarnings(as.integer(x[[horizontal_col]])),
      vertical = if (is.na(vertical_col)) NA_integer_ else suppressWarnings(as.integer(x[[vertical_col]])),
      stringsAsFactors = FALSE)
    if (anyNA(out$slide_id) || any(!nzchar(out$slide_id)) || anyDuplicated(out$slide_id))
      stop("Slide inventory contains missing or duplicate IDs: ", path)
    out
  }
  current <- read_inventory(current_file)
  baseline <- read_inventory(baseline_file)
  ids <- union(baseline$slide_id, current$slide_id)
  b <- match(ids, baseline$slide_id); c <- match(ids, current$slide_id)
  justification <- rep("", length(ids))
  approved <- rep(FALSE, length(ids))
  change_type <- rep("", length(ids))
  availability <- rep("", length(ids))
  artifact_reason <- rep("", length(ids))
  if (is.data.frame(change_justifications) && nrow(change_justifications) &&
      all(c("slide_id", "justification") %in% names(change_justifications))) {
    if (!is.null(stock_id) && "stock_id" %in% names(change_justifications))
      change_justifications <- change_justifications[
        as.character(change_justifications$stock_id) == as.character(stock_id), , drop = FALSE]
    j <- match(ids, as.character(change_justifications$slide_id))
    found <- !is.na(j)
    justification[found] <- as.character(change_justifications$justification[j[found]])
    if ("approved" %in% names(change_justifications))
      approved[found] <- tolower(as.character(change_justifications$approved[j[found]])) %in% c("true", "1", "yes")
    if ("change_type" %in% names(change_justifications))
      change_type[found] <- as.character(change_justifications$change_type[j[found]])
    if ("availability_status" %in% names(change_justifications))
      availability[found] <- as.character(change_justifications$availability_status[j[found]])
    if ("artifact_reason" %in% names(change_justifications))
      artifact_reason[found] <- as.character(change_justifications$artifact_reason[j[found]])
  }
  status <- ifelse(is.na(b), "added",
    ifelse(is.na(c), ifelse(ids %in% allowed_missing_ids,
      "approved_replacement_or_merge", "missing"),
      ifelse(baseline$topic[b] != current$topic[c], "topic_changed",
        ifelse(!is.na(baseline$title[b]) & !is.na(current$title[c]) &
          baseline$title[b] != current$title[c], "title_changed", "preserved"))))
  if (isTRUE(strict_changes)) {
    change_reason_ok <- nzchar(trimws(justification)) & approved
    status[is.na(b) & !change_reason_ok] <- "unjustified_addition"
    status[is.na(b) & change_reason_ok] <- "added_justified"
    removed <- !is.na(b) & is.na(c)
    status[removed] <- "unjustified_removal"
    status[removed & nzchar(availability) & tolower(availability) %in%
      c("unavailable", "not_applicable", "not_requested", "error")] <- "missing_with_availability_reason"
    status[removed & change_reason_ok & tolower(change_type) %in%
      c("approved_removal", "approved_replacement")] <- "removed_justified"
    changed <- !is.na(b) & !is.na(c) & status %in% c("topic_changed", "title_changed")
    status[changed & change_reason_ok & tolower(change_type) %in%
      c("approved_change", "approved_replacement")] <- "changed_justified"
  }
  out <- data.frame(slide_id = ids,
    baseline_topic = ifelse(is.na(b), NA_character_, baseline$topic[b]),
    current_topic = ifelse(is.na(c), NA_character_, current$topic[c]),
    baseline_title = ifelse(is.na(b), NA_character_, baseline$title[b]),
    current_title = ifelse(is.na(c), NA_character_, current$title[c]),
    status = status, availability_status = availability,
    artifact_reason = artifact_reason, justification = justification,
    stringsAsFactors = FALSE)

  html_document_cache <- new.env(parent = emptyenv())
  read_html_document <- function(path) {
    key <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (exists(key, envir = html_document_cache, inherits = FALSE))
      return(get(key, envir = html_document_cache, inherits = FALSE))
    size <- file.info(key)$size
    txt <- if (is.finite(size) && size > 0) rawToChar(readBin(key, "raw", n = size)) else ""
    assign(key, txt, envir = html_document_cache)
    txt
  }
  count_html_content <- function(path, id) {
    if (is.null(path) || !file.exists(path)) return(NULL)
    html <- read_html_document(path)
    pattern <- paste0("(?is)<section\\b[^>]*\\bid=[\\\"']", id,
      "[\\\"'][^>]*>.*?</section\\s*>")
    block <- regmatches(html, regexpr(pattern, html, perl = TRUE))
    if (!length(block) || !nzchar(block)) return(list(found = FALSE, figures = 0L,
      tables = 0L, text = FALSE, navigation = FALSE))
    image_matches <- ss3_embedded_raster_uris(block)
    image_checks <- if (length(image_matches)) lapply(image_matches,
      ss3_validate_embedded_image) else list()
    list(found = TRUE,
      figures = length(gregexpr("(?is)<img\\b", block, perl = TRUE)[[1L]][
        gregexpr("(?is)<img\\b", block, perl = TRUE)[[1L]] > 0L]),
      tables = length(gregexpr("(?is)<table\\b", block, perl = TRUE)[[1L]][
        gregexpr("(?is)<table\\b", block, perl = TRUE)[[1L]] > 0L]),
      text = grepl("(?is)<(h[1-6]|p|li|td|th)\\b[^>]*>\\s*[^<[:space:]][^<]*</(h[1-6]|p|li|td|th)>", block, perl = TRUE),
      images_valid = all(vapply(image_checks, function(x) isTRUE(x$valid), logical(1))),
      navigation = {
        at <- match(id, current$slide_id)
        is_title <- !is.na(at) && (("topic_key" %in% names(current) &&
          identical(as.character(current$topic[at]), "title")) ||
          (is.finite(current$horizontal[at]) && is.finite(current$vertical[at]) &&
            current$horizontal[at] == 0L && current$vertical[at] == 0L))
        is_title || grepl(paste0('href="#/', current$horizontal[at],
          '/', current$vertical[at], '"'), html, fixed = TRUE)
      })
  }
  if (!is.null(current_html_file) || !is.null(baseline_html_file)) {
    if (is.null(current_html_file) || is.null(baseline_html_file))
      stop("Both current_html_file and baseline_html_file are required for HTML content checks.")
    html_status <- rep("", nrow(out))
    current_figures <- baseline_figures <- current_tables <- baseline_tables <- rep(NA_integer_, nrow(out))
    for (i in seq_len(nrow(out))) {
      if (is.na(c[[i]])) next
      old <- if (is.na(b[[i]])) NULL else count_html_content(baseline_html_file, ids[[i]])
      new <- count_html_content(current_html_file, ids[[i]])
      if (is.null(new)) next
      current_figures[[i]] <- new$figures
      current_tables[[i]] <- new$tables
      if (!is.null(old)) {
        baseline_figures[[i]] <- old$figures
        baseline_tables[[i]] <- old$tables
      }
      if (!new$found) html_status[[i]] <- "html_section_missing"
      else if (!isTRUE(new$images_valid)) html_status[[i]] <- "blank_corrupt_or_placeholder_image"
      else if (!is.null(old) && old$figures > new$figures) html_status[[i]] <- "figure_removed"
      else if (!is.null(old) && old$tables > new$tables) html_status[[i]] <- "table_removed"
      else if (is.na(b[[i]]) && new$figures == 0L && new$tables == 0L && !new$text)
        html_status[[i]] <- "empty_added_slide"
      else if (is.finite(current$horizontal[match(ids[[i]], current$slide_id)]) &&
          is.finite(current$vertical[match(ids[[i]], current$slide_id)]) && !new$navigation)
        html_status[[i]] <- "navigation_broken"
    }
    out$baseline_figures <- baseline_figures
    out$current_figures <- current_figures
    out$baseline_tables <- baseline_tables
    out$current_tables <- current_tables
    out$html_status <- html_status
    html_affected <- nzchar(html_status) & out$status %in%
      c("preserved", "added_justified", "changed_justified")
    out$status[html_affected] <- html_status[html_affected]
  }
  failure_status <- c("missing", "topic_changed", "title_changed", "unjustified_addition",
    "missing_with_availability_reason", "html_section_missing", "blank_corrupt_or_placeholder_image", "figure_removed",
    "table_removed", "navigation_broken", "empty_added_slide")
  attr(out, "validation_status") <- if (any(out$status %in% failure_status)) "failed" else "passed"
  out
}

ss3_validate_distribution_map <- function(inventory, html, map_available = FALSE,
    map_selected = TRUE) {
  map_required <- isTRUE(map_available) && isTRUE(map_selected)
  map_rows <- inventory[inventory$slide_id == "stock-distribution", , drop = FALSE]
  in_data <- nrow(map_rows) == 1L && identical(as.character(map_rows$topic_key[[1L]]), "data")
  data_rows <- inventory$vertical[inventory$topic_key == "data"]
  first_data <- in_data && length(data_rows) > 0L && "vertical" %in% names(inventory) &&
    !is.na(map_rows$vertical[[1L]]) && as.integer(map_rows$vertical[[1L]]) ==
      min(as.integer(data_rows), na.rm = TRUE)
  map_html <- FALSE
  if (in_data && is.character(html) && length(html) == 1L && !is.na(html)) {
    opening <- regexpr('id="stock-distribution"', html, fixed = TRUE)
    if (opening[[1L]] > 0L) {
      section_tokens <- gregexpr("<section", html, fixed = TRUE)[[1L]]
      if (section_tokens[[1L]] > 0L) {
        prior <- section_tokens[section_tokens <= opening[[1L]]]
        following <- section_tokens[section_tokens > tail(prior, 1L)]
        section_start <- tail(prior, 1L)
        section_end <- if (length(following)) following[[1L]] - 1L else nchar(html)
        section_html <- substr(html, section_start, section_end)
        map_html <- grepl('src="data:image/', section_html, fixed = TRUE)
      }
    }
  }
  map_navigation <- in_data && !is.null(html) && grepl(paste0(
    'href="#/', map_rows$horizontal[[1L]], '/', map_rows$vertical[[1L]], '" data-h="',
    map_rows$horizontal[[1L]], '" data-v="', map_rows$vertical[[1L]], '"'), html, fixed = TRUE)
  map_ok <- map_required && first_data && map_html && map_navigation
  data.frame(
    slide_id = "stock-distribution-first-in-data",
    status = if (map_ok) "present" else if (!map_required && !nrow(map_rows))
      "skipped_custom_selection" else "missing_or_invalid",
    required_count = as.integer(map_required), found_count = as.integer(map_ok),
    stringsAsFactors = FALSE)
}

ss3_validate_slide_manifest <- function(inventory_file,
                                         manifest_file = "ss3-wise/presentation/canonical-slide-manifest.csv",
                                         forecast_requested = FALSE,
                                         available_forecast_figures = character(),
                                         distribution_map_available = FALSE,
                                         availability_file = NULL,
                                         reference_requirements = NULL,
                                         html_file = NULL,
                                         output_file = NULL,
                                         content_mode = "full",
                                         mode_selection_file = NULL,
                                         distribution_map_expected = FALSE,
                                         required_scientific_slides = character()) {
  if (!file.exists(inventory_file)) stop("Slide inventory not found: ", inventory_file)
  if (!file.exists(manifest_file)) stop("Canonical slide manifest not found: ", manifest_file)
  inv <- utils::read.csv(inventory_file, stringsAsFactors = FALSE, check.names = FALSE)
  req <- utils::read.csv(manifest_file, stringsAsFactors = FALSE, check.names = FALSE)
  content_mode <- tolower(as.character(content_mode[[1L]] %||% "full"))
  custom <- identical(content_mode, "custom")
  matches_requirement <- function(id, ids) {
    switch(id,
      selectivity = grepl("^selectivity(-|$)", ids),
      indices = grepl("^indices(-|$)", ids),
      compositions = ids == "compositions" |
        grepl("^(age|length)-compositions?(-|$)", ids),
      `osa-results` = grepl("^osa-(results|length|age)(-|$)", ids),
      `catch-fit` = grepl("^catch-fit(-|$)", ids),
      `stockrecruit` = grepl("^stockrecruit(-|$)", ids),
      ids == id)
  }
  mode_selection <- data.frame()
  if (content_mode != "full") {
    if (is.null(mode_selection_file) || !file.exists(mode_selection_file))
      stop("Non-Full presentation requires its mode-selection manifest.")
    mode_selection <- utils::read.csv(mode_selection_file, stringsAsFactors = FALSE,
      check.names = FALSE)
    if (!all(c("slide_id", "selected", "reason") %in% names(mode_selection)))
      stop("Mode-selection manifest lacks slide_id, selected and reason fields.")
    selected_ids <- as.character(mode_selection$slide_id[tolower(as.character(mode_selection$selected)) %in% c("true", "1")])
    if (anyDuplicated(mode_selection$slide_id)) stop("Mode-selection manifest has duplicate slide IDs.")
    missing <- setdiff(selected_ids, inv$slide_id)
    unexpected <- setdiff(inv$slide_id, selected_ids)
    if (length(missing) || length(unexpected))
      stop("Selected slide IDs do not exactly match the assembled presentation inventory. ",
        if (length(missing)) paste0("Missing: ", paste(missing, collapse = ", "), ". "),
        if (length(unexpected)) paste0("Unexpected: ", paste(unexpected, collapse = ", "), "."))
    mandatory <- if (custom) c("title-slide", "identity") else character()
    if (!all(mandatory %in% selected_ids))
      stop("Custom presentation is missing mandatory slides: ",
        paste(setdiff(mandatory, selected_ids), collapse = ", "))
    slide_is_selected <- function(id) any(matches_requirement(id, selected_ids))
    req <- req[vapply(as.character(req$slide_id), slide_is_selected, logical(1)), , drop = FALSE]
  }
  needed <- c("slide_id", "topic_key")
  if (!all(needed %in% names(inv))) stop("Inventory needs slide_id and topic_key columns.")
  if (anyDuplicated(inv$slide_id)) stop("Duplicate slide IDs found in assembled inventory.")
  availability <- if (!is.null(availability_file) && file.exists(availability_file))
    utils::read.csv(availability_file, stringsAsFactors = FALSE, check.names = FALSE) else data.frame()
  availability_dir <- if (!is.null(availability_file)) dirname(availability_file) else ""
  read_availability <- function(name) {
    path <- file.path(availability_dir, name)
    if (!nzchar(availability_dir) || !file.exists(path)) return(data.frame())
    tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) data.frame())
  }
  reference_availability <- read_availability("reference-point-comparison-availability.csv")
  diagnostic_availability <- read_availability("diagnostic-module-coverage.csv")
  has_available_component <- function(components) {
    if (!nrow(availability) || !all(c("component", "status") %in% names(availability))) return(NA)
    any(availability$component %in% components &
      tolower(as.character(availability$status)) == "available")
  }
  diagnostic_module_available <- function(module) {
    if (!nrow(diagnostic_availability) ||
        !all(c("module", "status") %in% names(diagnostic_availability))) return(NA)
    z <- diagnostic_availability$status[diagnostic_availability$module == module]
    length(z) == 1L && identical(tolower(as.character(z[[1L]])), "available")
  }
  condition_available <- function(key) {
    ref_keys <- c(reference_process_figure = "process_figure",
      reference_recruitment_figure = "recruitment_figure",
      reference_recruitment_screen = "recruitment_screen", reference_methods = "reference_methods")
    if (identical(key, "available_bases")) {
      return(nrow(reference_availability) > 0L &&
        "status" %in% names(reference_availability) &&
        identical(tolower(as.character(reference_availability$status[[1L]])), "available") &&
        "bases" %in% names(reference_availability) &&
        nzchar(as.character(reference_availability$bases[[1L]])))
    }
    if (identical(key, "available_observations"))
      return(has_available_component("abundance_index_fit"))
    if (identical(key, "available_compositions"))
      return(has_available_component(c("age_composition_fit", "length_composition_fit",
        "conditional_age_at_length")))
    if (identical(key, "available_fishing_impact"))
      return(has_available_component("fishing_impact"))
    if (identical(key, "available_catch_fit")) {
      if (!nrow(availability) || !all(c("component", "status") %in% names(availability))) return(NA)
      z <- tolower(as.character(availability$status[availability$component == "catch_fit"]))
      return(length(z) == 1L && z %in% c("available", "error"))
    }
    if (identical(key, "available_components"))
      return(has_available_component(c("selectivity", "length_at_age", "population_biology",
        "stock_recruit")))
    diagnostic_keys <- c(available_osa_tests = "osa_statistical_tests",
      available_runs_tests = "runs_tests", available_retrospectives = "retrospective_analysis",
      available_hindcasts = "hindcast_mase")
    if (key %in% names(diagnostic_keys)) return(diagnostic_module_available(diagnostic_keys[[key]]))
    if (key %in% names(ref_keys)) return(isTRUE(reference_requirements[[ref_keys[[key]]]]))
    if (identical(key, "legacy_process_diagnostics")) {
      if (any(availability$component == "process_tables"))
        return(has_available_component("process_tables"))
      if (isTRUE(reference_requirements[["process_figure"]])) return(FALSE)
      key <- "available_process_diagnostics"
    }
    if (identical(key, "forecast_requested")) return(isTRUE(forecast_requested))
    if (identical(key, "forecast_expected_unavailable")) {
      z <- tolower(as.character(availability$status[availability$component == "forecast_module"]))
      return(length(z) == 1L && z %in% c("unavailable", "failed"))
    }
    if (identical(key, "verified_map")) return(isTRUE(distribution_map_available))
    if (identical(key, "spatial_window")) {
      z <- availability$status[availability$component == "spatial_window"]
      return(length(z) == 1L && identical(tolower(as.character(z[[1L]])), "available"))
    }
    if (startsWith(key, "spatial-")) {
      z <- availability$status[availability$component == key]
      return(length(z) == 1L && identical(tolower(as.character(z[[1L]])), "available"))
    }
    if (startsWith(key, "forecast_plot_"))
      return(sub("^forecast_plot_", "", key) %in% available_forecast_figures)
    if (!nrow(availability) || !all(c("applicability", "status") %in% names(availability))) return(NA)
    z <- availability$status[availability$applicability == key]
    if (!length(z)) return(NA)
    identical(tolower(as.character(z[[1L]])), "available")
  }
  active <- vapply(seq_len(nrow(req)), function(i) {
    if (content_mode != "full") return(slide_is_selected(as.character(req$slide_id[[i]])))
    if (req$requirement[[i]] == "required") return(TRUE)
    condition_available(req$applicability[[i]]) %in% TRUE
  }, logical(1))
  rows <- lapply(seq_len(nrow(req)), function(i) {
    if (!active[[i]]) return(data.frame(order = req$order[[i]], topic_key = req$topic_key[[i]],
      slide_id = req$slide_id[[i]], status = "skipped_unavailable_or_not_requested",
      required_count = 0L, found_count = NA_integer_, applicability = req$applicability[[i]],
      role = req$content_role[[i]], stringsAsFactors = FALSE))
    hit <- matches_requirement(req$slide_id[[i]], inv$slide_id)
    correct_topic <- if (req$topic_key[[i]] == "title") hit & inv$slide_id == "title-slide" else
      hit & inv$topic_key == req$topic_key[[i]]
    data.frame(order = req$order[[i]], topic_key = req$topic_key[[i]],
      slide_id = req$slide_id[[i]], status = if (any(correct_topic)) "present" else "missing_or_wrong_topic",
      required_count = 1L, found_count = sum(correct_topic),
      applicability = req$applicability[[i]], role = req$content_role[[i]],
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  html <- NULL
  if (!is.null(html_file)) {
    if (!file.exists(html_file)) stop("Hierarchical HTML not found: ", html_file)
    html <- rawToChar(readBin(html_file, "raw", n = file.info(html_file)$size))
    checks <- list()
    add_check <- function(id, ok, role, topic_key = "reference-points") {
      checks[[length(checks) + 1L]] <<- data.frame(order = NA_integer_, topic_key = topic_key,
        slide_id = id, status = if (isTRUE(ok)) "present" else "missing_or_invalid",
        required_count = 1L, found_count = as.integer(isTRUE(ok)),
        applicability = "html_content", role = role, stringsAsFactors = FALSE)
    }
    if (custom) {
      tags <- regmatches(html, gregexpr('(?i)<section\\b[^>]*\\sid="[^"]+"', html, perl = TRUE))[[1L]]
      html_ids <- sub('^.*\\sid="([^"]+)"$', '\\1', tags, perl = TRUE)
      selected_counts <- tabulate(match(html_ids, selected_ids), nbins = length(selected_ids))
      invalid <- selected_ids[selected_counts != 1L]
      excluded <- intersect(html_ids, setdiff(mode_selection$slide_id, selected_ids))
      add_check("content:custom-selection", !length(invalid) && !length(excluded),
        paste0("Each selected slide is embedded exactly once and excluded slides are omitted.",
          if (length(invalid)) paste0(" Missing or repeated: ", paste(invalid, collapse = ", "), "."),
          if (length(excluded)) paste0(" Excluded slides present: ", paste(excluded, collapse = ", "), ".")),
        topic_key = "presentation")
    }
    ids <- c("b0-definitions", "stockpilot-standard-configuration", "reference-point-table",
      if (isTRUE(reference_requirements[["process_figure"]])) "production-process-error",
      if (isTRUE(reference_requirements[["recruitment_figure"]])) "recruitment-recdev-regime-screen",
      if (isTRUE(reference_requirements[["recruitment_screen"]])) "productivity-regime-assessment",
      if (isTRUE(reference_requirements[["reference_methods"]])) c("regulated-dynamic-b0-method",
        "regulated-dynamic-f30-method", "historical-unfished-b0-alternatives"))
    if (content_mode != "full") ids <- intersect(ids, selected_ids)
    for (id in ids) {
      pattern <- paste0('(?is)<section\\b[^>]*\\bid="', id, '"[^>]*>.*?</section>')
      match <- regmatches(html, regexpr(pattern, html, perl = TRUE))
      has_heading <- length(match) == 1L && grepl("(?is)<h[12]\\b[^>]*>.+?</h[12]>", match, perl = TRUE)
      needs_figure <- id %in% c("production-process-error", "recruitment-recdev-regime-screen",
        "historical-unfished-b0-alternatives")
      needs_table <- id %in% c("b0-definitions", "stockpilot-standard-configuration",
        "reference-point-table", "productivity-regime-assessment")
      content_ok <- has_heading &&
        (!needs_figure || grepl('(?is)<img\\b[^>]*src="data:image/', match, perl = TRUE)) &&
        (!needs_table || grepl("(?is)<table\\b", match, perl = TRUE)) &&
        (!grepl("^regulated-dynamic-.*-method$", id) || grepl('class="rp-flow"', match, fixed = TRUE))
      add_check(paste0("content:", id), content_ok, "Required heading and scientific content; figures embedded")
      row <- inv[inv$slide_id == id, , drop = FALSE]
      nav_ok <- nrow(row) == 1L && row$topic_key == "reference-points" &&
        grepl(paste0('href="#/', row$horizontal, '/', row$vertical, '" data-h="',
          row$horizontal, '" data-v="', row$vertical, '"'), html, fixed = TRUE)
      add_check(paste0("navigation:", id), nav_ok, "Reference points topic and clickable slide address")
    }
    scientific_figures <- unique(required_scientific_slides)
    if (custom) scientific_figures <- intersect(scientific_figures, selected_ids)
    for (id in scientific_figures) {
      if (!grepl("^[a-z0-9-]+$", id)) stop("Invalid required scientific slide ID: ", id)
      tag <- paste0('(?is)<section\\b[^>]*\\bid="', id, '"[^>]*>.*?</section>')
      block <- regmatches(html, regexpr(tag, html, perl = TRUE))
      row <- inv[inv$slide_id == id, , drop = FALSE]
      has_figure <- length(block) == 1L &&
        grepl('(?is)<img\\b[^>]*src="data:image/', block, perl = TRUE)
      has_destination <- nrow(row) == 1L && identical(row$topic_key[[1L]], "model") &&
        grepl(paste0('href="#/', row$horizontal, '/', row$vertical, '" data-h="',
          row$horizontal, '" data-v="', row$vertical, '"'), html, fixed = TRUE)
      add_check(paste0("content:", id), has_figure && has_destination,
        "Expected scientific figure is embedded and its Model destination works structurally", "model")
    }
    forecast_ids <- c("forecast-configuration", "forecast-scenario-table",
      "forecast-historical_projected_four_panel", "forecast-relative_biomass_fishing_mortality",
      "forecast-catch_vs_F_over_reference", "forecast-subsequent_SSB_vs_F_over_reference",
      "forecast-historical_projected_kobe", "forecast-forecast_kobe_density",
      "forecast-kobe-quadrant-probabilities", "forecast-probability_of_risk")
    forecast_state_rows <- availability$status[availability$component == "forecast_module"]
    forecast_state <- if (length(forecast_state_rows) == 1L)
      tolower(as.character(forecast_state_rows[[1L]])) else if (isTRUE(forecast_requested)) "available" else "not_selected"
    selected_forecast_ids <- if (custom) intersect(forecast_ids, selected_ids) else forecast_ids
    if (content_mode == "standard") {
      catalogue <- utils::read.csv("ss3-wise/presentation/slide-catalogue.csv",
        stringsAsFactors = FALSE, check.names = FALSE)
      standard_forecast_patterns <- catalogue$slide_id_pattern[catalogue$topic_key == "forecasts" &
        tolower(as.character(catalogue$standard_default)) %in% c("yes", "true", "1")]
      selected_forecast_ids <- forecast_ids[vapply(forecast_ids, function(id)
        any(vapply(standard_forecast_patterns, function(pattern) grepl(pattern, id), logical(1))), logical(1))]
    }
    # A reused Full source can contain forecasts deliberately excluded by Custom.
    if (custom && !any(grepl("^forecast-", selected_ids)))
      forecast_state <- "not_selected"
    if (forecast_state == "available") {
      if ("forecast-scenario-risks" %in% inv$slide_id) {
        risk_section <- regmatches(html, regexpr('(?is)<section\\b[^>]*\\bid="forecast-scenario-risks"[^>]*>.*?</section>', html, perl = TRUE))
        add_check("forecast:scenario-risk-table", length(risk_section) == 1L &&
          grepl("(?is)<table\\b[^>]*>.+?</table>", risk_section, perl = TRUE),
          "Scenario changes and risks table is rendered", topic_key = "forecasts")
      }
      for (id in selected_forecast_ids) {
        row <- inv[inv$slide_id == id, , drop = FALSE]
        section_match <- regmatches(html, regexpr(paste0('(?is)<section\\b[^>]*\\bid="', id, '"[^>]*>.*?</section>'), html, perl = TRUE))
        is_table <- id %in% c("forecast-scenario-table", "forecast-kobe-quadrant-probabilities")
        valid_content <- length(section_match) == 1L && !identical(section_match, "") &&
          grepl("(?is)<h[12]\\b[^>]*>.+?</h[12]>", section_match, perl = TRUE) &&
          if (is_table) grepl("(?is)<table\\b[^>]*>.+?</table>", section_match, perl = TRUE) else
            if (id == "forecast-configuration") grepl("(?is)<p\\b[^>]*>.+?</p>", section_match, perl = TRUE) else
              grepl('(?is)<img\\b[^>]*src="data:image/', section_match, perl = TRUE) &&
                grepl("(?is)<figcaption\\b[^>]*>.+?</figcaption>", section_match, perl = TRUE)
        valid_navigation <- nrow(row) == 1L && row$topic_key == "forecasts" &&
          grepl(paste0('href="#/', row$horizontal, '/', row$vertical, '" data-h="',
            row$horizontal, '" data-v="', row$vertical, '"'), html, fixed = TRUE)
        add_check(paste0("forecast:content:", id), valid_content,
          "Forecast table, figure, heading and embedded artifact", topic_key = "forecasts")
        add_check(paste0("forecast:navigation:", id), valid_navigation,
          "Forecast topic and slide navigation", topic_key = "forecasts")
      }
      add_check("forecast:complete-core-inventory", all(selected_forecast_ids %in% inv$slide_id),
        paste("Selected forecast slides present:", length(selected_forecast_ids)), topic_key = "forecasts")
    } else if (forecast_state %in% c("unavailable", "failed")) {
      row <- inv[inv$slide_id == "forecast-availability", , drop = FALSE]
      section_match <- regmatches(html, regexpr('(?is)<section\\b[^>]*\\bid="forecast-availability"[^>]*>.*?</section>', html, perl = TRUE))
      valid <- nrow(row) == 1L && row$topic_key == "forecasts" && length(section_match) == 1L &&
        grepl("(?is)Forecast reporting status:", section_match, perl = TRUE) &&
        grepl("(?is)Reason:", section_match, perl = TRUE)
      add_check("forecast:availability-explained", valid,
        "Requested but unavailable or failed forecasts have an explicit status slide", topic_key = "forecasts")
    } else {
      absent <- !any(inv$topic_key == "forecasts") && !any(inv$slide_id %in% forecast_ids) &&
        !any(inv$slide_id == "forecast-availability")
      add_check("forecast:not-selected", absent,
        "Forecast window omitted only because the module was not selected", topic_key = "forecasts")
    }
    required_nav_topics <- if (content_mode == "full") "reference-points" else
      unique(as.character(inv$topic_key[inv$topic_key %in% c("architecture", "data", "model",
        "results", "spatial-results", "reference-points", "diagnostics", "forecasts")]))
    topic_controls_ok <- length(required_nav_topics) > 0L && all(vapply(required_nav_topics,
      function(topic) grepl(paste0('data-topic="', topic, '"'), html, fixed = TRUE), logical(1)))
    add_check("navigation:controls", grepl('id="topic-navigation"', html, fixed = TRUE) &&
      topic_controls_ok && grepl("Reveal.slide(", html, fixed = TRUE),
      "Topic controls for selected topic windows and native slide navigation")
    spatial_enabled <- if (custom)
      any(req$topic_key == "spatial-results") ||
        any(mode_selection$family_id[mode_selection$slide_id %in% selected_ids] == "spatial")
      else isTRUE(condition_available("spatial_window"))
    spatial_topic_present <- any(inv$topic_key == "spatial-results")
    add_check("topic-window:spatial-results",
      if (spatial_enabled) spatial_topic_present else !spatial_topic_present,
      if (spatial_enabled) "Spatial results topic appears only when supported area outputs are available" else
        "Spatial results topic is omitted for single-area or unsupported assessments", topic_key = "spatial-results")
    if (spatial_enabled) {
      spatial_rows <- req[req$topic_key == "spatial-results", , drop = FALSE]
      for (i in seq_len(nrow(spatial_rows))) {
        id <- spatial_rows$slide_id[[i]]
        row <- inv[inv$slide_id == id, , drop = FALSE]
        pattern <- paste0('(?is)<section\\b[^>]*\\bid="', id, '"[^>]*>.*?</section>')
        match <- regmatches(html, regexpr(pattern, html, perl = TRUE))
        exists <- length(match) == 1L && !identical(match, "")
        is_scope <- identical(id, "spatial-results-scope")
        content_ok <- exists && grepl("(?is)<h[12]\\b[^>]*>.+?</h[12]>", match, perl = TRUE) &&
          if (is_scope) grepl("(?is)<p\\b[^>]*>.+?</p>", match, perl = TRUE) else
            grepl('(?is)<img\\b[^>]*src="data:image/', match, perl = TRUE) && grepl("(?is)<figcaption\\b", match, perl = TRUE)
        nav_ok <- nrow(row) == 1L && row$topic_key == "spatial-results" &&
          grepl(paste0('href="#/', row$horizontal, '/', row$vertical, '" data-h="',
            row$horizontal, '" data-v="', row$vertical, '"'), html, fixed = TRUE)
        add_check(paste0("content:", id), content_ok,
          if (is_scope) "Scope text and heading" else "Embedded figure, heading and caption", topic_key = "spatial-results")
        add_check(paste0("navigation:", id), nav_ok, "Spatial topic assignment and clickable subtopic address", topic_key = "spatial-results")
      }
    }
    image_matches <- ss3_embedded_raster_uris(html)
    image_checks <- if (length(image_matches)) lapply(image_matches,
      ss3_validate_embedded_image) else list()
    image_ok <- (custom || length(image_checks) > 0L) && all(vapply(image_checks,
      function(x) isTRUE(x$valid), logical(1)))
    invalid_reasons <- if (!length(image_checks)) "No supported embedded raster image was found." else
      unique(vapply(image_checks[!vapply(image_checks, function(x) isTRUE(x$valid), logical(1))],
        function(x) x$reason, character(1)))
    add_check("content:embedded-raster-images", image_ok,
      paste("Embedded raster validation:", paste(invalid_reasons, collapse = "; ")),
      topic_key = "presentation")
    out <- rbind(out, do.call(rbind, checks))
  }
  map_required <- isTRUE(distribution_map_available) || isTRUE(distribution_map_expected)
  map_check <- ss3_validate_distribution_map(inv, html, map_available = map_required)
  if (map_required || any(inv$slide_id == "stock-distribution")) {
    out <- rbind(out, data.frame(order = NA_integer_, topic_key = "data",
      slide_id = map_check$slide_id[[1L]], status = map_check$status[[1L]],
      required_count = map_check$required_count[[1L]], found_count = map_check$found_count[[1L]],
      applicability = "verified_map",
      role = "Verified Global SS3 Database stock-area map is embedded and first in the Data window",
      stringsAsFactors = FALSE))
  }
  if (length(required_scientific_slides) && !custom) {
    for (id in unique(required_scientific_slides)) {
      present <- sum(inv$slide_id == id & inv$topic_key == "model")
      out <- rbind(out, data.frame(order = NA_integer_, topic_key = "model", slide_id = id,
        status = if (present == 1L) "present" else "missing_or_wrong_topic",
        required_count = 1L, found_count = present, applicability = "benchmark_scientific_content",
        role = "Verified example scientific slide", stringsAsFactors = FALSE))
    }
  }
  topics <- unique(req$topic_key[req$requirement == "required"])
  for (topic in topics) {
    if (!topic %in% c("title", "")) {
      present <- any(inv$topic_key == topic)
      out <- rbind(out, data.frame(order = NA_integer_, topic_key = topic,
        slide_id = paste0("topic-window:", topic), status = if (present) "present" else "missing",
        required_count = 1L, found_count = as.integer(present), applicability = "required_topic",
        role = "Canonical navigable topic window", stringsAsFactors = FALSE))
    }
  }
  out <- out[order(is.na(out$order), out$order, out$topic_key), , drop = FALSE]
  rownames(out) <- NULL
  if (!is.null(output_file)) {
    dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(out, output_file, row.names = FALSE, na = "")
  }
  if (any(out$status %in% c("missing", "missing_or_wrong_topic", "missing_or_invalid"))) {
    attr(out, "validation_status") <- "failed"
  } else attr(out, "validation_status") <- "passed"
  out
}
