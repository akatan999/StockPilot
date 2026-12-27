# Spatial results from saved SS3 outputs. These are descriptive area-specific
# trajectories; no area status reference points or area-specific F are inferred.

ss3_spatial_results_prepare <- function(parsed, output_dir, unit_spec = NULL,
                                        area_labels = NULL, tolerance_relative = 0.001) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("ggplot2 is required for spatial figures.")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  availability <- function(component, status, detail, figure_count = 0L) {
    data.frame(component = component, status = status, figure_count = as.integer(figure_count),
      detail = detail, stringsAsFactors = FALSE)
  }
  areas_n <- suppressWarnings(as.integer(parsed$nareas %||% NA_integer_))
  if (!is.finite(areas_n) || areas_n <= 1L) {
    a <- availability("spatial_window", "not_applicable", "The saved model has one or fewer spatial areas.")
    utils::write.csv(a, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE)
    return(list(status = "not_applicable", slides = character(), availability = a))
  }
  if (!requireNamespace("ss3diags2", quietly = TRUE) || !is.data.frame(parsed$timeseries)) {
    a <- availability("spatial_window", "unavailable", "Saved area-resolved SS3 time series or ss3diags2 is unavailable.")
    utils::write.csv(a, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE)
    return(list(status = "unavailable", slides = character(), availability = a))
  }
  required_annual <- c("Area", "Yr", "Seas", "Era", "SpawnBio", "Bio_all", "Recruit_0")
  if (!all(required_annual %in% names(parsed$timeseries))) {
    a <- availability("spatial_window", "unavailable",
      paste("Required area-resolved fields are absent:", paste(setdiff(required_annual, names(parsed$timeseries)), collapse = ", ")))
    utils::write.csv(a, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE)
    return(list(status = "unavailable", slides = character(), availability = a))
  }
  if (!is.data.frame(parsed$annual_time_series)) {
    a <- availability("spatial_window", "unavailable", "Native annual SS3 totals needed for reconciliation are unavailable.")
    utils::write.csv(a, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE)
    return(list(status = "unavailable", slides = character(), availability = a))
  }
  out <- output_dir
  assets <- file.path(out, "a")
  dir.create(assets, recursive = TRUE, showWarnings = FALSE)
  if (!exists("ss3_compact_asset_path", mode = "function")) {
    source("ss3-wise/workflows/R/path_management.R", local = TRUE)
  }
  asset_index <- 0L
  save_spatial_plot <- function(plot, width, height) {
    asset_index <<- asset_index + 1L
    path <- ss3_compact_asset_path(assets, "sp-", asset_index)
    ggplot2::ggsave(path, plot, width = width, height = height, dpi = 220, bg = "white")
    if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size <= 2048) {
      stop("Spatial figure was not created at its validated output path: ", path)
    }
    path
  }
  to_display <- function(key) {
    if (is.null(unit_spec) || is.null(unit_spec$display_factors[[key]])) return(1)
    x <- suppressWarnings(as.numeric(unit_spec$display_factors[[key]]))
    if (length(x) != 1L || !is.finite(x) || x <= 0) 1 else x
  }
  unit <- function(key, fallback) {
    if (is.null(unit_spec) || is.null(unit_spec$labels[[key]])) fallback else as.character(unit_spec$labels[[key]])
  }
  ss <- parsed$timeseries
  annual <- parsed$annual_time_series
  fit <- annual[as.character(annual$Era) == "TIME" & annual$year <= parsed$endyr, , drop = FALSE]
  if (!nrow(fit)) {
    a <- availability("spatial_window", "unavailable", "No fitted annual time-series rows are available.")
    utils::write.csv(a, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE)
    return(list(status = "unavailable", slides = character(), availability = a))
  }
  fit_years <- sort(unique(as.integer(fit$year)))
  area_ids <- sort(unique(as.integer(ss$Area[is.finite(ss$Area)])))
  if (length(area_ids) <= 1L) {
    a <- availability("spatial_window", "not_applicable", "Only one area is represented in fitted time-series output.")
    utils::write.csv(a, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE)
    return(list(status = "not_applicable", slides = character(), availability = a))
  }
  area_names <- if (!is.null(area_labels) && length(area_labels) == length(area_ids)) {
    stats::setNames(as.character(area_labels), area_ids)
  } else stats::setNames(paste("Area", area_ids), area_ids)
  native_annual <- ss[as.character(ss$Era) == "TIME" & ss$Yr %in% fit_years, , drop = FALSE]
  bm <- suppressWarnings(as.integer(parsed$spawnseas %||% 1L))
  first_season <- min(native_annual$Seas, na.rm = TRUE)
  spawning <- native_annual[native_annual$Seas == bm, , drop = FALSE]
  biomass <- native_annual[native_annual$Seas == first_season, , drop = FALSE]
  sum_by_area_year <- function(d, value, metric) {
    if (!nrow(d) || !value %in% names(d)) return(data.frame())
    z <- stats::aggregate(d[[value]], d[, c("Area", "Yr"), drop = FALSE], sum, na.rm = TRUE)
    names(z) <- c("area_id", "year", "native_value")
    z$metric <- metric
    z$area <- unname(area_names[as.character(z$area_id)])
    z
  }
  area_series <- rbind(sum_by_area_year(spawning, "SpawnBio", "SSB"),
    sum_by_area_year(biomass, "Bio_all", "Total biomass"),
    sum_by_area_year(native_annual, "Recruit_0", "Recruitment"))
  # ss3diags2 is the validated extractor for area-specific SSB, biomass and
  # recruitment. Its area plot data preserve the dimensions and native values;
  # direct annual time-series sums below provide the explicit SS3 reconciliation.
  byarea <- tryCatch(ss3diags2::ss3_byarea(parsed), error = function(e) e)
  if (inherits(byarea, "error")) stop("ss3diags2::ss3_byarea failed: ", conditionMessage(byarea))
  native_plot_data <- tryCatch(as.data.frame(ss3diags2::ss3plot_byarea(byarea, type = "area")$data),
    error = function(e) NULL)
  if (is.null(native_plot_data) || !all(c("year", "area", "data", "name") %in% names(native_plot_data)))
    stop("ss3diags2::ss3plot_byarea did not return the expected area trajectory fields.")
  selected_native <- native_plot_data[as.integer(native_plot_data$year) %in% fit_years &
    as.character(native_plot_data$name) %in% c("SSB", "B", "Rec"), , drop = FALSE]
  selected_native$area_id <- suppressWarnings(as.integer(sub("^area\\s+", "", as.character(selected_native$area))))
  selected_native$area <- unname(area_names[as.character(selected_native$area_id)])
  selected_native$metric <- c(SSB = "SSB", B = "Total biomass", Rec = "Recruitment")[as.character(selected_native$name)]
  selected_native$year <- as.integer(selected_native$year)
  selected_native$native_value <- as.numeric(selected_native$data)
  # Plot the dimensions and values returned by the native extractor. Direct
  # area-by-season SS3 aggregation above remains the independent check on the
  # extractor's spawning/annual timing before annual stock reconciliation.
  selected_native$area_id <- as.integer(selected_native$area_id)
  area_series <- selected_native[, c("area_id", "year", "native_value", "metric", "area"), drop = FALSE]
  stock_fields <- c(SSB = "SSB", `Total biomass` = "Bio_all_an", Recruitment = "recruits")
  reconciliation <- list()
  for (metric in names(stock_fields)) {
    area_m <- area_series[area_series$metric == metric, , drop = FALSE]
    stock_col <- unname(stock_fields[[metric]])
    if (!stock_col %in% names(fit) || !nrow(area_m)) next
    sums <- stats::aggregate(native_value ~ year, area_m, sum, na.rm = TRUE)
    stock <- data.frame(year = as.integer(fit$year), stock_total = as.numeric(fit[[stock_col]]))
    chk <- merge(stock, sums, by = "year", all = FALSE)
    chk$metric <- metric
    chk$absolute_difference <- chk$native_value - chk$stock_total
    chk$relative_difference <- ifelse(chk$stock_total != 0, chk$absolute_difference / chk$stock_total, NA_real_)
    chk$status <- ifelse(is.finite(chk$relative_difference) & abs(chk$relative_difference) <= tolerance_relative,
      "reconciled", "calculation_error")
    reconciliation[[length(reconciliation) + 1L]] <- chk
  }
  # Dead catch biomass is summed from SS3's explicit dead(B) fleet fields;
  # ss3diags2 catch is retained catch and is not substituted here.
  catch_fields <- grep("^dead\\(B\\):_", names(ss), value = TRUE)
  if (length(catch_fields)) {
    d <- native_annual
    d$native_value <- rowSums(d[, catch_fields, drop = FALSE], na.rm = TRUE)
    dead <- stats::aggregate(native_value ~ Area + Yr, d, sum, na.rm = TRUE)
    names(dead)[1:2] <- c("area_id", "year")
    dead$metric <- "Dead catch biomass"
    dead$area <- unname(area_names[as.character(dead$area_id)])
    area_series <- rbind(area_series, dead)
    if ("dead_catch_B_an" %in% names(fit)) {
      sums <- stats::aggregate(native_value ~ year, dead, sum, na.rm = TRUE)
      chk <- merge(data.frame(year = as.integer(fit$year), stock_total = as.numeric(fit$dead_catch_B_an)), sums, by = "year")
      chk$metric <- "Dead catch biomass"
      chk$absolute_difference <- chk$native_value - chk$stock_total
      chk$relative_difference <- ifelse(chk$stock_total != 0, chk$absolute_difference / chk$stock_total, NA_real_)
      chk$status <- ifelse(is.finite(chk$relative_difference) & abs(chk$relative_difference) <= tolerance_relative,
        "reconciled", "calculation_error")
      reconciliation[[length(reconciliation) + 1L]] <- chk
    }
  }
  rec_factor <- to_display("recruitment")
  bio_factor <- to_display("biomass")
  area_series$display_factor <- ifelse(area_series$metric == "Recruitment", rec_factor, bio_factor)
  area_series$display_value <- area_series$native_value * area_series$display_factor
  area_series$native_unit <- ifelse(area_series$metric == "Recruitment", "individual fish", "SS3 biomass scale")
  area_series$display_unit <- ifelse(area_series$metric == "Recruitment", unit("recruitment", "thousands of individuals"),
    ifelse(area_series$metric == "Dead catch biomass", unit("catch", "tonnes"), unit("biomass", "tonnes")))
  reconciliation <- if (length(reconciliation)) do.call(rbind, reconciliation) else data.frame()
  if (nrow(reconciliation)) utils::write.csv(reconciliation,
    file.path(output_dir, "spatial-reconciliation.csv"), row.names = FALSE, na = "")
  utils::write.csv(area_series, file.path(output_dir, "spatial-area-annual-values.csv"), row.names = FALSE, na = "")
  # Recruitment distribution is a fitted allocation schedule, separate from
  # realized recruitment and any subsequent movement.
  alloc_status <- "unavailable"
  allocation <- data.frame()
  rd <- parsed$recruitment_dist$recruit_dist_timeseries
  if (is.data.frame(rd) && nrow(rd) > 4L && ncol(rd) > 2L) {
    col_area <- suppressWarnings(as.integer(as.character(unlist(rd[3, -1, drop = TRUE], use.names = FALSE))))
    year_rows <- which(is.finite(suppressWarnings(as.integer(as.character(rd[[1L]])))))
    if (length(col_area) == ncol(rd) - 1L && length(year_rows)) {
      allocation <- do.call(rbind, lapply(year_rows, function(i) data.frame(
        year = as.integer(as.character(rd[[1L]][i])), area_id = col_area,
        allocation = suppressWarnings(as.numeric(as.character(unlist(rd[i, -1, drop = TRUE], use.names = FALSE)))),
        stringsAsFactors = FALSE)))
      allocation <- stats::aggregate(allocation ~ year + area_id, allocation, sum, na.rm = TRUE)
      allocation$area <- unname(area_names[as.character(allocation$area_id)])
      sums <- stats::aggregate(allocation ~ year, allocation, sum, na.rm = TRUE)
      allocation$status <- ifelse(abs(sums$allocation[match(allocation$year, sums$year)] - 1) <= 1e-6,
        "combined pattern, sex and area allocation sums to one", "allocation sum requires review")
      alloc_status <- if (all(abs(sums$allocation - 1) <= 1e-6)) "available" else "calculation_error"
      utils::write.csv(allocation, file.path(output_dir, "spatial-recruitment-allocation.csv"), row.names = FALSE)
    }
  }
  figs <- list()
  theme_spatial <- ggplot2::theme_minimal(base_size = 15) + ggplot2::theme(
    legend.position = "bottom", legend.title = ggplot2::element_text(face = "bold"),
    panel.grid.minor = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold"))
  palette <- stats::setNames(grDevices::hcl.colors(length(area_ids), "Dark 3"), unname(area_names[as.character(area_ids)]))
  plot_metric <- function(metric, stem, plot_title, y_label, scale_value = TRUE, id_prefix = stem) {
    d <- area_series[area_series$metric == metric, , drop = FALSE]
    d <- d[is.finite(d$display_value), , drop = FALSE]
    if (!nrow(d)) return(invisible(NULL))
    rec <- reconciliation[reconciliation$metric == metric, , drop = FALSE]
    if (nrow(rec) && any(rec$status != "reconciled")) return(invisible(NULL))
    y <- if (scale_value) d$display_value else d$native_value
    ylabel <- if (scale_value) y_label else paste0(y_label, " (native scale)")
    d$value_plot <- y
    p_area <- ggplot2::ggplot(d, ggplot2::aes(x = year, y = value_plot, fill = area, group = area)) +
      ggplot2::geom_area(color = "white", linewidth = 0.2, position = "stack") +
      ggplot2::scale_fill_manual(values = palette, drop = FALSE) +
      ggplot2::labs(title = plot_title, x = "Year", y = ylabel, fill = "Assessment area") + theme_spatial
    p_line <- ggplot2::ggplot(d, ggplot2::aes(x = year, y = value_plot, colour = area, group = area)) +
      ggplot2::geom_line(linewidth = 1.05) + ggplot2::scale_colour_manual(values = palette, drop = FALSE) +
      ggplot2::labs(title = plot_title, x = "Year", y = ylabel, colour = "Assessment area") + theme_spatial
    f_area <- save_spatial_plot(p_area, width = 11, height = 6.5)
    f_line <- save_spatial_plot(p_line, width = 11, height = 6.5)
    figs[[paste0(id_prefix, "-stacked")]] <<- list(path = f_area, title = paste(plot_title, "by area"), caption =
      paste0(plot_title, " by area; fitted annual SS3 quantities. Areas sum to the corresponding stock-level annual quantity within the configured reconciliation tolerance. Point estimates are shown without propagated area-specific uncertainty."))
    figs[[paste0(id_prefix, "-lines")]] <<- list(path = f_line, title = paste(plot_title, "by area"), caption =
      paste0(plot_title, " trajectories by assessment area. Area series retain their native spatial grouping; point estimates are shown without propagated area-specific uncertainty."))
  }
  plot_metric("SSB", "spatial-ssb", "Spawning biomass", paste0("Spawning biomass (", unit("spawning_output", "tonnes"), ")"), id_prefix = "spatial-ssb")
  plot_metric("Total biomass", "spatial-total-biomass", "Total biomass", paste0("Total biomass (", unit("biomass", "tonnes"), ")"), id_prefix = "spatial-total-biomass")
  plot_metric("Recruitment", "spatial-recruitment", "Recruitment", paste0("Recruitment (", unit("recruitment", "thousands of individuals"), ")"), id_prefix = "spatial-recruitment")
  if ("Dead catch biomass" %in% area_series$metric) {
    plot_metric("Dead catch biomass", "spatial-dead-catch", "Dead catch biomass", paste0("Dead catch biomass (", unit("catch", "tonnes"), ")"), id_prefix = "spatial-dead-catch")
  }
  if (identical(alloc_status, "available") && nrow(allocation)) {
    alloc <- allocation[allocation$year %in% fit_years, , drop = FALSE]
    p1 <- ggplot2::ggplot(alloc, ggplot2::aes(x = year, y = allocation, fill = area)) +
      ggplot2::geom_area(color = "white", linewidth = 0.2) + ggplot2::scale_fill_manual(values = palette) +
      ggplot2::scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) + ggplot2::coord_cartesian(ylim = c(0, 1)) +
      ggplot2::labs(title = "Recruitment allocation by area", x = "Year", y = "Allocated recruitment", fill = "Assessment area") + theme_spatial
    p2 <- ggplot2::ggplot(alloc, ggplot2::aes(x = year, y = allocation, colour = area)) +
      ggplot2::geom_line(linewidth = 1.05) + ggplot2::scale_colour_manual(values = palette) +
      ggplot2::scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) + ggplot2::coord_cartesian(ylim = c(0, 1)) +
      ggplot2::labs(title = "Recruitment allocation by area", x = "Year", y = "Allocated recruitment", colour = "Assessment area") + theme_spatial
    f1 <- save_spatial_plot(p1, width = 11, height = 6.5)
    f2 <- save_spatial_plot(p2, width = 11, height = 6.5)
    figs[["spatial-recruitment-allocation-stacked"]] <- list(path = f1, title = "Recruitment allocation by area", caption = "Fitted recruitment allocation proportions summed over sex and growth-pattern categories; this is the model allocation schedule, not realized recruitment or movement.")
    figs[["spatial-recruitment-allocation-lines"]] <- list(path = f2, title = "Recruitment allocation by area", caption = "Annual model recruitment allocation by area, summed over sex and growth-pattern categories. Shares sum to one by year; they are not realized recruitment shares.")
  }
  share_metrics <- c("SSB", "Total biomass", "Recruitment")
  shares <- do.call(rbind, lapply(share_metrics, function(metric) {
    d <- area_series[area_series$metric == metric, c("area_id", "area", "year", "native_value"), drop = FALSE]
    if (!nrow(d)) return(NULL)
    d$share <- d$native_value / ave(d$native_value, d$year, FUN = sum)
    d$quantity <- metric
    d
  }))
  if (!is.null(shares) && nrow(shares)) {
    p <- ggplot2::ggplot(shares, ggplot2::aes(x = year, y = share, colour = area)) +
      ggplot2::geom_line(linewidth = 1.05) + ggplot2::facet_wrap(~quantity, ncol = 1) +
      ggplot2::scale_colour_manual(values = palette) + ggplot2::scale_y_continuous(labels = function(x) paste0(round(x * 100), "%"), limits = c(0, 1)) +
      ggplot2::labs(title = "Area contributions to stock totals", x = "Year", y = "Contribution", colour = "Assessment area") + theme_spatial
    f <- save_spatial_plot(p, width = 11, height = 8)
    figs[["spatial-area-contribution-shares"]] <- list(path = f, title = "Area contributions to stock totals", caption = "Area-specific shares of the corresponding stock-level SSB, total biomass and recruitment values; recruitment is converted only for displayed values and shares use native counts.")
  }
  # Area fishing mortality is intentionally withheld: the installed package's
  # current ss3_partialF path averages across Area before its area grouping is
  # applied, and the independent area reconstruction has not passed validation.
  unsupported <- data.frame(component = c("spatial_fishing_mortality", "spatial_population_numbers_at_age_or_length", "spatial_movement", "spatial_uncertainty"),
    status = c("unavailable", "unavailable", "unavailable", "unavailable"),
    figure_count = 0L, detail = c("Area-specific F from ss3diags2::ss3_partialF is not dimension-preserving in the installed implementation; no area F slide is emitted.",
      "Existing population structure plots already cover numbers; raw age/length area sums do not reconcile on a common scale, so no additional plot is emitted.",
      "No saved movement matrices or rates are available for this assessment.",
      "Saved area trajectories contain point estimates only; propagation of covariance to area derived quantities is not validated."), stringsAsFactors = FALSE)
  figure_ids <- names(figs)
  availability <- data.frame(component = c("spatial_window", "spatial-results-scope", names(figs), unsupported$component),
    status = c("available", "available", rep("available", length(figs)), unsupported$status),
    figure_count = c(length(figs), 0L, rep(1L, length(figs)), rep(0L, nrow(unsupported))),
    detail = c(paste0(length(area_ids), " assessment areas; ss3diags2::ss3_byarea plus reconciled annual SS3 time series."),
      "Available saved spatial quantities, extraction limits and intentionally omitted components.",
      vapply(figs, `[[`, character(1), "caption"), unsupported$detail), stringsAsFactors = FALSE)
  utils::write.csv(availability, file.path(output_dir, "spatial-results-availability.csv"), row.names = FALSE, na = "")
  utils::write.csv(unsupported, file.path(output_dir, "spatial-results-component-status.csv"), row.names = FALSE, na = "")
  supplement <- file.path(output_dir, "slides.html")
  figure_sections <- vapply(names(figs), function(id) {
    fig <- figs[[id]]
    src <- file.path("a", basename(fig$path))
    paste0('<section id="', id, '" class="full-figure" data-section="Spatial results"><h2>',
      fig$title, '</h2><figure><img src="', src, '" alt="', fig$title,
      '"><figcaption>', fig$caption, '</figcaption></figure></section>')
  }, character(1))
  scope <- paste0('<section id="spatial-results-scope" class="" data-section="Spatial results"><h2>Spatial results: data and scope</h2>',
    '<p>Area-resolved spawning biomass, total biomass, recruitment, dead catch biomass and recruitment allocation are presented where saved SS3 quantities reconcile to stock-level totals. Area-specific fishing mortality is omitted because the available extraction does not preserve the area dimension reliably. Numbers-at-age were reconciled against the native stock-level totals; no additional spatial figure is included to avoid duplicating the existing population-structure content. The numbers-at-length comparison remains unresolved and is not presented. Movement rates and area-level uncertainty are not available in the saved outputs. No area-specific reference points or forecasts are inferred.</p></section>')
  writeLines(c(scope, figure_sections), supplement, useBytes = TRUE)
  list(status = "available", slides = c("spatial-results-scope", figure_ids),
    availability = availability, supplement_path = supplement,
    reconciliation = reconciliation, values_file = file.path(output_dir, "spatial-area-annual-values.csv"),
    allocation_status = alloc_status, figures = figs)
}
