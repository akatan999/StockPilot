# Resolve only the saved layouts produced by the StockPilot launchers.
stockpilot_saved_forecast_dir <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path))
    stop("Provide one saved forecast directory.")
  required <- c("stochastic_catch_scenario_table.csv", "technical_summary.txt")
  candidates <- c(path, file.path(path, "stochastic"),
    file.path(path, "forecasts", "stochastic"),
    file.path(path, "stockpilot", "forecasts", "stochastic"))
  for (candidate in candidates) {
    files <- file.info(file.path(candidate, required))
    if (all(!is.na(files$size) & !files$isdir & files$size > 0))
      return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
  }
  stop("No complete saved stochastic forecast under ", path, ". Expected ",
    paste(required, collapse = " and "), " together. Checked: ",
    paste(candidates, collapse = "; "), call. = FALSE)
}

# Call before any estimation or saved-output processing. The approved builder
# consumes a linear source and owns all modular navigation.
stockpilot_prepare_run <- function(input, output, modules, cfg) {
  source("ss3-wise/workflows/R/review.R", local = TRUE)
  source("ss3-wise/workflows/R/path_management.R", local = TRUE)
  if (!dir.exists(input)) stop("Assessment directory missing: ", input)
  if (!length(modules) || !all(modules %in% c("review", "process_error", "reference_points",
      "fishing_impact", "forecasts", "presentation", "report"))) stop("Invalid modules.")
  if (!is.null(cfg$geography$stock_code)) {
    source("ss3-wise/workflows/R/distribution_map.R", local = TRUE)
    polygon <- ss3_explicit_stock_polygon(cfg$geography$database_root, cfg$geography$stock_code)
    geometry <- ss3_read_polygon_archive(polygon$path, polygon$layer)
    message("StockPilot geography: ", cfg$geography$stock_code, " | ", polygon$path,
      " | ", polygon$layer, " | validated polygon features: ", nrow(geometry))
  }
  if (grepl("(^|/)[.][.](/|$)", chartr("\\", "/", output)))
    stop("Use a resolved output path without parent traversal.")
  origin <- ss3_canonical_comparison_path(input)
  check_destination <- function(path) {
    if (length(path) != 1L || is.na(path) || !nzchar(path) ||
        grepl("(^|/)[.][.](/|$)", chartr("\\", "/", path)))
      stop("Supply a resolved output or cache path without parent traversal.")
    dest <- ss3_canonical_comparison_path(path)
    if (identical(dest, origin) || startsWith(dest, paste0(origin, "/")))
      stop("Output must be outside the assessment directory: ", path)
  }
  check_destination(output)
  for (path in list(cfg$asset_cache_dir, cfg[["presentation"]]$biology_cache_dir,
      cfg[["report"]]$biology_cache_dir,
      cfg$forecast_options$output_dir, cfg$forecast_options$stochastic_output_dir))
    if (!is.null(path)) check_destination(path)
  deps <- read.csv("install/dependencies.csv", stringsAsFactors = FALSE)
  profiles <- c("review", "diagnostics", intersect(modules, c("forecasts", "presentation", "report")),
    if ("report" %in% modules) "presentation")
  needed <- deps$package[deps$profile %in% profiles]
  missing <- needed[!vapply(needed, function(pkg)
    length(find.package(pkg, quiet = TRUE)) > 0L, logical(1))]
  if (length(missing)) stop("Missing R packages: ", paste(missing, collapse = ", "))
  if ("forecasts" %in% modules) {
    if (!is.null(cfg$forecast_config)) {
      if (!file.exists(cfg$forecast_config)) stop("Forecast configuration file not found.")
      explicit <- source(cfg$forecast_config, local = new.env())$value
      for (path in list(explicit$output_dir, explicit$stochastic_output_dir))
        if (!is.null(path)) check_destination(path)
    }
    settings <- if (!is.null(cfg$forecast_config)) explicit else cfg$forecast_options
    if (!is.null(settings$forecast_method) && !identical(settings$forecast_method,"stochastic"))
      stop("The user forecast product requires the stochastic workflow.")
    runners <- c("ss3-wise/forecast/run_forecasts.R", "ss3-wise/forecast/run_stochastic_forecasts.R")
    if (!all(file.exists(runners))) stop("Forecast runner scripts missing.")
  }
  ss3_assert_output_root_budget(output, reserve_characters = 80L)
  if (!any(c("presentation", "report") %in% modules)) return(cfg)
  if (!("forecasts" %in% modules) && !is.null(cfg$forecast_output_dir))
    cfg$forecast_output_dir <- stockpilot_saved_forecast_dir(cfg$forecast_output_dir)
  source("ss3-wise/workflows/R/quarto_discovery.R", local = TRUE)
  source("ss3-wise/workflows/R/presentation_assets.R", local = TRUE)
  for (kind in intersect(modules, c("presentation", "report"))) {
    opts <- cfg[[kind]]
    opts$quarto_bin <- ss3_resolve_quarto_path(
      if (is.null(opts$quarto_bin)) cfg$quarto_bin else opts$quarto_bin)
    assets <- opts$introduction_asset_dir
    if (is.null(assets)) assets <- "ss3-wise/presentation/assets/architecture"
    files <- file.path(assets, ss3_architecture_files(kind == "presentation"))
    if (kind == "presentation") {
      logo <- opts$presenter_logo_path
      if (is.null(logo)) logo <- "ss3-wise/presentation/assets/slu-logo-colour.png"
      files <- c(files, logo, "ss3-wise/presentation/assessment-presentation.qmd",
        "ss3-wise/presentation/assets/theme.scss")
      view <- if (is.null(opts$content_mode)) "full" else tolower(opts$content_mode)
      if (!view %in% c("full", "standard", "custom")) stop("Unknown content mode.")
      if (view == "custom" && !length(opts$custom_selection) &&
          !length(opts$custom_selection_path)) stop("Custom requires a selection.")
      if (!is.null(opts$custom_selection_path)) files <- c(files, opts$custom_selection_path)
      if (!is.null(opts$linear_output_path)) files <- c(files, opts$linear_output_path)
      if (!is.null(opts$navigation_layout) && opts$navigation_layout != "linear")
        stop("Use presentation_output for modular assembly. The linear renderer requires linear navigation.")
      if (is.null(cfg$presentation_output)) cfg$presentation_output <- "modular"
      if (!identical(cfg$presentation_output, "modular")) stop("Only modular presentation output is supported.")
      if (cfg$presentation_output == "modular") {
        if (!any(nzchar(Sys.which(c("powershell.exe", "powershell"))))) stop("PowerShell required.")
        files <- c(files, "ss3-wise/presentation/build_hierarchical_presentation.ps1",
          "ss3-wise/presentation/slide-catalogue.csv", "ss3-wise/presentation/canonical-slide-manifest.csv",
          "ss3-wise/presentation/assets/responsive-slide-content.css",
          "ss3-wise/presentation/assets/approved-navigation-and-fit.css")
        if (is.null(opts$hierarchical_output_path))
          opts$hierarchical_output_path <- file.path(output, paste0("StockPilot-", view, ".html"))
        check_destination(opts$hierarchical_output_path)
        ss3_assert_safe_path(opts$hierarchical_output_path, "Modular output")

      }
    } else {
      files <- c(files, "ss3-wise/writing/complete-assessment-report.qmd")
    }
    missing <- files[!file.exists(files) | dir.exists(files) | file.size(files) == 0]
    if (length(missing)) stop("Missing or empty reporting assets: ", paste(missing, collapse = ", "))
    cfg[[kind]] <- opts
  }
  cfg
}
