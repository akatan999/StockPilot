# Source from any directory. Set stockpilot_config_file to launch on sourcing,
# or call stockpilot_run_config() after editing the configuration.
stockpilot_run_config <- local({
  source_files <- unlist(lapply(sys.frames(), function(frame) frame$ofile), use.names = FALSE)
  master <- tail(source_files[basename(source_files) == "StockPilot.R"], 1L)
  if (!length(master)) stop("Source the StockPilot.R file from the installed repository.")
  root <- dirname(normalizePath(master, winslash = "/", mustWork = TRUE))
  if (!file.exists(file.path(root, "config", "preflight.R")))
    stop("StockPilot repository is incomplete: ", root)

  function(config_file) {
    config_file <- normalizePath(config_file, winslash = "/", mustWork = TRUE)
    cfg <- dget(config_file)
    stopifnot(is.list(cfg), length(cfg$mode) == 1L, cfg$mode %in% c("fresh", "saved"))
    options <- cfg$stockpilot_config
    resolve <- function(path) {
      if (is.null(path)) return(NULL)
      if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path))
        stop("Expected a single nonempty path in ", config_file)
      if (!grepl("^([A-Za-z]:)?[/\\\\]", path.expand(path))) path <- file.path(dirname(config_file), path)
      normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
    }
    if (!is.null(options$geography)) {
      options$geography$database_root <- resolve(options$geography$database_root)
      options$geography$coastline_file <- if (is.null(options$geography$coastline_file))
        file.path(root, "assets", "geography", "ne_10m_coastline.gpkg") else
        resolve(options$geography$coastline_file)
      if (is.null(options$geography$coastline_layer))
        options$geography$coastline_layer <- "ne_10m_coastline"
      if (!file.exists(options$geography$coastline_file))
        stop("Coastline file missing. Supply geography$coastline_file or restore the bundled asset.")
    }
    for (field in c("quarto_bin", "forecast_output_dir", "regulated_reference_point_file", "asset_cache_dir"))
      if (!is.null(options[[field]])) options[[field]] <- resolve(options[[field]])
    if (!is.null(options$presentation$custom_selection_path))
      options$presentation$custom_selection_path <- resolve(options$presentation$custom_selection_path)

    if (!is.null(options$forecast_output_dir) && "forecasts" %in% cfg$modules)
      stop("Select new forecasts or attach saved forecasts for reporting.")
    if (cfg$mode == "fresh" && (!is.null(cfg$bundle_file) || !is.null(cfg$diagnostic_output_dir)))
      stop("Use saved mode to attach an assessment bundle or diagnostic output.")
    if (cfg$mode == "saved" && !identical(as.integer(cfg$retro_peels), 0L))
      stop("Set retro_peels = 0L for saved mode. Compatible saved peels can still be used.")
    exe <- resolve(cfg$ss3_executable)
    if (cfg$mode == "fresh" || "forecasts" %in% cfg$modules) {
      if (is.null(exe) || !file.exists(exe)) stop("Set ss3_executable to an installed, compatible SS3 executable.")
      if (cfg$mode == "saved") options$forecast_options$executable <- exe
    }
    if (is.null(cfg$assessment_dir) || is.null(cfg$output_dir))
      stop("Set assessment_dir and output_dir in ", config_file)
    values <- list(assessment_dir = resolve(cfg$assessment_dir), output_dir = resolve(cfg$output_dir),
      stock_name = cfg$stock_name, ss3_executable = exe, retro_peels = cfg$retro_peels,
      retro_workers = cfg$retro_workers, stockpilot_modules = cfg$modules,
      bundle_file = resolve(cfg$bundle_file), diagnostic_output_dir = resolve(cfg$diagnostic_output_dir),
      stockpilot_config = options)
    old <- setwd(root)
    on.exit(setwd(old), add = TRUE)
    source(if (cfg$mode == "fresh") "config/run-full.R" else "config/run-saved.R",
      local = list2env(values, parent = globalenv()))
    invisible(values$output_dir)
  }
})
if (exists("stockpilot_config_file", inherits = FALSE))
  stockpilot_run_config(stockpilot_config_file)
