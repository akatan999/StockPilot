# From the repository root, set stockpilot_example to CBH, Pandalus or YFT.
# Only rendering is enabled. Rebase the saved file pointers in an output copy.
local({
  ids <- c(CBH = "Central Baltic herring", Pandalus = "Pandalus borealis",
           YFT = "ICCAT yellowfin tuna")
  id <- match.arg(stockpilot_example, names(ids))
  view <- if (exists("example_view")) match.arg(tolower(example_view),
    c("full", "standard", "custom")) else "full"
  stock_name <- unname(ids[id])
  assessment_dir <- normalizePath(file.path("examples/validated-results/portable", id),
    winslash = "/", mustWork = TRUE)
  diagnostic_output_dir <- assessment_dir
  stockpilot_modules <- if (exists("example_modules")) example_modules else "presentation"
  if (!length(stockpilot_modules) || !all(stockpilot_modules %in% c("presentation","report")))
    stop("Portable examples support presentation and report regeneration only.")
  output_dir <- if (exists("example_output_dir")) example_output_dir else file.path("outputs", id, view)
  stockpilot_config <- list(presentation = list(content_mode = view), report = list(formats = c("html", "docx")))
  # The release examples carry verified polygon identities independent of the renderer.
  map_registry <- utils::read.csv("assets/geography/example-polygons.csv", stringsAsFactors = FALSE)
  stock_code <- map_registry$stock_id[map_registry$example == id]
  if (length(stock_code) != 1L) stop("Missing or ambiguous stock identity for bundled example ", id)
  stockpilot_config$geography <- utils::modifyList(list(stock_code = stock_code),
    if (exists("example_geography")) example_geography else list())
  stockpilot_config$require_distribution_map <- TRUE
  stockpilot_config$required_presentation_slides <- if (id == "Pandalus")
    c("male-to-female-transition-probability-by-age",
      "female-fraction-by-age-in-the-terminal-year-by-area") else character()

  if (view == "custom") stockpilot_config$presentation$custom_selection <-
    if (exists("example_selection")) example_selection else list(topics = c("Results", "Diagnostics"))
  forecasts <- file.path(assessment_dir, "forecasts", "stochastic")
  if (dir.exists(forecasts)) stockpilot_config$forecast_output_dir <- forecasts
  obj <- readRDS(file.path(assessment_dir, "assessment-review-data.rds"))
  obj$assessment_dir <- obj$saved$model_dir <- assessment_dir
  # Native biology reporting resolves the control file and data echo together.
  obj$saved$parsed$inputs$dir <- assessment_dir
  if (!is.null(obj$fishing_impact$plot_paths)) {
    paths <- obj$fishing_impact$plot_paths
    paths[] <- file.path(assessment_dir, basename(paths))
    stopifnot(all(file.exists(paths)))
    obj$fishing_impact$plot_paths <- paths
  }
  if (!is.null(obj$reference_point_artifact)) {
    obj$reference_point_artifact <- file.path(assessment_dir, basename(obj$reference_point_artifact))
    stopifnot(file.exists(obj$reference_point_artifact))
    stockpilot_config$regulated_reference_point_file <- obj$reference_point_artifact
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  bundle_file <- file.path(output_dir, "example.rds")
  if (!file.exists(bundle_file) || !identical(tryCatch(readRDS(bundle_file),
      error = function(e) NULL), obj)) saveRDS(obj, bundle_file, compress = FALSE)
  rm(obj)
  source("config/run-saved.R", local = TRUE)
})
