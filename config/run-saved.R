# Source from the StockPilot root after defining the variables below.
stopifnot(dir.exists(assessment_dir), is.character(stock_name), length(stock_name) == 1L)
local({
source("config/preflight.R", local = TRUE)
source("ss3-wise/workflows/R/run_stockpilot.R", local = TRUE)
if (!exists("bundle_file")) bundle_file <- NULL
if (!exists("diagnostic_output_dir")) diagnostic_output_dir <- NULL
if (!exists("stockpilot_config")) stockpilot_config <- list()
if (!exists("stockpilot_modules")) stockpilot_modules <- if (is.null(bundle_file))
  c("review", "presentation") else "presentation"
stockpilot_config <- stockpilot_prepare_run(assessment_dir, output_dir, stockpilot_modules, stockpilot_config)
stockpilot_run(assessment_dir = assessment_dir, output_dir = output_dir,
  stock_name = stock_name, modules = stockpilot_modules, bundle_file = bundle_file,
  diagnostic_output_dir = diagnostic_output_dir, config = stockpilot_config)
})
