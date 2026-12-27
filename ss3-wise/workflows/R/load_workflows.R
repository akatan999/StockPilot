# Load the generic saved-assessment workflow functions into an R environment.

ss3_load_workflows <- function(workflow_dir = "ss3-wise/workflows/R", envir = .GlobalEnv) {
  required <- c("assessment.R", "trajectories.R", "diagnostics.R", "multimodel.R",
                "model_execution.R", "retrospective_execution.R", "review.R",
                "native_dynamic_b0.R", "regulated_reference.R", "regulated_reference_seasonal.R", "units.R", "distribution_map.R", "diagnostic_config.R",
                "regime_screen.R", "life_history.R", "process_error.R",
                "standard_reporting_tables.R", "reference_presentation.R",
                "retrospective_plot.R", "fishing_impact.R", "rendering_helpers.R")
  paths <- file.path(workflow_dir, required)
  missing <- paths[!file.exists(paths)]
  if (length(missing)) stop("Workflow files are missing: ", paste(missing, collapse = ", "),
                            call. = FALSE)
  for (path in paths) sys.source(path, envir = envir)
  invisible(required)
}
