# StockPilot v1.0.1
# Full workflow starting from original SS3 input files.
# Run from the StockPilot repository root.
# Original assessment files are preserved.

local({

  required <- c("assessment_dir", "output_dir",
                "stock_name", "ss3_executable")

  for (v in required) {
    if (!exists(v, inherits = TRUE))
      stop("Required configuration missing: ", v)
  }

  get_option <- function(name, default) {
    if (exists(name, inherits = TRUE))
      get(name, inherits = TRUE)
    else default
  }

  input_dir <- normalizePath(
    assessment_dir, winslash = "/", mustWork = TRUE
  )

  executable <- normalizePath(
    ss3_executable, winslash = "/", mustWork = TRUE
  )

  out <- normalizePath(
    output_dir, winslash = "/", mustWork = FALSE
  )

  if (identical(tolower(input_dir), tolower(out)) ||
      startsWith(tolower(out),
                 paste0(tolower(input_dir), "/")))
    stop("Output directory must be outside the input directory.")

  if (dir.exists(out) &&
      length(list.files(out, all.files = TRUE,
                        no.. = TRUE)) > 0L)
    stop("Full workflow requires a new or empty output directory.")

  peels <- get_option("retro_peels", 5L)
  workers <- get_option("retro_workers", 1L)

  modules <- get_option(
    "stockpilot_modules",
    c("review", "process_error", "reference_points",
      "fishing_impact", "forecasts",
      "presentation", "report")
  )

  cfg <- get_option("stockpilot_config", list())

  if (!is.null(cfg$forecast_config))
    stop("Use forecast_options for a fresh assessment.")
  if (!is.null(cfg[["presentation"]]$linear_output_path) ||
      !is.null(cfg$regulated_reference_point_file) || !is.null(cfg$forecast_output_dir))
    stop("Use run-saved.R to attach outputs from an existing fit.")
  if (any(c("output_dir", "stochastic_output_dir", "fitted_control_file") %in% names(cfg$forecast_options)))
    stop("The fresh launcher owns the staged control file and forecast directories.")

  source("ss3-wise/workflows/R/load_workflows.R", local = TRUE)
  ss3_load_workflows(envir = environment())

  source("ss3-wise/workflows/R/run_stockpilot.R", local = TRUE)

  source("config/preflight.R", local = TRUE)
  cfg <- stockpilot_prepare_run(input_dir, file.path(out, "stockpilot"), modules, cfg)
  if (!"review" %in% modules) stop("A fresh fit requires review to build the analytical bundle.")
  if (!is.finite(peels) || peels < 0 || peels != as.integer(peels) ||
      !is.finite(workers) || workers < 1 || workers != as.integer(workers))
    stop("Supply non-negative integer peels and positive integer workers.")
  dir.create(out, recursive = TRUE,
             showWarnings = FALSE)
  checkpoint <- function(stage, status, detail = "") {
    cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"), stage, status, detail, "\n",
        file = file.path(out, "launcher.log"), append = TRUE)
  }
  run_stage <- function(stage, expr) {
    checkpoint(stage, "started")
    value <- tryCatch(force(expr), error = function(e) {
      checkpoint(stage, "failed", conditionMessage(e))
      stop(e)
    })
    checkpoint(stage, "returned")
    value
  }

  cat("\n=== STOCKPILOT: MODEL ESTIMATION ===\n")

  fit <- run_stage("estimation", ss3_run_model(
    assessment_dir = input_dir,
    working_dir = file.path(out, "assessment"),
    executable = executable,
    overwrite = FALSE,
    verbose = TRUE
  ))

  if (!isTRUE(fit$output_readable) ||
      !is.null(fit$run_error)) {
    checkpoint("estimation", "failed", fit$run_error)
    stop("SS3 execution requires inspection.")
  }

  fitted_dir <- fit$stage$working_dir

  if (peels > 0L) {

    cat("\n=== STOCKPILOT: RETROSPECTIVES ===\n")

    retro <- run_stage("retrospectives", ss3_execute_retrospectives(
      assessment_dir = fitted_dir,
      executable = fit$stage$executable,
      peels = peels,
      workers = workers,
      force_fresh = TRUE,
      reuse_valid = FALSE,
      verbose = TRUE
    ))
    cfg$review$retrospective_dir <- basename(retro$path)
  }

  if ("forecasts" %in% modules) {

    if (is.null(cfg$forecast_options))
      cfg$forecast_options <- list()

    cfg$forecast_options$model_dir <- fitted_dir
    cfg$forecast_options$executable <- fit$stage$executable
    cfg$forecast_options$saved_parameter_file <-
      file.path(fitted_dir, "ss3.par")

    cfg$forecast_output_dir <- NULL
  }

  cat("\n=== STOCKPILOT: ANALYSIS AND REPORTING ===\n")

  run_stage("analysis_and_reporting", stockpilot_run(
    assessment_dir = fitted_dir,
    output_dir = file.path(out, "stockpilot"),
    stock_name = stock_name,
    modules = modules,
    config = cfg
  ))

  cat("\n=== STOCKPILOT WORKFLOW RETURNED ===\n")
  cat("Inspect diagnostic and execution logs.\n")
  cat("Results:", out, "\n")

})
