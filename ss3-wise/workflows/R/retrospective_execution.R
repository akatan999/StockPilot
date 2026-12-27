# Generic retrospective execution through the validated r4ss implementation.

ss3_execute_retrospectives <- function(assessment_dir, retrospective_dir = NULL,
                                       executable = NULL, peels = 5L, workers = 1L,
                                       reuse_valid = FALSE, force_fresh = TRUE,
                                       verbose = FALSE, resume_existing = FALSE) {
  if (!requireNamespace("r4ss", quietly = TRUE)) stop("Package r4ss is required.")
  if (!requireNamespace("future", quietly = TRUE)) stop("Package future is required.")
  peels <- as.integer(peels)
  workers <- as.integer(workers)
  if (length(peels) != 1L || is.na(peels) || peels < 0L)
    stop("peels must be a non-negative integer.")
  if (length(workers) != 1L || is.na(workers) || workers < 1L)
    stop("workers must be a positive integer.")
  assessment_dir <- normalizePath(assessment_dir, winslash = "/", mustWork = TRUE)
  if (is.null(retrospective_dir)) retrospective_dir <- file.path(assessment_dir, "Retrospective")
  if (is.null(executable)) executable <- file.path(assessment_dir, "ss3.exe")
  if (!file.exists(executable)) stop("Staged SS3 executable not found: ", executable)
  retrospective_dir <- normalizePath(retrospective_dir, winslash = "/", mustWork = FALSE)
  if (!startsWith(tolower(retrospective_dir), paste0(tolower(assessment_dir), "/")))
    stop("Retrospective output must be inside the isolated execution stage.")
  if (!dir.exists(assessment_dir)) stop("Execution stage not found.")
  if (!isTRUE(force_fresh) && isTRUE(reuse_valid)) {
    stop("Reuse is permitted only after provenance, executable compatibility, completeness, and terminal years are verified; no reusable-run manifest was supplied.")
  }
  if (isTRUE(force_fresh) && !isTRUE(resume_existing) &&
      dir.exists(retrospective_dir) && length(list.files(retrospective_dir)))
    stop("Fresh retrospective mode requires an empty output directory: ", retrospective_dir)
  if (isTRUE(resume_existing) && !file.exists(file.path(assessment_dir,
      "stockpilot-execution-result.rds")))
    stop("Cannot resume retrospectives without a fresh-run marker in this execution stage.")
  dir.create(retrospective_dir, recursive = TRUE, showWarnings = FALSE)
  baseline <- tryCatch(r4ss::SS_output(assessment_dir, verbose = FALSE, printstats = FALSE),
    error = function(e) e)
  if (inherits(baseline, "error")) stop("Could not read the fresh unpeeled output: ", conditionMessage(baseline))
  terminal_year <- suppressWarnings(as.integer(baseline$endyr %||% NA_integer_))
  if (is.na(terminal_year)) stop("Could not establish the fitted terminal year from the fresh output.")
  started <- Sys.time()
  if (!isTRUE(resume_existing)) {
    base_dir <- file.path(retrospective_dir, "retro0")
    dir.create(base_dir, recursive = TRUE, showWarnings = FALSE)
    base_files <- list.files(assessment_dir, full.names = TRUE, recursive = FALSE)
    base_files <- base_files[file.info(base_files)$isdir %in% FALSE]
    base_files <- base_files[basename(base_files) %in% c("Report.sso", "CompReport.sso",
      "Forecast-report.sso", "warning.sso", "warning.sso_old", "ss3.log", "ss3.std",
      "ss3.par", "ss_summary.sso", "covar.sso", "derived_posteriors.sso",
      "stockpilot-execution-console.txt")]
    file.copy(base_files, base_dir, overwrite = TRUE)
    prior_plan <- future::plan()
    on.exit(future::plan(prior_plan), add = TRUE)
    if (workers == 1L) future::plan(future::sequential) else
      future::plan(future::multisession, workers = workers)
    if (peels > 0L) {
      years <- -seq_len(peels)
      r4ss::retro(dir = assessment_dir, newsubdir = basename(retrospective_dir),
        subdirstart = "retro", years = years, overwrite = TRUE,
        exe = basename(executable), verbose = verbose)
    }
  }
  ended <- Sys.time()
  expected <- stats::setNames(terminal_year - c(0L, seq_len(peels)),
    c("retro0", if (peels) paste0("retro-", seq_len(peels))))
  dirs <- file.path(retrospective_dir, names(expected))
  checks <- lapply(seq_along(dirs), function(i) {
    path <- dirs[[i]]
    parsed <- tryCatch(r4ss::SS_output(path, verbose = FALSE, printstats = FALSE),
      error = function(e) e)
    actual <- if (inherits(parsed, "error")) NA_integer_ else
      suppressWarnings(as.integer(parsed$Retro_year %||% NA_integer_))
    report <- file.path(path, "Report.sso")
    data.frame(retrospective = names(expected)[[i]], path = path,
      expected_terminal_year = unname(expected[[i]]), actual_terminal_year = actual,
      report_start_year = if (inherits(parsed, "error")) NA_integer_ else parsed$startyr,
      full_model_end_year = if (inherits(parsed, "error")) NA_integer_ else parsed$endyr,
      ss3_version = if (inherits(parsed, "error")) NA_character_ else
        sub(";.*$", "", as.character(parsed$SS_version[[1L]])),
      report_present = file.exists(report) && file.info(report)$size > 1024L,
      readable = !inherits(parsed, "error"), error = if (inherits(parsed, "error"))
        conditionMessage(parsed) else "", stringsAsFactors = FALSE)
  })
  validation <- do.call(rbind, checks)
  validation$valid <- validation$report_present & validation$readable &
    validation$actual_terminal_year == validation$expected_terminal_year &
    validation$report_start_year == baseline$startyr &
    validation$full_model_end_year == baseline$endyr &
    validation$ss3_version == sub(";.*$", "", as.character(baseline$SS_version[[1L]]))
  if (exists("ss3_validate_retrospective_set", mode = "function", inherits = TRUE)) {
    established <- get("ss3_validate_retrospective_set", mode = "function", inherits = TRUE)(
      reports = lapply(dirs, function(path) tryCatch(r4ss::SS_output(path,
        verbose = FALSE, printstats = FALSE), error = function(e) NULL)) |>
        stats::setNames(names(expected)),
      expected_years = expected, expected_start_year = baseline$startyr,
      expected_end_year = baseline$endyr,
      reference_version = sub(";.*$", "", as.character(baseline$SS_version[[1L]])))
    validation$established_status <- established$status
    validation$established_reason <- established$reason
    validation$valid <- validation$valid & established$status == "available"
  }
  utils::write.csv(validation, file.path(retrospective_dir,
    "retrospective-execution-validation.csv"), row.names = FALSE, na = "")
  if (any(!validation$valid)) stop("One or more fresh retrospective outputs failed terminal-year/completeness validation; see retrospective-execution-validation.csv.")
  list(path = retrospective_dir, peels = peels, workers = workers,
    expected_terminal_years = expected, validation = validation,
    started = started, ended = ended,
    elapsed_seconds = as.numeric(difftime(ended, started, units = "secs")),
    reused = isTRUE(resume_existing))
}
