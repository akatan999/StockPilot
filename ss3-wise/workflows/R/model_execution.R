# Isolated Stock Synthesis execution. This module stages input files and a
# selected executable, invokes the installed r4ss runner, and never modifies
# the source assessment directory.

ss3_execution_sha256 <- function(paths) {
  paths <- paths[file.exists(paths) & !dir.exists(paths)]
  if (!length(paths)) return(data.frame(path = character(), sha256 = character()))
  if (!exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE))
    stop("This R installation does not provide tools::sha256sum; refusing to record an unverified hash.")
  hashes <- tools::sha256sum(paths)
  data.frame(path = normalizePath(paths, winslash = "/", mustWork = TRUE),
    sha256 = unname(as.character(hashes)), stringsAsFactors = FALSE)
}

ss3_validate_execution_inputs <- function(assessment_dir) {
  if (!dir.exists(assessment_dir)) stop("Assessment directory not found: ", assessment_dir)
  assessment_dir <- normalizePath(assessment_dir, winslash = "/", mustWork = TRUE)
  starter <- file.path(assessment_dir, "starter.ss")
  if (!file.exists(starter)) stop("Required SS3 input is missing: starter.ss")
  starter_info <- r4ss::SS_readstarter(file = starter)
  dat <- as.character(starter_info$datfile %||% "")
  ctl <- as.character(starter_info$ctlfile %||% "")
  named <- c(dat, ctl)
  if (length(named) != 2L || any(!nzchar(named) | named %in% c(".", "..") |
      grepl("[/\\\\:]", named)))
    stop("Stage a self-contained model with local data and control filenames in starter.ss.")
  use_par <- as.integer(starter_info$init_values_src)
  if (length(use_par) != 1L || !use_par %in% 0:1)
    stop("Unrecognized starter parameter initialization setting.")
  required <- file.path(assessment_dir, c("starter.ss", named, "forecast.ss",
    if (use_par == 1L) "ss3.par"))
  # In the supported 3.30 control format the first value selects empirical weight at age.
  control <- file.path(assessment_dir, ctl)
  if (file.exists(control) && !dir.exists(control)) {
    lines <- trimws(sub("#.*$", "", readLines(control, warn = FALSE)))
    first <- lines[nzchar(lines)][1L]
    if (isTRUE(grepl("^1([[:space:]]|$)", first)))
      required <- c(required, file.path(assessment_dir, "wtatage.ss"))
  }
  optional_names <- c("wtatage.ss", "tagyears.ss", "tagloss.ss",
    "ageerr.ss", "ss3.ctl", "ss3.dat")
  optional <- file.path(assessment_dir, optional_names)
  required <- unique(required[nzchar(required)])
  missing <- required[!file.exists(required) | dir.exists(required) | file.size(required) == 0]
  if (length(missing)) stop("Required SS3 input file(s) are missing: ",
    paste(basename(missing), collapse = ", "))
  inputs <- unique(c(required, optional[file.exists(optional)]))
  list(directory = assessment_dir, starter = starter, data = file.path(assessment_dir, dat),
    control = control, input_files = inputs, copy_par = use_par == 1L)
}

`%||%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[[1L]])) y else x

ss3_stage_assessment <- function(assessment_dir, working_dir, executable,
                                 overwrite = FALSE) {
  if (!is.character(executable) || length(executable) != 1L || !file.exists(executable))
    stop("A configured SS3 executable file is required.")
  executable <- normalizePath(executable, winslash = "/", mustWork = TRUE)
  inputs <- ss3_validate_execution_inputs(assessment_dir)
  source_key <- tolower(sub("/$", "", inputs$directory))
  stage_key <- tolower(sub("/$", "", normalizePath(working_dir, winslash = "/", mustWork = FALSE)))
  if (grepl("(^|/)[.][.](/|$)", chartr("\\", "/", working_dir)) ||
      identical(stage_key, source_key) || startsWith(stage_key, paste0(source_key, "/")))
    stop("Execution stage must be outside the source assessment directory.")
  if (dir.exists(working_dir) && length(list.files(working_dir, all.files = TRUE,
      no.. = TRUE)) && !isTRUE(overwrite)) stop("Execution stage is not empty: ", working_dir)
  dir.create(working_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(working_dir)) stop("Could not create execution stage: ", working_dir)
  r4ss::copy_SS_inputs(dir.old = inputs$directory, dir.new = working_dir,
    create.dir = TRUE, overwrite = TRUE, recursive = FALSE, use_ss_new = FALSE,
    copy_exe = FALSE, copy_par = inputs$copy_par, verbose = FALSE)
  expected <- file.path(working_dir, basename(inputs$input_files))
  absent <- !file.exists(expected)
  if (any(absent) && !all(file.copy(inputs$input_files[absent], expected[absent])))
    stop("Could not stage all model-specific inputs.")
  if (!identical(ss3_execution_sha256(inputs$input_files)$sha256,
                 ss3_execution_sha256(expected)$sha256))
    stop("Staged input hashes differ from the originals. Execution cancelled.")
  staged_executable <- file.path(working_dir, "ss3.exe")
  if (file.exists(staged_executable) && !isTRUE(overwrite))
    stop("A staged executable already exists; refusing to overwrite it.")
  if (!file.copy(executable, staged_executable, overwrite = TRUE))
    stop("Could not stage the configured SS3 executable.")
  staged_inputs <- list.files(working_dir, full.names = TRUE, recursive = FALSE)
  staged_inputs <- staged_inputs[basename(staged_inputs) != "ss3.exe"]
  list(source = inputs, working_dir = normalizePath(working_dir, winslash = "/"),
    executable = staged_executable, staged_files = staged_inputs,
    hashes = ss3_execution_sha256(c(staged_inputs, staged_executable)))
}

ss3_run_model <- function(assessment_dir, working_dir, executable,
                          overwrite = FALSE, verbose = FALSE) {
  stage <- ss3_stage_assessment(assessment_dir, working_dir, executable, overwrite)
  utils::write.csv(stage$hashes, file.path(stage$working_dir, "staged-inputs.csv"), row.names = FALSE)
  started <- Sys.time()
  run_error <- NULL
  tryCatch(r4ss::run(dir = stage$working_dir, exe = basename(stage$executable),
    skipfinished = FALSE, show_in_console = FALSE,
    console_output_file = "stockpilot-execution-console.txt", verbose = verbose),
    error = function(e) { run_error <<- conditionMessage(e); NULL })
  ended <- Sys.time()
  report_path <- file.path(stage$working_dir, "Report.sso")
  log_path <- file.path(stage$working_dir, "ss3.log")
  if (!file.exists(report_path) || file.info(report_path)$size <= 1024L) {
    stop("Fresh SS3 execution did not produce a readable-size Report.sso. ",
      if (!is.null(run_error)) paste("r4ss error:", run_error) else "No saved-output fallback was used.")
  }
  parsed <- tryCatch(r4ss::SS_read(dir = stage$working_dir, verbose = FALSE),
    error = function(e) e)
  if (inherits(parsed, "error") || is.null(parsed))
    stop("Fresh SS3 output could not be read: ", if (inherits(parsed, "error"))
      conditionMessage(parsed) else "SS_read returned NULL.")
  header <- tryCatch(ss3_read_report_header(report_path), error = function(e) NULL)
  log_summary <- if (exists("ss3_read_log_summary", mode = "function", inherits = TRUE))
    ss3_read_log_summary(log_path) else data.frame()
  objective <- if (nrow(log_summary) && is.finite(suppressWarnings(as.numeric(
      log_summary$final_function_value[[1L]]))))
    as.numeric(log_summary$final_function_value[[1L]]) else
      suppressWarnings(as.numeric(header$objective[[1L]] %||% NA_real_))
  result <- list(stage = stage, started = started, ended = ended,
    elapsed_seconds = as.numeric(difftime(ended, started, units = "secs")),
    run_error = run_error, report = report_path, log = log_path,
    report_header = header, log_summary = log_summary, parsed = parsed, objective = objective,
    output_readable = TRUE)
  saveRDS(result[c("started", "ended", "elapsed_seconds", "run_error",
    "report", "log", "report_header", "log_summary", "objective", "output_readable")],
    file.path(stage$working_dir, "stockpilot-execution-result.rds"))
  result
}
