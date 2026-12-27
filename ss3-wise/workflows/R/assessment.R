# Generic discovery, inventory, provenance, and saved-report readers for SS3.

ss3_sha256_file <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  toupper(gsub(":", "", as.character(openssl::sha256(con)), fixed = TRUE))
}

ss3_discover <- function(path, recursive = TRUE) {
  stopifnot(length(path) == 1L, dir.exists(path))
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  dirs <- if (recursive) list.dirs(root, recursive = TRUE, full.names = TRUE) else root
  dirs <- unique(c(root, dirs))

  rows <- lapply(dirs, function(dir) {
    files <- list.files(dir, all.files = FALSE, recursive = FALSE)
    has_report <- "Report.sso" %in% files
    has_input <- any(grepl("^(starter\\.ss|.*\\.(ctl|dat))$", files, ignore.case = TRUE))
    if (!has_report && !has_input) return(NULL)
    data.frame(
      model_dir = normalizePath(dir, winslash = "/", mustWork = TRUE),
      has_report = has_report,
      has_input = has_input,
      status = if (has_report) "saved-output-candidate" else "input-only-candidate",
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(data.frame(model_dir = character(), has_report = logical(),
                                       has_input = logical(), status = character()))
  out <- do.call(rbind, rows)
  out[order(out$model_dir), , drop = FALSE]
}

ss3_inventory <- function(model_dir, recursive = TRUE) {
  stopifnot(length(model_dir) == 1L, dir.exists(model_dir))
  root <- normalizePath(model_dir, winslash = "/", mustWork = TRUE)
  paths <- list.files(root, all.files = TRUE, recursive = recursive, full.names = TRUE)
  paths <- paths[file.info(paths)$isdir %in% FALSE]
  if (!length(paths)) {
    return(data.frame(relative_path = character(), role = character(), size_bytes = numeric(),
                      last_write_utc = character(), sha256 = character()))
  }
  if (!requireNamespace("openssl", quietly = TRUE)) {
    stop("The openssl package is required for SHA-256 provenance.", call. = FALSE)
  }
  relative <- substring(paths, nchar(root) + 2L)
  role <- ifelse(basename(paths) == "Report.sso", "saved-report",
      ifelse(grepl("^(ss3|ss)\\.log$", basename(paths), ignore.case = TRUE), "saved-log",
      ifelse(grepl("^(starter\\.ss|forecast\\.ss|.*\\.(ctl|dat))$", basename(paths),
                   ignore.case = TRUE), "input-or-control",
        ifelse(grepl("\\.sso$", paths, ignore.case = TRUE), "saved-output", "other"))))
  info <- file.info(paths)
  utc <- format(as.POSIXct(info$mtime, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  hashes <- vapply(paths, ss3_sha256_file, character(1))
  out <- data.frame(relative_path = relative, role = role, size_bytes = info$size,
                    last_write_utc = utc, sha256 = unname(hashes), stringsAsFactors = FALSE)
  out[order(out$relative_path), , drop = FALSE]
}

ss3_read_report_header <- function(report_file) {
  stopifnot(length(report_file) == 1L, file.exists(report_file))
  lines <- readLines(report_file, warn = FALSE, encoding = "UTF-8")
  get_value <- function(pattern, group = 1L) {
    hit <- grep(pattern, lines, perl = TRUE, value = TRUE)
    if (!length(hit)) return(NA_character_)
    match <- regexec(pattern, hit[[1L]], perl = TRUE)
    pieces <- regmatches(hit[[1L]], match)[[1L]]
    if (length(pieces) <= group) NA_character_ else trimws(pieces[[group + 1L]])
  }
  version <- grep("^#V", lines, value = TRUE)
  version <- if (length(version)) sub("^#V", "", version[[1L]]) else NA_character_
  data.frame(
    version_build = version,
    start_time = get_value("^StartTime:\\s*(.*)$"),
    end_time = get_value("^EndTime:\\s*(.*)$"),
    data_file = get_value("^Data_File:\\s*(.*)$"),
    control_file = get_value("^Control_File:\\s*(.*)$"),
    convergence_level = get_value("^Convergence_Level:\\s*([^ ]+)"),
    hessian_log_determinant = get_value("^Hessian:\\s*([-+0-9.eE]+)"),
    final_phase = get_value("^Final_phase:\\s*(\\d+)"),
    iterations = get_value("^N_iterations:\\s*(\\d+)"),
    objective = get_value("^total_LogL:\\s*([-+0-9.eE]+)"),
    stringsAsFactors = FALSE
  )
}

ss3_read_log_summary <- function(log_file) {
  if (!file.exists(log_file)) {
    return(data.frame(status = "missing-log", final_function_value = NA_character_,
                      final_gradient_magnitude = NA_character_, exit_code = NA_character_,
                      convergence_criterion = NA_character_, stringsAsFactors = FALSE))
  }
  lines <- readLines(log_file, warn = FALSE, encoding = "UTF-8")
  final_mark <- grep("final statistics", lines, ignore.case = TRUE)
  segment <- if (length(final_mark)) lines[seq.int(final_mark[[length(final_mark)]], length(lines))] else lines
  function_lines <- grep("^\\s*Function value", segment, value = TRUE, perl = TRUE)
  if (!length(function_lines)) {
    return(data.frame(status = "log-fields-unavailable", final_function_value = NA_character_,
                      final_gradient_magnitude = NA_character_, exit_code = NA_character_,
                      convergence_criterion = NA_character_, stringsAsFactors = FALSE))
  }
  line <- function_lines[[length(function_lines)]]
  match <- regexec("Function value\\s+([-+0-9.eE]+);\\s*maximum gradient component mag\\s+([-+0-9.eE]+)",
                   line, ignore.case = TRUE, perl = TRUE)
  parts <- regmatches(line, match)[[1L]]
  exit <- grep("Exit code\\s*=", segment, value = TRUE, ignore.case = TRUE)
  exit_parts <- if (length(exit)) regmatches(exit[[length(exit)]],
    regexec("Exit code\\s*=\\s*([-+0-9]+);\\s*converg criter\\s+([-+0-9.eE]+)",
            exit[[length(exit)]], ignore.case = TRUE, perl = TRUE))[[1L]] else character()
  data.frame(
    status = if (length(parts) >= 3L) "log-fields-read" else "log-fields-unavailable",
    final_function_value = if (length(parts) >= 3L) parts[[2L]] else NA_character_,
    final_gradient_magnitude = if (length(parts) >= 3L) parts[[3L]] else NA_character_,
    exit_code = if (length(exit_parts) >= 3L) exit_parts[[2L]] else NA_character_,
    convergence_criterion = if (length(exit_parts) >= 3L) exit_parts[[3L]] else NA_character_,
    stringsAsFactors = FALSE
  )
}

ss3_saved_log_path <- function(model_dir) {
  candidates <- file.path(model_dir, c("ss3.log", "ss.log"))
  found <- candidates[file.exists(candidates)]
  if (length(found)) found[[1L]] else candidates[[1L]]
}

ss3_read_saved_output <- function(model_dir, inventory_recursive = TRUE) {
  stopifnot(length(model_dir) == 1L, dir.exists(model_dir))
  report_file <- file.path(model_dir, "Report.sso")
  if (!file.exists(report_file)) stop("Report.sso is missing; no saved fit to read.", call. = FALSE)
  if (!requireNamespace("r4ss", quietly = TRUE)) stop("Package r4ss is required.", call. = FALSE)
  reader_messages <- character()
  reader_warnings <- character()
  report <- withCallingHandlers(
    r4ss::SS_output(dir = model_dir, verbose = FALSE),
    message = function(m) {
      reader_messages <<- c(reader_messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      reader_warnings <<- c(reader_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(
    model_dir = normalizePath(model_dir, winslash = "/", mustWork = TRUE),
    report_header = ss3_read_report_header(report_file),
    log_summary = ss3_read_log_summary(ss3_saved_log_path(model_dir)),
    parsed = report,
    # Multimodel callers hash the complete selected assessment set separately. Avoid
    # recursively hashing each model's retrospective tree a second time there.
    inventory = ss3_inventory(model_dir, recursive = inventory_recursive),
    reader_messages = reader_messages,
    reader_warnings = reader_warnings,
    status = "saved-output-read; input-output pairing not inferred"
  )
}

ss3_executable_provenance <- function(executable_file) {
  stopifnot(length(executable_file) == 1L, file.exists(executable_file))
  if (!requireNamespace("openssl", quietly = TRUE)) {
    stop("The openssl package is required for SHA-256 provenance.", call. = FALSE)
  }
  info <- file.info(executable_file)
  data.frame(
    path = normalizePath(executable_file, winslash = "/", mustWork = TRUE),
    size_bytes = info$size,
    last_write_utc = format(as.POSIXct(info$mtime, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    sha256 = ss3_sha256_file(executable_file),
    version_status = "not verified; executable was not run and embedded version is not read by this workflow",
    stringsAsFactors = FALSE
  )
}

ss3_convergence_summary <- function(saved_output) {
  if (!is.list(saved_output) || is.null(saved_output$parsed)) {
    stop("Pass the result of ss3_read_saved_output().", call. = FALSE)
  }
  h <- saved_output$report_header
  p <- saved_output$parsed
  text_value <- function(x) if (length(x)) as.character(x[[1L]]) else NA_character_
  numeric_value <- function(x) {
    if (!length(x)) return(NA_real_)
    suppressWarnings(as.numeric(x[[1L]]))
  }
  parsed_objective <- numeric_value(p$objective)
  if (!is.finite(parsed_objective)) parsed_objective <- numeric_value(h$objective)
  data.frame(
    metric = c("convergence_level", "hessian_log_determinant", "final_phase",
               "iterations", "objective"),
    report_text_value = vapply(
      c("convergence_level", "hessian_log_determinant", "final_phase", "iterations", "objective"),
      function(name) text_value(h[[name]]), character(1)),
    r4ss_parsed_value = c(numeric_value(p$maximum_gradient_component),
                          numeric_value(p$log_det_hessian), numeric_value(p$Final_phase),
                          numeric_value(p$N_iterations), parsed_objective),
    interpretation = "reported values only; no scientific pass/fail threshold applied",
    stringsAsFactors = FALSE
  )
}

ss3_version_check <- function(saved_output) {
  if (!is.list(saved_output) || is.null(saved_output$parsed)) {
    stop("Pass the result of ss3_read_saved_output().", call. = FALSE)
  }
  from_text <- sub(";.*$", "", saved_output$report_header$version_build)
  parsed <- sub(";.*$", "", saved_output$parsed$SS_version)
  status <- if (is.na(from_text) || is.na(parsed)) "missing-version-evidence" else
    if (identical(from_text, parsed)) "consistent" else "version-disagreement"
  data.frame(evidence = c("Report.sso header", "r4ss parsed SS_version"),
             reported_version = c(from_text, parsed), status = status,
             stringsAsFactors = FALSE)
}
