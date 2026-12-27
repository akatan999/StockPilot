# Read and status saved retrospective outputs without starting SS3.

ss3_validate_retrospective_set <- function(reports, expected_years, expected_start_year,
                                           expected_end_year, reference_version) {
  stopifnot(is.list(reports), length(expected_years) > 0L,
            !is.null(names(expected_years)), !anyDuplicated(names(expected_years)),
            all(is.finite(expected_years)))
  labels <- names(expected_years)
  required <- c("SS_version", "Retro_year", "startyr", "endyr", "timeseries",
                "parameters", "derived_quants")
  rows <- lapply(labels, function(label) {
    x <- reports[[label]]
    status <- "available"
    reason <- ""
    if (is.null(x)) {
      status <- "missing_report"
      reason <- "No parsed Report.sso is available for this expected peel."
    } else {
      missing <- setdiff(required, names(x))
      if (length(missing)) {
        status <- "incomplete_report"
        reason <- paste("Missing parsed fields:", paste(missing, collapse = ", "))
      } else {
        version <- sub(";.*$", "", as.character(x$SS_version[[1L]]))
        if (!identical(version, reference_version)) {
          status <- "version_mismatch"
          reason <- paste("Expected SS3", reference_version, "but read", version)
        } else if (!identical(as.integer(x$startyr), as.integer(expected_start_year)) ||
                   !identical(as.integer(x$endyr), as.integer(expected_end_year))) {
          status <- "assessment_period_mismatch"
          reason <- "The saved report start or full model end year differs from the reference."
        } else if (!identical(as.integer(x$Retro_year), as.integer(expected_years[[label]]))) {
          status <- "peel_year_mismatch"
          reason <- paste("Expected peel terminal year", expected_years[[label]],
                          "but read", x$Retro_year)
        } else {
          ts <- x$timeseries
          annual <- x$annual_time_series
          if (!is.data.frame(ts) || !all(c("Yr", "Era") %in% names(ts)) ||
              !is.data.frame(x$parameters) || !is.data.frame(x$derived_quants)) {
            status <- "incomplete_report"
            reason <- "A required saved time-series or parameter table is unavailable."
          } else {
            # Native r4ss::SS_output() exposes the annual records as `timeseries`;
            # `annual_time_series` is not present in every r4ss version. Prefer
            # the StockPilot-normalized table when available, otherwise validate
            # the native Yr/Era rows without inventing or recalculating values.
            years <- if (is.data.frame(annual) && all(c("year", "Era") %in% names(annual)))
              annual$year[annual$Era == "TIME"] else ts$Yr[ts$Era == "TIME"]
            required_years <- seq.int(expected_start_year, expected_years[[label]])
            if (!all(required_years %in% years)) {
              status <- "incomplete_time_series"
              reason <- "The annual TIME series does not cover every year through the peel terminal year."
            }
          }
        }
      }
    }
    x_version <- if (is.null(x$SS_version)) NA_character_ else
      sub(";.*$", "", as.character(x$SS_version[[1L]]))
    data.frame(
      peel = label,
      expected_retro_year = as.integer(expected_years[[label]]),
      observed_retro_year = if (is.null(x$Retro_year)) NA_integer_ else as.integer(x$Retro_year),
      report_start_year = if (is.null(x$startyr)) NA_integer_ else as.integer(x$startyr),
      report_end_year = if (is.null(x$endyr)) NA_integer_ else as.integer(x$endyr),
      ss3_version = x_version,
      time_rows = if (is.data.frame(x$timeseries)) nrow(x$timeseries) else NA_integer_,
      parameter_rows = if (is.data.frame(x$parameters)) nrow(x$parameters) else NA_integer_,
      derived_quantity_rows = if (is.data.frame(x$derived_quants)) nrow(x$derived_quants) else NA_integer_,
      status = status, reason = reason, stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

ss3_read_one_retrospective <- function(task) {
  messages <- warnings <- character()
  started <- proc.time()[["elapsed"]]
  report <- tryCatch(
    withCallingHandlers(
      r4ss::SS_output(dir = task$directory, verbose = FALSE),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      },
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  list(label = task$label,
    report = if (inherits(report, "error")) NULL else report,
    error = if (inherits(report, "error")) conditionMessage(report) else "",
    messages = messages, warnings = warnings,
    elapsed_seconds = unname(proc.time()[["elapsed"]] - started))
}

ss3_read_retrospective_set <- function(directories, expected_years, expected_start_year,
                                       expected_end_year, reference_version,
                                       progress = TRUE, workers = 1L) {
  if (!requireNamespace("r4ss", quietly = TRUE)) stop("Package r4ss is required.", call. = FALSE)
  stopifnot(!is.null(names(directories)), identical(names(directories), names(expected_years)))
  workers <- as.integer(workers)
  if (length(workers) != 1L || is.na(workers) || workers < 1L)
    stop("workers must be a positive integer.", call. = FALSE)
  reports <- setNames(vector("list", length(directories)), names(directories))
  read_errors <- character()
  messages <- list()
  warnings <- list()
  timings <- list()
  tasks <- lapply(names(directories), function(label) list(label = label,
    directory = unname(directories[[label]])))
  names(tasks) <- names(directories)
  present <- vapply(tasks, function(task) dir.exists(task$directory) &&
    file.exists(file.path(task$directory, "Report.sso")), logical(1))
  read_tasks <- tasks[present]
  missing_labels <- names(tasks)[!present]
  if (length(missing_labels)) for (label in missing_labels)
    read_errors[[label]] <- "missing_report"

  actual_workers <- min(workers, length(read_tasks))
  if (isTRUE(progress) && length(read_tasks)) cat("[read] reading ", length(read_tasks),
    " saved retrospective reports with ", actual_workers, " worker(s)\n", sep = "")
  if (length(read_tasks) && actual_workers > 1L) {
    cluster <- parallel::makeCluster(actual_workers)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    library_paths <- .libPaths()
    parallel::clusterCall(cluster, function(paths) { .libPaths(paths); TRUE }, library_paths)
    parallel::clusterExport(cluster, "ss3_read_one_retrospective",
      envir = environment())
    read_results <- parallel::parLapply(cluster, read_tasks,
      ss3_read_one_retrospective)
  } else {
    read_results <- lapply(read_tasks, ss3_read_one_retrospective)
  }
  for (result in read_results) {
    label <- result$label
    reports[[label]] <- result$report
    if (nzchar(result$error)) read_errors[[label]] <- result$error
    messages[[label]] <- result$messages
    warnings[[label]] <- result$warnings
    timings[[label]] <- data.frame(component = "retrospective_read", item = label,
      elapsed_seconds = result$elapsed_seconds,
      status = if (is.null(result$report)) "read_error" else "read",
      stringsAsFactors = FALSE)
    if (isTRUE(progress)) cat("[read] done retrospective ", label, " (",
      format(round(result$elapsed_seconds, 3), nsmall = 3), " s)\n", sep = "")
  }
  inventory <- ss3_validate_retrospective_set(
    reports, expected_years, expected_start_year, expected_end_year, reference_version
  )
  for (label in names(read_errors)) {
    inventory$status[inventory$peel == label] <- read_errors[[label]]
    inventory$reason[inventory$peel == label] <- if (identical(read_errors[[label]], "missing_report"))
      "Report.sso is missing." else read_errors[[label]]
  }
  list(reports = reports, inventory = inventory, messages = messages, warnings = warnings,
       timings = if (length(timings)) do.call(rbind, timings) else data.frame())
}

# Keep unavailable data, calculation errors, and successful results distinct.
ss3_capture_diagnostic <- function(expr, supported = TRUE, unavailable_reason = NULL) {
  if (!isTRUE(supported)) {
    return(list(status = "unavailable", value = NULL, reason = unavailable_reason,
                warnings = character()))
  }
  call <- substitute(expr)
  warnings <- character()
  value <- tryCatch(
    withCallingHandlers(eval(call, envir = parent.frame()), warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) e
  )
  if (inherits(value, "error")) {
    return(list(status = "calculation_error", value = NULL,
                reason = conditionMessage(value), warnings = warnings))
  }
  if (is.null(value)) {
    return(list(status = "unavailable", value = NULL,
                reason = "The diagnostic function returned NULL.", warnings = warnings))
  }
  list(status = "available", value = value, reason = "", warnings = warnings)
}
