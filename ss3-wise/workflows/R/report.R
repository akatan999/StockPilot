# Deterministic file-based report from saved outputs; never invokes the SS3 executable.

ss3_write_report <- function(saved_output, output_dir, include_source_path = FALSE) {
  if (!is.list(saved_output) || is.null(saved_output$parsed)) {
    stop("Pass the result of ss3_read_saved_output().", call. = FALSE)
  }
  model_dir <- normalizePath(saved_output$model_dir, winslash = "/", mustWork = TRUE)
  out <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  if (identical(out, model_dir) || startsWith(out, paste0(model_dir, "/"))) {
    stop("Report output must be outside the assessment directory.", call. = FALSE)
  }
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(out)) stop("Could not create report output directory.", call. = FALSE)

  trajectories <- ss3_extract_trajectories(saved_output)
  convergence <- ss3_convergence_summary(saved_output)
  version_check <- ss3_version_check(saved_output)
  trajectory_notes <- attr(trajectories, "reader_notes")
  write.csv(saved_output$inventory, file.path(out, "file-inventory.csv"), row.names = FALSE,
            na = "")
  write.csv(trajectories, file.path(out, "population-trajectories.csv"), row.names = FALSE,
            na = "")
  write.csv(saved_output$report_header, file.path(out, "saved-report-header.csv"), row.names = FALSE,
            na = "")
  write.csv(saved_output$log_summary, file.path(out, "log-convergence.csv"), row.names = FALSE,
            na = "")
  write.csv(convergence, file.path(out, "convergence-summary.csv"), row.names = FALSE,
            na = "")
  write.csv(version_check, file.path(out, "version-check.csv"), row.names = FALSE,
            na = "")

  pkgs <- c("r4ss", "ss3diags2", "ss3diags", "FLCore", "ggplot2", "rmarkdown", "knitr",
            "quarto", "openssl")
  versions <- vapply(pkgs, function(pkg) {
    if (requireNamespace(pkg, quietly = TRUE)) utils::packageDescription(pkg)$Version else "not installed"
  }, character(1))
  package_provenance <- do.call(rbind, lapply(pkgs, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      return(data.frame(package = pkg, version = "not installed", remote_repo = "",
                        remote_ref = "", remote_sha = "", built = "", stringsAsFactors = FALSE))
    }
    d <- utils::packageDescription(pkg)
      data.frame(package = pkg, version = utils::packageDescription(pkg)$Version,
               remote_repo = if (is.null(d$RemoteRepo)) "" else d$RemoteRepo,
               remote_ref = if (is.null(d$RemoteRef)) "" else d$RemoteRef,
               remote_sha = if (is.null(d$RemoteSha)) "" else d$RemoteSha,
               built = if (is.null(d$Built)) "" else d$Built, stringsAsFactors = FALSE)
  }))
  write.csv(package_provenance, file.path(out, "package-provenance.csv"), row.names = FALSE,
            na = "")
  if (length(saved_output$parsed$warnings)) {
    write.csv(data.frame(warning = saved_output$parsed$warnings, stringsAsFactors = FALSE),
              file.path(out, "saved-model-warnings.csv"), row.names = FALSE)
  }
  reader_notes <- c(
    if (length(saved_output$reader_messages)) paste0("message: ", saved_output$reader_messages),
    if (length(saved_output$reader_warnings)) paste0("warning: ", saved_output$reader_warnings),
    if (length(trajectory_notes)) paste0("trajectory message: ", trajectory_notes)
  )
  if (length(reader_notes)) {
    write.csv(data.frame(note = reader_notes, stringsAsFactors = FALSE),
              file.path(out, "reader-notes.csv"), row.names = FALSE)
  }
  display_source <- if (isTRUE(include_source_path)) model_dir else basename(model_dir)
  report <- c(
    "# Saved SS3 assessment report", "",
    paste0("- Assessment source: `", display_source, "`"),
    paste0("- Read status: ", saved_output$status),
    paste0("- SS version/build: ", saved_output$report_header$version_build),
    paste0("- Output-reader version consistency: ", version_check$status[[1L]]),
    paste0("- Internal run time: ", saved_output$report_header$start_time, " to ",
           saved_output$report_header$end_time),
    paste0("- Convergence level (reported): ", saved_output$report_header$convergence_level),
    paste0("- Final phase / iterations: ", saved_output$report_header$final_phase, " / ",
           saved_output$report_header$iterations),
    paste0("- Objective / Hessian log determinant: ", saved_output$report_header$objective, " / ",
           saved_output$report_header$hessian_log_determinant),
    paste0("- Log final objective / gradient / exit code: ",
           saved_output$log_summary$final_function_value, " / ",
           saved_output$log_summary$final_gradient_magnitude, " / ",
           saved_output$log_summary$exit_code),
    "- No scientific pass/fail threshold is applied.",
    "- Input/output pairing is not inferred from filenames or modification times.",
    paste0("- Saved model warnings: ", length(saved_output$parsed$warnings)),
    paste0("- Reader messages/warnings: ", length(reader_notes)),
    "", "## Software", "",
    paste0("- R: ", getRversion()),
    paste0("- ", names(versions), ": ", unname(versions)),
    "", "## Files", "",
    "See `file-inventory.csv` for relative paths, roles, size, last-write time, and SHA-256.",
    "See `package-provenance.csv` for installed versions and recorded source revisions.",
    "See `reader-notes.csv` for parser notices, including ambiguous input/output choices.",
    "See `convergence-summary.csv` for report text and r4ss-parsed fields.",
    "See `log-convergence.csv` for the saved optimizer log's final values and criterion.",
    "See `version-check.csv` for saved header/parser version agreement.",
    "See `population-trajectories.csv` for year-labelled saved-output trajectories.",
    "Units are copied from FLCore; NA means the source object did not provide a unit.",
    "Missing values remain missing; no interpolation or zero-fill is performed."
  )
  writeLines(report, file.path(out, "assessment-report.md"), useBytes = TRUE)
  invisible(normalizePath(out, winslash = "/", mustWork = TRUE))
}
