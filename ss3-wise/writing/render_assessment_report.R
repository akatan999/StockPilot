# Render standardized reports from a validated ss3-wise output bundle.
# This workflow reads the bundle only; it does not read model directories or execute SS3.

ss3_render_assessment_report <- function(data_file, output_dir, assessment_label = NULL,
                                         quarto_bin = NULL) {
  if (!file.exists(data_file)) stop("Validated output bundle not found: ", data_file)
  if (is.null(quarto_bin) || !nzchar(quarto_bin)) {
    quarto_bin <- Sys.getenv("QUARTO_PATH", unset = Sys.which("quarto"))
  }
  if (!nzchar(quarto_bin) || !file.exists(quarto_bin)) {
    stop("Quarto executable not found. Set QUARTO_PATH or pass quarto_bin.")
  }

  data_file <- normalizePath(data_file, winslash = "/", mustWork = TRUE)
  output_stem <- gsub("[^A-Za-z0-9_-]+", "_", basename(dirname(data_file)))
  if (!nzchar(output_stem)) stop("Could not derive a safe report filename from the bundle directory.")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
  template <- normalizePath(file.path("ss3-wise", "writing", "assessment-report.qmd"),
    winslash = "/", mustWork = TRUE)

  Sys.setenv(QUARTO_PATH = quarto_bin)
  r_bin <- R.home("bin")
  Sys.setenv(PATH = paste(r_bin, Sys.getenv("PATH"), sep = .Platform$path.sep))
  Sys.setenv(R_LIBS_USER = paste(.libPaths(), collapse = .Platform$path.sep))

  manifest <- data.frame(
    item = "validated_output_bundle",
    path = data_file,
    checksum = unname(tools::md5sum(data_file)),
    checksum_algorithm = "MD5",
    bytes = file.info(data_file)$size,
    status = "read_only_input",
    seconds = NA_real_,
    stringsAsFactors = FALSE
  )
  for (format in c("html", "docx")) {
    message("Rendering ", format, " from validated output bundle...")
    started <- proc.time()[["elapsed"]]
    quarto::quarto_render(
      input = template,
      output_format = format,
      output_file = paste0(output_stem, "_assessment_report.", format),
      execute_params = list(data_file = data_file, assessment_label = assessment_label),
      quarto_args = c("--output-dir", output_dir),
      quiet = FALSE
    )
    elapsed <- proc.time()[["elapsed"]] - started
    output_file <- file.path(output_dir, paste0(output_stem, "_assessment_report.", format))
    if (!file.exists(output_file)) stop("Quarto did not create ", output_file)
    manifest <- rbind(manifest, data.frame(
      item = paste0("report_", format),
      path = normalizePath(output_file, winslash = "/", mustWork = TRUE),
      checksum = unname(tools::md5sum(output_file)),
      checksum_algorithm = "MD5",
      bytes = file.info(output_file)$size,
      status = "rendered",
      seconds = elapsed,
      stringsAsFactors = FALSE
    ))
    message(format, " complete in ", round(elapsed, 1), " seconds: ", output_file)
  }

  manifest <- rbind(manifest, data.frame(
    item = c("R", "Quarto", "quarto_R_package"),
    path = c(R.version.string, as.character(quarto::quarto_version()),
      as.character(utils::packageVersion("quarto"))),
    checksum = "", checksum_algorithm = "", bytes = NA_real_, status = "render_environment", seconds = NA_real_,
    stringsAsFactors = FALSE
  ))
  utils::write.csv(manifest, file.path(output_dir, "phase7a-render-manifest.csv"),
    row.names = FALSE, na = "")
  invisible(manifest)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 2L || length(args) > 4L) {
    stop(paste(
      "Usage: Rscript ss3-wise/writing/render_assessment_report.R",
      "<validated-output-bundle.rds> <output-directory> [assessment-label] [quarto-executable]"
    ))
  }
  ss3_render_assessment_report(args[[1L]], args[[2L]],
    assessment_label = if (length(args) >= 3L) args[[3L]] else NULL,
    quarto_bin = if (length(args) == 4L) args[[4L]] else NULL)
}
