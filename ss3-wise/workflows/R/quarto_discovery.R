# Resolve Quarto from explicit configuration, the standard environment/PATH, or
# the installed R quarto package. No workstation-specific executable path is
# embedded in the framework.
ss3_resolve_quarto_path <- function(configured_path = NULL, required = TRUE,
                                    verify = TRUE) {
  candidates <- list()
  add <- function(label, value) {
    if (length(value) == 1L && !is.na(value) && nzchar(trimws(as.character(value))))
      candidates[[length(candidates) + 1L]] <<- list(label = label,
        path = trimws(as.character(value)))
  }
  add("explicit configuration", configured_path)
  add("QUARTO_PATH", Sys.getenv("QUARTO_PATH", unset = ""))
  path_hit <- Sys.which("quarto")
  add("system PATH", unname(path_hit))
  if (requireNamespace("quarto", quietly = TRUE)) {
    package_path <- tryCatch(quarto::quarto_path(), error = function(e) "")
    add("R quarto package", package_path)
  }
  tried <- character()
  for (candidate in candidates) {
    path <- candidate$path
    tried <- c(tried, paste0(candidate$label, " = ", path))
    if (dir.exists(path)) {
      exe <- if (.Platform$OS.type == "windows") "quarto.exe" else "quarto"
      path <- file.path(path, exe)
    }
    if (!file.exists(path) || dir.exists(path)) next
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    version <- NA_character_
    if (isTRUE(verify)) {
      output <- tryCatch(system2(path, "--version", stdout = TRUE, stderr = TRUE),
        error = function(e) structure(conditionMessage(e), status = 127L))
      status <- attr(output, "status")
      if (is.null(status)) status <- 0L
      version <- trimws(paste(as.character(output), collapse = " "))
      if (!identical(as.integer(status), 0L) || !nzchar(version)) next
    }
    attr(path, "quarto_version") <- version
    attr(path, "quarto_source") <- candidate$label
    return(path)
  }
  if (!isTRUE(required)) return(NULL)
  detail <- if (length(tried)) paste(tried, collapse = "\n") else "no candidate paths were returned"
  stop("Quarto executable not found or not runnable. Configure presentation$quarto_bin, set QUARTO_PATH, add Quarto to PATH, or use the installed R quarto package. Checked:\n", detail)
}
