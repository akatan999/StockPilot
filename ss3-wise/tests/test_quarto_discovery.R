source("ss3-wise/workflows/R/quarto_discovery.R")

# The resolver can be sourced without Quarto and reports a clean optional miss.
resolved_optional <- ss3_resolve_quarto_path(required = FALSE, verify = TRUE)
stopifnot(is.null(resolved_optional) || (length(resolved_optional) == 1L &&
  file.exists(resolved_optional)))

# Explicit executable paths are accepted when present, without embedding a
# workstation-specific path in the production resolver.
tmp <- tempfile("quarto-resolver-test-")
dir.create(tmp)
exe <- file.path(tmp, if (.Platform$OS.type == "windows") "quarto.exe" else "quarto")
invisible(file.create(exe))
resolved_explicit <- ss3_resolve_quarto_path(exe, required = TRUE, verify = FALSE)
stopifnot(identical(as.character(resolved_explicit), normalizePath(exe,
  winslash = "/", mustWork = TRUE)))
stopifnot(identical(attr(resolved_explicit, "quarto_source"), "explicit configuration"))
unlink(tmp, recursive = TRUE)
cat("Quarto discovery checks passed; current execution environment Quarto status: ",
  if (is.null(resolved_optional)) "unavailable" else "available", "\n", sep = "")
