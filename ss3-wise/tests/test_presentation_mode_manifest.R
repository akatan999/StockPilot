args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: Rscript test_presentation_mode_manifest.R <mode-output-dir> <custom-output-dir>")
standard_dir <- args[[1L]]
custom_dir <- args[[2L]]
source("ss3-wise/presentation/validate_slide_manifest.R")
source("ss3-wise/workflows/R/cache.R")

check_mode <- function(path, mode) {
  inventory <- file.path(path, "hierarchical-slide-inventory.csv")
  selection <- file.path(path, "presentation-mode-selection.csv")
  html_path <- file.path(path, paste0(mode, ".html"))
  if (!file.exists(html_path)) {
    html_candidates <- list.files(path, pattern = "\\.html$", full.names = TRUE)
    if (length(html_candidates) != 1L)
      stop("Expected one rendered HTML deck in mode directory: ", path)
    html_path <- html_candidates[[1L]]
  }
  slide_inventory <- utils::read.csv(inventory, stringsAsFactors = FALSE, check.names = FALSE)
  selection_file <- file.path(path, "presentation-mode-selection.csv")
  availability_file <- file.path(path, "presentation-slide-availability.csv")
  selection <- if (file.exists(selection_file)) utils::read.csv(selection_file,
    stringsAsFactors = FALSE, check.names = FALSE) else data.frame()
  if (!file.exists(availability_file)) {
    candidates <- file.path(c(dirname(path), dirname(dirname(path))), "full", "presentation",
      "presentation-slide-availability.csv")
    found <- candidates[file.exists(candidates)]
    if (length(found)) availability_file <- found[[1L]]
  }
  availability <- if (file.exists(availability_file)) utils::read.csv(availability_file,
    stringsAsFactors = FALSE, check.names = FALSE) else data.frame()
  forecast_status <- if (is.data.frame(availability) && nrow(availability) &&
      all(c("component", "status") %in% names(availability))) {
    tolower(as.character(availability$status[availability$component == "forecast_module"]))
  } else character()
  forecast_requested <- length(forecast_status) == 1L && identical(forecast_status, "available")
  checked <- ss3_validate_slide_manifest(inventory_file = inventory,
    html_file = html_path,
    content_mode = mode, mode_selection_file = selection_file,
    forecast_requested = forecast_requested,
    availability_file = if (file.exists(availability_file)) availability_file else NULL,
    distribution_map_available = "stock-distribution" %in% slide_inventory$slide_id)
  if (!identical(attr(checked, "validation_status"), "passed"))
    stop(mode, " mode manifest did not pass.")
  checked
}
standard <- check_mode(standard_dir, "standard")
custom <- check_mode(custom_dir, "custom")

# Controlled negative: selected IDs and assembled IDs must agree exactly.
selection_path <- file.path(custom_dir, "presentation-mode-selection.csv")
original <- utils::read.csv(selection_path, stringsAsFactors = FALSE)
selected <- which(tolower(as.character(original$selected)) %in% c("true", "1"))
if (length(selected) < 2L) stop("Custom test fixture does not contain selected scientific content.")
original$selected[[selected[[2L]]]] <- FALSE
negative_path <- tempfile(fileext = ".csv")
utils::write.csv(original, negative_path, row.names = FALSE)
negative <- tryCatch(ss3_validate_slide_manifest(
  inventory_file = file.path(custom_dir, "hierarchical-slide-inventory.csv"),
  content_mode = "custom", mode_selection_file = negative_path), error = identity)
unlink(negative_path)
if (!inherits(negative, "error")) stop("Negative mode-manifest mismatch test did not fail.")

# Mode and selector changes must affect the whole-deck cache fingerprint.
root <- normalizePath(".", winslash = "/", mustWork = TRUE)
full <- ss3_presentation_cache_fingerprint("StockPilot", settings = list(content_mode = "full"),
  input_paths = character(), code_roots = c(presentation = file.path(root, "ss3-wise/presentation")))
standard_fp <- ss3_presentation_cache_fingerprint("StockPilot", settings = list(content_mode = "standard"),
  input_paths = character(), code_roots = c(presentation = file.path(root, "ss3-wise/presentation")))
custom_fp <- ss3_presentation_cache_fingerprint("StockPilot", settings = list(content_mode = "custom",
  custom_selection = list(slide_ids = "reference-point-kobe")), input_paths = character(),
  code_roots = c(presentation = file.path(root, "ss3-wise/presentation")))
if (length(unique(c(full$key, standard_fp$key, custom_fp$key))) != 3L)
  stop("Full, Standard, and Custom settings did not create distinct cache keys.")
cache_root <- tempfile("stockpilot-mode-cache-")
dir.create(cache_root)
on.exit(unlink(cache_root, recursive = TRUE), add = TRUE)
validation_file <- tempfile(fileext = ".csv")
utils::write.csv(data.frame(status = "passed"), validation_file, row.names = FALSE)
ss3_presentation_cache_store(cache_root, standard_fp,
  if (file.exists(file.path(standard_dir, "standard.html")))
    file.path(standard_dir, "standard.html") else
      list.files(standard_dir, pattern = "\\.html$", full.names = TRUE)[[1L]],
  file.path(standard_dir, "hierarchical-slide-inventory.csv"),
  validation_file, mode_selection = file.path(standard_dir,
    "presentation-mode-selection.csv"))
cache_hit <- ss3_presentation_cache_lookup(cache_root, standard_fp)
cache_miss <- ss3_presentation_cache_lookup(cache_root, custom_fp)
if (!identical(cache_hit$status, "hit") || !identical(cache_miss$status, "miss"))
  stop("Mode cache hit or cross-mode invalidation test failed.")
unlink(validation_file)

cat("PASS: Standard and Custom mode manifests match their slide inventories.\n")
cat("PASS: a deliberately mismatched mode manifest is rejected.\n")
cat("PASS: content mode and Custom selection invalidate the presentation cache.\n")
cat("PASS: cache reuses its own mode and rejects a different mode key.\n")
