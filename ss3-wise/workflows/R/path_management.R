# Shared path handling for generated artifacts on Windows and other platforms.
# Windows output paths stay below a conservative 240-character budget so that
# PNG devices, Quarto, and PowerShell behave consistently without registry changes.

ss3_path_character_count <- function(path) {
  if (!length(path)) return(integer())
  nchar(gsub("\\\\", "/", as.character(path)), type = "chars")
}

ss3_path_is_safe <- function(path, max_characters = 240L) {
  if (!identical(.Platform$OS.type, "windows")) return(rep(TRUE, length(path)))
  ss3_path_character_count(path) <= as.integer(max_characters)
}

ss3_assert_safe_path <- function(path, label = "Output path", max_characters = 240L) {
  unsafe <- !ss3_path_is_safe(path, max_characters)
  if (any(unsafe)) {
    stop(label, " exceeds the StockPilot Windows path budget (", max_characters,
      " characters): ", paste(path[unsafe], collapse = "; "),
      ". Choose a shorter final output directory.", call. = FALSE)
  }
  invisible(path)
}

ss3_managed_working_dir <- function(project_root, namespace, key,
                                    max_characters = 240L) {
  safe_piece <- function(x, limit = 16L) {
    x <- gsub("[^A-Za-z0-9-]+", "-", as.character(x))
    x <- gsub("-+", "-", x)
    substr(x, 1L, limit)
  }
  path <- file.path(project_root, ".sp", safe_piece(namespace), safe_piece(key))
  ss3_assert_safe_path(path, "Managed working directory", max_characters)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(path)) stop("Could not create managed working directory: ", path, call. = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

ss3_assert_output_root_budget <- function(output_dir, reserve_characters = 80L,
                                          max_characters = 240L) {
  if (!identical(.Platform$OS.type, "windows")) return(invisible(output_dir))
  root_chars <- ss3_path_character_count(normalizePath(output_dir,
    winslash = "/", mustWork = FALSE))
  if (root_chars + as.integer(reserve_characters) > as.integer(max_characters)) {
    stop("Output directory leaves too little room for generated artifacts under the StockPilot Windows path budget. ",
      "Choose a shorter final output directory; no registry changes are required.", call. = FALSE)
  }
  invisible(output_dir)
}

ss3_resolve_artifact_path <- function(directory, preferred_name, compact_name,
                                      max_characters = 240L) {
  preferred <- file.path(directory, preferred_name)
  if (all(ss3_path_is_safe(preferred, max_characters))) {
    return(list(path = preferred, requested_path = preferred,
      compacted = FALSE, max_characters = max_characters))
  }
  compact <- file.path(directory, compact_name)
  ss3_assert_safe_path(compact, "Compact final artifact path", max_characters)
  list(path = compact, requested_path = preferred,
    compacted = TRUE, max_characters = max_characters)
}

ss3_short_staging_dir <- function(prefix = "sp-", parent = tempdir(),
                                  max_characters = 240L) {
  path <- tempfile(prefix, tmpdir = parent)
  ss3_assert_safe_path(path, "Temporary staging directory", max_characters)
  if (!dir.create(path, recursive = TRUE, showWarnings = FALSE)) {
    stop("Could not create temporary staging directory: ", path, call. = FALSE)
  }
  path
}

ss3_compact_asset_path <- function(directory, prefix, index, extension = ".png",
                                   max_characters = 240L) {
  name <- paste0(prefix, sprintf("%02d", as.integer(index)), extension)
  path <- file.path(directory, name)
  ss3_assert_safe_path(path, "Generated asset path", max_characters)
  path
}
