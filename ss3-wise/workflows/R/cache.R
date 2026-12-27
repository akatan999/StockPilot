# Small persistent cache for components derived from saved SS3 outputs.
ss3_cache_hash <- function(path) unname(tools::md5sum(path))

ss3_cache_fingerprint <- function(input_dir, configuration = list(), code_files = character(),
                                  packages = c("r4ss", "ss3diags2", "ss3diags", "ggplot2")) {
  if (!dir.exists(input_dir)) stop("Input directory not found: ", input_dir)
  root <- normalizePath(input_dir, winslash = "/", mustWork = TRUE)
  paths <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = FALSE)
  paths <- paths[!file.info(paths)$isdir]
  if (!length(paths)) stop("No input files were found for cache fingerprinting.")
  info <- file.info(paths)
  files <- data.frame(path = substring(normalizePath(paths, winslash = "/"), nchar(root) + 2L),
    size = info$size,
    mtime_utc = format(as.POSIXct(info$mtime, tz = "UTC"), "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"),
    checksum = vapply(paths, ss3_cache_hash, character(1)), stringsAsFactors = FALSE)
  files <- files[order(files$path), , drop = FALSE]
  code_files <- code_files[file.exists(code_files)]
  code <- if (length(code_files)) data.frame(path = normalizePath(code_files, winslash = "/"),
    checksum = vapply(code_files, ss3_cache_hash, character(1)), stringsAsFactors = FALSE) else data.frame()
  package_versions <- vapply(packages, function(p) {
    if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "unavailable"
  }, character(1))
  payload <- list(files = files, code = code, configuration = configuration,
    R = as.character(getRversion()), packages = package_versions)
  serialized <- tempfile(fileext = ".rds")
  on.exit(unlink(serialized), add = TRUE)
  writeBin(serialize(payload, NULL, version = 3L), serialized)
  key <- ss3_cache_hash(serialized)
  list(key = key, metadata = payload)
}

ss3_cache_get_or_compute <- function(cache_dir, component, fingerprint, compute, force = FALSE) {
  stopifnot(is.function(compute), length(component) == 1L, nzchar(component))
  component_dir <- file.path(cache_dir, component)
  dir.create(component_dir, recursive = TRUE, showWarnings = FALSE)
  cache_file <- file.path(component_dir, paste0(fingerprint$key, ".rds"))
  if (!isTRUE(force) && file.exists(cache_file)) {
    object <- tryCatch(readRDS(cache_file), error = function(e) NULL)
    if (is.list(object) && identical(object$key, fingerprint$key)) {
      return(list(value = object$value, status = "reused", cache_file = cache_file,
        fingerprint = fingerprint$key))
    }
  }
  value <- compute()
  object <- list(key = fingerprint$key, created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    value = value, fingerprint = fingerprint$metadata)
  tmp <- tempfile(pattern = paste0(component, "-"), tmpdir = component_dir, fileext = ".rds")
  saveRDS(object, tmp, version = 3L)
  if (!file.copy(tmp, cache_file, overwrite = TRUE)) stop("Could not store cache component: ", component)
  unlink(tmp)
  list(value = value, status = "calculated", cache_file = cache_file,
    fingerprint = fingerprint$key)
}

# Fingerprint every input that can change the rendered hierarchical deck. Paths
# select files but are not part of the key, so identical content can be reused
# across isolated output stages. Assessment identity remains an explicit key
# field to prevent cross-stock reuse.
ss3_presentation_cache_fingerprint <- function(assessment_id, settings, input_paths,
    code_roots, packages = c("r4ss", "ss3diags2", "ggplot2", "dplyr", "knitr"),
    quarto_version = NA_character_) {
  file_hash <- function(path) unname(tools::md5sum(path))
  inventory <- list()
  add_path <- function(label, path, source_kind) {
    if (is.na(path) || !nzchar(path)) {
      inventory[[length(inventory) + 1L]] <<- data.frame(label = label,
        relative_path = "<not-supplied>", size = NA_real_, hash = "",
        source = source_kind, stringsAsFactors = FALSE)
      return(invisible(NULL))
    }
    if (dir.exists(path)) {
      root <- normalizePath(path, winslash = "/", mustWork = TRUE)
      candidates <- list.files(root, recursive = TRUE, full.names = TRUE,
        all.files = FALSE, include.dirs = FALSE)
      candidates <- candidates[!file.info(candidates)$isdir]
      rel_all <- substring(normalizePath(candidates, winslash = "/"), nchar(root) + 2L)
      # Ignore tool-generated staging/cache directories. The rendered deck and
      # its validation artifacts are cached separately and are not source inputs.
      keep <- !grepl("(^|/)(\\.quarto|_freeze|cache|[.]sp|output|outputs|rendered)(/|$)",
        rel_all, ignore.case = TRUE)
      candidates <- candidates[keep]
      rel_all <- rel_all[keep]
      ext <- tolower(tools::file_ext(candidates))
      if (identical(source_kind, "asset-directory")) {
        candidates <- candidates[ext %in% c("png", "jpg", "jpeg", "svg", "gif", "webp", "woff", "woff2", "ttf", "otf", "css", "js", "html")]
      } else {
        # A parsed assessment bundle is the authoritative fingerprint for saved
        # scientific outputs. Hash raw assessment inputs separately, while
        # avoiding large duplicated SS3 covariance/report products. Forecast,
        # diagnostic, and regime directories are limited to artifacts consumed
        # by reporting; executable and scenario scratch outputs are excluded.
        key_label <- tolower(label)
        allowed <- if (grepl("assessment$|assessment_inputs", key_label)) {
          c("ss", "ss_new", "dat", "ctl", "txt", "csv", "par")
        } else if (grepl("forecast", key_label)) {
          c("rds", "csv", "png", "json", "html", "yml", "yaml", "txt", "ss", "ss_new", "dat", "ctl", "par")
        } else if (grepl("diagnostic|recruitment|biology|scorecard|francis|regulated", key_label)) {
          c("rds", "csv", "png", "json", "html", "txt")
        } else {
          c("rds", "csv", "png", "json", "html", "txt", "ss", "dat", "ctl")
        }
        candidates <- candidates[ext %in% allowed]
      }
      if (length(candidates)) {
        rel <- substring(normalizePath(candidates, winslash = "/"), nchar(root) + 2L)
      } else rel <- character()
      if (!length(candidates)) {
        inventory[[length(inventory) + 1L]] <<- data.frame(label = label,
          relative_path = "<empty>", size = 0, hash = "", source = source_kind,
          stringsAsFactors = FALSE)
        return(invisible(NULL))
      }
      rel <- substring(normalizePath(candidates, winslash = "/"), nchar(root) + 2L)
      info <- file.info(candidates)
      inventory[[length(inventory) + 1L]] <<- data.frame(label = label,
        relative_path = rel, size = info$size,
        hash = vapply(candidates, file_hash, character(1)), source = source_kind,
        stringsAsFactors = FALSE)
      return(invisible(NULL))
    }
    if (file.exists(path)) {
      inventory[[length(inventory) + 1L]] <<- data.frame(label = label,
        relative_path = basename(path), size = file.info(path)$size,
        hash = file_hash(path), source = source_kind, stringsAsFactors = FALSE)
    } else {
      inventory[[length(inventory) + 1L]] <<- data.frame(label = label,
        relative_path = "<missing>", size = NA_real_, hash = "",
        source = source_kind, stringsAsFactors = FALSE)
    }
    invisible(NULL)
  }
  if (length(input_paths)) for (i in seq_along(input_paths)) {
    path <- as.character(input_paths[[i]])
    kind <- if (dir.exists(path) && grepl("asset|introduction|architecture", names(input_paths)[i], ignore.case = TRUE))
      "asset-directory" else "input"
    add_path(names(input_paths)[i], path, kind)
  }
  inputs <- if (length(inventory)) do.call(rbind, inventory) else data.frame()
  if (nrow(inputs)) inputs <- inputs[order(inputs$label, inputs$relative_path), , drop = FALSE]

  code_inventory <- list()
  for (i in seq_along(code_roots)) {
    root_path <- as.character(code_roots[[i]])
    if (dir.exists(root_path)) {
      root <- normalizePath(root_path, winslash = "/", mustWork = TRUE)
      candidates <- list.files(root, recursive = TRUE, full.names = TRUE,
        all.files = FALSE, include.dirs = FALSE)
      candidates <- candidates[!file.info(candidates)$isdir]
      ext <- tolower(tools::file_ext(candidates))
      candidates <- candidates[ext %in% c("r", "qmd", "ps1", "css", "scss", "js") &
        !grepl("(^|/)(\\.quarto|_freeze|cache|[.]sp|output|outputs|rendered)(/|$)",
          substring(normalizePath(candidates, winslash = "/"), nchar(root) + 2L),
          ignore.case = TRUE)]
      if (length(candidates)) {
        rel <- substring(normalizePath(candidates, winslash = "/"), nchar(root) + 2L)
        code_inventory[[length(code_inventory) + 1L]] <- data.frame(
          root = names(code_roots)[i], relative_path = rel,
          hash = vapply(candidates, file_hash, character(1)), stringsAsFactors = FALSE)
      }
    } else if (file.exists(root_path)) {
      code_inventory[[length(code_inventory) + 1L]] <- data.frame(
        root = names(code_roots)[i], relative_path = basename(root_path),
        hash = file_hash(root_path), stringsAsFactors = FALSE)
    }
  }
  code <- if (length(code_inventory)) do.call(rbind, code_inventory) else data.frame()
  if (nrow(code)) code <- code[order(code$root, code$relative_path), , drop = FALSE]
  versions <- vapply(packages, function(p) if (requireNamespace(p, quietly = TRUE))
    as.character(utils::packageVersion(p)) else "unavailable", character(1))
  payload <- list(schema = 1L, assessment_id = as.character(assessment_id),
    settings = settings, inputs = inputs, code = code, R = as.character(getRversion()),
    packages = versions, quarto_version = as.character(quarto_version))
  raw <- serialize(payload, NULL, version = 3L)
  tmp <- tempfile(fileext = ".bin")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(raw, tmp)
  list(key = file_hash(tmp), metadata = payload)
}

ss3_presentation_cache_paths <- function(cache_dir, fingerprint) {
  folder <- file.path(cache_dir, fingerprint$key)
  list(folder = folder, html = file.path(folder, "presentation.html"),
    inventory = file.path(folder, "slide-inventory.csv"),
    validation = file.path(folder, "slide-manifest-check.csv"),
    mode_selection = file.path(folder, "presentation-mode-selection.csv"),
    manifest = file.path(folder, "cache-manifest.rds"))
}

ss3_presentation_cache_lookup <- function(cache_dir, fingerprint) {
  paths <- ss3_presentation_cache_paths(cache_dir, fingerprint)
  miss <- function(reason) list(status = "miss", reason = reason, paths = paths)
  if (!file.exists(paths$manifest)) return(miss("cache manifest absent"))
  manifest <- tryCatch(readRDS(paths$manifest), error = function(e) NULL)
  if (is.null(manifest) || !identical(manifest$key, fingerprint$key))
    return(miss("cache manifest unreadable or key mismatch"))
  required <- c(paths$html, paths$inventory, paths$validation)
  if (!all(file.exists(required))) return(miss("cached presentation asset missing"))
  if (!identical(ss3_cache_hash(paths$html), manifest$html_md5) ||
      !identical(ss3_cache_hash(paths$inventory), manifest$inventory_md5) ||
      !identical(ss3_cache_hash(paths$validation), manifest$validation_md5))
    return(miss("cached presentation asset checksum mismatch"))
  if (!is.null(manifest$mode_selection_md5) &&
      (!file.exists(paths$mode_selection) ||
       !identical(ss3_cache_hash(paths$mode_selection), manifest$mode_selection_md5)))
    return(miss("cached content-mode selection manifest is absent or has a checksum mismatch"))
  list(status = "hit", reason = "all cached artifacts passed identity and checksum checks",
    paths = paths, manifest = manifest)
}

ss3_presentation_cache_store <- function(cache_dir, fingerprint, html, inventory,
    validation, metadata = list(), mode_selection = NULL) {
  paths <- ss3_presentation_cache_paths(cache_dir, fingerprint)
  dir.create(paths$folder, recursive = TRUE, showWarnings = FALSE)
  sources <- c(html, inventory, validation)
  if (!all(file.exists(sources))) stop("Cannot cache presentation: a required artifact is missing.")
  targets <- c(paths$html, paths$inventory, paths$validation)
  stored_ok <- vapply(seq_along(sources), function(i)
    file.copy(sources[[i]], targets[[i]], overwrite = TRUE), logical(1))
  if (!all(stored_ok)) stop("Could not write cached presentation artifacts.")
  selection_md5 <- NULL
  if (!is.null(mode_selection)) {
    if (!file.exists(mode_selection)) stop("Content-mode selection manifest is missing.")
    if (!file.copy(mode_selection, paths$mode_selection, overwrite = TRUE))
      stop("Could not cache the content-mode selection manifest.")
    selection_md5 <- ss3_cache_hash(paths$mode_selection)
  }
  manifest <- c(list(schema = 1L, key = fingerprint$key,
    html_md5 = ss3_cache_hash(paths$html), inventory_md5 = ss3_cache_hash(paths$inventory),
    validation_md5 = ss3_cache_hash(paths$validation),
    mode_selection_md5 = selection_md5,
    created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    fingerprint = fingerprint$metadata), metadata)
  saveRDS(manifest, paths$manifest, version = 3L)
  invisible(paths)
}

ss3_presentation_cache_copy <- function(cache, html, inventory, validation,
    mode_selection = NULL) {
  dir.create(dirname(html), recursive = TRUE, showWarnings = FALSE)
  targets <- c(html, inventory, validation)
  sources <- c(cache$paths$html, cache$paths$inventory, cache$paths$validation)
  copied <- vapply(seq_along(sources), function(i)
    file.copy(sources[[i]], targets[[i]], overwrite = TRUE), logical(1))
  if (!all(copied))
    stop("Could not copy one or more validated presentation-cache artifacts.")
  if (!is.null(mode_selection) && !is.null(cache$manifest$mode_selection_md5)) {
    if (!file.exists(cache$paths$mode_selection) ||
        !file.copy(cache$paths$mode_selection, mode_selection, overwrite = TRUE))
      stop("Could not copy cached content-mode selection manifest.")
  }
  invisible(targets)
}
