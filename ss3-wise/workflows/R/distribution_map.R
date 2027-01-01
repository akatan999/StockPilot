# Create a stock-area map from an exact database stock code or registered identity.

ss3_registered_polygon_source <- function(database_root, row) {
  stock_code <- as.character(row$github_name[[1L]])
  archive <- as.character(row$zip_filename[[1L]])
  path <- file.path(database_root, stock_code, "shapefiles", archive)
  if (file.exists(path)) return(ss3_polygon_archive(path))
  if (identical(archive, paste0(stock_code, ".zip")))
    return(ss3_explicit_stock_polygon(database_root, stock_code))
  ss3_polygon_archive(path)
}

ss3_polygon_archive <- function(path) {
  if (!file.exists(path)) stop("The registered stock-area polygon archive is missing: ", path)
  archive <- utils::unzip(path, list = TRUE)
  layer <- archive$Name[grepl("\\.shp$", archive$Name, ignore.case = TRUE)]
  if (length(layer) != 1L)
    stop("Expected one registered stock-area shapefile in ", path, "; found ", length(layer), ".")
  list(path = normalizePath(path, winslash = "/"), layer = layer[[1L]], archive = archive)
}

# Explicit selection uses only the database stock directory and its named archive.
ss3_explicit_stock_polygon <- function(database_root, stock_code) {
  if (!is.character(stock_code) || length(stock_code) != 1L || is.na(stock_code) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", stock_code))
    stop("geography$stock_code must be one exact stock directory name, or NULL for automatic identification.")
  if (!is.character(database_root) || length(database_root) != 1L ||
      is.na(database_root) || !dir.exists(database_root))
    stop("Explicit stock_code requires an available geography$database_root.")
  folders <- list.dirs(database_root, full.names = TRUE, recursive = FALSE)
  hits <- folders[tolower(basename(folders)) == tolower(stock_code)]
  if (length(hits) > 1L) stop("Ambiguous explicit stock code: ", stock_code, ".")
  if (!length(hits) || basename(hits[[1L]]) != stock_code)
    stop("No exact database stock directory for geography$stock_code = ", stock_code, ".")
  expected <- paste0(stock_code, ".zip")
  archives <- list.files(file.path(hits[[1L]], "shapefiles"))
  matches <- archives[tolower(archives) == tolower(expected)]
  if (length(matches) > 1L) stop("Ambiguous stock polygon archive for ", stock_code, ".")
  if (identical(matches, expected))
    return(ss3_polygon_archive(file.path(hits[[1L]], "shapefiles", expected)))
  registry_archive <- file.path(database_root, "relational_database", "environmental", "geometries", expected)
  ss3_polygon_archive(registry_archive)
}

ss3_read_polygon_archive <- function(path, layer) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Package sf is required to validate stock geography.")
  dsn <- paste0("/vsizip/", normalizePath(path, winslash = "/", mustWork = TRUE), "/", layer)
  selected <- sf::st_read(dsn, quiet = TRUE)
  if (!nrow(selected) || is.na(sf::st_crs(selected)) || any(sf::st_is_empty(selected)) ||
      any(!sf::st_geometry_type(selected) %in% c("POLYGON", "MULTIPOLYGON")))
    stop("The stock archive has no usable non-empty polygon geometry with a CRS: ", dsn)
  selected <- sf::st_make_valid(selected)
  if (!all(sf::st_is_valid(selected) %in% TRUE) || any(sf::st_is_empty(selected)))
    stop("Stock geometry failed validation: ", dsn)
  selected
}



ss3_resolve_reporting_map <- function(geography, assessment_dir, parsed, cache_dir, stock_name,
                                       verified_path = NULL, verified_id = NULL) {
  database_warning <- paste(
    "StockPilot warning: The stock distribution map requires access to the private Global SS3 Database repository",
    "(https://github.com/akatan999/SS-worldwide-database). The map will be omitted.",
    "All other assessment, diagnostic, forecast and reporting modules will continue normally.")
  geography <- geography %||% list()
  default_coastline <- is.null(geography$coastline_file)
  coastline <- geography$coastline_file %||% file.path("assets", "geography", "ne_10m_coastline.gpkg")
  layer <- geography$coastline_layer %||% if (default_coastline) "ne_10m_coastline" else "ne_10m_land"
  local_database <- geography$database_root %||% Sys.getenv("STOCKPILOT_SS3_DATABASE", unset = "")
  fallback_code <- "polygon_unavailable_or_invalid"
  result <- tryCatch({
    if (!is.null(geography$geometry_file)) {
      ss3_cached_stock_area_map(stock_id = geography$stock_id, registry_file = geography$registry_file,
        geometry_file = geography$geometry_file, coastline_file = coastline,
        cache_dir = cache_dir, registry_layer = geography$registry_layer, coastline_layer = layer,
        expected_stock_name = geography$expected_stock_name)
    } else if (!is.null(verified_path) && file.exists(verified_path)) {
      list(status = "available", reason = "Existing map path was explicitly marked as externally verified.",
        stock_id = verified_id, output_file = normalizePath(verified_path, winslash = "/"),
        cache_status = "configured")
    } else {
      code <- geography$stock_code %||% basename(normalizePath(assessment_dir, winslash = "/", mustWork = FALSE))
      bundled <- ss3_example_stock_area_map(code, cache_dir, coastline, layer)
      if (!is.null(bundled)) bundled else if (dir.exists(local_database) && file.access(local_database, 4L) == 0L) {
        ss3_database_stock_area_map(assessment_dir, parsed, local_database, cache_dir,
          coastline_file = coastline, coastline_layer = layer, expected_stock_name = stock_name,
          stock_code = geography$stock_code)
      } else {
        list(status = "unavailable", reason = database_warning, reason_code = "database_unavailable",
          cache_status = "not_configured", stock_id = geography$stock_code)
      }
    }
  }, error = function(e) list(status = "calculation_error", reason = conditionMessage(e),
    cache_status = "error", stock_id = geography$stock_code))
  if (!identical(result$status, "available")) {
    result$reason_code <- result$reason_code %||% fallback_code
    result$warning <- if (identical(result$reason_code, "database_unavailable")) database_warning else
      paste("StockPilot warning: The stock distribution map will be omitted.", result$reason)
  }
  result
}

ss3_example_stock_area_map <- function(stock_code, cache_dir, coastline_file, coastline_layer,
                                       registry_path = "assets/geography/example-polygons.csv") {
  # Only an exact database ID or stock code can select a bundled archive.
  if (is.null(stock_code) || !file.exists(registry_path)) return(NULL)
  registry <- utils::read.csv(registry_path, stringsAsFactors = FALSE)
  row <- registry[registry$stock_id == stock_code | registry$stock_code == stock_code, , drop = FALSE]
  if (nrow(row) == 0L) return(NULL)
  if (nrow(row) != 1L) stop("Ambiguous bundled stock polygon for ", stock_code)
  archive <- file.path(dirname(registry_path), row$archive)
  if (!file.exists(archive) || !identical(tolower(unname(tools::sha256sum(archive))), tolower(row$sha256)))
    stop("Missing or modified bundled stock polygon for ", stock_code)
  source <- ss3_polygon_archive(archive)
  result <- ss3_cached_stock_area_map(stock_id = row$stock_id, registry_file = NULL,
    geometry_file = source$path, coastline_file = coastline_file, cache_dir = cache_dir,
    registry_layer = source$layer, coastline_layer = coastline_layer, expected_stock_name = row$stock_name)
  result$database_stock_id <- row$stock_id
  result$database_registry <- normalizePath(registry_path, winslash = "/")
  result$assessment_identity <- paste(row$stock_code, row$stock_id, sep = " | ")
  result$caption <- paste0(row$stock_name, " assessment area from the Global SS3 Database. Source polygons from ",
    row$source, ".")
  result
}

ss3_database_stock_area_map <- function(assessment_dir, parsed, database_root,
    cache_dir, coastline_file = NULL, coastline_layer = "ne_10m_land",
    expected_stock_name = NULL, stock_code = NULL) {
  unavailable <- function(reason) list(status = "unavailable", reason = reason,
    stock_id = NA_character_, stock_name = NA_character_, scientific_name = NA_character_,
    source_layer = NA_character_, output_file = NA_character_, cache_status = "not_configured")
  if (is.null(database_root) || length(database_root) != 1L ||
      !nzchar(as.character(database_root)) || !dir.exists(database_root))
    return(unavailable("The Global SS3 Database root was not configured or is unavailable."))
  metadata_file <- file.path(database_root, "relational_database", "production", "model_metadata.csv")
  register_file <- file.path(database_root, "relational_database", "metadata", "stock_register_144_approved.csv")
  aliases_file <- file.path(database_root, "relational_database", "metadata", "stock_aliases_144_approved.csv")
  if (!is.null(stock_code)) {
    register <- if (file.exists(register_file)) utils::read.csv(register_file, stringsAsFactors = FALSE)
    row <- if (is.data.frame(register)) register[
      (register$stock_id == stock_code | register$github_name == stock_code | register$canonical_name == stock_code) &
        register$status == "EXACT", , drop = FALSE]
    if (is.data.frame(row) && nrow(row) > 1L) stop("Ambiguous registered stock identity: ", stock_code)
    if (is.data.frame(row) && nrow(row) == 1L) {
      polygon <- ss3_registered_polygon_source(database_root, row)
      stock_id <- row$stock_id
      stock_name <- row$canonical_name
      scientific_name <- row$scientific_name
    } else {
      polygon <- ss3_explicit_stock_polygon(database_root, stock_code)
      stock_id <- stock_name <- stock_code
      scientific_name <- NA_character_
    }
    assessment_identity <- paste0(stock_code, " | identity: explicit database stock code")
    register_file <- NULL
  } else {
    if (any(!file.exists(c(metadata_file, register_file, aliases_file))))
      return(unavailable("The approved Global SS3 Database stock metadata or alias registry is incomplete."))
    metadata <- utils::read.csv(metadata_file, stringsAsFactors = FALSE, check.names = FALSE)
    register <- utils::read.csv(register_file, stringsAsFactors = FALSE, check.names = FALSE)
    aliases <- utils::read.csv(aliases_file, stringsAsFactors = FALSE, check.names = FALSE)
    if (!all(c("stock_id", "data_file", "control_file", "stock_name") %in% names(metadata)) ||
        !all(c("stock_id", "canonical_name", "github_name", "zip_filename", "scientific_name", "status") %in% names(register)) ||
        !all(c("stock_id", "alias", "status") %in% names(aliases)))
      return(unavailable("The approved Global SS3 Database registry has an unsupported schema."))
    basename_lower <- function(x) tolower(basename(gsub("\\\\", "/", as.character(x))))
    source_data <- parsed$Data_File %||% NA_character_
    source_control <- parsed$Control_File %||% NA_character_
    if (is.na(source_data) || is.na(source_control) || !nzchar(source_data) || !nzchar(source_control)) {
      return(unavailable("Saved SS3 report does not identify both data and control inputs for an exact registry match."))
    }
    hit <- metadata[basename_lower(metadata$data_file) == basename_lower(source_data) &
      basename_lower(metadata$control_file) == basename_lower(source_control), , drop = FALSE]
    identity_basis <- "exact data/control filename pair"
    if (nrow(hit) != 1L) {
      # SS3 installations often use generic data.ss/control.ss names. In that
      # case require an exact assessment-directory alias from the approved
      # database registry to resolve the otherwise duplicated input pair.
      folder_name <- basename(normalizePath(assessment_dir, winslash = "/", mustWork = FALSE))
      exact_ids <- unique(c(
        as.character(metadata$stock_id[tolower(metadata$stock_name) == tolower(folder_name)]),
        as.character(register$stock_id[tolower(register$canonical_name) == tolower(folder_name)]),
        as.character(register$stock_id[tolower(register$github_name) == tolower(folder_name)]),
        as.character(aliases$stock_id[tolower(aliases$alias) == tolower(folder_name) & aliases$status == "EXACT"])))
      exact_ids <- exact_ids[!is.na(exact_ids) & nzchar(exact_ids)]
      hit <- metadata[metadata$stock_id %in% exact_ids, , drop = FALSE]
      if (nrow(hit) == 1L) identity_basis <- "exact registered assessment-directory alias; saved input filenames are absent or non-unique"
    }
    if (nrow(hit) != 1L) {
      return(unavailable(paste("Input filenames resolve to", nrow(hit),
        "Global SS3 Database assessment records; a unique pair is required.")))
    }
    stock_id <- as.character(hit$stock_id[[1L]])
    row <- register[register$stock_id == stock_id & register$status == "EXACT", , drop = FALSE]
    if (nrow(row) != 1L) return(unavailable("The model metadata stock ID has no unique EXACT approved registry record."))
    stock_name <- as.character(row$canonical_name[[1L]])
    scientific_name <- as.character(row$scientific_name[[1L]])
    assessment_identity <- paste0(as.character(hit$stock_name[[1L]]),
      " | ", source_data, " | ", source_control, " | identity: ", identity_basis)
    polygon <- tryCatch(ss3_registered_polygon_source(database_root, row), error = identity)
    if (inherits(polygon, "error")) return(unavailable(conditionMessage(polygon)))
  }
  zip_path <- polygon$path
  archive <- polygon$archive
  shp <- polygon$layer
  readmes <- archive$Name[grepl("(^|/)README\\.txt$|(^|/)DISCLAIMER.*\\.txt$", archive$Name,
    ignore.case = TRUE)]
  notes <- if (length(readmes)) tryCatch(paste(vapply(readmes, function(nm) {
    dest <- tempfile(fileext = ".txt")
    on.exit(unlink(dest), add = TRUE)
    utils::unzip(zip_path, files = nm, exdir = dirname(dest), overwrite = TRUE)
    readLines(file.path(dirname(dest), nm), warn = FALSE)
  }, character(1)), collapse = " "), error = function(e) "") else ""
  is_proxy <- grepl("proxy", basename(shp), ignore.case = TRUE) ||
    grepl("proxy", notes, ignore.case = TRUE)
  registry_file <- NULL
  if (is.null(stock_code)) {
    registry_file <- file.path(cache_dir, "database-stock-registry.csv")
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    map_registry <- data.frame(stock_id = stock_id, stock_name = stock_name,
      source_layer = basename(shp), stringsAsFactors = FALSE)
    utils::write.csv(map_registry, registry_file, row.names = FALSE, na = "")
  }
  if (is.null(coastline_file) || !file.exists(coastline_file))
    return(unavailable("The exact Global SS3 Database stock-area polygon is identified, but a verified coastline source is unavailable."))
  result <- ss3_cached_stock_area_map(stock_id = stock_id,
    registry_file = registry_file, geometry_file = zip_path,
    coastline_file = coastline_file, cache_dir = cache_dir,
    registry_layer = shp, coastline_layer = coastline_layer,
    expected_stock_name = stock_name)
  result$scientific_name <- scientific_name
  result$database_stock_id <- if (is.null(stock_code)) stock_id else NA_character_
  result$database_registry <- if (is.null(register_file)) NA_character_ else
    normalizePath(register_file, winslash = "/")
  result$assessment_identity <- assessment_identity
  result$is_proxy <- is_proxy
  result$caption <- paste0("Global SS3 Database stock-area polygon for ", stock_name,
    if (is.null(stock_code)) paste0(" (", stock_id, ")"), ".",
    if (is_proxy) " The database identifies this polygon as a proxy assessment area." else "")
  result
}

ss3_stock_area_map <- function(stock_id, registry_file, geometry_file, coastline_file,
                               output_file, registry_layer = NULL,
                               coastline_layer = "ne_10m_land",
                               expected_stock_name = NULL) {
  result <- list(status = "unavailable", reason = NULL, stock_id = stock_id,
    stock_name = NA_character_, source_layer = NA_character_, features = 0L,
    output_file = NA_character_, registry_md5 = NA_character_,
    geometry_md5 = NA_character_, coastline_md5 = NA_character_,
    extent = NA_character_)
  inputs <- c(registry_file, geometry_file, coastline_file)
  if (length(stock_id) != 1L || is.na(stock_id) || !nzchar(stock_id)) {
    result$reason <- "No external stock identifier was configured."
    return(result)
  }
  if (any(!file.exists(inputs))) {
    result$reason <- paste("Required external map input is missing:",
      paste(inputs[!file.exists(inputs)], collapse = "; "))
    return(result)
  }
  if (!requireNamespace("sf", quietly = TRUE) || !requireNamespace("ggplot2", quietly = TRUE)) {
    result$reason <- "The already installed sf or ggplot2 package is unavailable."
    return(result)
  }

  direct_archive <- is.null(registry_file) && !is.null(registry_layer) &&
    grepl("\\.zip$", geometry_file, ignore.case = TRUE)
  if (is.null(registry_file) && !direct_archive) {
    result$reason <- "A stock registry or a verified archive layer is required."
    return(result)
  }
  registry <- if (direct_archive) data.frame(stock_id = stock_id,
    stock_name = expected_stock_name %||% stock_id, source_layer = registry_layer) else
    utils::read.csv(registry_file, stringsAsFactors = FALSE, check.names = FALSE)
  if (!all(c("stock_id", "stock_name", "source_layer") %in% names(registry))) {
    result$reason <- "External stock registry lacks the required stock_id, stock_name, or source_layer field."
    return(result)
  }
  registry_row <- registry[registry$stock_id == stock_id, , drop = FALSE]
  if (nrow(registry_row) != 1L) {
    result$reason <- paste("Stock identifier resolves to", nrow(registry_row),
      "registry rows; an exact unique match is required.")
    return(result)
  }
  if (!is.null(expected_stock_name) && length(expected_stock_name) == 1L &&
      !is.na(expected_stock_name) && nzchar(expected_stock_name) &&
      !identical(as.character(registry_row$stock_name[[1L]]), as.character(expected_stock_name))) {
    result$reason <- "The selected stock identifier resolves to a different registered stock name than configured."
    return(result)
  }
  registered_layer <- as.character(registry_row$source_layer[[1L]])
  is_database_archive <- grepl("\\.zip$", geometry_file, ignore.case = TRUE)
  if (is_database_archive) {
    # Use the stock-area shapefile distributed with the matching assessment in
    # the Global SS3 Database. The registry layer name must identify the exact
    # shapefile inside that archive; do not substitute a merged/derived map.
    archive_layer <- if (!is.null(registry_layer) && nzchar(registry_layer)) {
      registry_layer
    } else {
      registered_layer
    }
    if (!identical(tolower(basename(archive_layer)), tolower(basename(registered_layer)))) {
      result$reason <- "Configured database archive layer does not match the stock registry source layer."
      return(result)
    }
    selected <- tryCatch(ss3_read_polygon_archive(geometry_file, archive_layer), error = identity)
    if (inherits(selected, "error")) {
      result$reason <- conditionMessage(selected)
      return(result)
    }
  } else {
    if (!is.null(registry_layer)) {
      polygons <- sf::st_read(geometry_file, layer = registry_layer, quiet = TRUE)
    } else {
      polygons <- sf::st_read(geometry_file, quiet = TRUE)
    }
    required_fields <- c("stock_id", "stock_name", "source_layer")
    if (!all(required_fields %in% names(polygons))) {
      result$reason <- "External geometry lacks registry identity fields."
      return(result)
    }
    selected <- polygons[polygons$stock_id == stock_id, , drop = FALSE]
    if (!nrow(selected)) {
      result$reason <- "The exact stock identifier has no polygon in the external geometry database."
      return(result)
    }
    if (any(as.character(selected$stock_name) != as.character(registry_row$stock_name[[1L]])) ||
        any(as.character(selected$source_layer) != registered_layer)) {
      result$reason <- "Registry and polygon identity fields disagree for this stock identifier."
      return(result)
    }
  }
  if (is.na(sf::st_crs(selected))) {
    result$reason <- "Selected stock geometry has a missing CRS."
    return(result)
  }
  selected <- sf::st_make_valid(selected)
  if (any(!sf::st_is_valid(selected))) {
    result$reason <- "Selected stock geometry remains invalid after standard geometry repair."
    return(result)
  }
  coastline <- sf::st_read(coastline_file, layer = coastline_layer, quiet = TRUE)
  if (is.na(sf::st_crs(coastline))) {
    result$reason <- "External coastline layer has no coordinate reference system."
    return(result)
  }
  if (sf::st_crs(coastline) != sf::st_crs(selected)) {
    coastline <- sf::st_transform(coastline, sf::st_crs(selected))
  }

  # Carry date-line-crossing stock areas into a local equal-area projection
  # before dissolving and masking. Planar union on 0–360 degree coordinates
  # can produce topology errors or a world-spanning map for Pacific stocks.
  if (sf::st_is_longlat(selected)) {
    xy <- sf::st_coordinates(sf::st_geometry(selected))
    circular <- sort(unique(xy[, 1L] %% 360))
    gaps <- diff(c(circular, circular[[1L]] + 360))
    gap_index <- which.max(gaps)
    arc_start <- circular[(gap_index %% length(circular)) + 1L]
    arc_end <- circular[[gap_index]]
    if (arc_end < arc_start) arc_end <- arc_end + 360
    center_lon <- (arc_start + arc_end) / 2
    if (center_lon > 180) center_lon <- center_lon - 360
    center_lat <- mean(range(xy[, 2L], finite = TRUE))
    selected <- sf::st_wrap_dateline(selected,
      options = c("WRAPDATELINE=YES", "DATELINEOFFSET=180"), quiet = TRUE)
    coastline <- sf::st_wrap_dateline(coastline,
      options = c("WRAPDATELINE=YES", "DATELINEOFFSET=180"), quiet = TRUE)
    overlay_crs <- paste0("+proj=laea +lat_0=", format(center_lat, digits = 10),
      " +lon_0=", format(center_lon, digits = 10),
      " +datum=WGS84 +units=m +no_defs")
    selected <- sf::st_transform(selected, overlay_crs)
    coastline <- sf::st_transform(coastline, overlay_crs)
  }

  # Merge archive sub-polygons before drawing so their internal borders do
  # not appear as artificial lines. Remove land only from the display copy;
  # the registered source geometry and its provenance remain unchanged.
  old_s2 <- sf::sf_use_s2()
  sf::sf_use_s2(FALSE)
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  stock_union <- sf::st_union(sf::st_make_valid(sf::st_geometry(selected)))
  selected_display <- sf::st_sf(geometry = stock_union)
  selected_display <- sf::st_make_valid(selected_display)
  land_near <- lengths(sf::st_intersects(coastline, selected_display)) > 0L
  if (any(land_near)) {
    land_union <- sf::st_union(sf::st_make_valid(sf::st_geometry(coastline[land_near, , drop = FALSE])))
    selected_display <- suppressWarnings(sf::st_difference(selected_display, land_union))
    selected_display <- sf::st_make_valid(selected_display)
  }

  bbox <- sf::st_bbox(selected)
  span_x <- unname(bbox["xmax"] - bbox["xmin"])
  span_y <- unname(bbox["ymax"] - bbox["ymin"])
  if (!is.finite(span_x) || !is.finite(span_y) || span_x <= 0 || span_y <= 0) {
    result$reason <- "Selected stock area has no usable geographic extent."
    return(result)
  }
  pad_x <- max(span_x * 0.08, if (sf::st_is_longlat(selected)) 1 else 1000)
  pad_y <- max(span_y * 0.08, if (sf::st_is_longlat(selected)) 1 else 1000)
  xlim <- c(unname(bbox["xmin"] - pad_x), unname(bbox["xmax"] + pad_x))
  ylim <- c(unname(bbox["ymin"] - pad_y), unname(bbox["ymax"] + pad_y))
  crop_box <- sf::st_bbox(c(xmin = xlim[1L], ymin = ylim[1L],
    xmax = xlim[2L], ymax = ylim[2L]), crs = sf::st_crs(selected))
  coast <- suppressWarnings(sf::st_crop(coastline, crop_box))
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = coast, fill = "#edf1ee", colour = "#9ba7a0",
      linewidth = 0.18) +
    ggplot2::geom_sf(data = selected_display, fill = "#6ba9b5", colour = NA,
      alpha = 0.55) +
    ggplot2::coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "#f8faf8", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(8, 8, 8, 8))
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(output_file, p, width = 8, height = 5, dpi = 220, bg = "white")
  if (!file.exists(output_file) || file.info(output_file)$size == 0) {
    result$reason <- "Map rendering did not create a non-empty image."
    return(result)
  }
  result$status <- "available"
  result$reason <- if (direct_archive) {
    "Stock code and polygon verified directly from the Global SS3 Database archive."
  } else if (is_database_archive) {
    "Exact stock_id and stock_name resolved through the Global SS3 Database registry; the registered stock-area shapefile was read directly from its database archive."
  } else {
    "Exact stock_id, stock_name, source layer, and polygon match verified against the external registry."
  }
  result$stock_name <- as.character(registry_row$stock_name[[1L]])
  result$source_layer <- as.character(registry_row$source_layer[[1L]])
  result$features <- nrow(selected)
  result$output_file <- normalizePath(output_file, winslash = "/")
  if (!is.null(registry_file)) result$registry_md5 <- unname(tools::md5sum(registry_file))
  result$geometry_md5 <- unname(tools::md5sum(geometry_file))
  result$coastline_md5 <- unname(tools::md5sum(coastline_file))
  result$extent <- paste(format(xlim, digits = 7), collapse = ",")
  result
}

# Reuse a verified map until one of its geographic inputs changes. The large
# coastline and polygon files are checked by size and modification time to keep
# an ordinary cache hit inexpensive; their content hashes are retained in the
# map manifest from the render that created the cached image.
ss3_cached_stock_area_map <- function(stock_id, registry_file, geometry_file,
    coastline_file, cache_dir, registry_layer = NULL,
    coastline_layer = "ne_10m_land", expected_stock_name = NULL) {
  files <- c(registry_file, geometry_file, coastline_file)
  result_file <- file.path(cache_dir, paste0(stock_id, "_distribution_map.png"))
  manifest_file <- file.path(cache_dir, paste0(stock_id, "_distribution_map_manifest.csv"))
  result <- list(status = "unavailable", reason = NULL, stock_id = stock_id,
    stock_name = expected_stock_name %||% NA_character_, source_layer = NA_character_,
    features = 0L, output_file = NA_character_, cache_status = "miss")
  if (any(!file.exists(files))) {
    result$reason <- paste("Required external map input is missing:",
      paste(files[!file.exists(files)], collapse = "; "))
    return(result)
  }
  info <- file.info(files)
  signature <- data.frame(path = normalizePath(files, winslash = "/"),
    size = as.numeric(info$size), modified = as.numeric(info$mtime),
    stringsAsFactors = FALSE)
  options_signature <- data.frame(map_style = "database-ocean-mask-local-equal-area-v3",
    registry_layer = if (is.null(registry_layer)) "" else registry_layer,
    coastline_layer = coastline_layer,
    expected_stock_name = if (is.null(expected_stock_name)) "" else expected_stock_name,
    stringsAsFactors = FALSE)
  if (file.exists(result_file) && file.exists(manifest_file)) {
    cached <- tryCatch(utils::read.csv(manifest_file, stringsAsFactors = FALSE,
      na.strings = character()), error = function(e) NULL)
    current <- if (!is.null(cached) && all(c("path", "size", "modified") %in% names(cached)))
      cached[, c("path", "size", "modified"), drop = FALSE] else NULL
    files_match <- !is.null(current) && nrow(current) == nrow(signature) &&
      identical(as.character(current$path), as.character(signature$path)) &&
      isTRUE(all.equal(as.numeric(current$size), as.numeric(signature$size))) &&
      isTRUE(all.equal(as.numeric(current$modified), as.numeric(signature$modified)))
    cached_option <- function(name) {
      value <- cached[[name]][[1L]]
      if (is.na(value)) "" else as.character(value)
    }
    options_match <- !is.null(cached) && all(names(options_signature) %in% names(cached)) &&
      identical(cached_option("map_style"), options_signature$map_style[[1L]]) &&
      identical(cached_option("registry_layer"), options_signature$registry_layer[[1L]]) &&
      identical(cached_option("coastline_layer"), options_signature$coastline_layer[[1L]]) &&
      identical(cached_option("expected_stock_name"), options_signature$expected_stock_name[[1L]])
    if (files_match && options_match &&
        identical(as.character(cached$stock_id[[1L]]), as.character(stock_id)) &&
        isTRUE(file.exists(result_file)) &&
        identical(unname(tools::md5sum(result_file)), as.character(cached$map_md5[[1L]]))) {
      result$status <- "available"
      result$reason <- as.character(cached$reason[[1L]])
      result$stock_name <- as.character(cached$stock_name[[1L]])
      result$source_layer <- as.character(cached$source_layer[[1L]])
      result$features <- as.integer(cached$features[[1L]])
      result$output_file <- normalizePath(result_file, winslash = "/")
      result$cache_status <- "hit"
      result$registry_md5 <- as.character(cached$registry_md5[[1L]])
      result$geometry_md5 <- as.character(cached$geometry_md5[[1L]])
      result$coastline_md5 <- as.character(cached$coastline_md5[[1L]])
      result$extent <- as.character(cached$extent[[1L]])
      return(result)
    }
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  result <- ss3_stock_area_map(stock_id, registry_file, geometry_file,
    coastline_file, result_file, registry_layer = registry_layer,
    coastline_layer = coastline_layer, expected_stock_name = expected_stock_name)
  result$cache_status <- "miss"
  if (identical(result$status, "available")) {
    manifest <- cbind(data.frame(stock_id = result$stock_id,
      stock_name = result$stock_name, reason = result$reason,
      source_layer = result$source_layer, features = result$features,
      output_file = result$output_file, registry_md5 = result$registry_md5,
      geometry_md5 = result$geometry_md5, coastline_md5 = result$coastline_md5,
      extent = result$extent, map_md5 = unname(tools::md5sum(result_file)),
      stringsAsFactors = FALSE), signature)
    manifest <- cbind(manifest, options_signature)
    utils::write.csv(manifest, manifest_file, row.names = FALSE, na = "")
  }
  result
}

`%||%` <- function(x, y) if (is.null(x)) y else x
