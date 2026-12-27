# Content checks for presentation raster assets. A valid file header is not
# enough: failed native exports can leave a well-formed but entirely white PNG.
ss3_validate_image_file <- function(path, minimum_visible_fraction = 0.001,
                                    minimum_colours = 4L) {
  fail <- function(reason) list(valid = FALSE, reason = reason,
    width = NA_integer_, height = NA_integer_, visible_fraction = NA_real_,
    colour_count = NA_integer_)
  if (length(path) != 1L || is.na(path) || !file.exists(path))
    return(fail("image file is missing"))
  info <- file.info(path)
  if (!is.finite(info$size) || info$size < 256)
    return(fail("image file is empty or too small to contain a scientific figure"))
  ext <- tolower(tools::file_ext(path))
  image <- tryCatch({
    if (ext == "png") {
      if (!requireNamespace("png", quietly = TRUE)) stop("The png package is unavailable.")
      png::readPNG(path)
    } else if (ext %in% c("jpg", "jpeg")) {
      if (!requireNamespace("jpeg", quietly = TRUE)) stop("The jpeg package is unavailable.")
      jpeg::readJPEG(path)
    } else stop("Unsupported raster image format.")
  }, error = function(e) e)
  if (inherits(image, "error")) return(fail(paste("image cannot be decoded:", conditionMessage(image))))
  dims <- dim(image)
  if (length(dims) < 2L || dims[[1L]] < 2L || dims[[2L]] < 2L)
    return(fail("decoded image has invalid dimensions"))
  if (length(dims) == 2L) image <- array(image, c(dims, 1L))
  channels <- dim(image)[[3L]]
  if (channels < 1L || channels > 4L || any(!is.finite(image)))
    return(fail("decoded image has invalid channel data"))
  alpha <- if (channels == 4L) image[, , 4L] else if (channels == 2L) image[, , 2L] else
    matrix(1, dims[[1L]], dims[[2L]])
  rgb <- if (channels == 2L) image[, , 1L, drop = FALSE] else
    image[, , seq_len(min(3L, channels)), drop = FALSE]
  if (dim(rgb)[[3L]] == 1L) rgb <- array(rep(rgb, 3L), c(dims[[1L]], dims[[2L]], 3L))
  # Sample large images evenly to keep completeness checking bounded.
  rows <- unique(round(seq(1, dims[[1L]], length.out = min(600L, dims[[1L]]))))
  cols <- unique(round(seq(1, dims[[2L]], length.out = min(600L, dims[[2L]]))))
  sampled <- rgb[rows, cols, , drop = FALSE]
  sampled_alpha <- alpha[rows, cols, drop = FALSE]
  pixel_values <- matrix(sampled, ncol = 3L)
  corner <- as.numeric(sampled[1L, 1L, ])
  deviation <- apply(abs(sweep(pixel_values, 2L, corner, "-")), 1L, max)
  visible <- sampled_alpha > 0.01 & deviation > 0.015
  visible_fraction <- mean(visible)
  colour_count <- nrow(unique(round(pixel_values, 2L)))
  valid <- visible_fraction >= minimum_visible_fraction && colour_count >= minimum_colours
  list(valid = valid,
    reason = if (valid) "decoded raster has visible non-background scientific content" else
      "decoded raster is blank or placeholder-like (insufficient non-background pixel variation)",
    width = as.integer(dims[[2L]]), height = as.integer(dims[[1L]]),
    visible_fraction = visible_fraction, colour_count = colour_count)
}

ss3_validate_image_raw <- function(raw, extension = ".png") {
  if (!is.raw(raw) || !length(raw)) return(list(valid = FALSE, reason = "image bytes are missing"))
  path <- tempfile("stockpilot-image-check-", fileext = extension)
  on.exit(unlink(path), add = TRUE)
  writeBin(raw, path)
  ss3_validate_image_file(path)
}

ss3_validate_embedded_image <- function(data_uri) {
  fail <- function(reason) list(valid = FALSE, reason = reason)
  if (length(data_uri) != 1L || is.na(data_uri) || !nzchar(data_uri))
    return(fail("embedded image is missing"))
  match <- regexec("^data:image/(png|jpeg|jpg);base64,([A-Za-z0-9+/=\\r\\n]+)$",
    data_uri, ignore.case = TRUE, perl = TRUE)
  parts <- regmatches(data_uri, match)[[1L]]
  if (length(parts) != 3L) return(fail("embedded raster data URI is malformed or unsupported"))
  if (!requireNamespace("base64enc", quietly = TRUE))
    return(fail("base64enc is unavailable for embedded-image validation"))
  raw <- tryCatch(base64enc::base64decode(gsub("\\s+", "", parts[[3L]])),
    error = function(e) e)
  if (inherits(raw, "error") || !is.raw(raw)) return(fail("embedded image base64 is corrupt"))
  ext <- if (tolower(parts[[2L]]) == "png") ".png" else ".jpg"
  path <- tempfile("stockpilot-image-check-", fileext = ext)
  on.exit(unlink(path), add = TRUE)
  writeBin(raw, path)
  ss3_validate_image_file(path)
}

ss3_embedded_raster_uris <- function(markup) {
  if (length(markup) != 1L || is.na(markup) || !nzchar(markup)) return(character())
  tags <- regmatches(markup, gregexpr("(?is)<img\\b[^>]*>", markup, perl = TRUE))[[1L]]
  if (!length(tags) || identical(tags, "")) return(character())
  uris <- unlist(lapply(tags, function(tag) {
    hit <- regexec("(?is)\\bsrc\\s*=\\s*([\\\"'])(data:image/(?:png|jpeg|jpg);base64,[A-Za-z0-9+/=\\r\\n]+)\\1",
      tag, perl = TRUE)
    parts <- regmatches(tag, hit)[[1L]]
    if (length(parts) == 3L) parts[[3L]] else character()
  }), use.names = FALSE)
  unique(uris)
}
