# Recover the explicitly labelled SS3 spawning blocks when the native parser
# cannot distinguish repeated area / biological-pattern columns.
ss3_native_dynamic_b0 <- function(parsed, assessment_dir) {
  d <- parsed$Dynamic_Bzero
  path <- file.path(assessment_dir, "Report.sso")
  lines <- if (file.exists(path)) trimws(readLines(path, warn = FALSE)) else character()
  fitted <- if (length(parsed$startyr) && length(parsed$endyr))
    seq.int(parsed$startyr, parsed$endyr) else NULL
  annual <- parsed$annual_time_series
  if (!is.data.frame(annual) || !all(c("year", "SSB") %in% names(annual))) {
    q <- parsed$derived_quants
    use <- if (is.data.frame(q)) grepl("^SSB_[0-9]{4}$", q$Label) else logical()
    annual <- if (any(use)) data.frame(year = as.integer(sub("^SSB_", "", q$Label[use])),
      SSB = q$Value[use]) else NULL
  }
  reconcile <- function(year, actual, reference, label) {
    if (is.null(reference)) return(NA_real_)
    at <- match(year, reference$year)
    if (anyDuplicated(reference$year) || anyNA(at) || any(!is.finite(reference$SSB[at])))
      stop("Incomplete or ambiguous native comparison for ", label, ".")
    other <- reference$SSB[at]
    error <- max(abs(actual - other) / pmax(abs(other), 1)) * 100
    if (!is.finite(error) || error > 0.02) stop(label, " does not reconcile with native SS3 output.")
    error
  }
  validate <- function(x) {
    ix <- which(x$Era == "TIME")
    if (!length(ix) || !is.numeric(x$Yr) || any(!is.finite(x$Yr)) ||
        any(x$Yr != floor(x$Yr)) || anyDuplicated(x$Yr[ix]) ||
        (!is.null(fitted) && !setequal(x$Yr[ix], fitted)) ||
        any(!is.finite(x$SSB[ix]) | x$SSB[ix] < 0 |
            !is.finite(x$SSB_nofishing[ix]) | x$SSB_nofishing[ix] <= 0))
      stop("Invalid or incomplete native spawning biomass series.")
    ix
  }
  parsed_total <- is.data.frame(d) && all(c("Yr", "Era", "SSB", "SSB_nofishing") %in% names(d))
  if (!any(grepl("^Spawning_Biomass_Report_[12] ", lines))) {
    if (!parsed_total) stop("Native no-fishing report is unavailable or has no recognised aggregate.")
    ix <- validate(d)
    return(list(data = d, source = "r4ss Dynamic_Bzero",
      max_with_fishery_difference_percent = reconcile(d$Yr[ix], d$SSB[ix], annual, "Historical SSB"),
      max_no_fishing_difference_percent = NA_real_))
  }
  block <- function(label) {
    k <- grep(paste0("^Spawning_Biomass_Report_[12] ", label), trimws(lines))
    if (length(k) != 1L) stop("Cannot uniquely identify native spawning block: ", label)
    area <- strsplit(trimws(lines[k + 1L]), "[[:space:]]+")[[1L]]
    gp <- strsplit(trimws(lines[k + 2L]), "[[:space:]]+")[[1L]]
    if (!identical(area[1:2], c("Yr", "Area:")) || !identical(gp[1:2], c("xxxx", "GP:")))
      stop("Unrecognized native spawning-block dimensions.")
    area <- as.integer(area[-(1:2)]); gp <- as.integer(gp[-(1:2)])
    if (!length(area) || length(area) != length(gp) || anyNA(c(area, gp)) ||
        any(area < 1L | area > parsed$nareas | gp < 1L | gp > parsed$N_bio_patterns) ||
        anyDuplicated(paste(area, gp))) stop("Ambiguous native spawning-block dimensions.")
    rows <- lines[seq.int(k + 3L, length(lines))]
    end <- which(!nzchar(trimws(rows)))[1L]
    if (is.na(end) || end < 2L) stop("Empty native spawning block.")
    tab <- utils::read.table(text = paste(rows[seq_len(end - 1L)], collapse = "\n"),
      header = FALSE, colClasses = c("integer", "character", rep("numeric", length(area))))
    if (ncol(tab) != length(area) + 2L || anyDuplicated(tab[[1L]]))
      stop("Invalid native spawning-block rows.")
    list(year = tab[[1L]], era = tab[[2L]], values = as.matrix(tab[, -(1:2), drop = FALSE]),
      dimensions = data.frame(area = area, biological_pattern = gp))
  }
  no <- block("No_fishery_for_Z=M_and_dynamic_Bzero")
  yes <- block("With_fishery")
  if (!identical(no$dimensions, yes$dimensions) || !identical(no$year, yes$year) ||
      !identical(no$era, yes$era)) stop("Native spawning blocks have inconsistent dimensions.")
  out <- data.frame(Yr = no$year, Era = no$era, SSB = rowSums(yes$values),
    SSB_nofishing = rowSums(no$values))
  ix <- validate(out)
  if (any(!is.finite(c(yes$values, no$values)) | c(yes$values, no$values) < 0))
    stop("Missing or invalid native area-pattern spawning component.")
  unfished <- if (parsed_total) {
    ind <- validate(d)
    data.frame(year = d$Yr[ind], SSB = d$SSB_nofishing[ind])
  }
  list(data = out, source = "Report.sso labelled area and biological-pattern blocks",
    dimensions = no$dimensions,
    max_with_fishery_difference_percent = reconcile(out$Yr[ix], out$SSB[ix], annual, "Historical SSB"),
    max_no_fishing_difference_percent = reconcile(out$Yr[ix], out$SSB_nofishing[ix], unfished, "Unfished SSB"),
    with_fishing_by_area_pattern = yes$values, no_fishing_by_area_pattern = no$values)
}
