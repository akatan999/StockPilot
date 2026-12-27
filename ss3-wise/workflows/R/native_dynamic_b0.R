# Recover the explicitly labelled SS3 spawning blocks when the native parser
# cannot distinguish repeated area / biological-pattern columns.
ss3_native_dynamic_b0 <- function(parsed, assessment_dir) {
  d <- parsed$Dynamic_Bzero
  if (is.data.frame(d) && all(c("Yr", "Era", "SSB_nofishing") %in% names(d)) &&
      !anyDuplicated(d$Yr[d$Era == "TIME"])) return(list(data = d, source = "r4ss Dynamic_Bzero"))
  path <- file.path(assessment_dir, "Report.sso")
  if (!file.exists(path)) stop("Native no-fishing report is unavailable.")
  lines <- readLines(path, warn = FALSE)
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
  a <- parsed$annual_time_series
  ix <- which(out$Era == "TIME"); j <- match(out$Yr[ix], a$year)
  if (!length(ix) || anyNA(j) || any(!is.finite(out$SSB_nofishing[ix])) ||
      any(out$SSB_nofishing[ix] <= 0)) stop("Invalid native no-fishing spawning series.")
  error <- max(abs(out$SSB[ix] - a$SSB[j]) / pmax(abs(a$SSB[j]), 1)) * 100
  if (!is.finite(error) || error > 0.02) stop("Area-pattern spawning sums do not match annual SSB.")
  list(data = out, source = "Report.sso labelled area and biological-pattern blocks",
    dimensions = no$dimensions, max_with_fishery_difference_percent = error,
    no_fishing_by_area_pattern = no$values)
}
