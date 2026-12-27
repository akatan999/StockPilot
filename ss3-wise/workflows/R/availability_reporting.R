# Human-readable availability summaries derived from saved component statuses.
# This distinguishes a partially available module from an unavailable module.
ss3_availability_reason <- function(item) {
  reason <- if (is.data.frame(item) && "reason" %in% names(item)) item$reason[[1L]] else
    if (is.list(item)) item$reason else NULL
  if (is.null(reason) || !length(reason) || is.na(reason[[1L]]) || !nzchar(as.character(reason[[1L]])))
    return("reason not recorded")
  sub("[.]$", "", as.character(reason[[1L]]))
}

ss3_status_value <- function(item) {
  value <- if (is.data.frame(item) && "status" %in% names(item)) item$status[[1L]] else
    if (is.list(item)) item$status else NULL
  if (is.null(value) || !length(value) || is.na(value[[1L]])) return(NA_character_)
  as.character(value[[1L]])
}

ss3_hindcast_availability_text <- function(items) {
  if (!is.list(items) || !length(items))
    return("Hindcast diagnostics: component availability was not recorded in the saved bundle")
  aliases <- c(cpue = "abundance-index", index = "abundance-index", age = "age-composition",
    len = "length-composition", length = "length-composition", joint = "joint")
  component_name <- function(name) {
    if (name %in% names(aliases)) unname(aliases[[name]]) else gsub("[_]+", " ", name)
  }
  available <- vapply(items, function(item) identical(ss3_status_value(item), "available"), logical(1))
  names_available <- vapply(names(items), component_name, character(1))
  missing <- which(!available)
  if (!length(missing))
    return(paste0("Hindcast diagnostics: available for ", paste(names_available, collapse = ", ")))
  missing_text <- vapply(missing, function(i) paste0(names_available[[i]], " unavailable (",
    ss3_availability_reason(items[[i]]), ")"), character(1))
  if (any(available)) paste0("Hindcast diagnostics partially available: ",
    paste(c(names_available[available], missing_text), collapse = "; ")) else
      paste0("Hindcast diagnostics unavailable for ", paste(names_available, collapse = ", "),
        "; ", paste(unique(vapply(items, ss3_availability_reason, character(1))), collapse = "; "))
}

ss3_regulated_reference_availability_text <- function(bundle_status, reference_content) {
  content_status <- NULL
  config <- reference_content$configuration
  if (is.data.frame(config) && nrow(config) && "regulated_reference_status" %in% names(config))
    content_status <- as.character(config$regulated_reference_status[[1L]])
  status <- if (!is.null(content_status) && length(content_status) && !is.na(content_status[[1L]]))
    content_status[[1L]] else ss3_status_value(bundle_status)
  if (identical(status, "available"))
    return("Experimental Regulated Dynamic B0 and matched F30: available from saved reference-point results")
  if (status %in% c("unavailable", "not_selected")) {
    reason <- if (is.data.frame(config) && nrow(config) && "reason" %in% names(config) &&
        identical(content_status, status)) as.character(config$reason[[1L]]) else
          ss3_availability_reason(bundle_status)
    if (is.na(reason) || !nzchar(reason) || identical(reason, "reason not recorded"))
      reason <- "reason not recorded in the saved results"
    return(paste0("Experimental Regulated Dynamic B0 and matched F30: ", if (status == "not_selected") "not calculated in this run; " else "unavailable; ",
      sub("[.]$", "", reason)))
  }
  "Experimental Regulated Dynamic B0 and matched F30: no calculated artifact or calculation status was supplied in the saved bundle. This does not establish model incompatibility."
}

ss3_saved_module_availability_text <- function(diagnostics, bundle_status, reference_content) {
  retrospective <- diagnostics$retrospective
  retrospective_available <- identical(ss3_status_value(retrospective), "available")
  retrospective_text <- if (retrospective_available)
    "Retrospective diagnostics: available from saved outputs" else
      paste0("Retrospective diagnostics: unavailable; ", ss3_availability_reason(retrospective))
  hindcasts <- diagnostics$hindcast
  hindcast_text <- ss3_hindcast_availability_text(hindcasts)
  if (!retrospective_available && is.list(hindcasts) && length(hindcasts) &&
      all(vapply(hindcasts, function(item) identical(ss3_status_value(item), "unavailable"), logical(1))) &&
      identical(ss3_availability_reason(retrospective), ss3_availability_reason(hindcasts[[1L]]))) {
    diagnostic_text <- paste0("Retrospective and hindcast diagnostics unavailable; ",
      ss3_availability_reason(retrospective))
  } else {
    diagnostic_text <- paste(retrospective_text, hindcast_text, sep = ". ")
  }
  paste(diagnostic_text,
    ss3_regulated_reference_availability_text(bundle_status, reference_content), sep = ". ")
}
