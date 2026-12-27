# Read and compare any explicitly selected set of saved SS3 assessment outputs.

ss3_bind_rows <- function(rows) {
  rows <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, rows)
  if (!length(rows)) return(data.frame())
  columns <- unique(unlist(lapply(rows, names), use.names = FALSE))
  rows <- lapply(rows, function(x) {
    for (column in setdiff(columns, names(x))) x[[column]] <- NA
    x[, columns, drop = FALSE]
  })
  do.call(rbind, rows)
}

ss3_discover_retrospective_paths <- function(model_dir, retrospective_dir = "Retrospective") {
  root <- file.path(model_dir, retrospective_dir)
  if (!dir.exists(root)) return(list(directories = character(), expected_years = integer()))
  dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  labels <- basename(dirs)
  keep <- grepl("^retro-?[0-9]+$", labels)
  dirs <- dirs[keep]
  labels <- labels[keep]
  if (!length(dirs)) return(list(directories = character(), expected_years = integer()))
  offset <- as.integer(sub("^retro", "", labels))
  order <- order(offset, decreasing = TRUE)
  dirs <- stats::setNames(dirs[order], labels[order])
  list(directories = dirs, offsets = offset[order])
}

ss3_read_multimodel_assessments <- function(model_dirs, model_ids = NULL,
                                             read_retrospectives = TRUE,
                                             retrospective_dir = "Retrospective",
                                             progress = TRUE,
                                             retrospective_workers = 1L,
                                             retrospective_reference_version = NULL) {
  if (is.null(model_ids)) {
    model_ids <- names(model_dirs)
    if (is.null(model_ids) || any(!nzchar(model_ids))) {
      model_ids <- basename(normalizePath(model_dirs, winslash = "/", mustWork = TRUE))
    }
  }
  if (is.list(model_dirs)) model_dirs <- unlist(model_dirs, use.names = FALSE)
  model_dirs <- as.character(model_dirs)
  stopifnot(length(model_dirs) > 0L, length(model_dirs) == length(model_ids),
            all(nzchar(model_ids)), !anyDuplicated(model_ids), all(dir.exists(model_dirs)))
  names(model_dirs) <- model_ids
  reports <- setNames(vector("list", length(model_dirs)), model_ids)
  retrospectives <- setNames(vector("list", length(model_dirs)), model_ids)
  metadata <- vector("list", length(model_dirs))
  retro_inventories <- vector("list", length(model_dirs))
  timings <- list()

  for (id in model_ids) {
    started <- proc.time()[["elapsed"]]
    if (isTRUE(progress)) cat("[read] start assessment ", id, "\n", sep = "")
    saved <- tryCatch(ss3_read_saved_output(model_dirs[[id]], inventory_recursive = FALSE),
                      error = function(e) e)
    seconds <- unname(proc.time()[["elapsed"]] - started)
    timings[[length(timings) + 1L]] <- data.frame(component = "assessment_output_extraction",
      item = id, elapsed_seconds = seconds,
      status = if (inherits(saved, "error")) "read_error" else "read",
      stringsAsFactors = FALSE)
    if (isTRUE(progress)) cat("[read] done assessment ", id, " (",
      format(round(seconds, 3), nsmall = 3), " s)\n", sep = "")
    if (inherits(saved, "error")) {
      reports[[id]] <- list(status = "read_error", error = conditionMessage(saved))
      retrospectives[[id]] <- NULL
      metadata[[id]] <- data.frame(model = id, model_dir = model_dirs[[id]],
        status = "read_error", error = conditionMessage(saved), stringsAsFactors = FALSE)
      retro_inventories[[id]] <- data.frame(model = id, peel = NA_character_,
        status = "unavailable", reason = "The full saved report could not be read.")
      next
    }
    reports[[id]] <- saved
    h <- saved$report_header
    parsed <- saved$parsed
    metadata[[id]] <- data.frame(
      model = id, model_dir = saved$model_dir, status = "available",
      ss3_version = sub(";.*$", "", h$version_build), version_build = h$version_build,
      data_file = h$data_file, control_file = h$control_file,
      start_year = as.integer(parsed$startyr), end_year = as.integer(parsed$endyr),
      objective = suppressWarnings(as.numeric(h$objective)),
      convergence_level = h$convergence_level,
      hessian_log_determinant = h$hessian_log_determinant,
      final_phase = h$final_phase, iterations = h$iterations,
      parameter_rows = if (is.data.frame(parsed$parameters)) nrow(parsed$parameters) else NA_integer_,
      stringsAsFactors = FALSE
    )
    if (!isTRUE(read_retrospectives)) next

    discovered <- ss3_discover_retrospective_paths(model_dirs[[id]], retrospective_dir)
    if (!length(discovered$directories)) {
      retrospectives[[id]] <- NULL
      retro_inventories[[id]] <- data.frame(model = id, peel = NA_character_,
        status = "no_retrospective_outputs", reason = "No saved retrospective directories were found.")
      next
    }
    expected <- as.integer(parsed$endyr) + discovered$offsets
    names(expected) <- names(discovered$directories)
    retro_set <- ss3_read_retrospective_set(
      discovered$directories, expected, as.integer(parsed$startyr),
      as.integer(parsed$endyr), if (is.null(retrospective_reference_version))
        sub(";.*$", "", parsed$SS_version) else retrospective_reference_version, progress = progress,
      workers = retrospective_workers
    )
    retrospectives[[id]] <- retro_set
    retro_inventories[[id]] <- cbind(model = id, retro_set$inventory)
    if (nrow(retro_set$timings)) timings[[length(timings) + 1L]] <- retro_set$timings
  }

  list(model_dirs = model_dirs, models = reports, retrospectives = retrospectives,
       metadata = do.call(rbind, metadata),
       retrospective_inventory = do.call(rbind, retro_inventories),
       timings = if (length(timings)) do.call(rbind, timings) else data.frame())
}

# Age fit outputs from older SS3/r4ss reports may be represented by the fit table plus
# age_data_info even when agedbase has zero rows. Pearson/OSA calculations still require
# raw composition rows in agedbase/lendbase.
ss3_add_conditional_age_diagnostics <- function(diagnostics, parsed, seed = 1L,
                                                nsim = 999L, alpha = 0.05) {
  if (!is.data.frame(parsed$condbase) || !nrow(parsed$condbase)) return(diagnostics)
  diagnostics$pearson_caal <- ss3_capture_diagnostic(
    ss3diags2::ss3_resid(parsed, quant = "con", type = "pearson", seed = seed))
  diagnostics$osa_caal <- ss3_capture_diagnostic(
    ss3diags2::ss3_resid(parsed, quant = "con", type = "osa", seed = seed))
  diagnostics$osa_test_caal <- if (identical(diagnostics$osa_caal$status, "available"))
    ss3_capture_diagnostic(ss3diags2::ss3_osatest(diagnostics$osa_caal$value,
      nsim = nsim, alpha = alpha, seed = seed)) else
    ss3_capture_diagnostic(NULL, supported = FALSE, unavailable_reason = diagnostics$osa_caal$reason)
  diagnostics
}

ss3_composition_support <- function(parsed) {
  has_rows <- function(x) is.data.frame(x) && nrow(x) > 0L
  age_rows <- has_rows(parsed$agedbase)
  length_rows <- has_rows(parsed$lendbase)
  age_fit <- has_rows(parsed$age_comp_fit_table)
  length_fit <- has_rows(parsed$len_comp_fit_table)
  list(
    has_age = age_rows || (age_fit && !is.null(parsed$age_data_info)),
    has_length = length_rows || (length_fit && !is.null(parsed$len_data_info)),
    age_residual_rows = age_rows,
    length_residual_rows = length_rows,
    age_fit_rows = if (age_fit) nrow(parsed$age_comp_fit_table) else 0L,
    length_fit_rows = if (length_fit) nrow(parsed$len_comp_fit_table) else 0L
  )
}

ss3_collect_multimodel_diagnostics <- function(model_set, osa_seed = 1L,
                                                osa_simulations = 999L,
                                                osa_alpha = 0.05,
                                                mase_baseline_floor = 0.1,
                                                progress = TRUE) {
  stopifnot(is.list(model_set), length(model_set$models) > 0L,
            !is.null(names(model_set$models)))
  out <- setNames(vector("list", length(model_set$models)), names(model_set$models))
  timing_rows <- list()
  for (id in names(model_set$models)) {
    saved <- model_set$models[[id]]
    if (!is.list(saved) || is.null(saved$parsed)) {
      out[[id]] <- list(model = id,
        status = if (is.list(saved) && length(saved$status)) saved$status else "unavailable",
        error = if (is.list(saved) && length(saved$error)) saved$error else "Saved output could not be read.")
      next
    }
    x <- saved$parsed
    support <- ss3_composition_support(x)
    has_index <- is.data.frame(x$cpue) && nrow(x$cpue) > 0L
    has_age_rows <- support$age_residual_rows
    has_length_rows <- support$length_residual_rows
    has_age <- support$has_age
    has_length <- support$has_length
    unavailable <- function(reason) ss3_capture_diagnostic(NULL, supported = FALSE,
                                                            unavailable_reason = reason)
    timed <- function(component, expr) {
      started <- proc.time()[["elapsed"]]
      if (isTRUE(progress)) cat("[diagnostic] start ", id, ": ", component, "\n", sep = "")
      value <- force(expr)
      seconds <- unname(proc.time()[["elapsed"]] - started)
      timing_rows[[length(timing_rows) + 1L]] <<- data.frame(model = id,
        component = component, elapsed_seconds = seconds,
        status = if (identical(value$status, "calculation_error")) "calculation_error" else value$status,
        stringsAsFactors = FALSE)
      if (isTRUE(progress)) cat("[diagnostic] done ", id, ": ", component, " (",
        format(round(seconds, 3), nsmall = 3), " s; ", value$status, ")\n", sep = "")
      value
    }
    idx <- if (has_index) timed("index_residuals", ss3_capture_diagnostic(ss3diags2::ss3_iresid(x))) else
      unavailable("No saved abundance-index observations.")
    age <- if (has_age) timed("age_residuals", ss3_capture_diagnostic(ss3diags2::ss3_iresid(x, quant = "age"))) else
      unavailable("No saved marginal age-composition observations.")
    pearson_age <- if (has_age_rows) timed("pearson_age", ss3_capture_diagnostic(
      ss3diags2::ss3_resid(x, quant = "age", type = "pearson"))) else
      unavailable(if (has_age) "Raw age-composition rows are absent from the saved parsed output."
        else "No saved marginal age-composition observations.")
    osa_age <- if (has_age_rows) timed("osa_age_residuals", ss3_capture_diagnostic(
      ss3diags2::ss3_resid(x, quant = "age", type = "osa", seed = osa_seed))) else
      unavailable(if (has_age) "Raw age-composition rows are absent from the saved parsed output."
        else "No saved marginal age-composition observations.")
    osa_test <- if (osa_age$status == "available") timed("osa_age_test", ss3_capture_diagnostic(
      ss3diags2::ss3_osatest(osa_age$value, nsim = osa_simulations,
                             alpha = osa_alpha, seed = osa_seed))) else
      unavailable(osa_age$reason)
    osa_length <- if (has_length_rows) timed("osa_length_residuals", ss3_capture_diagnostic(
      ss3diags2::ss3_resid(x, type = "osa", seed = osa_seed))) else
      unavailable(if (has_length) "Raw length-composition rows are absent from the saved parsed output."
        else "No saved length-composition observations.")
    osa_test_length <- if (osa_length$status == "available") timed("osa_length_test", ss3_capture_diagnostic(
      ss3diags2::ss3_osatest(osa_length$value, nsim = osa_simulations,
                             alpha = osa_alpha, seed = osa_seed))) else
      unavailable(osa_length$reason)
    runs_index <- if (idx$status == "available") timed("runs_index", ss3_capture_diagnostic(
      ss3diags2::ss3_runs(idx$value))) else unavailable(idx$reason)
    runs_age <- if (age$status == "available") timed("runs_age", ss3_capture_diagnostic(
      ss3diags2::ss3_runs(age$value))) else unavailable(age$reason)

    retro_set <- model_set$retrospectives[[id]]
    retro_models <- if (is.null(retro_set)) list() else
      retro_set$reports[retro_set$inventory$status == "available"]
    usable_retro <- "retro0" %in% names(retro_models) &&
      any(grepl("^retro-[0-9]+$", names(retro_models)))
    retro <- if (usable_retro) timed("retrospective_statistics", ss3_capture_diagnostic(
      ss3diags2::ss3_retro(retro_models, fwd = TRUE))) else
      unavailable("A validated retro0 and at least one validated negative peel are required.")
    mohn_result <- if (retro$status == "available") timed("mohn_rho",
      ss3_mohn_with_peel_reference_points(retro$value)) else NULL
    mohn <- if (is.null(mohn_result)) unavailable(retro$reason) else
      ss3_capture_diagnostic(mohn_result$value)
    mohn_reference_audit <- if (is.null(mohn_result)) data.frame() else mohn_result$reference_audit

    hindcasts <- setNames(vector("list", 3L), c("cpue", "age", "len"))
    for (quantity in names(hindcasts)) {
      supported <- usable_retro && switch(quantity, cpue = has_index,
        age = has_age, len = has_length)
      reason <- if (!usable_retro) retro$reason else switch(quantity,
        cpue = "No saved abundance-index observations.",
        age = "No saved marginal age-composition observations.",
        len = "No saved length-composition observations.")
      hindcasts[[quantity]] <- if (supported) timed(paste0("hindcast_", quantity), ss3_capture_diagnostic(
        ss3diags2::ss3_hindcast(retro_models, quant = quantity,
                                MAE.base.adj = mase_baseline_floor))) else unavailable(reason)
    }
    out[[id]] <- list(model = id, status = "available", index_residuals = idx,
      age_residuals = age, pearson_age = pearson_age, osa_age = osa_age,
      osa_test = osa_test, osa_length = osa_length, osa_test_length = osa_test_length,
      runs_index = runs_index, runs_age = runs_age,
      retrospective = retro, mohn = mohn, mohn_reference_audit = mohn_reference_audit,
      hindcast = hindcasts,
      has_index = has_index, has_age = has_age, has_length = has_length,
      has_age_rows = has_age_rows, has_length_rows = has_length_rows)
    out[[id]] <- ss3_add_conditional_age_diagnostics(out[[id]], x, osa_seed,
      osa_simulations, osa_alpha)
  }
  attr(out, "timings") <- if (length(timing_rows)) do.call(rbind, timing_rows) else data.frame()
  out
}

# Preserve the native ss3diags2 convention: each saved FLStockR contributes its
# own reference points to ss3_mohn(). Never replace a failed peel reference with
# the full-assessment value. A zero/non-finite member invalidates that peel's
# associated equilibrium reference-point set; relative rho is then unavailable.
ss3_mohn_with_peel_reference_points <- function(retrospective) {
  if (!is.list(retrospective) || length(retrospective) < 2L ||
      is.null(names(retrospective)) || any(!nzchar(names(retrospective)))) {
    stop("Mohn's rho requires named saved retrospective stocks including retro0 and at least one peel.")
  }
  ref_value <- function(refs, parameter) {
    if (is.null(refs) || is.null(dimnames(refs)$params) ||
        !parameter %in% dimnames(refs)$params) return(NA_real_)
    suppressWarnings(as.numeric(refs[parameter]))[[1L]]
  }
  audit <- lapply(names(retrospective), function(peel) {
    stock <- retrospective[[peel]]
    refs <- tryCatch(FLCore::refpts(stock), error = function(e) NULL)
    b0 <- ref_value(refs, "B0")
    btgt <- ref_value(refs, "Btgt")
    msy <- ref_value(refs, "MSY")
    ftgt <- ref_value(refs, "Ftgt")
    # Btgt is derived from the peel's unfished equilibrium. Treat the biomass
    # and fishing ratios as unavailable when the associated native equilibrium
    # solution is incomplete (e.g. zero MSY/Ftgt), even if a residual Btgt is
    # numerically positive. This avoids presenting failed solver output as a
    # valid scale denominator.
    valid_set <- all(is.finite(c(b0, btgt, msy, ftgt))) &&
      all(c(b0, btgt, msy, ftgt) > 0)
    reason <- if (valid_set) "" else paste0(
      "Native peel equilibrium reference-point set is invalid or zero (B0=",
      format(b0, digits = 6), ", Btgt=", format(btgt, digits = 6),
      ", MSY=", format(msy, digits = 6), ", Ftgt=", format(ftgt, digits = 6),
      "); relative diagnostics are unavailable and no full-assessment reference was substituted.")
    data.frame(peel = as.character(peel),
      reference_basis = "independently estimated native peel reference points",
      native_B0 = b0, native_Btgt = btgt, native_MSY = msy, native_Ftgt = ftgt,
      status = if (valid_set) "valid" else "invalid",
      reason = reason, stringsAsFactors = FALSE)
  })
  audit <- do.call(rbind, audit)
  rownames(audit) <- NULL

  # ss3_mohn performs the established rho/fcrho calculations using each
  # FLStockR's own refpts. Absolute SSB and F results remain available even if
  # an equilibrium reference point failed for a peel.
  values <- as.data.frame(ss3diags2::ss3_mohn(retrospective,
    quants = c("SSB", "F", "B/Btgt", "F/Ftgt")))
  invalid_peels <- audit$peel[audit$status != "valid"]
  if (length(invalid_peels)) {
    invalid_rows <- values$quant %in% c("B/Btgt", "F/Ftgt") &
      values$peel %in% invalid_peels
    values$rho[invalid_rows] <- NA_real_
    values$fcrho[invalid_rows] <- NA_real_
    # ss3_mohn's Combined row is a mean over the complete peel set. If any
    # member is invalid, report the combined relative statistic as unavailable.
    combined <- values$quant %in% c("B/Btgt", "F/Ftgt") & values$peel == "Combined"
    values$rho[combined] <- NA_real_
    values$fcrho[combined] <- NA_real_
  }
  list(value = values, reference_audit = audit, status = "available")
}

ss3_apply_mohn_rho_screen <- function(scorecard, rho_range = c(-0.22, 0.30)) {
  if (!is.null(rho_range) && (length(rho_range) != 2L ||
      any(!is.finite(rho_range)) || rho_range[[1L]] > rho_range[[2L]])) {
    stop("A valid Mohn's rho screening range is required; the established default is -0.22 to 0.30.")
  }
  if (!is.data.frame(scorecard) ||
      !all(c("diagnostic", "value", "threshold", "status") %in% names(scorecard))) {
    stop("Scorecard must contain diagnostic, value, threshold, and status columns.")
  }
  rho_rows <- grepl("^(SSB|F|B/Btgt|F/Ftgt) (rho|fcrho)$", scorecard$diagnostic)
  if (!any(rho_rows)) return(scorecard)
  if (is.null(rho_range)) {
    # Keep the threshold provenance already carried by the saved scorecard
    # (for example, "not configured"). A missing range means these values
    # cannot be scored; it does not establish a new threshold label.
    values <- suppressWarnings(as.numeric(as.character(scorecard$value[rho_rows])))
    scorecard$status[rho_rows] <- ifelse(is.finite(values), "not_scored", "unavailable")
    return(scorecard)
  }
  values <- suppressWarnings(as.numeric(as.character(scorecard$value[rho_rows])))
  finite <- is.finite(values)
  threshold <- paste(format(rho_range[[1L]], trim = TRUE), "to",
    format(rho_range[[2L]], trim = TRUE))
  statuses <- rep("unavailable", length(values))
  statuses[finite] <- ifelse(values[finite] >= rho_range[[1L]] &
    values[finite] <= rho_range[[2L]], "screen_pass", "screen_fail")
  scorecard$threshold[rho_rows] <- threshold
  scorecard$status[rho_rows] <- statuses
  scorecard
}

ss3_update_scorecard_mohn <- function(scorecard, mohn, rho_range = c(-0.22, 0.30)) {
  if (!is.data.frame(scorecard) || !is.data.frame(mohn) || !nrow(mohn) ||
      !all(c("diagnostic", "value", "status") %in% names(scorecard))) return(scorecard)
  combined <- mohn[as.character(mohn$peel) == "Combined", , drop = FALSE]
  for (i in seq_len(nrow(combined))) {
    for (field in c("rho", "fcrho")) {
      label <- paste(as.character(combined$quant[[i]]), field)
      at <- which(as.character(scorecard$diagnostic) == label)
      if (!length(at)) next
      value <- suppressWarnings(as.numeric(combined[[field]][[i]]))
      scorecard$value[at] <- value
      scorecard$status[at] <- if (!is.finite(value)) "unavailable" else "not_scored"
    }
  }
  ss3_apply_mohn_rho_screen(scorecard, rho_range)
}

ss3_multimodel_scorecard <- function(diagnostics, runs_p_threshold = 0.05,
                                     adjusted_mase_threshold = 1,
                                     rho_range = c(-0.22, 0.30)) {
  if (!is.null(rho_range) && (length(rho_range) != 2L ||
      any(!is.finite(rho_range)) || rho_range[[1L]] > rho_range[[2L]])) {
    stop("A valid Mohn's rho screening range is required; the established default is -0.22 to 0.30.")
  }
  rows <- list()
  add <- function(model, diagnostic, value, threshold, status) {
    rows[[length(rows) + 1L]] <<- data.frame(model = model, diagnostic = diagnostic,
      value = as.numeric(value), threshold = paste(threshold, collapse = " to "),
      status = status, stringsAsFactors = FALSE)
  }
  add_result <- function(model, label, result, value_column, threshold, rule) {
    if (result$status != "available") {
      add(model, label, NA_real_, threshold, result$status)
      return(invisible(NULL))
    }
    d <- as.data.frame(result$value)
    if (!nrow(d) || !value_column %in% names(d)) {
      add(model, label, NA_real_, threshold, "unavailable")
      return(invisible(NULL))
    }
    for (i in seq_len(nrow(d))) {
      value <- suppressWarnings(as.numeric(d[[value_column]][[i]]))
      detail <- if ("index" %in% names(d)) paste0(label, ": ", d$index[[i]]) else label
      pass <- if (!is.finite(value)) NA else rule(value)
      status <- if (is.na(pass)) "unavailable" else if (pass) "screen_pass" else "screen_fail"
      add(model, detail, value, threshold, status)
    }
  }
  for (id in names(diagnostics)) {
    d <- diagnostics[[id]]
    if (!identical(d$status, "available")) next
    add_result(id, "Runs index", d$runs_index, "runs.p", runs_p_threshold,
               function(x) x >= runs_p_threshold)
    for (quantity in names(d$hindcast)) {
      h <- d$hindcast[[quantity]]
      if (h$status != "available") {
        add(id, paste("Adjusted MASE", quantity), NA_real_, adjusted_mase_threshold, h$status)
        next
      }
      mase <- h$value$mase
      if (!is.data.frame(mase) || !nrow(mase)) {
        add(id, paste("Adjusted MASE", quantity), NA_real_, adjusted_mase_threshold,
            "unavailable")
        next
      }
      for (i in seq_len(nrow(mase))) {
        value <- as.numeric(mase$MASE.adj[[i]])
        add(id, paste("Adjusted MASE", quantity, mase$index[[i]], sep = ": "), value,
            adjusted_mase_threshold, if (!is.finite(value)) "unavailable" else
              if (value < adjusted_mase_threshold) "screen_pass" else "screen_fail")
      }
    }
    if (is.null(rho_range)) {
      if (d$mohn$status != "available") {
        add(id, "Mohn rho / forecast rho", NA_real_, "not configured", "not_scored")
      } else {
        combined <- as.data.frame(d$mohn$value)
        combined <- combined[combined$peel == "Combined", , drop = FALSE]
        for (i in seq_len(nrow(combined))) for (field in c("rho", "fcrho"))
          add(id, paste(combined$quant[[i]], field), combined[[field]][[i]],
              "not configured", "not_scored")
      }
    } else if (d$mohn$status != "available") {
      for (quantity in c("SSB", "F", "B/Btgt", "F/Ftgt")) for (field in c("rho", "fcrho"))
        add(id, paste(quantity, field), NA_real_, rho_range, d$mohn$status)
    } else {
      combined <- as.data.frame(d$mohn$value)
      combined <- combined[combined$peel == "Combined", , drop = FALSE]
      for (i in seq_len(nrow(combined))) for (field in c("rho", "fcrho")) {
        value <- as.numeric(combined[[field]][[i]])
        pass <- is.finite(value) && value >= rho_range[[1L]] && value <= rho_range[[2L]]
        add(id, paste(combined$quant[[i]], field), value, rho_range,
            if (!is.finite(value)) "unavailable" else if (pass) "screen_pass" else "screen_fail")
      }
    }
  }
  if (!length(rows)) return(data.frame(model = character(), diagnostic = character(),
    value = numeric(), threshold = character(), status = character()))
  ss3_apply_mohn_rho_screen(do.call(rbind, rows), rho_range)
}

ss3_multimodel_parameter_table <- function(model_set) {
  ids <- names(model_set$models)
  tables <- lapply(ids, function(id) {
    saved <- model_set$models[[id]]
    if (!is.list(saved) || is.null(saved$parsed) ||
        !is.data.frame(saved$parsed$parameters)) return(NULL)
    x <- saved$parsed$parameters
    x$model <- id
    x
  })
  tables <- Filter(Negate(is.null), tables)
  if (!length(tables)) return(list(estimates = data.frame(), comparability = data.frame()))
  estimates <- ss3_bind_rows(tables)
  key <- if ("Num" %in% names(estimates)) paste(estimates$Num, estimates$Label, sep = "|") else estimates$Label
  groups <- split(estimates, key)
  comparability <- do.call(rbind, lapply(groups, function(x) {
    signature <- interaction(x$Phase, x$Min, x$Max, drop = TRUE, lex.order = TRUE)
    data.frame(parameter = as.character(x$Label[[1L]]), number = if ("Num" %in% names(x)) x$Num[[1L]] else NA_integer_,
      models_present = length(unique(x$model)), required_models = length(ids),
      structural_comparability = if (length(unique(x$model)) == length(ids) && length(unique(signature)) == 1L)
        "same label, phase, and printed bounds" else "not directly aligned",
      stringsAsFactors = FALSE)
  }))
  list(estimates = estimates, comparability = comparability)
}
