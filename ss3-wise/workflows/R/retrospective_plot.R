# Plot saved retrospective stocks using native ss3diags2 visual conventions.
# Ratios and annotations use the peel-specific targets of the saved Mohn results.
ss3_plot_saved_retrospective <- function(diagnostics) {
  retro <- diagnostics$retrospective
  if (!is.list(retro) || !identical(retro$status, "available") ||
      is.null(retro$value)) stop("Saved retrospective stocks are unavailable.")
  stocks <- retro$value
  audit <- diagnostics$mohn_reference_audit
  valid_peels <- if (is.data.frame(audit) && all(c("peel", "status") %in% names(audit))) {
    as.character(audit$peel[!is.na(audit$status) & audit$status == "valid"])
  } else {
    names(stocks)[vapply(seq_along(stocks), function(i) {
      refs <- tryCatch(FLCore::refpts(stocks[[i]]), error = function(e) NULL)
      params <- dimnames(refs)$params
      if (is.null(refs) || !all(c("Btgt", "Ftgt") %in% params)) return(FALSE)
      vals <- as.numeric(refs[c("Btgt", "Ftgt")])
      all(is.finite(vals) & vals > 0)
    }, logical(1))]
  }
  valid <- length(stocks) > 1L && names(stocks)[1L] %in% valid_peels &&
    any(names(stocks)[-1L] %in% valid_peels)
  quantities <- c("SSB", "F", if (isTRUE(valid)) c("B/Btgt", "F/Ftgt"))
  p <- ss3diags2::ss3plot_retro(stocks, type = quantities, fcast = TRUE, ncol = 2L)
  if (isTRUE(valid) && length(setdiff(names(stocks), valid_peels))) {
    # Keep absolute trajectories for every peel, omitting invalid relative
    # series without replacing their denominators with the reference run's.
    for (layer in p$layers) {
      data <- layer$data
      if (is.data.frame(data) && all(c("quant", "peel") %in% names(data))) {
        data <- as.data.frame(data)
        keep <- !as.character(data$quant) %in% c("B/Btgt", "F/Ftgt") |
          as.character(data$peel) %in% valid_peels
        layer$data <- data[keep, , drop = FALSE]
      }
    }
  }
  mohn <- diagnostics$mohn$value
  labels <- c(SSB = "SSB", F = "F", `B/Btgt` = "B/Btarget", `F/Ftgt` = "F/Ftarget")
  if (is.data.frame(mohn) && all(c("quant", "peel", "rho", "fcrho") %in% names(mohn))) {
    for (q in quantities) {
      row <- mohn[as.character(mohn$quant) == q & mohn$peel == "Combined", , drop = FALSE]
      if (nrow(row) == 1L && is.finite(row$rho)) {
        labels[q] <- paste0(labels[q], ": rho = ", sprintf("%.2f", row$rho),
          if (is.finite(row$fcrho)) sprintf(" (%.2f)", row$fcrho) else "")
      }
    }
  }
  p <- p + ggplot2::facet_wrap(~quant, scales = "free_y", ncol = 2L,
    labeller = ggplot2::as_labeller(labels))
  if (isTRUE(valid)) {
    lines <- data.frame(quant = factor(c("B/Btgt", "F/Ftgt"), levels = quantities), y = 1)
    p <- p + ggplot2::geom_hline(data = lines, ggplot2::aes(yintercept = y),
      inherit.aes = FALSE, linetype = "dotted", colour = "grey40")
  }
  ss3_check_retrospective_panels(p, require_relative = isTRUE(valid))
  p
}

# Check rendered facets and the relative reference line without running SS3.
ss3_check_retrospective_panels <- function(plot, require_relative = TRUE) {
  built <- ggplot2::ggplot_build(plot)
  panels <- as.character(built$layout$layout$quant)
  expected <- c("SSB", "F", if (require_relative) c("B/Btgt", "F/Ftgt"))
  stopifnot(identical(panels, expected))
  if (require_relative) {
    lines <- Filter(function(layer) inherits(layer$geom, "GeomHline"), plot$layers)
    stopifnot(length(lines) == 1L, all(lines[[1L]]$data$y == 1),
      identical(as.character(lines[[1L]]$data$quant), c("B/Btgt", "F/Ftgt")))
  }
  invisible(panels)
}
