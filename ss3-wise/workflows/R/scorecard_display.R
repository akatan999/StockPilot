# Display the existing saved single-model scores with the native ss3diags2 plotter.
# This module does not recompute diagnostic values or thresholds.

ss3_scorecard_labels <- function(labels) {
  labels <- gsub("^Adjusted MASE: cpue:", "Adjusted MASE: abundance index:", labels)
  labels <- gsub("^Adjusted MASE: len:", "Adjusted MASE: length composition:", labels)
  labels <- gsub("^Adjusted MASE: age:", "Adjusted MASE: marginal age composition:", labels)
  labels <- gsub("^Adjusted MASE: con:", "Adjusted MASE: conditional age-at-length:", labels)
  labels <- sub("^Adjusted MASE age$", "Adjusted MASE: marginal age composition", labels)
  labels
}

ss3wise_scorecard <- function(scores, model_label) {
  required <- c("diagnostic", "value", "threshold", "status")
  if (!is.data.frame(scores) || !all(required %in% names(scores))) {
    stop("Saved scorecard must contain diagnostic, value, threshold, and status columns.")
  }
  if ("model" %in% names(scores) && length(unique(scores$model)) > 1L) {
    stop("The single-model scorecard received more than one model.")
  }
  scores <- scores[, required, drop = FALSE]
  if (!nrow(scores)) {
    summary <- data.frame(Model = model_label, PASS = 0L, FAIL = 0L, Available = 0L,
      `PASS (%)` = NA_real_, `FAIL (%)` = NA_real_,
      check.names = FALSE, stringsAsFactors = FALSE)
    display <- data.frame(Diagnostic = character(), Value = numeric(),
      Threshold = character(), Status = character(), stringsAsFactors = FALSE)
    return(list(native = list(table = data.table::data.table(model = model_label),
      values = data.table::data.table(model = character(), criterion = character(),
        value = numeric(), pass = integer())), summary = summary, display = display))
  }
  scores$diagnostic <- as.character(scores$diagnostic)
  if (anyDuplicated(scores$diagnostic)) stop("Saved diagnostic labels must be unique.")
  values <- suppressWarnings(as.numeric(as.character(scores$value)))
  statuses <- as.character(scores$status)
  pass <- ifelse(statuses == "screen_pass", 1L,
    ifelse(statuses == "screen_fail", 0L, NA_integer_))
  score_values <- data.table::data.table(model = model_label,
    criterion = scores$diagnostic, value = values, pass = pass)
  score_table <- data.table::as.data.table(data.frame(model = model_label,
    as.list(stats::setNames(as.list(pass), scores$diagnostic)),
    check.names = FALSE, stringsAsFactors = FALSE))
  n_pass <- sum(pass == 1L, na.rm = TRUE)
  n_fail <- sum(pass == 0L, na.rm = TRUE)
  available <- n_pass + n_fail
  summary <- data.frame(Model = model_label, PASS = n_pass, FAIL = n_fail,
    Available = available,
    `PASS (%)` = if (available) 100 * n_pass / available else NA_real_,
    `FAIL (%)` = if (available) 100 * n_fail / available else NA_real_,
    check.names = FALSE, stringsAsFactors = FALSE)
  display <- data.frame(Diagnostic = scores$diagnostic,
    Value = values, Threshold = as.character(scores$threshold),
    Status = unname(c(screen_pass = "PASS", screen_fail = "FAIL",
      unavailable = "Unavailable", not_scored = "Not scored",
      calculation_error = "Calculation error")[statuses]),
    check.names = FALSE, stringsAsFactors = FALSE)
  display$Status[is.na(display$Status)] <- "Unavailable"
  list(native = list(table = score_table, values = score_values),
    summary = summary, display = display)
}

ss3wise_scorecard_plot <- function(scorecard) {
  if (!requireNamespace("ss3diags2", quietly = TRUE)) {
    stop("The installed ss3diags2 scorecard plotter is required.")
  }
  if (!nrow(scorecard$native$values)) return(NULL)
  p <- ss3diags2::ss3plot_scorecard(scorecard$native, values = FALSE,
    text = FALSE)
  raw <- p$data
  raw$lab <- ifelse(is.na(raw$pass), "-", as.character(as.integer(raw$pass)))
  model <- as.character(scorecard$summary$Model[[1L]])
  summary <- scorecard$summary
  summary_rows <- data.frame(model = model,
    criterion = c("PASS (%)", "FAIL (%)"),
    value = c(summary[["PASS (%)"]], summary[["FAIL (%)"]]),
    pass = NA_integer_, res = "summary",
    lab = ifelse(is.finite(c(summary[["PASS (%)"]], summary[["FAIL (%)"]])),
      sprintf("%.1f%%", c(summary[["PASS (%)"]], summary[["FAIL (%)"]])), "NA"),
    stringsAsFactors = FALSE)
  levels <- c("PASS (%)", "FAIL (%)", levels(raw$criterion))
  raw$criterion <- factor(as.character(raw$criterion), levels = levels)
  summary_rows$model <- factor(summary_rows$model, levels = levels(raw$model))
  summary_rows$criterion <- factor(summary_rows$criterion, levels = levels)
  summary_rows$res <- factor(summary_rows$res,
    levels = c("pass", "fail", "unavailable", "summary"))
  raw$res <- factor(as.character(raw$res),
    levels = c("pass", "fail", "unavailable", "summary"))
  p$data <- rbind(raw, summary_rows)
  p + ggplot2::geom_text(ggplot2::aes(label = lab), size = 3.2) +
    ggplot2::scale_y_discrete(labels = ss3_scorecard_labels) +
    ggplot2::scale_fill_manual(values = c(pass = "#A5D66F",
      fail = "#F4A184", unavailable = "#D9D9D9", summary = "#A9CBE6"),
      breaks = c("pass", "fail", "unavailable", "summary"),
      labels = c("PASS = 1", "FAIL = 0", "Unavailable", "Summary"),
      name = NULL, drop = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 0),
      panel.grid = ggplot2::element_blank())
}
