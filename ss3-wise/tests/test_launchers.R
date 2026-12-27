# Static and preflight checks only. No SS3 executable required.
source("config/preflight.R")
source("ss3-wise/workflows/R/model_execution.R")
local({
  input <- tempfile("stockpilot-source-")
  dir.create(input)
  expect_error <- function(expr, pattern) {
    result <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(result, "error"), grepl(pattern, conditionMessage(result)))
  }
  out <- "outputs/launcher-test"
  expect_error(stockpilot_prepare_run(input, file.path(input, "bad"), "review", list()),
    "outside")
  expect_error(stockpilot_prepare_run(input, out, "presentation",
    list(presentation = list(introduction_asset_dir = input))), "Missing or empty")
  cfg <- stockpilot_prepare_run(input, out, "presentation", list())
  stopifnot(cfg$presentation_output == "modular",
    cfg$presentation$hierarchical_output_path == file.path(out, "StockPilot-full.html"))
  cfg <- stockpilot_prepare_run(input, out, "presentation", list(presentation_output = "linear"))
  stopifnot(is.null(cfg$presentation$hierarchical_output_path))
  expect_error(stockpilot_prepare_run(input, out, "presentation",
    list(presentation = list(navigation_layout = "modular"))), "linear navigation")
  expect_error(stockpilot_prepare_run(input, out, "presentation",
    list(presentation = list(content_mode = "custom"))), "Custom requires")
  source("ss3-wise/presentation/validate_slide_manifest.R", local = TRUE)
  inventory <- tempfile(fileext = ".csv")
  available <- tempfile(fileext = ".csv")
  write.csv(data.frame(slide_id = "production-process-error", topic_key = "reference-points"),
    inventory, row.names = FALSE)
  write.csv(data.frame(component = "process_tables", status = "available"),
    available, row.names = FALSE)
  checked <- ss3_validate_slide_manifest(inventory_file = inventory, availability_file = available)
  stopifnot(identical(checked$status[checked$slide_id == "process-diagnostics"], "missing_or_wrong_topic"))
  stopifnot(all(c("copy_par", "copy_exe") %in% names(formals(r4ss::copy_SS_inputs))),
    all(c("years", "newsubdir", "exe") %in% names(formals(r4ss::retro))),
    all(c("dir", "exe", "console_output_file") %in% names(formals(r4ss::run))))
})
cat("Launcher preflight checks passed. No models executed.\n")
