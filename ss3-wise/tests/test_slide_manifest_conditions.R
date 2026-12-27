source("ss3-wise/presentation/validate_slide_manifest.R")

local({
tmp <- tempfile("stockpilot-manifest-")
dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
availability <- data.frame(component = c("catch_fit", "abundance_index_fit", "selectivity",
  "age_composition_fit"),
  status = rep("available", 4), stringsAsFactors = FALSE)
utils::write.csv(availability, file.path(tmp, "presentation-slide-availability.csv"), row.names = FALSE)
utils::write.csv(data.frame(status = "available", bases = "assessment_target;MSY"),
  file.path(tmp, "reference-point-comparison-availability.csv"), row.names = FALSE)
diag <- data.frame(module = c("runs_tests", "retrospective_analysis", "hindcast_mase",
  "osa_statistical_tests"), status = rep("available", 4), stringsAsFactors = FALSE)
utils::write.csv(diag, file.path(tmp, "diagnostic-module-coverage.csv"), row.names = FALSE)

inventory <- data.frame(slide_id = c("title-slide", "catch-fit-1", "compositions", "osa-results-group-1", "reference-point-kobe",
    "retrospective", "mohn-rho", "hindcast", "runs"),
  topic_key = c("title", "model", "model", "diagnostics", "results", "diagnostics", "diagnostics", "diagnostics", "diagnostics"),
  stringsAsFactors = FALSE)
inventory_path <- file.path(tmp, "inventory.csv")
utils::write.csv(inventory, inventory_path, row.names = FALSE)

check <- ss3_validate_slide_manifest(inventory_file = inventory_path,
  availability_file = file.path(tmp, "presentation-slide-availability.csv"),
  output_file = NULL)
status <- setNames(as.character(check$status), as.character(check$slide_id))
stopifnot(identical(status[["catch-fit"]], "present"))
stopifnot(identical(status[["compositions"]], "present"))
stopifnot(identical(status[["osa-results"]], "present"))
stopifnot(identical(status[["reference-point-kobe"]], "present"))
stopifnot(identical(status[["retrospective"]], "present"))
stopifnot(identical(status[["mohn-rho"]], "present"))
stopifnot(identical(status[["hindcast"]], "present"))
stopifnot(identical(status[["runs"]], "present"))

diag$status[diag$module == "retrospective_analysis"] <- "not_applicable"
utils::write.csv(diag, file.path(tmp, "diagnostic-module-coverage.csv"), row.names = FALSE)
check_unavailable <- ss3_validate_slide_manifest(inventory_file = inventory_path,
  availability_file = file.path(tmp, "presentation-slide-availability.csv"), output_file = NULL)
status_unavailable <- setNames(as.character(check_unavailable$status),
  as.character(check_unavailable$slide_id))
stopifnot(identical(status_unavailable[["retrospective"]],
  "skipped_unavailable_or_not_requested"))
cat("Conditional slide availability checks passed.\n")
})
