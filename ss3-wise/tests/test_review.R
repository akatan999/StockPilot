# Synthetic checks for the generic single-assessment entry point and missing-report handling.
source(file.path("ss3-wise", "workflows", "R", "load_workflows.R"))
ss3_load_workflows(envir = environment())

base <- tempfile("ss3-wise-review-")
input <- file.path(base, "assessment")
output <- file.path(base, "review")
dir.create(input, recursive = TRUE)
result <- ss3_review_assessment(input, output, assessment_id = "input-only",
                                render_html = FALSE)
stopifnot(result$bundle$read_status == "unavailable",
          all(result$bundle$diagnostic_status$status == "unavailable"),
          file.exists(file.path(output, "diagnostic-status.csv")),
          all(result$bundle$source_integrity$status == "unchanged"))

guarded <- tryCatch({
  ss3_review_assessment(input, file.path(input, "inside"), render_html = FALSE)
  FALSE
}, error = function(e) grepl("outside the assessment directory", conditionMessage(e), fixed = TRUE))
stopifnot(guarded)
cat("Synthetic generic-review and missing-report checks passed.\n")
