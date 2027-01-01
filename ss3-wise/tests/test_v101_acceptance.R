# Saved-output regression checks. Run from the StockPilot root.
source("ss3-wise/workflows/R/distribution_map.R")
source("ss3-wise/workflows/R/population_biology_plots.R")
source("ss3-wise/presentation/validate_slide_manifest.R")
`%||%` <- function(x, y) if (is.null(x)) y else x

root <- Sys.getenv("STOCKPILOT_TEST_ROOT", unset = "")
stopifnot(nzchar(root), dir.exists(root))
results <- character()
pass <- function(name) {
  results <<- c(results, name)
  cat("PASS", name, "\n")
}
map_manifest <- utils::read.csv("assets/geography/example-polygons.csv", stringsAsFactors = FALSE)
stopifnot(identical(sort(map_manifest$stock_id), c("S052", "S098", "S137")),
  identical(toupper(unname(as.character(tools::sha256sum(file.path("assets/geography", map_manifest$archive))))),
    map_manifest$sha256))
pass("Three exact bundled polygon archive hashes")

missing_map <- ss3_resolve_reporting_map(list(stock_code = "other-test-stock",
  database_root = file.path(root, "absent-database")), root, list(), root, "test")
stopifnot(identical(missing_map$reason_code, "database_unavailable"),
  grepl("https://github.com/akatan999/SS-worldwide-database", missing_map$warning, fixed = TRUE),
  grepl("All other assessment, diagnostic, forecast and reporting modules will continue normally.",
    missing_map$warning, fixed = TRUE))
present_database <- ss3_resolve_reporting_map(list(stock_code = "other-test-stock",
  database_root = root), root, list(), root, "test")
stopifnot(!identical(present_database$status, "available"),
  !identical(present_database$reason_code, "database_unavailable"),
  grepl("No exact database stock directory", present_database$warning, fixed = TRUE))
pass("Missing database and missing polygon produce different non-blocking warnings")

test_model <- list(inputs = list(dir = root), Control_File = "absent-test.ctl",
  endgrowth = data.frame(Sex = c(1L, 2L, 2L), Age_Beg = c(0, 0, 1),
    Herma_Trans = c(NA_real_, 0, .4)))
plot_info <- data.frame(native_function = c("r4ss::SSplotBiology", "r4ss::SSplotBiology"),
  subplot = c("31", "32"))
biology <- ss3_hermaphroditism_info(test_model, plot_info)
stopifnot(identical(biology$status, "available"), identical(biology$direction, "male-to-female"),
  is.na(biology$first_age), !identical(ss3_hermaphroditism_info(test_model)$status, "available"))
test_model$endgrowth$Herma_Trans[[1L]] <- .2
stopifnot(identical(ss3_hermaphroditism_info(test_model, plot_info)$status,
  "applicable_but_unavailable"))
pass("Native sex transition survives absent control file and ambiguous direction is rejected")

fixture <- file.path(root, "negative-inventory.csv")
minimal_req <- file.path(root, "negative-manifest.csv")
req <- utils::read.csv("ss3-wise/presentation/canonical-slide-manifest.csv", stringsAsFactors = FALSE)
utils::write.csv(req[req$slide_id == "title-slide", ], minimal_req, row.names = FALSE)
inv <- data.frame(slide_id = c("title-slide", "identity"), topic_key = c("title", "data"),
  vertical = c(0L, 0L))
utils::write.csv(inv, fixture, row.names = FALSE)
missing_required <- ss3_validate_slide_manifest(fixture, manifest_file = minimal_req,
  distribution_map_expected = TRUE,
  required_scientific_slides = "male-to-female-transition-probability-by-age")
absent_allowed <- ss3_validate_slide_manifest(fixture, manifest_file = minimal_req)
stopifnot(identical(attr(missing_required, "validation_status"), "failed"),
  identical(attr(absent_allowed, "validation_status"), "passed"),
  sum(missing_required$status %in% c("missing_or_invalid", "missing_or_wrong_topic")) == 2L)
pass("Manifest rejects missing expected map and scientific slide, permits unavailable optional geography")

