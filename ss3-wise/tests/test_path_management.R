source("ss3-wise/workflows/R/path_management.R")

long_directory <- paste0("C:/tmp/", paste(rep("nested-123456", 15L), collapse = "/"))
resolved <- ss3_resolve_artifact_path(long_directory,
  paste0(paste(rep("descriptive-stock-assessment", 8L), collapse = "_"), ".html"),
  "assessment.html")
stopifnot(isTRUE(resolved$compacted), basename(resolved$path) == "assessment.html",
  ss3_path_is_safe(resolved$path, 240L))

long_final <- paste0("C:/", paste(rep("x", 245L), collapse = ""), ".html")
rejected <- tryCatch({ ss3_assert_safe_path(long_final, "test destination"); FALSE },
  error = function(e) grepl("shorter final output directory", conditionMessage(e), fixed = TRUE))
stopifnot(isTRUE(rejected))
root_rejected <- tryCatch({ ss3_assert_output_root_budget(long_final, 80L); FALSE },
  error = function(e) grepl("Choose a shorter final output directory", conditionMessage(e), fixed = TRUE))
stopifnot(isTRUE(root_rejected))

# Exercise a real nested working directory, not only a synthetic path string.
deep_root <- file.path(tempdir(), paste0("long-path-test-", Sys.getpid()))
deep_dir <- deep_root
for (i in seq_len(2L)) deep_dir <- file.path(deep_dir, paste0("long-component-", sprintf("%02d", i), "-1234567890"))
dir.create(deep_dir, recursive = TRUE, showWarnings = FALSE)
stopifnot(dir.exists(deep_dir), ss3_path_is_safe(deep_dir, 240L))
actual <- ss3_resolve_artifact_path(deep_dir,
  paste0(paste(rep("long-descriptive-scientific-asset-name", 3L), collapse = "-"), ".png"),
  "fig-01.png")
stopifnot(isTRUE(actual$compacted), ss3_path_is_safe(actual$path, 240L))
writeBin(as.raw(c(1, 2, 3)), actual$path)
stopifnot(file.exists(actual$path), file.info(actual$path)$size == 3L)

staging <- ss3_short_staging_dir("sp-test-")
stopifnot(dir.exists(staging), ss3_path_is_safe(staging, 240L))
unlink(staging, recursive = TRUE, force = TRUE)
managed <- ss3_managed_working_dir(normalizePath(".", winslash = "/"), "phase15", "path-test")
stopifnot(dir.exists(managed), ss3_path_is_safe(managed, 240L))
unlink(managed, recursive = TRUE, force = TRUE)
unlink(deep_root, recursive = TRUE, force = TRUE)

cat("Windows path budget and compact artifact tests passed.\n")
