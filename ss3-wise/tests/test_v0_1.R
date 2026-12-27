# Synthetic, deterministic tests. Run from the project root with Rscript --vanilla.
source(file.path("ss3-wise", "workflows", "R", "assessment.R"))

fixture <- tempfile("ss3-wise-synthetic-")
dir.create(fixture)
writeLines(c(
  "#V3.30.24.00;_safe;_compile_date:_Sep 10 2025",
  "StartTime: Sat Apr 25 23:41:24 2026",
  "EndTime: Sat Apr 25 23:41:44 2026",
  "Data_File: synthetic.dat",
  "Control_File: synthetic.ctl",
  "Convergence_Level: 6.71145e-05 is_final_gradient",
  "Hessian: 337.804 is ln(determinant).",
  "Final_phase: 6",
  "N_iterations: 983",
  "total_LogL: 1192.88"
), file.path(fixture, "Report.sso"))
writeLines("synthetic input", file.path(fixture, "synthetic.dat"))
writeLines("synthetic control", file.path(fixture, "synthetic.ctl"))
writeLines("synthetic starter", file.path(fixture, "starter.ss"))

header <- ss3_read_report_header(file.path(fixture, "Report.sso"))
stopifnot(header$version_build == "3.30.24.00;_safe;_compile_date:_Sep 10 2025")
stopifnot(header$convergence_level == "6.71145e-05")
stopifnot(header$hessian_log_determinant == "337.804")
stopifnot(header$final_phase == "6", header$iterations == "983", header$objective == "1192.88")
writeLines(c(" - final statistics:",
             "Function value 1.1929e+03; maximum gradient component mag 6.7115e-05",
             "Exit code = 1; converg criter 1.0000e-04"), file.path(fixture, "ss3.log"))
log_summary <- ss3_read_log_summary(file.path(fixture, "ss3.log"))
stopifnot(log_summary$status == "log-fields-read",
          log_summary$final_gradient_magnitude == "6.7115e-05",
          log_summary$convergence_criterion == "1.0000e-04")
writeLines(readLines(file.path(fixture, "ss3.log")), file.path(fixture, "ss.log"))
stopifnot(basename(ss3_saved_log_path(fixture)) == "ss3.log")
file.remove(file.path(fixture, "ss3.log"))
stopifnot(basename(ss3_saved_log_path(fixture)) == "ss.log",
          ss3_read_log_summary(ss3_saved_log_path(fixture))$status == "log-fields-read")

found <- ss3_discover(fixture)
stopifnot(nrow(found) == 1L, found$has_report, found$has_input,
          found$status == "saved-output-candidate")
inv <- ss3_inventory(fixture)
stopifnot(nrow(inv) == 5L, all(nchar(inv$sha256) == 64L),
          identical(inv$relative_path, sort(inv$relative_path)))
input_only <- file.path(fixture, "input-only")
dir.create(input_only)
writeLines("synthetic starter", file.path(input_only, "starter.ss"))
input_found <- ss3_discover(fixture)
stopifnot(nrow(input_found) == 2L,
          input_found$status[input_found$model_dir == normalizePath(input_only, winslash = "/")] ==
            "input-only-candidate")
missing_saved <- tryCatch(ss3_read_saved_output(input_only),
                         error = function(e) conditionMessage(e))
stopifnot(grepl("Report.sso is missing", missing_saved, fixed = TRUE))
missing_report <- tryCatch(ss3_read_report_header(file.path(input_only, "absent.sso")),
                          error = function(e) conditionMessage(e))
stopifnot(grepl("file.exists", missing_report, fixed = TRUE))
writeLines("#V3.30.24.00", file.path(input_only, "Report.sso"))
partial <- ss3_read_report_header(file.path(input_only, "Report.sso"))
stopifnot(is.na(partial$convergence_level), is.na(partial$objective))
partial_convergence <- ss3_convergence_summary(list(
  parsed = list(maximum_gradient_component = 0.1),
  report_header = partial))
stopifnot(nrow(partial_convergence) == 5L,
          partial_convergence$r4ss_parsed_value[[1L]] == 0.1,
          all(is.na(partial_convergence$r4ss_parsed_value[-1L])))
unlink(fixture, recursive = TRUE)

cat("Synthetic v0.1 checks passed.\n")
