# Synthetic checks for generic multimodel handling and screen-state semantics.
source(file.path("ss3-wise", "workflows", "R", "diagnostics.R"))
source(file.path("ss3-wise", "workflows", "R", "multimodel.R"))

legacy_comp_support <- ss3_composition_support(list(
  agedbase = data.frame(), age_comp_fit_table = data.frame(Fleet = 1L),
  age_data_info = list(source = "saved report"),
  lendbase = data.frame(), len_comp_fit_table = data.frame(Fleet = 1L),
  len_data_info = list(source = "saved report")))
fit_table_only <- ss3_composition_support(list(
  age_comp_fit_table = data.frame(Fleet = 1L),
  len_comp_fit_table = data.frame(Fleet = 1L)))
stopifnot(legacy_comp_support$has_age, legacy_comp_support$has_length,
          !legacy_comp_support$age_residual_rows,
          !legacy_comp_support$length_residual_rows,
          !fit_table_only$has_age, !fit_table_only$has_length)
aligned_rows <- ss3_bind_rows(list(data.frame(model = "a", age = 1L),
                                   data.frame(model = "b", length = 2L)))
stopifnot(nrow(aligned_rows) == 2L,
          all(c("model", "age", "length") %in% names(aligned_rows)),
          is.na(aligned_rows$length[[1L]]), is.na(aligned_rows$age[[2L]]))

root <- tempfile("ss3-multimodel-")
dir.create(file.path(root, "Retrospective", "retro0"), recursive = TRUE)
dir.create(file.path(root, "Retrospective", "retro-2"), recursive = TRUE)
dir.create(file.path(root, "Retrospective", "other"), recursive = TRUE)
found <- ss3_discover_retrospective_paths(root)
stopifnot(identical(names(found$directories), c("retro0", "retro-2")),
          identical(found$offsets, c(0L, -2L)))

unavailable <- function(reason = "synthetic missing")
  list(status = "unavailable", value = NULL, reason = reason, warnings = character())
available <- function(value)
  list(status = "available", value = value, reason = "", warnings = character())

make_model <- function(id, mase, p, rho) list(
  model = id, status = "available",
  runs_index = available(data.frame(index = "series", runs.p = p)),
  hindcast = list(cpue = available(list(mase = data.frame(index = "series", MASE = mase,
    MASE.adj = mase))), age = unavailable(), len = unavailable()),
  mohn = available(data.frame(peel = "Combined", quant = c("SSB", "F", "B/Btgt", "F/Ftgt"),
    rho = rho, fcrho = rho / 2)))

diag_set <- list(a = make_model("a", 0.8, 0.06, 0.1),
                 b = make_model("b", 1.2, 0.01, 0.4),
                 c = list(model = "c", status = "available", runs_index = unavailable(),
                   hindcast = list(cpue = unavailable(), age = unavailable(), len = unavailable()),
                   mohn = unavailable()))
score <- ss3_multimodel_scorecard(diag_set, rho_range = c(-0.22, 0.30))
stopifnot(nrow(score) > 0L,
          score$status[score$model == "a" & grepl("Runs index", score$diagnostic)] == "screen_pass",
          score$status[score$model == "b" & grepl("Runs index", score$diagnostic)] == "screen_fail",
          score$status[score$model == "c" & grepl("Runs index", score$diagnostic)] == "unavailable",
          any(score$model == "a" & score$diagnostic == "Adjusted MASE: cpue: series" &
                score$status == "screen_pass"),
          any(score$model == "b" & grepl("SSB rho", score$diagnostic) &
                score$status == "screen_fail"))

missing_rho_range <- ss3_multimodel_scorecard(diag_set, rho_range = NULL)
missing_rows <- grepl("rho", missing_rho_range$diagnostic, ignore.case = TRUE)
stopifnot(all(missing_rho_range$status[missing_rows] == "not_scored"))
stopifnot(all(missing_rho_range$threshold[missing_rows] == "not configured"))
default_rho <- ss3_multimodel_scorecard(diag_set)
rho_rows <- grepl("rho", default_rho$diagnostic, ignore.case = TRUE)
stopifnot(all(default_rho$status[rho_rows] %in% c("screen_pass", "screen_fail", "unavailable")),
          all(default_rho$threshold[rho_rows] == "-0.22 to 0.3"))
rho_fixture <- data.frame(
  diagnostic = c("SSB rho", "SSB fcrho", "F rho", "F fcrho", "B/Btgt rho",
    "B/Btgt fcrho", "F/Ftgt rho", "F/Ftgt fcrho"),
  value = c(0.1, 0.3, -0.22, -0.2201, 0.3001, NA_real_, Inf, -0.1),
  threshold = rep("not configured", 8L), status = rep("not_scored", 8L),
  stringsAsFactors = FALSE)
rho_fixture <- ss3_apply_mohn_rho_screen(rho_fixture)
stopifnot(identical(rho_fixture$status,
  c("screen_pass", "screen_pass", "screen_pass", "screen_fail", "screen_fail",
    "unavailable", "unavailable", "screen_pass")),
  all(rho_fixture$threshold == "-0.22 to 0.3"))

par <- data.frame(Num = 1:2, Label = c("shared", "different"), Phase = c(1L, 2L),
  Min = c(-1, -2), Max = c(1, 2), Value = c(0.1, 0.2))
parameter_set <- list(models = list(
  model_a = list(status = "saved-output-read", parsed = list(parameters = par)),
  model_b = list(status = "saved-output-read", parsed = list(parameters = par))))
aligned <- ss3_multimodel_parameter_table(parameter_set)
stopifnot(nrow(aligned$estimates) == 4L, nrow(aligned$comparability) == 2L,
          all(aligned$comparability$models_present == 2L),
          all(aligned$comparability$structural_comparability ==
                "same label, phase, and printed bounds"))
unlink(root, recursive = TRUE)
cat("Synthetic multimodel structure and screen-state checks passed.\n")
