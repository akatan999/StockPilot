# Synthetic configuration and cache checks only. No SS3 or diagnostic simulations.
source("ss3-wise/workflows/R/run_stockpilot.R")
source("ss3-wise/workflows/R/cache.R")
source("ss3-wise/workflows/R/load_workflows.R")
ss3_load_workflows(envir = environment())
tmp <- tempfile("stockpilot-test-")
dir.create(tmp)
short <- ss3_resolve_longevity(parsed = list(accuage = 6, nagebins = 7))
long <- ss3_resolve_longevity(parsed = list(accuage = 7, nagebins = 8))
override <- ss3_resolve_longevity(list(classification_override = "long_lived"))
unknown <- ss3_resolve_longevity(parsed = list(nagebins = 8))
stopifnot(short$classification == "short_lived", identical(short$rho_range, c(-0.22, 0.30)),
  short$maximum_age == 6, grepl("#_Nages.*data_echo.ss_new", short$source),
  long$classification == "long_lived", identical(long$rho_range, c(-0.15, 0.20)),
  long$maximum_age == 7,
  override$analyst_override, unknown$classification == "unresolved", is.null(unknown$rho_range))
rho_fixture <- data.frame(model = "fixture",
  diagnostic = c("SSB rho", "SSB fcrho", "F rho", "F fcrho"),
  value = c(0.1, -0.3, 0.25, 0.21), threshold = "not configured",
  status = "not_scored")
rho_scored <- ss3_apply_mohn_rho_screen(rho_fixture, long$rho_range)
stopifnot(nrow(rho_scored) == 4L, all(rho_scored$status == c("screen_pass", "screen_fail",
  "screen_fail", "screen_fail")), all(rho_scored$threshold == "-0.15 to 0.2"))
cfg <- phase11b_resolve_config(fixed_biology = TRUE)
stopifnot(cfg$reference_points$biology_window_years == 5L, cfg$regime_switch$minimum_persistence_years == 5L,
  !cfg$regime_switch$fixed_biology_window_applicable)
cal <- ss3_reference_calendar(list(configuration = list(dynamic_B0_years = 3L,
  biology_window_years = 5L, recruitment_window_years = 15L), trajectory = data.frame(year = 2000:2025)), TRUE)
stopifnot(grepl("Not applicable", cal$actual_years_used[1]), cal$actual_years_used[3] == "2023, 2024, 2025")
# Seed a matching synthetic cache to exercise dispatch and reuse without running STARS.
assessment <- file.path(tmp, "assessment"); dir.create(assessment)
writeLines("synthetic cache fixture", file.path(assessment, "fixture.txt"))
parsed <- list(Empirical_wt_at_age = 0, NatMort_option = 3, GrowthModel_option = 1,
  Maturity_option = 1, Fecundity_option = 1)
bundle <- file.path(tmp, "source.rds"); saveRDS(list(saved = list(parsed = parsed)), bundle)
out <- file.path(tmp, "output"); view <- file.path(out, "process-error")
workflow_reference <- ss3_workflow_options()$reference_points
cache_overrides <- list(reference_points = list(
  biology_window_years = workflow_reference$regulated_biology_window_years %||% 5L,
  recruitment_window_years = workflow_reference$regulated_recruitment_window_years %||% 15L,
  terminal_dynamic_B0_years = workflow_reference$regulated_dynamic_B0_years %||% 3L,
  recruitment_estimator = workflow_reference$regulated_recruitment_estimator %||%
    "Lognormal bias-corrected mean"))
cache_cfg <- phase11b_resolve_config(overrides = cache_overrides, fixed_biology = TRUE)
fp <- ss3_cache_fingerprint(assessment,
  configuration = list(screen = cache_cfg, biological_relevance = NULL),
  code_files = c("ss3-wise/workflows/R/process_error.R", "ss3-wise/workflows/R/regime_screen.R"))
ss3_cache_get_or_compute(file.path(view, "cache"), "process-error", fp, function()
  list(config = cfg, screens = list(), process_summary = NULL, time_varying = data.frame(),
    figures = list(), errors = character(), fixed_biology = TRUE))
run <- stockpilot_run(assessment, out, modules = "process_error", bundle_file = bundle,
  config = list(process_error = list(fixed_biology = TRUE)))
stopifnot(any(run$log$component == "process_error_and_regime_screen" & run$log$status == "reused"),
  is.null(readRDS(bundle)$process_error), !is.null(readRDS(run$bundle_file)$process_error))
cat("Phase 12B synthetic configuration and cached dispatch checks passed.\n")
