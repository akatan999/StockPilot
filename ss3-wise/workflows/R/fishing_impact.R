# Reuse the native ss3diags2 fishing-impact counterfactual and plotters.
ss3_fishing_impact_calculate <- function(parsed, assessment_dir, cache_dir,
                                         output_dir, spawning_unit = NULL,
                                         force = FALSE) {
  if (is.null(parsed) || !is.list(parsed))
    stop("Fishing-impact analysis requires a parsed saved SS3 assessment.")
  if (!requireNamespace("ss3diags2", quietly = TRUE) ||
      !requireNamespace("ggplot2", quietly = TRUE))
    stop("Fishing-impact analysis requires the installed ss3diags2 and ggplot2 packages.")

  plot_types <- c("area", "prop", "line")
  settings <- list(function_name = "ss3diags2::ss3_impact",
    type = "cumulative", init = "equilibrium", sr = "ss3", M = "ss3",
    groups = NULL, plot_types = plot_types,
    spawning_unit = as.character(spawning_unit %||% parsed$SpawnOutputUnits %||% "native SS3 spawning-output units"))
  fingerprint <- ss3_cache_fingerprint(assessment_dir, configuration = settings,
    code_files = "ss3-wise/workflows/R/fishing_impact.R",
    packages = c("r4ss", "ss3diags2", "ggplot2", "FLCore"))
  cached <- ss3_cache_get_or_compute(cache_dir, "fishing-impact", fingerprint,
    compute = function() {
      impact <- ss3diags2::ss3_impact(parsed, type = "cumulative",
        init = "equilibrium", sr = "ss3", M = "ss3")
      if (!inherits(impact, "ss3impact") || !is.data.frame(impact$ssb) ||
          !nrow(impact$ssb) || !is.data.frame(impact$impact) || !nrow(impact$impact))
        stop("ss3diags2::ss3_impact returned no usable annual spawning-output results.")
      check <- impact$check
      required <- c("ss3", "projected", "ss3_dynB0", "dynB0")
      if (!is.data.frame(check) || !all(required %in% names(check)) || !nrow(check))
        stop("The native fishing-impact result lacks its SS3 and Dynamic B0 checks.")
      rel_error <- function(observed, reproduced) {
        ok <- is.finite(observed) & is.finite(reproduced)
        if (!any(ok)) return(NA_real_)
        max(abs(reproduced[ok] - observed[ok]) /
          pmax(abs(observed[ok]), .Machine$double.eps))
      }
      list(native = impact,
        validation = list(
          full_fishing_vs_saved_ssb_max_relative_difference = rel_error(check$ss3, check$projected),
          no_fishing_vs_native_dynamic_b0_max_relative_difference = rel_error(check$ss3_dynB0, check$dynB0),
          years = range(check$year, na.rm = TRUE),
          check_rows = nrow(check)),
        settings = settings,
        ss3diags2_version = as.character(utils::packageVersion("ss3diags2")))
    }, force = force)

  asset_dir <- file.path(output_dir, "assets", fingerprint$key)
  dir.create(asset_dir, recursive = TRUE, showWarnings = FALSE)
  asset_dir <- normalizePath(asset_dir, winslash = "/", mustWork = TRUE)
  # The figures remain the package's native plots. The axis label only records
  # the resolved display unit; the values are not rescaled here.
  source("ss3-wise/presentation/image_validation.R", local = TRUE)
  plot_paths <- stats::setNames(file.path(asset_dir, paste0("impact-", plot_types, ".png")), plot_types)
  for (type in plot_types) {
    path <- plot_paths[[type]]
    check <- if (file.exists(path)) tryCatch(ss3_validate_image_file(path), error = function(e) NULL) else NULL
    if (!isTRUE(check$valid)) {
      plot <- ss3diags2::ss3plot_impact(cached$value$native, type = type,
        ss3 = TRUE, text = TRUE)
      plot <- plot + ggplot2::labs(x = "Year",
        y = paste0("Spawning biomass (", settings$spawning_unit[[1L]], ")"))
      ggplot2::ggsave(path, plot = plot, width = 12.5, height = 6.4,
        units = "in", dpi = 180, bg = "white")
      check <- ss3_validate_image_file(path)
      if (!isTRUE(check$valid)) stop("Native fishing-impact figure failed image validation: ", type)
    }
  }
  list(status = "available", method = "ss3diags2::ss3_impact",
    native = cached$value$native, validation = cached$value$validation,
    settings = cached$value$settings, spawning_unit = settings$spawning_unit[[1L]],
    plot_paths = plot_paths, cache_status = cached$status,
    cache_key = fingerprint$key, cache_file = cached$cache_file,
    assumptions = paste("Native cumulative fleet counterfactual; equilibrium initialization; saved SS3 stock-recruitment and mortality; historical recruitment and fitted spawning contributions retained.",
      "The method pools dimensions handled by ss3diags2 and does not estimate area-specific fishing impact."))
}

ss3_fishing_impact_markdown <- function(result, presentation_mode = "extended") {
  if (!is.list(result) || !identical(result$status, "available")) return("")
  types <- if (identical(tolower(as.character(presentation_mode[[1L]])), "standard"))
    "area" else c("area", "prop", "line")
  labels <- c(area = "Cumulative fishing impact",
    prop = "Proportional fishing impact",
    line = "Annual fleet fishing impact")
  ids <- c(area = "fishing-impact-cumulative",
    prop = "fishing-impact-proportion",
    line = "fishing-impact-annual-fleet")
  notes <- c(
    area = paste0("Native ss3diags2 counterfactual in ", result$spawning_unit,
      ". Fleet groups are added cumulatively; the full-fishing trajectory is checked against saved SSB and the no-fishing trajectory against native Dynamic B0. This measure is distinct from conventional depletion and from native or Regulated Dynamic B0."),
    prop = "Proportions describe each fleet group's share of the cumulative loss under the native ordering; they are not independent stock-status ratios.",
    line = "Annual counterfactual trajectories are shown for the fleet groupings returned by ss3diags2.")
  paste(vapply(types, function(type) paste0(
    "## ", labels[[type]], " {#", ids[[type]], " .full-figure data-section=\"Results\"}\n\n",
    "```{r}\n#| label: plot-", ids[[type]], "\n#| fig-width: 13\n#| fig-height: 6.5\n#| out-width: 100%\n",
    "knitr::include_graphics(", encodeString(unname(result$plot_paths[[type]]), quote = "\""), ")\n``" , "`\n\n",
    "::: {.small-note}\n", notes[[type]], "\n:::\n"), character(1)), collapse = "\n")
}
