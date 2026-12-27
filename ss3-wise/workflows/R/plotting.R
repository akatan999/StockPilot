# Prefer ss3diags2's native graphics. Use r4ss only when a corresponding
# ss3diags2 plotter is unavailable or cannot consume the saved output.

# Generic fallback for the ss3diags2 index-residual panel. The native plotter
# smooths annual means after suppressing residuals outside +/-3. If all
# residuals for some years are suppressed, loess omits those rows and its
# shorter prediction vector cannot be assigned back to the full year table.
# This fallback fits only finite annual means, predicts at those same years,
# and leaves unsupported years as explicit gaps. Raw residual rows and values
# are never changed in the analytical bundle.
ss3_fallback_index_residual_plot <- function(x, native_error = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("ggplot2 is required for the aligned index-residual fallback.")
  if (inherits(x, "FLQuant")) x <- stats::setNames(list(x), "Index")
  if (!is.list(x) || !length(x))
    stop("Index residual fallback requires saved FLQuant or FLQuants values.")
  labels <- names(x)
  if (is.null(labels) || any(!nzchar(labels))) labels <- paste0("Index", seq_along(x))
  records <- lapply(seq_along(x), function(i) {
    q <- x[[i]]
    if (!inherits(q, "FLQuant"))
      stop("Index residual fallback encountered a non-FLQuant series: ", labels[[i]])
    dims <- dim(q)
    dn <- dimnames(q)
    if (length(dims) != 6L || length(dn) != 6L || is.null(dn[[2L]]))
      stop("Index residual fallback requires the saved FLQuant year dimension.")
    index <- arrayInd(seq_along(q), .dim = dims)
    keep_iter <- index[, 6L] == 1L
    year <- suppressWarnings(as.numeric(as.character(dn[[2L]][index[, 2L]])))
    data <- as.numeric(q)
    data.frame(year = year[keep_iter], data = data[keep_iter],
      name = labels[[i]], stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, records)
  d <- d[is.finite(d$year) & is.finite(d$data), , drop = FALSE]
  if (!nrow(d)) stop("No finite saved index residual observations are available to plot.")
  # Match ss3diags2's metric and smoother: residuals outside +/-3 are excluded
  # from those calculations. Retain all original values separately for an
  # explicitly labelled all-row RMSE and boundary symbols in the fallback.
  d$extreme <- is.finite(d$data) & abs(d$data) > 3
  d$metric_data <- d$data
  d$metric_data[d$extreme] <- NA_real_
  d$display_data <- d$data
  d$display_data[d$extreme] <- sign(d$display_data[d$extreme]) * 3
  d$name <- factor(d$name, levels = unique(labels))
  nl <- nlevels(d$name)
  offsets <- if (nl > 1L) stats::setNames(seq(-0.25, 0.25, length.out = nl), levels(d$name)) else
    stats::setNames(0, levels(d$name))
  d$x <- d$year + unname(offsets[as.character(d$name)])
  years <- sort(unique(d$year))
  annual_mean <- vapply(years, function(yr) {
    values <- d$metric_data[d$year == yr]
    if (any(is.finite(values))) mean(values, na.rm = TRUE) else NA_real_
  }, numeric(1))
  annual <- data.frame(year = years, m = annual_mean)
  annual$sm <- NA_real_
  estimable <- is.finite(annual$year) & is.finite(annual$m)
  if (sum(estimable) > 4L) {
    fit <- tryCatch(stats::loess(m ~ year, data = annual[estimable, , drop = FALSE]),
      error = function(e) NULL)
    if (!is.null(fit)) {
      annual$sm[estimable] <- vapply(annual$year[estimable], function(yr) {
        pred <- tryCatch(stats::predict(fit, newdata = data.frame(year = yr)),
          error = function(e) NA_real_)
        if (length(pred) == 1L && is.finite(pred[[1L]])) as.numeric(pred[[1L]]) else NA_real_
      }, numeric(1))
    }
  } else annual$sm[estimable] <- annual$m[estimable]
  rmse_by_name <- lapply(levels(d$name), function(label) {
    values <- d$metric_data[d$name == label]
    data.frame(index = label,
      RMSE.perc = if (any(is.finite(values))) round(100 * sqrt(mean(values^2, na.rm = TRUE)), 1) else NA_real_,
      nobs = sum(is.finite(values)), stringsAsFactors = FALSE)
  })
  combined <- data.frame(index = "Combined",
    RMSE.perc = round(100 * sqrt(mean(d$metric_data^2, na.rm = TRUE)), 1),
    nobs = sum(is.finite(d$metric_data)), stringsAsFactors = FALSE)
  rmse <- do.call(rbind, c(rmse_by_name, list(combined)))
  all_rmse <- do.call(rbind, c(lapply(levels(d$name), function(label) {
    values <- d$data[d$name == label]
    data.frame(index = label, RMSE.perc = round(100 * sqrt(mean(values^2, na.rm = TRUE)), 1),
      nobs = sum(is.finite(values)), stringsAsFactors = FALSE)
  }), list(data.frame(index = "Combined",
    RMSE.perc = round(100 * sqrt(mean(d$data^2, na.rm = TRUE)), 1),
    nobs = sum(is.finite(d$data)), stringsAsFactors = FALSE))))
  palette <- grDevices::hcl.colors(max(1L, nl), palette = "Dark 3")
  cols <- stats::setNames(palette[seq_len(nl)], levels(d$name))
  type <- attr(x, "type")
  if (is.null(type) || !length(type) || is.na(type[[1L]])) type <- "cpue"
  type <- as.character(type[[1L]])
  ylab <- switch(type, cpue = "Index residuals", len = "Mean length residuals",
    age = "Mean age residuals", con = "Mean age-at-length residuals",
    size = "Mean size residuals", "Residuals")
  plot <- ggplot2::ggplot(d) +
  ggplot2::geom_boxplot(ggplot2::aes(year, metric_data, group = year),
      fill = "grey85", colour = "grey50", outlier.shape = NA,
      width = 0.7, na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0, linetype = 2) +
    ggplot2::geom_segment(ggplot2::aes(x = x, xend = x, y = 0, yend = display_data,
      colour = name), na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(x, display_data, fill = name), shape = 21,
      size = 2, na.rm = TRUE) +
    ggplot2::geom_point(data = d[d$extreme, , drop = FALSE],
      ggplot2::aes(x, display_data, fill = name), shape = 24, size = 3.2,
      colour = "black", stroke = 0.45, na.rm = TRUE) +
    ggplot2::geom_text(data = d[d$extreme, , drop = FALSE],
      ggplot2::aes(x, display_data, label = format(data, digits = 2),
        vjust = ifelse(data > 3, -0.75, 1.4)), size = 2.8,
      colour = "black", na.rm = TRUE, show.legend = FALSE) +
    ggplot2::geom_line(data = annual, ggplot2::aes(year, sm),
      linewidth = 1, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ggplot2::scale_fill_manual(values = cols) +
    ggplot2::labs(x = "Year", y = ylab,
      title = paste0("RMSE (ss3diags2 rule, |residual| ≤ 3) = ",
        rmse$RMSE.perc[rmse$index == "Combined"], "%"),
      subtitle = paste0("All finite residuals: ",
        all_rmse$RMSE.perc[all_rmse$index == "Combined"],
        "%; extreme values are shown at ±3 with their original values labelled.")) +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks()) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "top",
      panel.grid.minor = ggplot2::element_blank())
  attr(plot, "rmse") <- rmse
  attr(plot, "all_residual_rmse") <- all_rmse
  attr(plot, "stockpilot_extreme_residuals") <- d[d$extreme, c("name", "year", "data"), drop = FALSE]
  attr(plot, "stockpilot_fallback_reason") <- if (is.null(native_error))
    "Native ss3diags2 index-residual plot was unavailable; aligned saved-data fallback used. Values outside +/-3 are shown at a boundary marker with their exact value." else
    paste0("Native ss3diags2 index-residual plot failed: ", conditionMessage(native_error),
      ". Aligned fallback used; finite saved observations are retained and smoothing gaps are left where no annual mean is estimable. Values outside +/-3 are shown at a boundary marker with their exact value.")
  plot
}

ss3_plot_index_residuals <- function(x) {
  if (requireNamespace("ss3diags2", quietly = TRUE)) {
    native <- tryCatch(ss3diags2::ss3plot_jres(x), error = identity)
    if (!inherits(native, "error")) return(native)
  } else native <- simpleError("ss3diags2 is not installed")
  ss3_fallback_index_residual_plot(x, native_error = native)
}

ss3_plot_data_availability <- function(parsed) {
  if (requireNamespace("ss3diags2", quietly = TRUE)) {
    has <- function(x) !is.null(x) && length(x) > 0L
    catch <- if (is.data.frame(parsed$catch) && nrow(parsed$catch))
      tryCatch(ss3diags2::ss3_catch(parsed), error = function(e) NULL) else NULL
    indices <- if (is.data.frame(parsed$cpue) && nrow(parsed$cpue))
      tryCatch(ss3diags2::ss3_indices(parsed), error = function(e) NULL) else NULL
    lencomp <- if (is.data.frame(parsed$lendbase) && nrow(parsed$lendbase))
      tryCatch(ss3diags2::ss3_lencomp(parsed), error = function(e) NULL) else NULL
    agecomp <- if (is.data.frame(parsed$agedbase) && nrow(parsed$agedbase))
      tryCatch(ss3diags2::ss3_agecomp(parsed), error = function(e) NULL) else NULL
    if (any(vapply(list(catch, indices, lencomp, agecomp), has, logical(1)))) {
      plot <- tryCatch(ss3diags2::ss3plot_data(catch = catch, indices = indices,
        lencomp = lencomp, agecomp = agecomp), error = function(e) NULL)
      if (!is.null(plot)) return(list(plot = plot, package = "ss3diags2"))
    }
  }
  list(plot = NULL, package = "r4ss")
}

ss3_plot_index_fit <- function(parsed) {
  nareas <- suppressWarnings(as.integer(parsed$nareas[1L]))
  nseasons <- suppressWarnings(as.integer(parsed$nseasons[1L]))
  if (length(nareas) != 1L || is.na(nareas) || nareas < 1L ||
      length(nseasons) != 1L || is.na(nseasons) || nseasons < 1L) {
    return(list(plot = NULL, package = "r4ss",
      reason = "Saved area or season dimensions are unavailable; use native r4ss."))
  }
  if (nareas > 1L || nseasons > 1L) {
    return(list(plot = NULL, package = "r4ss",
      reason = paste0("Native r4ss preserves the saved area and season structure (",
        nareas, if (nareas == 1L) " area; " else " areas; ",
        nseasons, if (nseasons == 1L) " season)." else " seasons).")))
  }
  if (requireNamespace("ss3diags2", quietly = TRUE)) {
    observed <- tryCatch(ss3diags2::ss3_indices(parsed), error = function(e) NULL)
    expected <- tryCatch(ss3diags2::ss3_indices(parsed, what = "exp"), error = function(e) NULL)
    if (!is.null(observed) && !is.null(expected)) {
      expected_rows <- tryCatch(ss3diags2::ss3_indices(parsed, what = "exp", long = TRUE),
        error = function(e) NULL)
      if (!is.null(expected_rows)) expected_rows <- as.data.frame(expected_rows)
      singleton_run <- FALSE
      if (is.data.frame(expected_rows) && nrow(expected_rows)) {
        grouping <- intersect(c("name", "season", "area"), names(expected_rows))
        groups <- if (length(grouping)) split(expected_rows,
          do.call(interaction, c(lapply(expected_rows[grouping], factor), list(drop = TRUE)))) else list(expected_rows)
        singleton_run <- any(vapply(groups, function(z) {
          years <- sort(unique(suppressWarnings(as.integer(as.character(z$year[is.finite(z$data)])))))
          if (!length(years)) return(FALSE)
          run_id <- cumsum(c(1L, diff(years) != 1L))
          any(tabulate(run_id) == 1L)
        }, logical(1)))
      }
      if (!singleton_run) {
      plot <- tryCatch(ss3diags2::ss3plot_indices(observed, fit = expected),
        error = function(e) NULL)
      if (!is.null(plot)) return(list(plot = plot, package = "ss3diags2"))
      }
      if (singleton_run) return(list(plot = NULL, package = "r4ss",
        reason = "ss3diags2's line-only index plot omits isolated expected values"))
    }
  }
  list(plot = NULL, package = "r4ss", reason = "ss3diags2 index plot unavailable for saved output")
}

ss3_plot_age_composition_fit <- function(parsed) {
  if (requireNamespace("ss3diags2", quietly = TRUE) &&
      is.data.frame(parsed$agedbase) && nrow(parsed$agedbase)) {
    observed <- tryCatch(ss3diags2::ss3_agecomp(parsed), error = function(e) NULL)
    expected <- tryCatch(ss3diags2::ss3_agecomp(parsed, what = "exp"), error = function(e) NULL)
    if (!is.null(observed) && !is.null(expected)) {
      plot <- tryCatch(ss3diags2::ss3plot_comps(observed, fit = expected),
        error = function(e) NULL)
      if (!is.null(plot)) return(list(plot = plot, package = "ss3diags2"))
    }
  }
  list(plot = NULL, package = "r4ss")
}

# Resolve the r4ss catch-fit plotting scale from catch-producing fleets only.
# SSplotCatch's default inspects all fleet catch-unit codes, which can be
# misleading when non-fish fleets use a different code from the fisheries.
ss3_catch_fit_configuration <- function(parsed) {
  unavailable <- function(reason) list(status = "unavailable", reason = reason,
    catchasnumbers = NA, unit = NA_character_, fleets = integer())
  catch <- parsed$catch
  if (!is.data.frame(catch) || !nrow(catch) || !"Fleet" %in% names(catch))
    return(unavailable("Saved catch observations are unavailable."))
  fish <- as.logical(parsed$IsFishFleet %||% logical())
  codes <- suppressWarnings(as.integer(parsed$catch_units))
  observed_fleets <- sort(unique(suppressWarnings(as.integer(as.character(catch$Fleet)))))
  observed_fleets <- observed_fleets[is.finite(observed_fleets)]
  selected <- observed_fleets[observed_fleets >= 1L & observed_fleets <= length(fish) &
    fish[observed_fleets]]
  if (!length(selected) || length(codes) < max(selected))
    return(unavailable("Catch-producing fleet units could not be resolved from saved assessment metadata."))
  selected_codes <- codes[selected]
  if (anyNA(selected_codes) || any(!selected_codes %in% c(1L, 2L)))
    return(unavailable("Catch-producing fleet units include an unsupported or undocumented SS3 code."))
  if (length(unique(selected_codes)) != 1L)
    return(unavailable("Catch-producing fleets use mixed biomass and number units; an aggregated observed-versus-expected plot would mix incompatible quantities."))
  use_numbers <- identical(selected_codes[[1L]], 2L)
  unit <- if (use_numbers) "thousands of individuals" else "tonnes"
  # Verify that ss3diags2 maps observed and expected values to the same unit
  # for every plotted fleet before passing the saved model to r4ss.
  if (requireNamespace("ss3diags2", quietly = TRUE)) {
    observed <- tryCatch(ss3diags2::ss3_catch(parsed, what = "obs", long = TRUE),
      error = function(e) NULL)
    expected <- tryCatch(ss3diags2::ss3_catch(parsed, what = "exp", long = TRUE),
      error = function(e) NULL)
    if (is.data.frame(observed) && is.data.frame(expected) &&
        all(c("fleet", "units") %in% names(observed)) &&
        all(c("fleet", "units") %in% names(expected))) {
      obs_units <- unique(observed[observed$fleet %in% selected, c("fleet", "units"), drop = FALSE])
      exp_units <- unique(expected[expected$fleet %in% selected, c("fleet", "units"), drop = FALSE])
      check <- merge(obs_units, exp_units, by = "fleet", suffixes = c("_obs", "_exp"))
      if (!nrow(check) || any(check$units_obs != check$units_exp))
        return(unavailable("Saved observed and expected catch extractions do not share units for every catch-producing fleet."))
    }
  }
  list(status = "available", reason = "Catch-fit units resolved from catch-producing fleets and verified against saved observed and expected rows.",
    catchasnumbers = use_numbers, unit = unit, fleets = selected)
}

# r4ss::SSplotCatch only emits its observed-versus-expected subplot when the
# two saved series differ. For SS3 runs where they coincide it can leave an
# empty device file behind. In that case show the actual saved paired catch
# rows, aggregated to annual stock totals, with points and lines kept distinct.
ss3_catch_pair_plot <- function(parsed, configuration) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("ggplot2 is required to display saved observed and expected catch rows.")
  catch <- parsed$catch
  required <- c("Yr", "Fleet", "Obs", "Exp")
  if (!is.data.frame(catch) || !all(required %in% names(catch)))
    stop("Saved SS3 catch rows do not contain paired observed and expected values.")
  fleet <- suppressWarnings(as.integer(as.character(catch$Fleet)))
  keep <- fleet %in% as.integer(configuration$fleets)
  obs <- suppressWarnings(as.numeric(catch$Obs))
  exp <- suppressWarnings(as.numeric(catch$Exp))
  year <- suppressWarnings(as.integer(floor(as.numeric(catch$Yr))))
  keep <- keep & is.finite(year) & is.finite(obs) & is.finite(exp)
  if (!any(keep)) stop("No finite paired catch rows are available for the selected catch-producing fleets.")
  rows <- data.frame(year = year[keep], observed = obs[keep], expected = exp[keep])
  annual <- stats::aggregate(cbind(observed, expected) ~ year, rows, sum, na.rm = TRUE)
  long <- rbind(data.frame(year = annual$year, value = annual$expected,
      series = "Expected", stringsAsFactors = FALSE),
    data.frame(year = annual$year, value = annual$observed,
      series = "Observed", stringsAsFactors = FALSE))
  equal <- isTRUE(all.equal(annual$observed, annual$expected, tolerance = 0))
  ggplot2::ggplot(long, ggplot2::aes(x = year, y = value, colour = series,
      linetype = series, shape = series, group = series)) +
    ggplot2::geom_line(linewidth = 0.8, na.rm = TRUE) +
    ggplot2::geom_point(size = 1.7, stroke = 0.4, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = c(Expected = "#0072B2", Observed = "#D55E00")) +
    ggplot2::scale_linetype_manual(values = c(Expected = "solid", Observed = "blank")) +
    ggplot2::scale_shape_manual(values = c(Expected = NA, Observed = 16)) +
    ggplot2::labs(x = "Year", y = paste0("Annual total catch (", configuration$unit, ")"),
      colour = NULL, linetype = NULL, shape = NULL,
      subtitle = paste0("Saved SS3 observed and expected catch rows pooled over catch-producing fleets, areas, and seasons",
        if (equal) "; the two annual series coincide in the saved output." else ".")) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(size = 13),
      axis.text = ggplot2::element_text(size = 11),
      plot.subtitle = ggplot2::element_text(size = 10))
}

ss3_plot_selectivity <- function(parsed) {
  if (requireNamespace("ss3diags2", quietly = TRUE)) {
    sel <- tryCatch(ss3diags2::ss3_sel(parsed), error = function(e) NULL)
    if (!is.null(sel) && length(sel)) {
      plot <- tryCatch(ss3diags2::ss3plot_sel(sel), error = function(e) NULL)
      if (!is.null(plot)) return(list(plot = plot, package = "ss3diags2"))
    }
  }
  list(plot = NULL, package = "r4ss")
}

# Build a saved-output curve for selectivity dimensions not represented by the
# preferred native ss3diags2 selectivity plot. These are parsed SS_output
# selectivity vectors, not reconstructed parameter curves.
ss3_selectivity_factors_equivalent <- function(parsed, factor_a = "Asel",
                                                factor_b = "Asel2", tolerance = 1e-8) {
  source <- parsed$ageselex
  if (!is.data.frame(source) || !nrow(source) || !"Factor" %in% names(source))
    return(list(equivalent = FALSE, status = "unavailable", matched_rows = 0L))
  coordinate_columns <- names(source)[grepl("^[0-9]+(?:\\.[0-9]+)?$", names(source))]
  dimensions <- intersect(c("Yr", "Fleet", "Sex", "Morph", "Seas", "Area", "GP", "Pattern"), names(source))
  if (!length(coordinate_columns) || !"Yr" %in% dimensions)
    return(list(equivalent = FALSE, status = "unavailable", matched_rows = 0L))
  a <- source[as.character(source$Factor) == factor_a, c(dimensions, coordinate_columns), drop = FALSE]
  b <- source[as.character(source$Factor) == factor_b, c(dimensions, coordinate_columns), drop = FALSE]
  if (!nrow(a) || !nrow(b)) return(list(equivalent = FALSE, status = "unavailable", matched_rows = 0L))
  key <- function(x) do.call(paste, c(lapply(x[, dimensions, drop = FALSE], as.character), sep = "|"))
  ka <- key(a); kb <- key(b)
  matched <- match(ka, kb)
  if (anyNA(matched) || length(unique(kb)) != nrow(b))
    return(list(equivalent = FALSE, status = "different dimensions", matched_rows = sum(!is.na(matched))))
  av <- as.matrix(a[, coordinate_columns, drop = FALSE]); bv <- as.matrix(b[matched, coordinate_columns, drop = FALSE])
  storage.mode(av) <- storage.mode(bv) <- "numeric"
  finite <- is.finite(av) & is.finite(bv)
  equal <- all(finite | (!is.finite(av) & !is.finite(bv))) &&
    all(abs(av[finite] - bv[finite]) <= tolerance)
  list(equivalent = equal, status = if (equal) "equivalent saved vectors" else "different saved vectors",
    matched_rows = length(matched))
}

ss3_selectivity_curve_plot <- function(parsed, dimension = c("age", "length"),
                                       fleet = NULL, factor = NULL,
                                       facet_values = NULL, overview = FALSE) {
  dimension <- match.arg(dimension)
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
  source <- if (dimension == "age") parsed$ageselex else parsed$sizeselex
  if (!is.data.frame(source) || !nrow(source)) return(NULL)
  factor_col <- if ("Factor" %in% names(source)) as.character(source$Factor) else rep(NA_character_, nrow(source))
  prefixes <- if (dimension == "age") "^Asel(2)?$" else "^Lsel$"
  keep <- grepl(prefixes, factor_col, ignore.case = FALSE)
  if (!is.null(factor)) keep <- keep & factor_col == factor
  if (!is.null(fleet)) keep <- keep & as.character(source$Fleet) == as.character(fleet)
  source <- source[keep, , drop = FALSE]
  if (!nrow(source)) return(NULL)
  coordinate_columns <- names(source)[grepl("^[0-9]+(?:\\.[0-9]+)?$", names(source))]
  if (!length(coordinate_columns)) return(NULL)
  coordinate <- suppressWarnings(as.numeric(coordinate_columns))
  ord <- order(coordinate)
  coordinate_columns <- coordinate_columns[ord]
  coordinate <- coordinate[ord]
  source$Yr <- suppressWarnings(as.numeric(as.character(source$Yr)))
  start_year <- suppressWarnings(as.numeric(parsed$startyr %||% NA_real_))
  end_year <- suppressWarnings(as.numeric(parsed$endyr %||% NA_real_))
  # SS_output also contains the startyr - 3 benchmark row and post-assessment
  # forecast/equilibrium rows. They are not fitted historical years and must
  # not be presented as if they were. Match r4ss's historical window.
  if (is.finite(start_year) && is.finite(end_year))
    source <- source[is.finite(source$Yr) & source$Yr >= start_year &
      source$Yr <= end_year, , drop = FALSE]
  if (!nrow(source)) return(NULL)

  dim_cols <- intersect(c("Fleet", "Sex", "Morph", "Seas", "Area", "GP", "Pattern"), names(source))
  context <- as.data.frame(lapply(dim_cols, function(nm) as.character(source[[nm]])),
    stringsAsFactors = FALSE)
  names(context) <- dim_cols
  group_key <- if (length(dim_cols)) do.call(paste, c(lapply(context, function(z)
    ifelse(is.na(z) | !nzchar(z), "?", z)), sep = "|")) else rep("all", nrow(source))
  values <- as.matrix(source[, coordinate_columns, drop = FALSE])
  storage.mode(values) <- "numeric"
  fleet_labels <- NULL
  if (is.data.frame(parsed$FleetNames) && all(c("Fleet", "Name") %in% names(parsed$FleetNames))) {
    fleet_labels <- stats::setNames(as.character(parsed$FleetNames$Name),
      as.character(parsed$FleetNames$Fleet))
  }
  curve_rows <- list()
  fitted_years <- sort(unique(source$Yr[is.finite(source$Yr)]))
  terminal_year <- if (length(fitted_years)) max(fitted_years) else NA_real_
  interior_years <- fitted_years[fitted_years < terminal_year]
  cut_points <- if (length(interior_years)) stats::quantile(interior_years,
    probs = seq(0, 1, length.out = 5L), na.rm = TRUE, names = FALSE, type = 1) else rep(terminal_year, 5L)
  compact_year_ranges <- function(years) {
    years <- sort(unique(as.numeric(years[is.finite(years)])))
    if (!length(years)) return("years unavailable")
    run <- cumsum(c(TRUE, diff(years) > 1))
    groups <- split(years, run)
    labels <- vapply(groups, function(g) {
      if (length(g) == 1L) format(g[[1L]], scientific = FALSE, trim = TRUE) else
        paste0(format(min(g), scientific = FALSE, trim = TRUE), "–",
          format(max(g), scientific = FALSE, trim = TRUE))
    }, character(1))
    paste(labels, collapse = "; ")
  }
  time_label <- function(year) {
    if (is.finite(terminal_year) && year == terminal_year)
      return(paste0("Terminal year (", format(terminal_year, scientific = FALSE, trim = TRUE), ")"))
    if (!length(interior_years)) return("Historical fitted years")
    k <- max(1L, min(4L, findInterval(year, cut_points, rightmost.closed = TRUE)))
    lo <- if (k == 1L) min(interior_years) else cut_points[[k]]
    hi <- if (k == 4L) max(interior_years) else cut_points[[k + 1L]]
    paste0(c("Early", "Middle", "Recent", "Late")[k], " historical years (",
      format(lo, scientific = FALSE, trim = TRUE), "–",
      format(hi, scientific = FALSE, trim = TRUE), ")")
  }
  groups <- split(seq_len(nrow(source)), group_key)
  for (g in groups) {
    order_g <- g[order(source$Yr[g], seq_along(g))]
    if (isTRUE(overview)) order_g <- order_g[which.max(source$Yr[order_g])]
    years_g <- source$Yr[order_g]
    if (anyDuplicated(years_g)) {
      # Duplicate year rows within the same full model dimension do not define
      # separate curves. Keep one only when their saved selectivity vectors
      # agree; otherwise retain both with an explicit row suffix.
      signatures <- apply(round(values[order_g, , drop = FALSE], 10), 1L,
        paste, collapse = "|")
      keep_g <- !duplicated(paste(years_g, signatures, sep = "::"))
      order_g <- order_g[keep_g]
      years_g <- source$Yr[order_g]
    }
    block_end <- if (length(order_g)) c(years_g[-1L] - 1, end_year) else numeric()
    if (length(order_g) == 1L && is.finite(start_year)) years_g[[1L]] <- start_year
    signatures <- apply(round(values[order_g, , drop = FALSE], 10), 1L,
      paste, collapse = "|")
    unique_signatures <- unique(signatures)
    representative <- match(unique_signatures, signatures)
    for (j in seq_along(unique_signatures)) {
      row_index <- order_g[representative[[j]]]
      curve <- values[row_index, ]
      if (!any(is.finite(curve)) || diff(range(curve, na.rm = TRUE)) <= 1e-8) next
      same <- which(signatures == unique_signatures[[j]])
      periods <- paste0(format(years_g[same], scientific = FALSE, trim = TRUE),
        ifelse(block_end[same] > years_g[same], paste0("–", format(block_end[same],
          scientific = FALSE, trim = TRUE)), ""))
      context_row <- source[row_index, dim_cols, drop = FALSE]
      facet_parts <- character()
      for (nm in if (isTRUE(overview)) intersect("Fleet", dim_cols) else dim_cols) {
        val <- as.character(context_row[[nm]][[1L]])
        if (nm == "Fleet" && !is.null(fleet_labels) && val %in% names(fleet_labels) &&
            nzchar(fleet_labels[[val]])) val <- paste0(fleet_labels[[val]], " (fleet ", val, ")")
        else if (nm == "Fleet") val <- paste("fleet", val)
        else val <- paste(tolower(nm), val)
        facet_parts <- c(facet_parts, val)
      }
      facet <- if (length(facet_parts)) paste(facet_parts, collapse = " · ") else "All model dimensions"
      context_label <- if (isTRUE(overview)) {
        context_parts <- vapply(setdiff(dim_cols, "Fleet"), function(nm) {
          val <- as.character(context_row[[nm]][[1L]])
          paste(tolower(nm), ifelse(is.na(val) || !nzchar(val), "not specified", val))
        }, character(1))
        if (length(context_parts)) paste(context_parts, collapse = "; ") else "All model dimensions"
      } else paste(unique(periods), collapse = "; ")
      curve_rows[[length(curve_rows) + 1L]] <- data.frame(
        coordinate = coordinate, value = as.numeric(curve), facet = facet,
        time_block = time_label(max(years_g[same], na.rm = TRUE)),
        saved_period = compact_year_ranges(years_g[same]),
        saved_year = max(years_g[same], na.rm = TRUE),
        curve_id = paste(group_key[[row_index]], unique_signatures[[j]], sep = "::"),
        stringsAsFactors = FALSE)
    }
  }
  if (!length(curve_rows)) return(NULL)
  long <- do.call(rbind, curve_rows)
  long$facet <- factor(long$facet, levels = unique(long$facet[ss3_natural_order(long$facet)]))
  if (!is.null(facet_values)) {
    long <- long[as.character(long$facet) %in% as.character(facet_values), , drop = FALSE]
    if (!nrow(long)) return(NULL)
    long$facet <- droplevels(long$facet)
  }
  long$time_block <- factor(long$time_block, levels = unique(long$time_block))
  x_label <- if (dimension == "age") "Age (years)" else "Length (cm)"
  factor_label <- if (identical(factor, "Asel2"))
    "Age-equivalent selectivity derived from length-based selectivity" else
    if (identical(factor, "Asel")) "Direct age-based selectivity" else
      if (dimension == "age") "Age-based selectivity" else "Length-based selectivity"
  plot <- ggplot2::ggplot(long, ggplot2::aes(x = coordinate, y = value,
      group = curve_id, colour = time_block)) +
    ggplot2::geom_line(linewidth = 0.75, alpha = 0.82, na.rm = TRUE) +
    ggplot2::facet_wrap(~facet, ncol = 3) +
    ggplot2::scale_colour_viridis_d(option = "turbo", name = "Fitted time block") +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    ggplot2::labs(x = x_label, y = "Selectivity (proportion)",
      title = factor_label,
      subtitle = paste0("Saved fitted historical schedules, ",
        if (is.finite(start_year) && is.finite(end_year)) paste0(start_year, "–", end_year) else "years as recorded",
        "; benchmark and post-assessment records excluded",
        if (isTRUE(overview)) "; latest fitted curve per saved model dimension" else
          "; colours group fitted time blocks; terminal year is identified separately")) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", size = 8),
      legend.text = ggplot2::element_text(size = 9),
      legend.key.width = grid::unit(1.2, "cm"))
  attr(plot, "source_year_range") <- range(source$Yr, na.rm = TRUE)
  attr(plot, "selectivity_factor") <- factor
  attr(plot, "selectivity_overview") <- isTRUE(overview)
  plot
}

ss3_natural_order <- function(x) {
  key <- tolower(as.character(x))
  key <- vapply(key, function(value) {
    hits <- gregexpr("[0-9]+", value, perl = TRUE)[[1L]]
    if (identical(hits, -1L)) return(value)
    values <- regmatches(value, list(hits))[[1L]]
    padded <- vapply(values, function(z) {
      number <- suppressWarnings(as.numeric(z))
      if (is.finite(number)) sprintf("%020.0f", number) else z
    }, character(1))
    regmatches(value, list(hits)) <- list(padded)
    value
  }, character(1), USE.NAMES = FALSE)
  order(key)
}

ss3_saved_index_coverage_note <- function(parsed, plot_result = NULL) {
  cpue <- parsed$cpue
  if (!is.data.frame(cpue) || !nrow(cpue)) return("No saved abundance-index rows are available.")
  years <- sort(unique(suppressWarnings(as.integer(as.character(cpue$Yr)))))
  years <- years[is.finite(years)]
  complete <- if (all(c("Obs", "Exp") %in% names(cpue)))
    sum(is.finite(suppressWarnings(as.numeric(cpue$Obs))) &
      is.finite(suppressWarnings(as.numeric(cpue$Exp)))) else NA_integer_
  note <- paste0("The saved fit uses ", ifelse(is.na(complete), nrow(cpue), complete),
    " rows with both observed and expected values. The native plot selected for this fit preserves all saved expected values; no values are added for unobserved years.",
    if (length(years) > 1L) paste0(" Recorded years span ", min(years), " to ", max(years), ".") else "")
  if (!is.null(plot_result$reason)) note <- paste(note,
    paste0("ss3diags2's line-only index plot would omit an isolated expected point; the report therefore uses native r4ss for this fit."))
  note
}
