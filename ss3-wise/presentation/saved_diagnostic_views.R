# Views of saved OSA results. No residual tests or simulations are run here.
ss3_saved_osa_table <- function(diagnostics) {
  parts <- list(osa_test = "Age", osa_test_length = "Length",
                osa_test_caal = "Conditional age-at-length")
  rows <- lapply(names(parts), function(key) {
    item <- diagnostics[[key]]
    if (!is.list(item) || !identical(item$status, "available") ||
        is.null(item$value) || !NROW(item$value)) return(NULL)
    z <- as.data.frame(item$value)
    z$Composition <- parts[[key]]
    z
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(data.frame())
  z <- do.call(rbind, rows)
  fields <- c(Composition = "Composition", panel = "Panel", N = "Sample size",
              AD = "AD statistic", p = "p-value", result = "Screen result")
  fields <- fields[names(fields) %in% names(z)]
  z <- z[, names(fields), drop = FALSE]
  names(z) <- unname(fields)
  z
}

ss3_saved_osa_plot <- function(residuals, tests = NULL, type = "bubble", panels = NULL,
                               lhpar = NULL, show_tests = TRUE) {
  # Use the native plotter without its test=TRUE option, which simulates tests again.
  p <- ss3diags2::ss3plot_resid(residuals, type = type, lhpar = lhpar,
    test = FALSE, text = FALSE, ncol = if (is.null(panels)) 3L else min(3L, length(panels)))
  if (is.null(panels)) panels <- unique(as.character(p$data$panel))
  filter_panels <- function(z) {
    if (!is.data.frame(z) || !"panel" %in% names(z)) return(z)
    z <- as.data.frame(z)
    z <- z[as.character(z$panel) %in% panels, , drop = FALSE]
    z$panel <- droplevels(factor(z$panel, levels = unique(as.character(z$panel))))
    z
  }
  p$data <- filter_panels(p$data)
  for (i in seq_along(p$layers)) {
    if (is.data.frame(p$layers[[i]]$data)) p$layers[[i]]$data <- filter_panels(p$layers[[i]]$data)
  }
  if (isTRUE(show_tests) && is.data.frame(tests) && all(c("panel", "result") %in% names(tests))) {
    t <- filter_panels(tests)
    if (nrow(t)) {
      t$x0 <- -Inf; t$x1 <- Inf; t$y0 <- -Inf; t$y1 <- Inf
      layers <- lapply(c(PASS = "#a6d96a", FAIL = "#f4a582"), function(col) col)
      backgrounds <- list()
      for (status in names(layers)) {
        part <- t[as.character(t$result) == status & !is.na(t$result), , drop = FALSE]
        if (nrow(part)) backgrounds[[length(backgrounds) + 1L]] <- ggplot2::geom_rect(
          data = part, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1),
          inherit.aes = FALSE, fill = layers[[status]], alpha = 0.3)
      }
      p$layers <- c(backgrounds, p$layers)
      p <- p + ggplot2::labs(caption = "Background: saved Anderson-Darling result, green PASS and red FAIL")
    }
  }
  p
}

ss3_saved_osa_panels <- function(item, tests = NULL, max_panels = 6L) {
  if (!is.list(item) || !identical(item$status, "available")) return(list())
  if (is.list(tests) && identical(tests$status, "available") &&
      is.data.frame(tests$value) && "panel" %in% names(tests$value)) {
    panels <- as.character(tests$value$panel)
  } else {
    p <- ss3diags2::ss3plot_resid(item$value, test = FALSE, text = FALSE)
    panels <- unique(as.character(p$data$panel))
  }
  panels <- unique(panels[!is.na(panels) & nzchar(panels)])
  if (!length(panels)) return(list())
  unname(split(panels, ceiling(seq_along(panels) / max_panels)))
}

ss3_display_precision <- function(x) {
  vapply(as.character(x), function(s) {
    n <- suppressWarnings(as.numeric(s))
    if (!is.na(n) && is.finite(n) && n != 0 && abs(n) < 0.001)
      formatC(n, format = "e", digits = 3) else s
  }, character(1), USE.NAMES = FALSE)
}

ss3_saved_convergence_view <- function(convergence, parsed) {
  if (!is.data.frame(convergence)) convergence <- data.frame()
  gradient <- if (is.list(parsed)) parsed[["maximum_gradient_component"]] else NULL
  if (nrow(convergence) && all(c("metric", "report_text_value", "r4ss_parsed_value") %in% names(convergence)) &&
      length(gradient) == 1L && is.finite(suppressWarnings(as.numeric(gradient))) &&
      !"maximum_gradient_component" %in% convergence$metric) {
    row <- convergence[1L, , drop = FALSE]
    for (key in names(row)) row[[key]] <- NA
    row$metric <- "maximum_gradient_component"
    row$report_text_value <- NA_character_
    row$r4ss_parsed_value <- as.character(gradient)
    if ("interpretation" %in% names(row)) row$interpretation <- "saved value; no threshold applied"
    convergence <- rbind(convergence, row)
  }
  for (key in intersect(c("report_text_value", "r4ss_parsed_value"), names(convergence)))
    convergence[[key]] <- ss3_display_precision(convergence[[key]])
  if ("metric" %in% names(convergence))
    convergence$metric <- gsub("_", " ", as.character(convergence$metric), fixed = TRUE)
  convergence
}

# Separate the saved table and plot without running the native diagnostic again.
ss3_split_runs_slide <- function(html) {
  pattern <- '(?s)<section\\b[^>]*\\bid="runs"[^>]*>.*?</section>'
  hit <- regexpr(pattern, html, perl = TRUE)
  if (hit[[1L]] < 0L) return(html)
  slide <- regmatches(html, hit)
  extract <- function(pattern) {
    m <- regexpr(pattern, slide, perl = TRUE)
    if (m[[1L]] < 0L) "" else regmatches(slide, m)
  }
  table <- extract('(?s)<table\\b[^>]*>.*?</table>')
  figure <- extract('(?s)<figure\\b[^>]*>.*?</figure>')
  if (!nzchar(table) || !nzchar(figure)) return(html)
  intro <- extract('(?s)</h2>\\s*(<p>.*?</p>)')
  intro <- sub('^</h2>\\s*', '', intro, perl = TRUE)
  notes <- extract('(?s)<aside\\b[^>]*class="notes"[^>]*>.*?</aside>')
  figure <- sub('<figure\\b', '<figure class="quarto-figure"', figure, perl = TRUE)
  if (!grepl('<figcaption\\b', figure, perl = TRUE)) {
    figure <- sub('</figure>', paste0(
      '<figcaption>Runs test for abundance-index residuals. Shading shows the saved three-sigma limits.</figcaption>',
      '</figure>'), figure, fixed = TRUE)
  }
  replacement <- paste0(
    '<section id="runs" class="slide level2 table-figure" data-section="Diagnostics">',
    '<h2>Runs tests</h2>', intro, '<div class="cell"><div class="cell-output-display">',
    table, '</div></div>', notes, '</section>',
    '<section id="runs-index-plot" class="slide level2 full-figure" data-section="Diagnostics">',
    '<h2>Runs-test index residuals</h2><div class="cell"><div class="cell-output-display">',
    figure, '</div></div></section>')
  start <- hit[[1L]]
  end <- start + attr(hit, "match.length") - 1L
  paste0(substr(html, 1L, start - 1L), replacement, substr(html, end + 1L, nchar(html)))
}
