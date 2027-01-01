# Shared static SS3 introduction assets used by the report and presentation.
# User-supplied illustrations remain outside the generic knowledge pack.

ss3_relative_asset_path <- function(path, from_dir) {
  target <- strsplit(normalizePath(path, winslash = "/", mustWork = TRUE), "/", fixed = TRUE)[[1L]]
  origin <- strsplit(normalizePath(from_dir, winslash = "/", mustWork = TRUE), "/", fixed = TRUE)[[1L]]
  common <- 0L
  for (i in seq_len(min(length(target), length(origin)))) {
    if (!identical(tolower(target[[i]]), tolower(origin[[i]]))) break
    common <- i
  }
  if (!common || !identical(tolower(target[[1L]]), tolower(origin[[1L]]))) {
    return(normalizePath(path, winslash = "/", mustWork = TRUE))
  }
  tail <- if (common < length(target)) target[(common + 1L):length(target)] else character()
  paste(c(rep("..", length(origin) - common), tail), collapse = "/")
}

ss3_architecture_files <- function(presentation = TRUE) {
  asset_names <- c("ss3Structure.png", "ss3StructurePopulationSubModel.png",
    "ss3StructureObservationSubModel.png", "ss3StructureStatisticalSubModel.png",
    "ss3StructureForecastSubModel.png")
  if (!presentation) return(asset_names)
  c(asset_names, "inputsIntoPopulationModel.PNG", "inputsIntoObservationModel.PNG",
    "inputsIntoStatisticalModel.PNG", "inputsIntoStatisticalModel.gif",
    "inputsIntoForecastModel.PNG", "vb_growth_fit_1.gif", "vb_growth_fit_2.gif")
}

ss3_model_architecture_markdown <- function(asset_dir, from_dir, image_width = NULL,
                                             presentation = FALSE,
                                             presentation_output_dir = NULL) {
  heading <- if (presentation) "##" else "###"
  asset_names <- ss3_architecture_files(FALSE)
  if (is.null(asset_dir) || !nzchar(asset_dir) || !dir.exists(asset_dir)) {
    return(paste0(heading, " Stock Synthesis architecture\n\nThe supplied SS3 architecture illustrations are unavailable. Configure an external asset directory to include them.\n"))
  }
  paths <- file.path(asset_dir, asset_names)
  missing <- asset_names[!file.exists(paths)]
  if (length(missing)) stop("Required supplied SS3 architecture illustration(s) missing: ",
    paste(missing, collapse = ", "))

  compact_asset_paths <- character()
  if (presentation && !is.null(presentation_output_dir)) {
    asset_dir_short <- file.path(presentation_output_dir, "a")
    dir.create(asset_dir_short, recursive = TRUE, showWarnings = FALSE)
    all_names <- ss3_architecture_files()
    ext <- tools::file_ext(all_names)
    compact_names <- paste0("a", sprintf("%02d", seq_along(all_names)), ".", ext)
    compact_asset_paths <- stats::setNames(file.path(asset_dir_short, compact_names), all_names)
    for (name in all_names) {
      target <- compact_asset_paths[[name]]
      ss3_assert_safe_path(target, "SS3 architecture asset path")
      source <- file.path(asset_dir, name)
      if (file.exists(source) && !file.copy(source, target, overwrite = TRUE))
        stop("Could not stage SS3 architecture asset: ", name)
    }
  }
  asset_path <- function(name) {
    if (length(compact_asset_paths) && name %in% names(compact_asset_paths) &&
        file.exists(compact_asset_paths[[name]])) return(compact_asset_paths[[name]])
    file.path(asset_dir, name)
  }
  display_path <- function(path) {
    if (presentation && !is.null(presentation_output_dir))
      return(normalizePath(path, winslash = "/", mustWork = TRUE))
    ss3_relative_asset_path(path, from_dir)
  }

  image_attr <- if (presentation) ".ss3-architecture-image" else
    if (is.null(image_width)) "" else paste0("width=", image_width)
  image <- function(name, alt, css_class = NULL, fig_alt = NULL) {
    attr_value <- paste(c(image_attr,
      if (is.null(css_class)) NULL else paste0(".", css_class),
      if (is.null(fig_alt)) NULL else paste0('fig-alt="', fig_alt, '"')),
      collapse = " ")
    attr <- if (nzchar(attr_value)) paste0("{", attr_value, "}") else ""
    paste0("![", alt, "](<", display_path(asset_path(name)), ">)", attr)
  }
  example <- function(name, alt, label = NULL) {
    path <- asset_path(name)
    if (!file.exists(path)) return(character())
    caption <- if (is.null(label)) "Supplied European lobster presentation illustration; conceptual example, not a result from the selected assessment." else label
    attr <- if (presentation) ".ss3-architecture-image" else
      if (is.null(image_width)) "" else paste0("width=", image_width)
    attr <- if (nzchar(attr)) paste0("{", attr, "}") else ""
    c(paste0("![", alt, "](<", display_path(path), ">)", attr), paste0("*", caption, "*"))
  }
  sections <- list(
    c(paste(heading, "How Stock Synthesis sub-models interact"), "",
      "Stock Synthesis links population dynamics, observation processes, statistical fitting and a forecast component. The supplied schematic shows the connections among all four; assessment-specific options and data determine the implementation.",
      "",
      image(asset_names[1L], "Supplied diagram of SS3 and its four interacting sub-models"),
      "*The four sub-models are linked parts of one assessment framework.*", ""),
    c(paste(heading, "Population sub-model"), "",
      if (presentation) "Population dynamics are represented over the dimensions and biological processes configured for the selected assessment; the next section documents those saved assumptions." else "The population sub-model represents the modelled population through time. Depending on the selected assessment, its structure can include age or length, sexes, seasons, areas, growth, maturity, recruitment, movement and mortality.",
      "",
      image(asset_names[2L], if (presentation) "SS3 population sub-model schematic" else "Supplied illustration of the Stock Synthesis population sub-model",
        if (presentation) "ss3-population-submodel-image" else NULL,
        if (presentation) "General Stock Synthesis population sub-model schematic." else NULL),
      if (presentation) "*SS3 population sub-model schematic*" else
        "*The illustration is a general SS3 schematic; the assessment-specific biological assumptions are described in the Population Biology section.*", ""),
    c(paste(heading, "Observation sub-model"), "",
      "The observation sub-model maps population quantities to expected catches, indices and composition observations. The represented observation types vary with the data available to the selected assessment.",
      "",
      image(asset_names[3L], "Supplied illustration of the Stock Synthesis observation sub-model"),
      "*The displayed likelihood forms are illustrative and are not a specification of every assessment likelihood.*", ""),
    c(paste(heading, "Statistical sub-model"), "",
      "The statistical sub-model combines the configured fitting components used to estimate model parameters from the available observations. The selected assessment's control file and saved report define its actual likelihood and estimation settings.",
      "",
      image(asset_names[4L], "Supplied illustration of the Stock Synthesis statistical sub-model"),
      "*The illustration is conceptual; assessment-specific likelihood components are reported separately.*", ""),
    c(paste(heading, "Forecast sub-model (conceptual overview)"), "",
      "The forecast sub-model can project configured population quantities under specified assumptions. This slide describes the SS3 component only: no forecast, catch option, harvest control rule or advice is calculated here.",
      "",
      image(asset_names[5L], "Supplied illustration of the Stock Synthesis forecast sub-model"),
      "*StockPilot can report saved forecasts and, when explicitly selected and supported, generate forecasts in an isolated workflow.*", "")
  )
  supplied_examples <- list(
    c(paste(heading, "Population model inputs: supplied lobster example"),
      "The following supplied diagram illustrates inputs to the population component. It is a conceptual example and does not describe the selected assessment's configuration.",
      example("inputsIntoPopulationModel.PNG", "Supplied illustration of population-model inputs")),
    c(paste(heading, "Observation model inputs: supplied lobster example"),
      "The following supplied diagram illustrates inputs to the observation component. It is a conceptual example and does not describe the selected assessment's observations.",
      example("inputsIntoObservationModel.PNG", "Supplied illustration of observation-model inputs")),
    c(paste(heading, "Statistical model inputs: supplied lobster example"),
      "The following supplied diagram illustrates inputs to the statistical component. It is a conceptual example and does not describe the selected assessment's estimation settings.",
      example("inputsIntoStatisticalModel.PNG", "Supplied illustration of statistical-model inputs")),
    c(paste(heading, "Statistical model process: supplied lobster animation"),
      "This supplied animation is an explanatory illustration only and is not generated from the selected assessment.",
      example("inputsIntoStatisticalModel.gif", "Animated illustration of the SS3 statistical sub-model")),
    c(paste(heading, "Forecast model inputs: supplied lobster example"),
      "The following supplied diagram is a conceptual illustration of forecast-model inputs. No forecast or advice is calculated.",
      example("inputsIntoForecastModel.PNG", "Supplied illustration of forecast-model inputs")),
    c(paste(heading, "Growth fitting animation: supplied lobster example 1"),
      "This supplied von Bertalanffy growth animation is a conceptual example only; it is not a fitted growth result for the selected assessment.",
      example("vb_growth_fit_1.gif", "First supplied von Bertalanffy growth-fitting animation")),
    c(paste(heading, "Growth fitting animation: supplied lobster example 2"),
      "This supplied von Bertalanffy growth animation is a conceptual example only; it is not a fitted growth result for the selected assessment.",
      example("vb_growth_fit_2.gif", "Second supplied von Bertalanffy growth-fitting animation"))
  )
  if (length(supplied_examples)) {
    supplied_examples <- lapply(supplied_examples, function(lines) {
      lines <- lines[vapply(lines, length, integer(1)) > 0L]
      if (length(lines) < 3L) return(character())
      c(lines[1L], "", lines[2L], "", unlist(lines[3:length(lines)], use.names = FALSE), "")
    })
    sections <- c(sections, supplied_examples)
  }
  if (presentation) {
    # Retain the approved bundled population schematic in presentation output.
    sections <- lapply(sections, function(lines)
      c(lines[1L], "", lines[2L], "", lines[3:length(lines)], ""))
    sections[[2L]][1L] <- paste0(sections[[2L]][1L], " {.population-submodel-slide}")
  } else {
    figure_number <- 0L
    sections <- lapply(sections, function(lines) {
      output <- character()
      i <- 1L
      while (i <= length(lines)) {
        line <- lines[[i]]
        if (!grepl("^!\\[", line)) {
          output <- c(output, line)
          i <- i + 1L
          next
        }
        figure_number <<- figure_number + 1L
        caption <- if (i < length(lines) && grepl("^\\*.*\\*$", trimws(lines[[i + 1L]]))) {
          sub("^\\*(.*)\\*$", "\\1", trimws(lines[[i + 1L]]))
        } else sub("^!\\[(.*?)\\].*$", "\\1", line)
        attributes <- regmatches(line, regexpr("\\{[^{}]*\\}$", line, perl = TRUE))
        if (length(attributes) && nzchar(attributes)) {
          attributes <- sub("\\}$", "", sub("^\\{", "", attributes, perl = TRUE), perl = TRUE)
          line <- sub("[[:space:]]*\\{[^{}]*\\}$", "", line, perl = TRUE)
        } else attributes <- character()
        if (!is.null(image_width) && !any(grepl("^width=", attributes))) {
          attributes <- c(attributes, paste0("width=", image_width))
        }
        attributes <- c(attributes, paste0("#fig-ss3-architecture-", figure_number),
          paste0('fig-cap=\"', gsub('\\\"', "'", caption), '\"'))
        output <- c(output, paste0(line, "{", paste(attributes, collapse = " "), "}"))
        i <- i + 1L
        if (i <= length(lines) && grepl("^\\*.*\\*$", trimws(lines[[i]]))) i <- i + 1L
      }
      output
    })
  }
  paste(unlist(sections, use.names = FALSE), collapse = "\n")
}

ss3_insert_markdown_section <- function(template_lines, marker, markdown) {
  location <- which(grepl(marker, template_lines, fixed = TRUE))
  if (length(location) != 1L) stop("Expected one insertion marker: ", marker)
  content <- strsplit(markdown, "\n", fixed = TRUE)[[1L]]
  c(if (location > 1L) template_lines[seq_len(location - 1L)], content,
    if (location < length(template_lines)) template_lines[seq.int(location + 1L, length(template_lines))])
}
