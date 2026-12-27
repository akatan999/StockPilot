# Run explicitly in a fresh R session from the repository root.
# Uses a separate library and never upgrades packages in the user's default library.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Usage: Rscript install/install-missing.R path/to/project-library")
dir.create(args[[1L]], recursive = TRUE, showWarnings = FALSE)
library_path <- normalizePath(args[[1L]], mustWork = TRUE)
.libPaths(c(library_path, .Library))
options(repos = c(CRAN = "https://cloud.r-project.org"))
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes", lib = library_path)
manifest <- read.csv("install/dependencies.csv", stringsAsFactors = FALSE)
manifest <- manifest[order(manifest$source != "CRAN"), ]
for (i in seq_len(nrow(manifest))) {
  row <- manifest[i, ]
  if (requireNamespace(row$package, quietly = TRUE)) next
  if (row$source == "CRAN") {
    remotes::install_version(row$package, version = row$tested_version,
      lib = library_path, upgrade = "never")
  } else {
    remotes::install_github(row$source, ref = row$revision,
      lib = library_path, upgrade = "never", dependencies = NA)
  }
  if (!requireNamespace(row$package, quietly = TRUE))
    stop("Unable to load ", row$package, ". Check build tools and the listed upstream source.")
}
