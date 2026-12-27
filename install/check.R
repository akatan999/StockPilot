args <- commandArgs(trailingOnly = TRUE)
profiles <- c("review", "diagnostics", "forecasts", "presentation", "report", "maps", "all")
if (length(args) > 1L || (length(args) && !args[[1L]] %in% profiles))
  stop("Choose one profile: ", paste(profiles, collapse = ", "))
profile <- if (length(args)) args[[1L]] else "review"
manifest <- read.csv("install/dependencies.csv", stringsAsFactors = FALSE)
wanted <- unique(c("review", "diagnostics", profile,
  if (profile == "report") "presentation"))
rows <- if (profile == "all") manifest else manifest[manifest$profile %in% wanted, ]
rows$installed <- vapply(rows$package, function(package) {
  path <- find.package(package, quiet = TRUE)
  if (!length(path)) return("")
  tryCatch(read.dcf(file.path(path, "DESCRIPTION"), fields = "Version")[1L, 1L],
    error = function(e) "")
}, character(1))
rows$status <- ifelse(!nzchar(rows$installed), "missing",
  ifelse(rows$installed == rows$tested_version, "tested version", "different version"))
print(rows[c("package", "tested_version", "installed", "status")], row.names = FALSE)
cat(R.version.string, "\n")
if (profile %in% c("all", "presentation", "report")) {
  source("ss3-wise/workflows/R/quarto_discovery.R")
  print(ss3_resolve_quarto_path(required = profile == "presentation", verify = TRUE))
}
if (profile %in% c("all", "presentation"))
  print(Sys.which(c("powershell.exe", "powershell")))
if (any(rows$status == "missing")) stop("Install the missing packages before running this profile.")
