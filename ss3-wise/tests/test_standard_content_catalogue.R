catalogue <- utils::read.csv("ss3-wise/presentation/slide-catalogue.csv",
  stringsAsFactors = FALSE, check.names = FALSE)
required <- c("summary", "identity", "provenance", "compositions",
  "length-compositions", "osa-results", "osa-length-group-1",
  "osa-conditional-age-at-length-group-1", "diagnostic-scorecard")
for (id in required) {
  hit <- which(vapply(catalogue$slide_id_pattern, function(pattern) grepl(pattern, id), logical(1)))
  if (!length(hit)) stop("No catalogue rule for mandatory Standard slide: ", id)
  hit <- hit[[1L]]
  if (!tolower(as.character(catalogue$standard_default[[hit]])) %in% c("yes", "true", "1"))
    stop("Mandatory Standard slide is not selected by default: ", id)
}
qmd <- paste(readLines("ss3-wise/presentation/assessment-presentation.qmd",
  warn = FALSE, encoding = "UTF-8"), collapse = "\n")
if (!grepl('Age-composition summary', qmd, fixed = TRUE) ||
    !grepl('Length-composition summary', qmd, fixed = TRUE) ||
    !grepl('not an observed-versus-predicted composition fit', qmd, fixed = TRUE) ||
    !grepl('No annual fit curve is reconstructed', qmd, fixed = TRUE))
  stop("Summary-only composition output is not clearly distinguished from observed/predicted fits.")
cat("PASS: mandatory Standard content is selected whenever its slide is available, and composition summaries are labelled distinctly.\n")
