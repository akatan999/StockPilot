# Supply a saved analytical bundle as the first argument. No SS3 execution.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("Supply a saved assessment-review-data.rds path.")
source("ss3-wise/workflows/R/retrospective_plot.R")
diagnostics <- readRDS(args[[1L]])$diagnostics
plot <- ss3_plot_saved_retrospective(diagnostics)
ss3_check_retrospective_panels(plot, require_relative = TRUE)
