script_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1L]])
root <- normalizePath(file.path(dirname(script_file), "..", ".."),
  winslash = "/", mustWork = TRUE)
old <- getwd()
setwd(root)
source("ss3-wise/presentation/image_validation.R")

blank <- tempfile(fileext = ".png")
grDevices::png(blank, width = 64, height = 64, bg = "white")
grDevices::dev.off()
stopifnot(!ss3_validate_image_file(blank)$valid)

corrupt <- tempfile(fileext = ".png")
writeBin(as.raw(rep(1L, 1024L)), corrupt)
stopifnot(!ss3_validate_image_file(corrupt)$valid)

valid <- tempfile(fileext = ".png")
plot_data <- data.frame(year = 1:10, value = (1:10)^2)
plot <- ggplot2::ggplot(plot_data, ggplot2::aes(year, value)) +
  ggplot2::geom_line(colour = "#0072B2", linewidth = 1) +
  ggplot2::geom_point(colour = "#D55E00", size = 2) +
  ggplot2::labs(x = "Year", y = "Observed and expected") + ggplot2::theme_minimal()
ggplot2::ggsave(valid, plot, width = 5, height = 3, dpi = 100, bg = "white")
stopifnot(isTRUE(ss3_validate_image_file(valid)$valid))

markup <- paste0('<section><img src="data:image/png;base64,',
  base64enc::base64encode(readBin(valid, "raw", n = file.info(valid)$size)),
  '"></section>')
stopifnot(length(ss3_embedded_raster_uris(markup)) == 1L)
stopifnot(isTRUE(ss3_validate_embedded_image(ss3_embedded_raster_uris(markup)[[1L]])$valid))

unlink(c(blank, corrupt, valid))
setwd(old)
cat("Image validation: blank and corrupt rejected; populated embedded raster accepted.\n")
