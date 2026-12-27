# Basic deterministic population trajectories from saved SS3 outputs.

ss3_extract_trajectories <- function(saved_output) {
  if (!is.list(saved_output) || is.null(saved_output$parsed)) {
    stop("Pass the result of ss3_read_saved_output().", call. = FALSE)
  }
  if (!requireNamespace("ss3diags2", quietly = TRUE) || !requireNamespace("FLCore", quietly = TRUE)) {
    stop("Packages ss3diags2 and FLCore are required.", call. = FALSE)
  }

  # Use only saved time-series quantities. This avoids Monte Carlo and reference-point
  # reconstruction; the extraction does not make an MSY or advice interpretation.
  notes <- character()
  stock <- withCallingHandlers(
    ss3diags2::ss3stk(saved_output$parsed, output = "mle", source = "timeseries"),
    message = function(m) {
      notes <<- c(notes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  quantity <- list(
    spawning_biomass = FLCore::ssb(stock),
    recruitment = FLCore::rec(stock),
    catch = FLCore::catch(stock),
    fishing_mortality = FLCore::harvest(stock)
  )
  definitions <- c(
    spawning_biomass = "ss3diags2/FLCore spawning biomass from saved SS3 time series",
    recruitment = "ss3diags2/FLCore recruitment from saved SS3 time series",
    catch = "ss3diags2/FLCore catch from saved SS3 time series",
    fishing_mortality = "ss3diags2/FLCore aggregate harvest; confirm SS3 basis before interpretation"
  )
  rows <- lapply(names(quantity), function(name) {
    arr <- as.array(quantity[[name]])
    years <- dimnames(arr)$year
    if (is.null(years)) stop("Trajectory has no explicit year labels: ", name, call. = FALSE)
    values <- as.numeric(arr)
    if (length(years) != length(values)) stop("Year/value length mismatch: ", name, call. = FALSE)
    unit <- FLCore::units(quantity[[name]])
    data.frame(year = as.integer(years), quantity = name, value = values,
               unit = if (length(unit)) as.character(unit[[1L]]) else NA_character_,
               definition = unname(definitions[[name]]),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out <- out[order(out$quantity, out$year), , drop = FALSE]
  attr(out, "reader_notes") <- notes
  out
}
