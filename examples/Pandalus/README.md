# Pandalus borealis

This example uses the owner-accepted fresh SS3 3.30.25.1 fit for `pra.27.3a4a` (1970–2024, two areas, four seasons, two sexes with sex transition) from SS3 Worldwide Database revision `104e638488270df8ac2a563f39cdce112921495b`. The fitted maximum gradient is 0.000147405. The saved analytical bundle retains the retrospective review and summaries from five peels, diagnostics, native reference points and fishing impact.

The forecast bundle comes from the definitive corrected production, including the 4,557 t bridge in 2025 and F controls for 2026–2027. It retains all 8,000 paired stochastic draws, the saved scenario and risk tables, the F validation audit and the accepted forecast figures. The negligible-fishing scenario uses absolute apical F = 0.001. The regulated Dynamic B0 and matched F30 reconstruction is unavailable for this model's combination of spatial recruitment allocation, multiple settlement areas and sex transition. Native references and supported fishing-impact results remain available.

```r
stockpilot_example <- "Pandalus"
example_view <- "full"
example_modules <- c("presentation", "report")
# Optional verified polygon from an authorised local database checkout.
# example_geography <- list(stock_code = "pra.27.3a4a", database_root = "path/to/database")
source("config/run-example.R")
```

Run from the repository root. Open `outputs/Pandalus/full/StockPilot-full.html` and the HTML/Word files in `outputs/Pandalus/full/report/`. To reproduce the fit separately, retrieve the four original files from the exact authorised source and verify the [source checksums](../source-checksums.csv). Raw assessment inputs, native covariance scenarios and superseded seasonal-F output are not part of this reporting bundle.
