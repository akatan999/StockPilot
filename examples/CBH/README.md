# Central Baltic herring

The accepted CBH R1 fit from stock code `her.27.25-2932` covers 1903–2024. The authorized source is the corresponding directory in the SS3 Worldwide Database at revision `104e638488270df8ac2a563f39cdce112921495b`. The fitted assessment used SS3 3.30.25.1 and reports maximum gradient 0.00000518344. Saved review includes the fitted baseline and five valid retrospective peels, process screens, fishing-impact figures and the regulated reference artifact.

The definitive forecast includes a 2025 bridge at the terminal catch of 75,236 t and F-controlled years 2026–2027. It contains eight native MSY scenarios and 1,000 paired stochastic draws per scenario. The nominal zero scenario uses absolute native apical F = 0.001. Biomass risk thresholds use the configured fractions of equilibrium B0. The portable bundle reuses the saved fit, diagnostics and forecasts.

From the repository root in an environment configured as in the installation guide, run:

```r
stockpilot_example <- "CBH"
example_view <- "full"
source("config/run-example.R")
```

Open `outputs/CBH/full/StockPilot-full.html`. Use `example_modules <- c("presentation", "report")` for HTML and Word reports. The verified map for `her.27.25-2932` is bundled and enabled by default. If retrieving raw SS3 inputs with permission, verify the checksums in [source-checksums.csv](../source-checksums.csv).
