# Central Baltic herring

The accepted CBH R1 fit from stock code `her.27.25-2932` covers 1903–2024. The authorized source is the corresponding directory in the SS3 Worldwide Database at revision `104e638488270df8ac2a563f39cdce112921495b`. The fitted assessment used SS3 3.30.25.1 and reports maximum gradient 0.00000518344. Saved review includes the fitted baseline and one retrospective peel, process screens, fishing-impact figures and the regulated reference artifact.

The linked forecast bundle is the accepted five-year Test I output. It includes a 2025 bridge of 100,000 t, four F-controlled years through 2029, eight scenarios, 200 draws per scenario, regulated F30/B30 and regulated Dynamic B0 risk thresholds. This historical acceptance run used an explicit zero-F scenario. Current configurations default to negligible fishing.

From the repository root in an environment configured as in the installation guide, run:

```r
stockpilot_example <- "CBH"
example_view <- "full"
source("config/run-example.R")
```

Open `outputs/CBH/full/StockPilot-full.html`. Use `example_modules <- c("presentation", "report")` for HTML and Word reports. To include a verified map, set `example_geography <- list(stock_code = "her.27.25-2932", database_root = "path/to/authorized/database")` before sourcing. If retrieving raw SS3 inputs with permission, verify the checksums in [source-checksums.csv](../source-checksums.csv). The former 2025 Run1 example is separate and is excluded from this candidate.
