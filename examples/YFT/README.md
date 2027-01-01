# ICCAT yellowfin tuna

The verified S137 saved fit covers 1950–2022, SS3 3.30.20.00. The source directory is `Yellowfin tuna ICCAT` in SS3 Worldwide Database revision `104e638488270df8ac2a563f39cdce112921495b`. The model has four seasons, **one model area** and 19 fleets including surveys. It demonstrates fleet-specific fits and diagnostic output. Pandalus provides the multi-area example. The saved maximum gradient is 0.0000338588.

The example contains the compressed analytical bundle. The bundle has no saved retrospective series. Stochastic forecasts were not generated for this saved-assessment example. The Forecasts window records their unavailability. A previously unavailable historical regression fixture was not executed. No fit was performed to expand this example.

```r
stockpilot_example <- "YFT"
example_view <- "full"
source("config/run-example.R")
```

Run from the repository root. The deck is `outputs/YFT/full/StockPilot-full.html`. Use the [source checksum manifest](../source-checksums.csv) with authorised access to the named source files. The verified ICCAT YFT-A polygon is bundled separately from the analytical results. See the [map attribution](../../assets/geography/README.md).
