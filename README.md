# StockPilot v1.0.1

**Prof. Massimiliano Cardinale**

StockPilot reviews Stock Synthesis assessments, runs configured stochastic management forecasts, and builds Full, Standard or Custom modular HTML presentations and HTML or editable Word technical reports. It uses native r4ss, ss3diags2 and FLR functionality wherever supported. Management scenarios are technical evaluations and do not constitute advice.

The owner completed fresh end-to-end acceptance in RStudio on Windows with Pandalus, including five retrospective peels and the accepted eight-scenario corrected forecast production. The independent RStudio acceptance installed dependencies into an empty library and reproduced the Pandalus Full presentation and HTML and Word reports from saved results. See the [release acceptance record](RELEASE_ACCEPTANCE.md) for the numerical checks.

## Install and run

1. Follow the [installation guide](docs/installation-guide.html) and inspect [tested dependencies](install/dependencies.csv).
2. Copy [StockPilot_user_config.R](config/StockPilot_user_config.R) to a local working folder and edit its settings.
3. For a fresh fit supply a compatible SS3 executable and the original SS3 input files. For saved reporting supply matching fitted outputs or a compatible saved bundle. Select modules and use a separate writable output directory.
4. In RStudio, run the following with your configuration and installation paths.

```r
stockpilot_config_file <- "path/to/StockPilot_user_config.R"
source("path/to/StockPilot/StockPilot.R")
```

The launcher locates the repository from its own file. Relative configuration paths resolve against the configuration file's directory. The supplied template documents defaults, alternatives and examples. See the [user manual](docs/user-manual.html) and [configuration guide](config/README.md).

## Reproduce the three examples

From the repository root, render saved [CBH](examples/CBH/README.md), [Pandalus](examples/Pandalus/README.md) or [ICCAT yellowfin tuna](examples/YFT/README.md) results without running SS3.

```r
stockpilot_example <- "Pandalus"
example_view <- "full"
example_modules <- c("presentation", "report")
source("config/run-example.R")
```

This produces modular HTML and HTML/Word reports. The three examples include their verified stock-area maps. For other stocks, configure an authorised local database checkout as described in the installation guide. The CBH example includes the definitive five-peel production results and 8,000 saved forecast draws. Pandalus includes its accepted stochastic forecast. Stochastic forecasts were not generated for the saved Yellowfin example.

## Release and support

[StockPilot repository](https://github.com/akatan999/StockPilot) · [Citation](CITATION.cff) · [Release notes](RELEASE_NOTES.md) · [Rights and attribution](ASSET_RIGHTS.md) · [Reproducibility](docs/reproducibility.md)

Report the StockPilot, R, package, SS3 and Quarto versions, the affected module, and a redacted configuration and error. See [rights and attribution](ASSET_RIGHTS.md) for applicable notices and external data requirements.
