# Canonical StockPilot presentation framework

`canonical-slide-manifest.csv` defines the approved structure, mandatory slide types and conditional scientific content for new assessment decks. Approved navigation and fitting styles are stored in `assets/approved-navigation-and-fit.css`. A selected assessment supplies its scientific data, plots and applicable slides; it does not define a new deck architecture.

The seven topic windows remain in this order: SS3 architecture, Data, Model, Results, Reference points, Diagnostics and Forecasts. Forecasts are conditional on being requested and supported by a selected forecast configuration. Other conditional items are checked against a machine-readable availability inventory. Unavailable, inapplicable and calculation-error states remain distinct in the analytical bundle and technical manifest.

When the Global SS3 Database registry resolves the selected assessment stock ID to its matching polygon, read the registered stock-area shapefile directly from that stock's geographical-area archive and cache the verified map. Dissolve adjacent features, mask land, and suppress internal polygon borders for display. Place `stock-distribution` first in Data. Registry IDs, archive paths and source layers belong in private assessment configuration. Proxy polygons must be identified as proxies. If no verified match is available, omit the map and retain the reason in `distribution-map-availability.csv`; do not infer species range or draw an approximate boundary.

Use the approved navigation builder, presentation style, figure fit rules and title branding. Preserve source figures and values, grouping only where needed for readability. In particular, do not reduce a set of model-fit plots to a single crowded figure; group related fleet, sex, season or biological process panels into readable supporting slides.

Run the lightweight manifest check after assembly:

```r
source("ss3-wise/presentation/validate_slide_manifest.R")
check <- ss3_validate_slide_manifest(
  inventory_file = "path/to/hierarchical-slide-inventory.csv",
  forecast_requested = TRUE,
  availability_file = "path/to/slide-availability.csv",
  output_file = "path/to/slide-manifest-check.csv"
)
stopifnot(identical(attr(check, "validation_status"), "passed"))
```
