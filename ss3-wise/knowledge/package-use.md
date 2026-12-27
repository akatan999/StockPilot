# Package use for v0.1

- `r4ss`: read saved SS3 outputs and expose native parsed fields. It is the primary parser.
- `ss3diags2`: extract basic stock trajectories from the saved time series through
  `ss3stk(..., source = "timeseries")`. Advanced diagnostics remain outside v0.1.
- `FLCore`: access the resulting stock quantities and units.
- `openssl`: calculate SHA-256 file hashes for provenance.
- Base R: deterministic discovery, metadata tables, status handling, and CSV/Markdown reports.

`ss3diags` is not a direct v0.1 dependency. `ggplot2` is an imported dependency of the installed
`ss3diags2` package but v0.1 produces no plots. `rmarkdown`, `knitr`, and the R `quarto` package
are not required by the v0.1 report writer; it emits deterministic CSV and Markdown files.
The Quarto CLI can be considered for a later report renderer without changing the saved-output
analysis definitions.

Declare required packages in a project setup mechanism; do not install packages from report
documents or skills. A user-specific library path belongs in local session configuration and
must not be copied into this pack.

The aggregate harvest returned by `ss3stk()` must be matched to the relevant saved SS3 series
for each assessment before interpretation; it must not be assumed to represent any one fleet's
F. If FLCore leaves a quantity's unit unset, retain that unit as missing until a stock-specific
configuration supplies a scientifically reviewed mapping.
