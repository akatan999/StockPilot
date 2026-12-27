# Process screening and longevity configuration

The optional `process_error` module calls the existing `ss3diags2` time-varying-deviation,
process-deviation and STARS functions. It uses fitted Main recruitment deviations. For fixed biology,
derived weight-at-age is excluded. Time-varying biological screening requires evidence of varying
input schedules or an explicit analyst setting. The stock-independent screen retains the Phase 11
persistence, recency, leave-one-out and relevance gates. A biological-relevance judgment is required
for confirmation by default. STARS detection has limited power and may miss shifts or flag isolated
events. A result is a screening recommendation requiring analyst approval.

Default reference windows are 5 biology years, 15 recruitment years and 3 terminal biomass years.
The minimum regime duration is 5 years, STARS cut-off length 10 and significance setting 0.10.
The screening ledger records configured and applied values separately. Actual calendar periods are
taken from saved reference-point configuration and its trajectory when available. The process cache
is keyed by assessment files, settings, code and package versions. No SS3 execution is required.

The shared Mohn's rho screening ranges are −0.22 to 0.30 for short-lived and −0.15 to 0.20 for
long-lived stocks, following the documented ICES rule of thumb. The SS3 data-file `#_Nages`
accumulator age (`accuage` in r4ss, checked against `data_echo.ss_new`) is the default operational
proxy. An age of 6 years or less selects the former, and greater than 6 selects the latter. These limits are screening
settings. They do not establish assessment validity. The analyst may override classification or
provide `review$rho_range`. Without reliable information, classification is unresolved and finite rho
values remain unscored. `#_Nages` is an accumulator age with age zero as the first age, not
the number of bins. Routine screening does not require external biological longevity information.
