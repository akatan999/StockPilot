# Saved SS3 assessment review

## Scope

This guidance covers discovery and inspection of an existing Stock Synthesis (SS3) run. It
does not fit or execute a model, select an assessment, establish management advice, or decide
scientific adequacy.

## Evidence order

- Treat saved report headers and corroborating saved logs as evidence of the version/build and
  run reported by those outputs.
- Treat the executable's embedded metadata or a verified checksum registry as separate evidence
  of binary identity. A sidecar version label alone does not establish which executable generated
  saved outputs.
- Compare output run times with input-file modification dates, but do not infer pairing from
  dates alone. Prefer a run archive, checksum manifest, or explicit provenance linking the exact
  files to the run.
- Keep output-family consistency distinct from input/output pairing. A coherent set of reports
  can still have an unverified relationship to the current input files.

## Reading and interpreting

- Prefer `r4ss::SS_output()` for reading saved SS3 outputs and extracting established report
  structures. Preserve parser warnings and notices, including ambiguous input file selection.
- Report convergence evidence such as final gradient, phase, iteration count, objective, and
  Hessian information separately. These values do not, by themselves, determine scientific
  adequacy.
- For a deterministic basic population trajectory, use the verified `ss3diags2::ss3stk()`
  saved-time-series path and retain FLCore's year labels, quantity names, units, and missingness.
  Do not infer MSY ratios, reference-point basis, or stock advice from generic output names.
- For fishing mortality, record the exact saved annual quantity and its configured standardization
  basis. Keep stock-level `F=Z-M`, unweighted or weighted Fbar, simple fleet sums, and fleet-specific
  F distinct; matching values in one assessment do not make those definitions interchangeable.
- Saved forecast settings, reference points, and forecast outputs may be read to explain the
  assessment's diagnostic quantities. Reading them does not authorize generating forecasts,
  changing catch options, applying harvest control rules, or producing advice. Keep native target
  ratios distinct from MSY ratios unless the reference-point basis is explicitly established.
- A missing file, unavailable quantity, parse warning, missing unit, missing peel, and calculation
  error are different states. Show the observed state; do not fill, interpolate, or score it
  silently.

## Reproducibility

Record file roles, relative paths, byte sizes, last-write times, SHA-256 hashes, software
versions, package source revisions, and the known pairing limitations. Write report products
outside the assessment directory. Keep private assessment paths and biological configuration
outside this generic knowledge pack.
