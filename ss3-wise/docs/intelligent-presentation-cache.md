# Presentation asset cache

The hierarchical renderer uses a persistent content-addressed cache for its completed
presentation, slide inventory, and completeness result. The cache key includes the assessment
identity; checksums of the relevant saved assessment, bundle, diagnostic, forecast, map, logo,
and configured process-figure inputs; presentation settings; source hashes for the presentation,
workflow, and forecast code; R and package versions; and the Quarto version. File timestamps are
not used as validity evidence. Cached files are accepted only when all required files exist,
their stored checksums match, and the saved completeness result is `passed`.

Each assessment has its own cache namespace. A different stock cannot reuse another stock's
presentation. A changed input, setting, renderer source, package version, or Quarto version
produces a cache miss. Missing or corrupt HTML, inventory, validation output, or manifest also
produces a miss and triggers normal rendering.

On a hit, the validated HTML and its two manifests are copied to the requested output location;
Quarto and hierarchical assembly are skipped. The cache stores the complete self-contained deck
as one presentation asset rather than maintaining a separate persistent entry per figure or
table. Existing analytical and diagnostic caches remain independently keyed. Therefore, a
presentation-only setting or source change currently invalidates the complete deck, while saved
analytical caches remain reusable. Fine-grained slide or figure caching is not implemented.

The cache is an acceleration layer only. It does not recalculate scientific values or change
their methods. Cached artifacts retain their content and validation checksums for provenance.
