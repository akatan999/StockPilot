# Tests directory

Synthetic checks cover file discovery, provenance, saved-output reading, convergence-field
extraction, population trajectories, retrospective identity, arbitrary multimodel peel
structure, configured screening thresholds, missing-result states, an empty input-only
assessment, and the single-assessment output-directory guard. Assessment-specific input parsing
is validated by private integration runs, not by a stock-specific fixture in this generic pack.
No assessment engine should run in the test suite.
