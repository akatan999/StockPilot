# Forecast uncertainty in saved StockPilot results

The approved stochastic workflow uses the native ss3diags2 joint multivariate
lognormal sampler. The saved forecast covariance propagates uncertainty in the
estimated and derived quantities included in the sampler, including predicted
recruitment and reference points where available. It does not add independent
future recruitment process deviations or implementation error. Inspect the
saved configuration and covariance diagnostics for each assessment.

Risk probabilities use paired draws from the same iteration and year. The
fishing-mortality risk comparison uses the paired fishing reference; biomass
limits use the configured fractions of the paired equilibrium B0. Kobe density
contours and quadrant probabilities use the same SSB and reported F draws,
normalized by the corresponding reference draws indexed by iteration. Groups
without valid paired references use fixed selected references, as recorded in
the quadrant export. Invalid draws are excluded and counted. A zero event count
does not establish zero underlying risk.

Catch is fixed within each scenario and year in the native draws inspected for
WHM. Those draws do not supply a catch prediction interval. Do not infer one
from variation in other quantities. Preserve covariance warnings and the
native sampler's documented handling of non-positive-definite matrices.
