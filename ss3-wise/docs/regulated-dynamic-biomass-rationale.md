# Scientific rationale for Regulated Dynamic B₀

Regulated Dynamic B₀ is an experimental reference-point alternative. Its purpose
is to describe unfished spawning biomass under a representative productivity
regime while limiting the influence of isolated exceptional cohorts. It does not
replace native SS3 reference points or determine a preferred management basis.

Native historical dynamic B₀ follows the saved no-fishing trajectory and its
time-varying inputs. The regulated calculation uses the fitted stock–recruitment
relationship, a trailing estimate of recruitment productivity relative to that
relationship, and the specified biological schedules. The recruitment multiplier
is estimated from information through the applicable reference period. A
lognormal bias-corrected mean is the standard configured estimator. The
terminal reference averages the specified number of annual regulated biomass
values. Record the applied windows and estimator with each result. A trailing
estimate can still respond to exceptional cohorts and to uncertainty in fitted
parameters. The historical calculation uses the full fitted assessment.

Biomass productivity and sustainable fishing mortality are distinct quantities.
Changes in recruitment productivity can change the biomass supported without
fishing. The fishing mortality that produces a chosen fraction of that biomass
also depends on survival, growth, maturity, selectivity, fleet allocation and
the recruitment response to spawning biomass. A change in B₀ alone does not
identify a corresponding F. The experimental matched F is obtained from the
historical constant-F counterfactual using the same biological and recruitment
assumptions as the unfished trajectory. Native apical F and reported F must be
kept separate and related using the assessment's reporting convention.

The resulting historical F at a biomass fraction is distinct from equilibrium
FMSY and is not an estimate of dynamic FMSY. Its interpretation depends on the
starting state, duration of fishing exposure and model structure. A valid
implementation must first reproduce the native F = 0 trajectory within the
documented tolerance. Where that gate or a matched F calculation is unavailable,
the corresponding experimental reference remains unavailable. Reference-point
uncertainty is not propagated unless explicitly calculated and documented.
