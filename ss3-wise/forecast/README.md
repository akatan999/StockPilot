# Single-model forecast scenarios

`R/forecast_scenarios.R` contains stock-independent helpers for reading saved SS3 outputs, constructing native `forecast.ss` inputs, converting reported F to SS3 apical F, allocating fleet F from terminal saved outputs, and validating scenario results. The entry point supplies a resolved configuration to the runners.

The operational forecast path is stochastic. It reuses `ss3diags2::ss3mvln(method = "joint")`, `ss3stk()`, `ss3_fwdprobs()`, `ss3_fwdrisk()`, `ss3_fwdtable()`, `ss3plot_fwd()`, and `ss3plot_kobe()` where supported. The isolated scenario runner obtains Hessian-enabled SS3 outputs and passes those saved covariance results to `ss3mvln`; the separate renderer consumes the saved reports and draws without executing SS3 or redrawing simulations. Small generic `ggplot2` overlays are limited to combining scenarios or showing risk probabilities when a native plot does not provide that comparison.

Stochastic uncertainty currently comes from the fitted-parameter and derived-quantity covariance represented by the native joint multivariate lognormal approximation. A configurable seed is passed to the native sampler for each scenario; reusing the seed provides common random numbers where supported by `ss3mvln`. This path does not simulate future recruitment process error, implementation error, or observation resampling. Catch distributions are not fabricated where the native method holds catch at the deterministic SS3 forecast expectation. Prediction intervals therefore appear only for quantities and periods supported by native draws.

The stochastic configuration includes the scenario set, simulation count, seed, confidence interval, reference-point basis, and plotting history. Existing deterministic helpers remain available for saved-output comparison and are not the operational StockPilot forecast method.

The driver uses native SS3 forecast execution in isolated copies of the saved assessment. A version- and horizon-matched parameter file can be supplied to keep scenario runs fixed; otherwise, the configured 1.0x scenario provides the isolated fit whose parameter vector is reused for other scenarios. It does not generate management advice or interpret stock status.

Recruitment and other forecast assumptions are taken from the native assessment configuration and recorded in the resolved configuration. Reference point meanings are preserved; an assessment target proxy is never silently presented as an independently estimated MSY point.

Independent scenario directories are run by `forecast_execute_ss3_scenarios()` using base R PSOCK
workers. `forecast_workers` defaults to two and accepts one for sequential fallback. The established
scenario cache is checked first, and only uncached directories are dispatched. Each scenario keeps
its own SS3 working directory and deterministic forecast input; MVLN draws are generated after the
SS3 batch with the existing scenario seed, preserving common-random-number behavior. The tested
default is two workers; larger worker counts may cause contention.
