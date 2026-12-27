list(stock_name = "Central Baltic herring", forecast_horizon = 5L, 
    reference_point_basis = "REGULATED_F30", ssb_reference_point_basis = "REGULATED_B30", 
    multipliers = c(0, 0.2, 0.4, 0.6, 0.8, 1, 1.2, 1.4), stochastic_simulations = 200L, 
    stochastic_seed = 20261211L, stochastic_interval = c(0.025, 
    0.975), forecast_method = "stochastic", stochastic_uncertainty_method = "joint_mvln", 
    stochastic_common_random_numbers = TRUE, forecast_workers = 2L, 
    biomass_threshold_basis = "regulated_dynamic_B0", blim_fraction = 0.15, 
    btarget_fraction = 0.3, dynamic_B0_years = 3L, regulated_reference = list(
        B0_value = 2857987.37776881, B30_value = 857396.213330644, 
        apical_F30 = 0.394095491402859, reported_F30 = 0.310022799257009, 
        biomass_units = "assessment biomass units"), regulated_dynamic_B0_value = 2857987.37776881, 
    intermediate_catch_tonnes = 1e+05, zero_F_epsilon = 0)
