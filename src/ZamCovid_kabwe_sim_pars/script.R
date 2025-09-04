source("util.R")

# Set simulation control parameters ---------------------------------------

dat <- readRDS("fits.rds")$fit
dat$steps_per_day <- 4
dat$dt <- 1 / dat$steps_per_day

simulate_control <- prepare_vaccination_scenarios(dat, scenario)


# Economic data ----------------------------------------------------------

if (scenario %in% c("counterfactual", "ext_dominance", "ext_dominance_comb")) {
  
  location <- "Zambia"
  # Ratios of hospital-based facility costs to all other costs in Kenya
  # from Barasa et al. 2021
  consum_hosp <- 8.3
  consum_outpx <- 6.3
  
  # Proportion of cases who received outpatient treatment and deaths in hospital
  # from Hines et.al. 2024 PLoSGH
  if (healthcare == "high") {
    p_outpx_tx <- 0.665 * 1.2
    p_death_hosp <- 0.2 * 1.2
  } else if (healthcare == "low") {
    p_outpx_tx <- 0.665 * 0.8
    p_death_hosp <- 0.2 * 0.8
  } else {
    p_outpx_tx <- 0.665
    p_death_hosp <- 0.2
  }
  
  
  # Assume outpatients seen at health-centre and inpatient at secondary level
  outpx_level <- "health_centre"
  inpx_level <- "secondary"
  
  # Assume purchasing-power-parity for Zambia is somewhere in the range of what
  # Woods et al. 2016 used for their multi-country analysis (relative to UK)
  ppp_elasticity <- c(1.5, 0.7)
  
} else if (scenario == "theoretical") {
  
  location <- ifelse(low_income, "low_income", "high_income")
  
  # If low_income assume CEA parameters as in Kabwe analysis
  # Else assume ??????
  consum_hosp <- ifelse(low_income, 8.3, 10)
  consum_outpx <- ifelse(low_income, 6.3, 10)
  
  p_outpx_tx <- ifelse(low_income, 0.665, 0.8)
  p_death_hosp <- ifelse(low_income, 0.2, 0.8)
  
  outpx_level <- ifelse(low_income, "health_centre", "primary")
  inpx_level <- ifelse(low_income, "secondary", "tertiary")
  
  ppp_elasticity <- ifelse(low_income, c(1.5, 0.7), 1)
}

# Summarise economic data from literature
econ_data <- get_cost_data(scenario, location, ppp_elasticity)

# Prepare cost parameters for CEA
cea_parameters <- make_cost_assumptions(dat$parameters$base, 
                                        econ_data, 
                                        consum_hosp = consum_hosp,
                                        consum_outpx = consum_outpx,
                                        p_outpx_tx = p_outpx_tx,
                                        p_death_hosp = p_death_hosp,
                                        outpx_level = outpx_level,
                                        inpx_level = inpx_level)


# Save outputs for simulation ---------------------------------------------

output <- list(
  fit = dat,
  econ_data = econ_data,
  control = simulate_control,
  cea_parameters = cea_parameters
)

saveRDS(output, "simulation_parameters.rds")
