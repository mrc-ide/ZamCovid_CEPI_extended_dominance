source("util.R")

econ_data <- get_cost_data()
wtp <- get_wtp()
model_scenarios <- readRDS("scenarios.rds")

# Vaccination and healthcare scenario names to include in analysis
vacc_nms <- grep("hc", names(model_scenarios$simulation), invert = TRUE)
hc_nms <- grep("hc", names(model_scenarios$simulation))

cost_assumptions <- make_cost_assumptions(
  model_scenarios$parameters[[1]][[1]], 
  econ_data,
  consum_hosp = 8.3,
  consum_outpx = 6.3,
  p_outpx_tx = model_scenarios$cea_pars$p_outpx_tx,
  p_death_hosp = model_scenarios$cea_pars$p_death_hosp)


## CEA results
factual <- baseline_dalys_cost(model_scenarios$fits_real,
                               cost_assumptions,
                               model_scenarios$fits_prepared$index)

dalys_vacc_scen <- purrr::map(model_scenarios$simulation[vacc_nms],
                              get_dalys_scen,
                              factual,
                              model_scenarios$fits_real,
                              cost_assumptions,
                              model_scenarios$fits_prepared$index)

dalys_hcare_scen <- purrr::map(model_scenarios$simulation[hc_nms],
                               get_dalys_scen,
                               factual,
                               model_scenarios$fits_real,
                               cost_assumptions,
                               model_scenarios$fits_prepared$index)


## Store useful outputs for downstream analysis
cea_results <- list(
  cost_assumptions = cost_assumptions,
  wtp = wtp,
  cea_vaccination = get_cea_scenarios(dalys_vacc_scen, factual, TRUE, "zm_gov"),
  cea_healthcare = get_cea_scenarios(dalys_hcare_scen, factual, TRUE, "zm_gov"))

## Plot results
dir.create("plots", FALSE, TRUE)



vacc_cea <- plot_cea_plane(dalys_vacc_scen, factual, cost_assumptions,
                           vacc_assumption = "zm_gov",
                           wtp = wtp)

hc_cea <- plot_cea_plane(dalys_hcare_scen, factual, cost_assumptions,
                         vacc_assumption = "zm_gov", vacc = FALSE,
                         wtp = wtp)


for (i in c(TRUE, FALSE)) {
  
  vacc_cea_traj <- plot_cea_trajectories(dalys_vacc_scen, factual, cost_assumptions,
                                         gdp = cost_assumptions$gdp_pc,
                                         gavi_cost = FALSE,
                                         plot_max_nmb = i)
  
  hc_cea_traj <- plot_cea_trajectories(dalys_hcare_scen, factual, cost_assumptions,
                                       gdp = cost_assumptions$gdp_pc,
                                       vacc = FALSE,
                                       plot_max_nmb = i)
  
  if (i) {
    cea_results$vacc_traj_high_wtp <- vacc_cea_traj$data
    cea_results$health_traj_high_wtp <- hc_cea_traj$data
  } else {
    cea_results$vacc_traj_low_wtp <- vacc_cea_traj$data
    cea_results$health_traj_low_wtp <- hc_cea_traj$data
  }
  
}


png("plots/fig1_cea_planes.png", units = "in", width = 13, height = 10, res = 300)
((vacc_cea / vacc_cea_traj$dalys_avrt_p / vacc_cea_traj$inc_cost_p) |
  (hc_cea / hc_cea_traj$dalys_avrt_p / hc_cea_traj$inc_cost_p)) +
  plot_annotation(tag_levels = "A")
dev.off()


png("plots/fig2_icers_nmb_uncertainty.png", units = "in", width = 14, height = 6, res = 300)
(plot_nmb_density(cea_results) | plot_icers_spread(cea_results, wtp)) +
  plot_annotation(tag_levels = "A")
dev.off()


png("plots/fig3_quarterly_nmb.png", units = "in", width = 12, height = 8, res = 300)
plot_quarterly_nmb(cea_results, wtp) +
  plot_annotation(tag_levels = "A")
dev.off()



png("plots/si_dalys_vacc_heatmap.png", units = "in", width = 10, height = 10, res = 300)
plot_accrued_heatmap(dalys_vacc_scen, factual, cost_assumptions,
                     vacc = TRUE)
dev.off()

png("plots/si_dalys_hc_heatmap.png", units = "in", width = 10, height = 10, res = 300)
plot_accrued_heatmap(dalys_hcare_scen, factual, cost_assumptions,
                     vacc = FALSE)
dev.off()


png("plots/factual_dalys.png", units = "in", width = 10, height = 10, res = 300)
plot_factual_dalys(factual)
dev.off()





tornado_assumptions <- list(
  hospital_costs = list(par = "cost_hosp",
                        low = 0.8,
                        high = 1.2),
  
  outpatient_costs = list(par = "cost_outpx",
                          low = 0.8,
                          high = 1.2),
  
  vaccination_costs = list(par = "cost_per_dose",
                           low = 0.8,
                           high = 1.2))


vacc_tornado <- 
  plot_tornado_vacc(dalys_vacc_scen, factual, cost_assumptions,
                    model_scenarios$fits_real,
                    model_scenarios$fits_prepared$index,
                    model_scenarios$simulation[vacc_nms],
                    tornado_assumptions)

health_tornado <- 
  plot_tornado_vacc(dalys_hcare_scen, factual, cost_assumptions,
                    model_scenarios$fits_real,
                    model_scenarios$fits_prepared$index,
                    model_scenarios$simulation[hc_nms],
                    tornado_assumptions,
                    vacc_scens = FALSE)


png("plots/si_tornado_vacc_low_wtp.png", units = "in", width = 14, height = 6, res = 300)
vacc_tornado$nmb_min | vacc_tornado$icers
dev.off()


png("plots/si_tornado_hc_low_wtp.png", units = "in", width = 14, height = 6, res = 300)
health_tornado$nmb_min | health_tornado$icers
dev.off()


png("plots/si_tornado_vacc_high_wtp.png", units = "in", width = 14, height = 6, res = 300)
vacc_tornado$nmb_max | vacc_tornado$icers
dev.off()


png("plots/si_tornado_hc_high_wtp.png", units = "in", width = 14, height = 6, res = 300)
health_tornado$nmb_max | health_tornado$icers
dev.off()




## Store results
cea_results$cost_sensitivity_vacc <- vacc_tornado$data
cea_results$cost_sensitivity_health <- health_tornado$data

saveRDS(cea_results, "kabwe_cea.rds")


## Results tables
rmarkdown::render("summary_tables.Rmd")




# png("plots/cea_vacc_kabwe.png", units = "in", width = 12, height = 8, res = 300)
# (vacc_cea / vacc_nmb$nmb_p) |
#   (vacc_nmb$dalys_avrt_p / vacc_nmb$cost_p / vacc_nmb$inc_cost_p)
# dev.off()


# png("plots/cea_health_kabwe.png", units = "in", width = 12, height = 8, res = 300)
# (hc_icer / hc_nmb$nmb_p) |
#   (hc_nmb$dalys_avrt_p / hc_nmb$cost_p / hc_nmb$inc_cost_p)
# dev.off()

# png("plots/icer_nmb_vacc_vs_hc_kabwe.png", units = "in", width = 12, height = 8, res = 300)
# (vacc_icer / vacc_nmb$nmb_p) |
#   (hc_icer / hc_nmb$nmb_p)
# dev.off()

# png("plots/age_vacc_heatmap_cepi.png", 
#     units = "in", width = 10, height = 10, res = 300)
# plot_age_heatmaps(model_scenarios, roll_out = "cepi")
# dev.off()
# 
# png("plots/age_vacc_heatmap_high_income.png", 
#     units = "in", width = 10, height = 10, res = 300)
# plot_age_heatmaps(model_scenarios, roll_out = "high_income")
# dev.off()
# 
# png("plots/age_vacc_heatmap_zambia.png", 
#     units = "in", width = 10, height = 10, res = 300)
# plot_age_heatmaps(model_scenarios, roll_out = "zambia")
# dev.off()
