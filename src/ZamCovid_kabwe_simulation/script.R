source("util.R")

version_check("ZamCovid", "0.1.3")
n_threads <- as.integer(Sys.getenv("CONTEXT_CORES",
                                   Sys.getenv("MC_CORES",
                                              getOption("mc.cores", 1))))

dat <- readRDS("inputs/sim_pars.rds")

control <- dat$control
fit <- dat$fit
econ_data <- dat$econ_data
cea_pars <- dat$cea_parameters

date_start <- as.Date(
  ZamCovid:::numeric_date_as_date(
    sapply(control$scenarios, function(x) x$start_date)))
date_end <- "2021-09-30"


## Prepare factual (fitted) trajectories for simulation
fits_prepared <- fits_simulate_prepare(fit, date_start, n_par)
fits_real <- c(fit$samples$trajectories[c("date", "state")],
               fit$rt[c("Rt_general", "eff_Rt_general")],
               fit$data,
               fit$severity["ifr"])
dat <- NULL
fit <- NULL


## Future beta_step trajectories based on fitted Rt objects
control <- compute_beta_step(fits_prepared, control)


## Update model parameters for vaccine simulation
pars <- update_simulate_pars(fits_prepared, control, cea_pars)


## Running the simulation!
res <- simulate_local(pars, control, fits_prepared, n_threads, seed = 4321)
names(res) <- names(control$scenarios)



## Plot results
dir.create("plots", FALSE, TRUE)

if (scenario == "counterfactual") {
  p <- (plot_scenario_cumulative(fits_real, res, sample = fits_prepared$index,
                                 outcome = "deaths_covid") /
          plot_scenario_cumulative(fits_real, res, sample = fits_prepared$index,
                                   outcome = "deaths_covid", which = "healthcare")) +
    plot_annotation(tag_levels = "A") 
  width <- 10
} else {
  p <- plot_scenario_cumulative(fits_real, res, sample = fits_prepared$index,
                           outcome = "deaths_covid", which = "ext_dom")
  width <- 18
}


png("plots/figure_2.png", units = "in", width = width, height = 8, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  scen_nms <- names(res)[c(2, 5, 4, 3, 7, 10, 9, 8, 12, 15, 14, 13)]
  p <- plot_effective_immunity(fits_real, res, pars, scen_plot = scen_nms,
                               add_ever_infected = TRUE,
                               sample = fits_prepared$index) 
  width <- 10
  height <- 8
} else {
  p <- plot_effective_immunity(fits_real, res, pars, scen_plot = names(res),
                               which = "ed", add_ever_infected = TRUE,
                               sample = fits_prepared$index) 
  width <- 18
  height <- 10
}


png("plots/figure_3.png", units = "in", width = width, height = height, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_scenario_cumulative(fits_real, res, sample = fits_prepared$index,
                                outcome = "inf_cum_all") /
    plot_scenario_cumulative(fits_real, res, sample = fits_prepared$index,
                             outcome = "inf_cum_all", which = "healthcare")
} else {
  p <- plot_scenario_cumulative(fits_real, res, sample = fits_prepared$index,
                                outcome = "inf_cum_all", which = "ext_dom")
  width <- 18
}


png("plots/si_inf_averted.png", units = "in", width = width, height = 8, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "infections_inc")
  width <- 10
  height <- 8
} else {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "infections_inc",
                                which = "ext_dom")
  width <- 18
  height <- 10
}


png("plots/si_vacc_infections.png", units = "in", width = width, height = height, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "hosp_occupancy")
  width <- 10
  height <- 8
} else {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "hosp_occupancy",
                                which = "ext_dom")
  width <- 18
  height <- 10
}


png("plots/si_vacc_hosp_occup.png", units = "in", width = width, height = height, res = 300)
p
dev.off()



if (scenario == "counterfactual") {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "deaths_covid")
  width <- 10
  height <- 8
} else {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "deaths_covid",
                                which = "ext_dom")
  width <- 18
  height <- 10
}


png("plots/si_vacc_deaths.png", units = "in", width = width, height = height, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_vaccinated(res[1:15], pars)
  width <- 10
  height <- 8
} else {
  p <- plot_vaccinated(res, pars)
  width <- 18
  height <- 10
}


png("plots/si_vacc_prop_vaccinated.png", units = "in", width = width, height = height, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_effective_immunity(fits_real, res, pars)
} else {
  p <- plot_effective_immunity(fits_real, res, pars)
}


png("plots/si_vacc_prop_immune.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_rt(fits_real, res)
} else {
  p <- plot_rt(fits_real, res, which = "ed")
  width <- 18
  height <- 15
}

png("plots/si_vacc_Rt.png", units = "in", width = width, height = height, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_severity(fits_real, res)
} else {
  p <- plot_severity(fits_real, res, which = "ed")
}


png("plots/si_vacc_ifr.png", units = "in", width = width, height = height, res = 300)
p
dev.off()



p1 <- plot_age_heatmaps(res, fits_real, pars, "cepi", plot_all = FALSE, 
                        vacc_only = TRUE, leg = FALSE)

p2 <- plot_age_heatmaps(res, fits_real, pars, "high_income", plot_all = FALSE,
                        vacc_only = TRUE)

p3 <- plot_age_heatmaps(res, fits_real, pars, "zambia", plot_all = FALSE,
                        vacc_only = TRUE, leg = FALSE)

png("plots/thesis_vacc_coverage_age.png", units = "in", width = 12, height = 10, res = 300)
p1 / p2 / p3
dev.off()


p1 <- plot_age_heatmaps(res, fits_real, pars, "cepi", pop_rate = 1e5,
                        plot_all = FALSE, inf_only = TRUE, leg = FALSE)

p2 <- plot_age_heatmaps(res, fits_real, pars, "high_income", pop_rate = 1e5,
                        plot_all = FALSE, inf_only = TRUE)

p3 <- plot_age_heatmaps(res, fits_real, pars, "zambia", pop_rate = 1e5,
                        plot_all = FALSE, inf_only = TRUE, leg = FALSE)

png("plots/thesis_inf_ratio_age.png", units = "in", width = 12, height = 10, res = 300)
p1 / p2 / p3
dev.off()


p1 <- plot_age_heatmaps(res, fits_real, pars, "cepi", pop_rate = 1e5,
                        plot_all = FALSE, hosp_only = TRUE, leg = FALSE)

p2 <- plot_age_heatmaps(res, fits_real, pars, "high_income", pop_rate = 1e5,
                        plot_all = FALSE, hosp_only = TRUE)

p3 <- plot_age_heatmaps(res, fits_real, pars, "zambia", pop_rate = 1e5,
                        plot_all = FALSE, hosp_only = TRUE, leg = FALSE)

png("plots/thesis_hosp_ratio_age.png", units = "in", width = 12, height = 10, res = 300)
p1 / p2 / p3
dev.off()



p1 <- plot_age_heatmaps(res, fits_real, pars, "cepi", pop_rate = 1e5,
                        plot_all = FALSE, deaths_only = TRUE, leg = FALSE)

p2 <- plot_age_heatmaps(res, fits_real, pars, "high_income", pop_rate = 1e5,
                        plot_all = FALSE, deaths_only = TRUE)

p3 <- plot_age_heatmaps(res, fits_real, pars, "zambia", pop_rate = 1e5,
                        plot_all = FALSE, deaths_only = TRUE, leg = FALSE)

png("plots/thesis_deaths_ratio_age.png", units = "in", width = 12, height = 10, res = 300)
p1 / p2 / p3
dev.off()




if (scenario == "counterfactual") {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "infections_inc",
                                which = "healthcare")
} else {
  p <- ggplot()
}


png("plots/si_health_infections.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()



if (scenario == "counterfactual") {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "hosp_occupancy",
                                which = "healthcare")
} else {
  p <- ggplot()
}


png("plots/si_health_hosp_occup.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()



if (scenario == "counterfactual") {
  p <- plot_scenario_timeseries(fits_real, res, outcome = "deaths_covid",
                                which = "healthcare")
} else {
  p <- ggplot()
}


png("plots/si_health_deaths.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_effective_immunity(fits_real, res, pars, which = "healthcare")
} else {
  p <- ggplot()
}


png("plots/si_health_prop_immune.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_rt(fits_real, res, which = "healthcare")
} else {
  p <- ggplot()
}


png("plots/si_health_Rt.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()


if (scenario == "counterfactual") {
  p <- plot_severity(fits_real, res, which = "healthcare")
} else {
  p <- ggplot()
}


png("plots/si_health_ifr.png", units = "in", width = 10, height = 8, res = 300)
p
dev.off()


## Render rmd
if (scenario == "counterfactual") {
  rmarkdown::render("paper_numbers.Rmd")
}

## Process final simulation object
res <- list(simulation = res,
            date_start = date_start,
            econ_data = econ_data,
            cea_pars = cea_pars,
            fits_prepared = fits_prepared,
            fits_real = fits_real,
            parameters = pars)


## Extract results relevant for the economic analyses into smaller objects
if (scenario == "counterfactual") {
  ext_dom <- NULL
} else {
  ext_dom <- process_ext_dom(res)
  ext_dom$wtp <- res$econ_data$wtp
}

saveRDS(res, "simulation_results.rds")
saveRDS(ext_dom, "ext_dom.rds")
