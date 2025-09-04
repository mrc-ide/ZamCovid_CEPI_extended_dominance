
compute_beta_step <- function(fits, control) {
  
  n_scenarios <- length(control$scenarios)
  nm_scenarios <- names(control$scenarios)
  
  dt <- fits$dt
  steps_per_day <- fits$steps_per_day
  step_end <- control$end_date * steps_per_day
  pars <- fits$pars
  
  # Make an array with one row per scenario
  rt_future <- do.call("rbind", replicate(
    n_scenarios, control$rt_scenarios, simplify = FALSE))
  rt_future$scenario <- nm_scenarios
  
  # Match step start date corresponding to each scenario
  scenario_step <- 
    sapply(control$scenarios, function(x) x$start_date) *
    steps_per_day
  rt_future$step_start <-
    scenario_step[match(rt_future$scenario, names(scenario_step))]
  
  # Get sample of fitted beta values, match to Rt values and complete if needed
  beta <- t(vapply(pars, "[[", numeric(length(pars[[1]]$beta_step)),
                   "beta_step"))
  rt <- t(fits$rt$Rt_general)
  eff_rt <- t(fits$rt$eff_Rt_general)
  
  n_beta_add <- step_end - ncol(beta)
  n_rt_add <- max(scenario_step) / steps_per_day - ncol(rt)
  
  if (n_beta_add > 0) {
    beta <- cbind(beta, matrix(rep(beta[, ncol(beta)], n_beta_add), nrow(beta)))
  }
  
  if (n_rt_add > 0) {
    rt <- cbind(rt, matrix(rep(rt[, ncol(rt)], n_rt_add), nrow(rt)))
    eff_rt <- cbind(eff_rt, matrix(rep(eff_rt[, ncol(eff_rt)], n_rt_add), nrow(eff_rt)))
  }
  
  step_rt <- unique(scenario_step)
  date_rt <- step_rt / steps_per_day
  final_beta_fits <- beta[, step_rt]
  
  final_rt_fits <- list(rt = rt, eff_rt = eff_rt)
  
  ## beta/Rt ratio
  rho <- rt_to_rho(final_rt_fits, final_beta_fits, date_rt)#scenario_step / steps_per_day)
  rt_future <- rt_future %>%
    dplyr::group_by(scenario) %>%
    dplyr::mutate(step_end = c(step_start[-1L] - 1L, step_end)) %>%
    dplyr::ungroup()
  
  control$beta_step <-
    setNames(
      lapply(
        nm_scenarios,
        create_beta_step,
        dt, rt_future, step_end, final_beta_fits, rho, n_beta_add, pars,
        control, beta),
      nm_scenarios
    )
  control
}


## rho = beta / rt
rt_to_rho <- function(fits, final_beta_fits, date_rt) {
  n_particles <- nrow(fits$rt)
  # date_rt <- unique(date_rt)
  n_restart <- length(date_rt)
  f <- function(rt) {
    array(
      matrix(final_beta_fits, c(n_particles, n_restart)) /
        matrix(fits[[rt]][, date_rt], c(n_particles, n_restart)),
      c(n_particles, n_restart),
      list(NULL)
    )
  }
  setNames(lapply(c("rt", "eff_rt"), f), c("rt", "rt_eff"))
}


create_beta_step <- function(key, dt, rt_future, step_end, final_beta_fits,
                             rho, n_beta_add, pars, control_pars, beta) {
  
  message(sprintf("Computing beta_step for scenario '%s'", key))
  scen_event <- rt_future[rt_future$scenario == key, ]
  beta_index <- control_pars$scenarios[[key]]$beta_index
  
  if (scenario == "counterfactual") {
    future_beta <- final_beta_fits[, beta_index]
  } else {
    future_beta <- final_beta_fits
  }
  
  beta[, seq(scen_event$step_start, scen_event$step_end)] <- future_beta
  beta
}
