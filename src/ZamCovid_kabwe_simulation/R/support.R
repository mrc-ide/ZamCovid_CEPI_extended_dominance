
fits_simulate_prepare <- function(fits, date_start, n_par) {

  restart <- fits$restart
  info <- restart$info
  
  ## Take a random sample of our parameters without replacement.
  n_par_fits <- nrow(restart$pars$sample)
  if (n_par > n_par_fits) {
    message(sprintf(
      "Reducing n_par from %d to %d as too few available in fits",
      n_par, n_par_fits))
    n_par <- n_par_fits
  }
  
  i <- sort(sample(n_par_fits, n_par, replace = FALSE))
  pars_mcmc <- restart$pars$sample[i, , drop = FALSE]
  state <- restart$state$state[, i, , drop = TRUE]
  
  message("Creating odin parameters from sampled parameters")
  pars <- apply(pars_mcmc, 1, restart$pars$transform)
  
  ## Note Rt objects from the fits have dim = c(time, vacc_classes, n_par)
  ## We will take Rt for n_vacc_class = 1
  rt <- list(
    Rt_general = restart$parent$rt$Rt_general[, 1, i],
    eff_Rt_general = restart$parent$rt$eff_Rt_general[, 1, i]
  )

  ## Our final object that we will use in the simulations
  ret <- fits[c("dt", "steps_per_day")]
  ret$scenario_step <- ZamCovid:::numeric_date(date_start) * ret$steps_per_day
  ret$date <- date_start
  ret$base <- fits$parameters$base
  ret$pars <- pars
  ret$state <- state
  ret$info <- info
  ret$rt <- rt
  ret$index <- i
  ret
}



update_simulate_pars <- function(fits, control, cea_pars) {
  
  pars <- fits$pars
  pars1 <- pars[[1]]
  baseline <- fits$base
  severity <- baseline$rel_severity
  
  
  ## Counterfactual vaccination schedules
  vaccine_schedule_effect <- 
    create_vaccination_counterfactual(control$scenarios, baseline)
  
  
  update <- NULL
  for (i in names(vaccine_schedule_effect)) {
    update[[i]] <-
      ZamCovid::ZamCovid_parameters_vaccination(
        pars1$dt,
        pars1$N_tot,
        n_groups = 16L,
        rel_susceptibility = severity$rel_susceptibility,
        rel_p_sympt = severity$rel_p_sympt,
        rel_p_hosp_if_sympt = severity$rel_p_hosp_if_sympt,
        rel_p_death = severity$rel_p_death,
        rel_infectivity = severity$rel_infectivity,
        vaccine_schedule = vaccine_schedule_effect[[i]],
        vaccine_index_dose2 = baseline$vaccine_index_dose2,
        vaccine_progression_rate = baseline$vaccine_progression_rate,
        n_doses = baseline$n_doses)
    
    # cea_pars$gamma_H_sev
    # pars1$gamma_H_sev_step
    update[[i]]$rel_p_G_D <- update[[i]]$rel_p_death
    update[[i]]$rel_p_H_D <- update[[i]]$rel_p_death
  }
  
  pars_update <- NULL
  for (i in seq_along(update)) {
    nm <- names(update[i])
    
    for (j in seq_along(pars)) {
      pars[[j]][names(update[[i]])] <- update[[i]]
    }
    pars_update[[nm]] <- pars
  }
  
  
  ## Update model parameters for healthcare capability counterfactuals
  if (scenario %in% c("counterfactual", "ext_dominance_comb")) {
    pars_update <- create_healthcare_counterfactual(pars_update, fits, control, cea_pars)
  }
  
  
  pars_update
}



create_vaccination_counterfactual <- function(control, base) {
  
  if (scenario == "counterfactual") {
    nms <- names(control)[1:15]
  } else {
    nms <- names(control)
  }
  
  
  shift_doses <- function(schedule, days_to_effect) {
    n_groups <- dim(schedule$doses)[1]
    n_doses <- dim(schedule$doses)[2]
    n_days <- dim(schedule$doses)[3]
    
    shift1 <- function(i, j) {
      c(rep(0, days_to_effect[j]),
        schedule$doses[i,j,],
        rep(0, max(days_to_effect) - days_to_effect[j]))
    }
    
    schedule_effect <-
      vapply(seq_len(n_groups),
             function (i) {
               vapply(seq_len(n_doses), function(j) shift1(i, j),
                      numeric(n_days + max(days_to_effect)))},
             array(0, c(n_days + max(days_to_effect), n_doses)))
    schedule_effect <- aperm(schedule_effect, c(3, 2, 1))
    
    schedule$doses <- schedule_effect
    schedule
    
  }
  
  
  ret <- NULL
  for (i in nms) {
    message(paste("Creating counterfactual for scenario", i))
    doses <- control[[i]]$doses
    vaccine_start <- control[[i]]$start_date
    n_days <- control[[i]]$n_days
    uptake <- control[[i]]$uptake_by_age
    age_priority <- control[[i]]$age_priority
    days_between_doses <- control[[i]]$days_between_doses
    
    tmp <- ZamCovid::vaccine_schedule_historic(
      data = NULL,
      uptake = uptake,
      age_priority = age_priority,
      pop_to_vaccinate = base$population$n,
      daily_doses_value = doses,
      weekly_doses = TRUE,
      days_between_doses = days_between_doses,
      start = vaccine_start,
      dose_waste = 0,
      n_days = n_days)
    
    ret[[i]] <- shift_doses(tmp, base$vaccine_days_to_effect)
    # ret[[i]] <- tmp
  }
  ret
}



create_healthcare_counterfactual <- function(pars_update, fits, control, cea_pars) {
  
  # Fitted parameters
  pars <- fits$pars
  
  if (scenario == "counterfactual") {
    # Scale fitted p_G_D piecewise function for each healthcare scenario
    nms <- names(control$scenarios)[16:24]
  } else {
    nms <- names(control$scenarios)
  }
  
  # Given dates at which we set p_G_D change points for the fits the resulting
  # fitted p_G_D_step trajectory is 1949 steps long. That is, the last change
  # point is on 2021-05-01 and dt is of 1 / 4. 
  
  # We will update p_G_D_step and p_sev_step by scaling values after the 
  # step of healthcare improvement "implementation". We assume the improvement
  # is gradually implemented over 21 days from this date by DECREASING
  # p_G_D and INCREASING p_sev in EQUAL PROPORTION.
  
  # We therefore need to reconstruct the _step trajectories for each 
  # healthcare scenario, by scaling values after the appropriate step. 
  
  implement_length <- 21 * 4
  p_G_D_length <- dim(fits$pars[[1]]$p_G_D_step)[1]
  
  for (i in seq_along(nms)) {
    
    nm <- nms[i]
    start_date <- control$scenarios[[nm]]$start_date
    step_start <- start_date * 4
    step_end <- step_start + implement_length
    scale_ifr <- control$scenarios[[nm]]$scale_ifr
    
    scale_vect_dec <- c(rep(1, step_start),
                        seq(1, 1 - scale_ifr, length.out = implement_length),
                        rep(1 - scale_ifr, p_G_D_length - step_end))
    
    scale_vect_inc <- c(rep(1, step_start),
                        seq(1, 1 + scale_ifr, length.out = implement_length),
                        rep(1 + scale_ifr, p_G_D_length - step_end))
    
    if (scenario == "counterfactual") {
      pars_update[[nm]] <- pars 
    }
    
    for (j in seq_along(pars_update[[nm]])) {
      
      pars_update[[nm]][[j]]$p_G_D_step <-
        pars_update[[nm]][[j]]$p_G_D_step * scale_vect_dec
      
      pars_update[[nm]][[j]]$p_sev_step <-
        pars_update[[nm]][[j]]$p_sev_step * scale_vect_inc
      
      pars_update[[nm]][[j]]$p_outpx_step <- 
        pars_update[[nm]][[j]]$p_outpx_step * scale_vect_inc
      # browser()
      pars_update[[nm]][[j]]$p_D_hosp_step[] <- 
        cea_pars$p_death_hosp * scale_vect_inc
    }
  }
  pars_update
}
