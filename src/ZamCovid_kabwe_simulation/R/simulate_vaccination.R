
# transform_states <- function (state1, info1, info2) {
#   fn <- function(state1, info1, info2, d1, d2, i1, i2, ny, 
#                  x1, x2, nm) {
#     if (length(d1) == 1) {
#       x2[1, ] <- x1
#     }
#     else if (length(d2) == 3) {
#       x2[, 1, , ] <- x1
#     }
#     else if (length(d2) == 4) {
#       x2[, 1, , , ] <- x1
#     }
#     else {
#       stop("Unexpected dimension of output")
#     }
#     x2
#   }
#   inflate_state(state1, info1, info2, fn)
# }


simulate_local <- function(pars, control, fits, n_threads, seed = 123) {
  
  # Ensure reproducible seed starting from RNG seed when distributing simulations
  # aross multiple nodes.
  seed <- dust::dust_rng_distributed_state(seed, n_nodes = length(pars))
  lapply(seq_along(pars), simulate_scen, pars, fits, control, n_threads, seed)
  
}


simulate_scen <- function(i, pars, fits, control, n_threads, seed) {
  
  el <- pars[[i]]
  st_index <- control$scenarios[[i]]$st_index
  st <- fits$state[, , st_index, drop = FALSE]
  stp <- fits$scenario_step[i]
  
  message(sprintf("-----\nRunning scenario %d / %d", i, length(pars)))
  time <- system.time(
    ret <- simulate_scen_one(el, fits, st, stp, n_threads, seed[[i]]))
  message(sprintf("Finished scenario %d in %2.1f s", i, time[["elapsed"]]))
  
  ret
}


simulate_scen_one <- function(pars, fits, st, step_start, n_threads, seed) {
  
  date_start <- step_start / fits$steps_per_day
  date_end <- ZamCovid:::numeric_date(date_end)
  dates <- seq(date_start, date_end)
  steps <- dates * fits$steps_per_day
  step_end <- last(steps)
  pars <- matrix(pars)
  
  message("Creating dust object")
  obj <- ZamCovid::ZamCovid$new(pars, step_start, NULL, pars_multi = TRUE,
                                n_threads = n_threads, seed = seed)
  
  info <- obj$info()[[1]]
  index <- simulate_index(info)
  obj$update_state(state = st)
  obj$set_index(index$run)
  
  message("Simulating!")
  state <- obj$simulate(steps)
  
  
  ret <- list(date = dates,
              state = state[, , 1, ],
              index = index)
  
  message("Calculating Rt")
  idx_s <- grep("^S", names(index$run))[1:80]
  idx_r <- grep("^R", names(index$run))[1:80]
  
  rt <- simulate_rt(steps, ret$state[idx_s, , ], pars, ret$state[idx_r, , ])
  
  message("Calculating vaccination")
  vaccination_summary <- simulate_calculate_vaccination(ret$state, index, pars[[1]])

  message("Calculating severity")
  severity <- simulate_calculate_severity(ret$state, index, pars[[1]])
  
  ret <- c(ret, rt, vaccination_summary, severity)
  
  ret
}



simulate_index <- function(info) {
  
  set_names <- function (x, nms) {
    names(x) <- nms
    x
  }
  index_S <- info$index$S
  names(index_S) <- paste0("S_", seq_along(index_S))
  
  index_D <- info$index$D
  names(index_D) <- paste0("D_", seq_along(index_D))
  
  index_I <- info$index$I_weighted
  names(index_I) <- paste0("I_", seq_along(index_I))
  
  index_infectious <- info$index$I_weighted
  names(index_infectious) <- paste0("I_", seq_along(index_infectious))
  
  index_n_vaccinated <- set_names(
    info$index$cum_n_vaccinated,
    paste0("n_vaccinated_", seq_along(index_S))
  )
  index_R <- info$index$R
  names(index_R) <- paste0("R_", seq_along(index_R))
  
  index <- c(ZamCovid::ZamCovid_index(info)$state,
             index_S, index_D, index_I, index_R,
             index_n_vaccinated, index_infectious)
  
  list(run = index,
       n_vaccinated = index_n_vaccinated,
       S = index_S,
       # I = index_I,
       # infectious = index_infectious,
       R = index_R,
       D = index_D)
}


simulate_rt <- function(steps, S, pars, R, weight_Rt = FALSE,
                        rt_type = c("Rt_general", "eff_Rt_general")) {

  dim_S <- dim(S)
  dim_R <- dim(R)
  x <- list(pars)
  
  rt <- ZamCovid::ZamCovid_Rt_trajectories(
    steps, S, pars, type = rt_type,
    initial_time_from_parameters = FALSE,
    # R = R,
    weight_Rt = weight_Rt)

  ret_rt <- rt[rt_type]
  for (i in rt_type) {
    if (weight_Rt) {
      ret_rt[[i]] <- mcstate::array_reshape(t(rt[[i]]), 1, dim_S[2:3])
      dimnames(ret_rt[[i]]) <- list(NULL, region_names, NULL)
    } else {
      ret_rt[[i]] <- ret_rt[[i]][, 1, ]
    }
  }
  ret_rt
}


simulate_calculate_vaccination <- function(state, index, pars) {
  
  n_groups <- length(pars$N_tot)
  n_strata <- dim(pars$rel_infectivity)[2]
  
  ## Get cumulative numbers in vaccine strata by age and time
  n_vaccinated <- apply(state[names(index$n_vaccinated), , , drop = FALSE],
                        c(1, 3), mean)
  n_vaccinated <-
    mcstate::array_reshape(n_vaccinated, 1L, c(n_groups, n_strata))
  
  ## Get number recovered in vaccine strata by age and time
  # R_raw: [age, vacc_strata, particle, time]
  R_raw <- mcstate::array_reshape(
    state[names(index$R), , , drop = FALSE], 1L, c(n_groups, n_strata))
  
  # take the sum over age
  R <- apply(R_raw, seq(2, 4), sum)
  # take the mean over the particles
  R <- apply(R, c(1, 3), mean)
  
  
  ## Output number of first and second doses
  idx_doses <- c("first_dose_no_effect" = 1, "first_dose_protection" = 2,
                 "second_dose_protection" = 3, "second_dose_waned" = 4)
  doses <- n_vaccinated[, idx_doses, ]
  dimnames(doses)[2] <- list(names(idx_doses))
  
  doses_inc <- aperm(apply(doses, c(1, 2), diff), c(2, 3, 1))
  doses_inc <- mcstate::array_bind(array(NA, c(dim(doses_inc)[-3], 1)),
                                   doses_inc)
  colnames(doses_inc) <- paste0(colnames(doses), "_inc")
  
  n_doses <- abind_quiet(doses, doses_inc, along = 2)
  
  list(n_vaccinated = n_vaccinated,
       n_doses = n_doses)
}

simulate_calculate_severity <- function(state, index, pars) {
  
  n_groups <- length(pars$N_tot)
  n_strata <- dim(pars$rel_infectivity)[2]
  
  ## Get number dead per vaccine strata, age and time
  D_raw <- mcstate::array_reshape(
    state[names(index$D), , , drop = FALSE], 1L, c(n_groups, n_strata))
  
  idx_doses <- c("first_dose_no_effect" = 1, "first_dose_protection" = 2,
                 "second_dose_protection" = 3, "second_dose_waned" = 4)
  D_raw <- D_raw[, idx_doses, , ]
  dimnames(D_raw)[2] <- list(names(idx_doses))
  
  deaths_inc <- state[grep("death", rownames(state), value = TRUE), , ]
  
  ifr <- state[grep("ifr", rownames(state), value = TRUE), , ]
  
  list(D_raw = D_raw,
       deaths_inc = deaths_inc,
       ifr = ifr)
}
