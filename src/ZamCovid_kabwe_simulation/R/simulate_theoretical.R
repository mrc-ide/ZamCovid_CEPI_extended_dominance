
prepare_theoretical_simulation <- function(fits, pars, new_n_tot = 1e6) {
  
  re_arrange_state(fits, pars, new_n_tot)
  
}


re_arrange_state <- function(fits, pars, new_n_tot) {
  
  browser()
  st <- fits$state[, , 1L]
  info <- fits$info$info
  N_tot_all <- fits$pars[[1]]$N_tot_all
  N_tot_age <- fits$pars[[1]]$N_tot
  
  
  ## Safety checks before re-arranging state object for theoretical simulation ##
  
  # 1. All should be susceptible and be in N_tot_PCR / sero
  stopifnot(all(st[info$index$susceptible, ] == N_tot_all))
  stopifnot(all(st[info$index$N_tot_sero, ] == N_tot_all))
  stopifnot(all(st[info$index$N_tot_PCR, ] == N_tot_all))
  
  # 2. I_weighted for seed compartment [4] should be == 1 (dummy value)
  stopifnot(all(st[info$index$I_weighted[4], ] == 1))
  
  # 3. Only the following compartments should be populated
  st_pop <- which(rowMeans(st, na.rm = TRUE) > 0)
  
  idxs <- c(unlist(info$index[1:5]), info$index$base_death_inc,
            info$index$all_deaths_inc, info$index$effective_susceptible,
            info$index$N_tot, info$index$S[1:16],
            info$index$tmp_vaccine_n_candidates[1:16],
            info$index$tmp_vaccine_probability[c(17:32, 49:64)], 
            info$index$I_weighted[4])
  
  stopifnot(length(idxs) == length(st_pop))
  stopifnot(all(st_pop == idxs))
  
  
  
  ## Check population age distribution ##
  
  # Age distribution for the new population of 1e6
  # new_n_age <- round(sim_pars$N_age_prop * new_n_tot)
  
  
  
}