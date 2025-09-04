
process_ext_dom <- function(res) {
  
  factual <- baseline_dalys_cost(res$fits_real,
                                 res$cea_pars,
                                 res$fits_prepared$index)
  
  wtp <- res$cea_pars$wtp$wtp
  
  tmp <- purrr::map(res$simulation,
                    is_it_cost_effective,
                    factual,
                    res$fits_real,
                    res$cea_pars,
                    res$fits_prepared$index,
                    wtp)
  
  tmp2 <- tmp %>% 
    totals_table()
  
  list(ext_dominance_res = tmp,
       summary = tmp2)
}


baseline_dalys_cost <- function(fit, he_pars, index) {
  
  ifr <- fit$ifr[fit$date[-1L], index]
  
  dalys <- calculate_dalys(fit, he_pars, index, NULL, FALSE)
  
  outpx_costs <- calculate_outpx_costs(fit, he_pars, index, NULL)
  
  inpx_costs <- calculate_inpx_costs(fit, he_pars, index, NULL)
  
  list(dalys = dalys,
       outpx_costs = outpx_costs,
       inpx_costs = inpx_costs,
       ifr = ifr)
}


fct_age_groups <- function(x) {
  x %>% 
    mutate(age_group = case_when(
      age_group == "75" ~ "75+",
      TRUE ~ paste(age_group, as.numeric(age_group) + 4, sep = "_"))) %>%
    mutate(age_group = factor(age_group,
                              levels = c(paste(seq(0, 70, 5),
                                               seq(4, 74, 5),
                                               sep = "_"), "75+")))
}


is_it_cost_effective <- function(scen, factual, fit, he_pars, index,
                                 wtp = NULL, threshold = 0.6) {
  
  dalys <- calculate_dalys(fit, he_pars, index, scen)$dalys
  
  outpx_costs <- calculate_outpx_costs(fit, he_pars, index, scen)$total %>% 
    mutate(outpx = outpx_D + outpx_R)
  
  inpx_costs <- calculate_inpx_costs(fit, he_pars, index, scen)$total %>% 
    mutate(inpx = hosp_R + hosp_D)
  
  n_vacc <- apply(scen$n_vaccinated[, c(1, 3), ], 3, sum)
  vacc_cost <- unlist(he_pars$vacc_cost)
  
  
  vacc_programme_cost <- n_vacc[length(n_vacc)] * vacc_cost
  
  cost <- outpx_costs %>% 
    left_join(inpx_costs, "name") %>% 
    mutate(cost = outpx + inpx + vacc_programme_cost) %>% 
    select(name, cost)
  
  
  
  tmp <- factual$dalys$dalys %>% 
    rename("fact_dalys" = "dalys") %>% 
    left_join(factual$outpx_costs$total %>% 
                mutate(tot_outpx = outpx_D + outpx_R) %>% 
                select(name, tot_outpx) %>% 
                left_join(factual$inpx_costs$total %>% 
                            mutate(tot_inpx = hosp_R + hosp_D) %>% 
                            select(name, tot_inpx),
                          by = "name") %>% 
                mutate(fact_cost = tot_outpx + tot_inpx) %>% 
                select(name, fact_cost), "name") %>% 
    left_join(dalys, "name") %>% 
    left_join(cost, "name") %>% 
    mutate(dalys_avrt = fact_dalys - dalys,
           inc_cost = cost - fact_cost,
           icers = inc_cost / dalys_avrt,
           ce_low_wtp = dalys_avrt * min(wtp),
           ce_high_wtp = dalys_avrt * max(wtp))
  
  
  
  vacc_traj <- data.frame(
    date = ZamCovid:::numeric_date_as_date(scen$date),
    n_vacc = apply(scen$n_vaccinated[, c(1, 3), ], 3, sum)) %>% 
    mutate(cost = n_vacc * vacc_cost)
  
  vacc_age <- data.frame(
    age_group = seq(0, 75, 5),
    n_vacc = scen$n_vaccinated[, c(1, 3), length(scen$date)] %>% 
      rowSums()) %>% 
    mutate(cost = n_vacc * vacc_cost)
  
  
  n_vaccinated <- list(
    total = sum(vacc_age$n_vacc),
    age = vacc_age)
  
  
  list(summary = tmp,
       dalys = dalys,
       outpx_costs = outpx_costs,
       inpx_costs = inpx_costs,
       n_vaccinated = n_vaccinated,
       vacc_cost = vacc_programme_cost,
       vacc_traj = vacc_traj)
}


calculate_dalys <- function(x, p, idx, s, by_age = TRUE) {
  
  disab_severe <- p$disab_severe
  disab_mild <- p$disab_mild
  
  
  yll_nms <- grep("yll_age", rownames(x$state), val = TRUE)
  case_nms <- grep("cases_age_mild|cases_age_severe", 
                   rownames(x$state), val = TRUE)
  fit_dates <- x$date[-1L]
  par_nms <- paste0("V", seq_len(length(idx)))
  
  if (!is.null(s)) {
    
    yll <- s$state[yll_nms, , ]
    dimnames(yll)[[2]] <- par_nms
    
    cases <- s$state[case_nms, , ]
    dimnames(cases)[[2]] <- par_nms
    
    cases_sev <- s$state[case_nms[1:16], , ]
    cases_mild <- s$state[case_nms[17:32], , ]
    
    dates <- ZamCovid:::numeric_date_as_date(s$date)
    max_date <- length(s$date)
    
  } else {
    
    yll <- x$state[yll_nms, idx, -1L]
    dimnames(yll)[[2]] <- par_nms
    
    cases <- x$state[case_nms, idx, -1L]
    dimnames(cases)[[2]] <- par_nms
    
    cases_sev <- x$state[case_nms[1:16], idx, -1L]
    cases_mild <- x$state[case_nms[17:32], idx, -1L]
    
    dates <- ZamCovid:::numeric_date_as_date(fit_dates)
    
    max_date <- max(fit_dates)
  }
  
  
  make_traj_mean_lb_ub <- function(m, d, nm) {
    suppressWarnings(
      data.frame(
        date = ZamCovid:::numeric_date_as_date(d),
        mean = colMeans(m),
        lb = matrixStats::colQuantiles(m, probs = 0.025),
        ub = matrixStats::colQuantiles(m, probs = 0.975)) %>% 
        pivot_longer(!date, names_to = "type", values_to = nm))
  }
  
  
  ## YLL trajectory (mean) and cumulative (particles) by age
  yll_age_traj <- apply(yll, c(1, 3), mean) %>% 
    as.data.frame() %>% 
    `colnames<-`(dates) %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(age_group = gsub("yll_age_", "", age_group)) %>% 
    fct_age_groups() %>% 
    pivot_longer(!age_group, names_to = "date", values_to = "yll") %>% 
    mutate(date = as.Date(date))
  
  yll_traj <- apply(yll, c(2, 3), sum)
  yll_traj <- make_traj_mean_lb_ub(as.matrix(yll_traj), 
                                   ZamCovid:::numeric_date(dates), "yll")
  
  yll_cum <- yll[, , max_date] %>% 
    as.data.frame() %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(type = "yll", .after = age_group,
           age_group = gsub("yll_age_", "", age_group)) %>% 
    fct_age_groups() %>% 
    pivot_longer(!c(age_group, type))
  
  
  ## Cases trajectory (mean) and cumulative (particles) by age
  cases_cum <- cases[, , max_date] %>%
    as.data.frame() %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(type = ifelse(str_detect(age_group, "severe"), "severe", "mild"),
           .after = age_group,
           age_group = gsub("cases_age_mild_|cases_age_severe_", "", 
                            age_group)) %>% 
    fct_age_groups() %>% 
    pivot_longer(!c(age_group, type), values_to = "cases")
  
  cases_age_traj <- apply(cases, c(1, 3), mean) %>% 
    as.data.frame() %>% 
    `colnames<-`(dates) %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(type = ifelse(str_detect(age_group, "severe"), "severe", "mild"),
           .after = age_group,
           age_group = gsub("cases_age_mild_|cases_age_severe_", "",
                            age_group)) %>% 
    pivot_longer(!c(age_group, type), names_to = "date", values_to = "cases") %>% 
    fct_age_groups() %>% 
    mutate(date = as.Date(date))
  
  cases_sev_traj <- apply(cases_sev, c(2, 3), mean)
  cases_sev_traj <- make_traj_mean_lb_ub(cases_sev_traj, 
                                         ZamCovid:::numeric_date(dates), "severe")
  
  cases_mild_traj <- apply(cases_mild, c(2, 3), mean)
  cases_mild_traj <- make_traj_mean_lb_ub(cases_mild_traj, 
                                          ZamCovid:::numeric_date(dates), "mild")
  
  
  ## YLD trajectory (mean) and cumulative (particles) by age
  yld_cum <- cases_cum %>% 
    mutate(value = ifelse(type == "severe",
                          cases * disab_severe,
                          cases * disab_mild)) %>% 
    group_by(age_group, name) %>% 
    summarise(value = sum(value), .groups = "keep") %>% 
    mutate(type = "yld", .after = age_group)
  
  yld_age_traj <- cases_age_traj %>% 
    mutate(yld = ifelse(type == "severe",
                        cases * disab_severe,
                        cases * disab_mild)) %>% 
    group_by(age_group, date) %>% 
    summarise(yld = sum(yld), .groups = "keep")
  
  yld_traj <- cases_sev_traj %>% 
    mutate(severe = severe * disab_severe) %>% 
    left_join(.,
              cases_mild_traj %>% 
                mutate(mild = mild * disab_mild),
              c("date", "type")) %>% 
    mutate(yld = severe + mild) %>% 
    select(date, type, yld)
  
  
  ## Output cumulative DALYs by particle, by age (mean)
  dalys <- rbind(yld_cum, yll_cum) %>% 
    group_by(name) %>% 
    summarise(dalys = sum(value), .groups = "keep")
  
  dalys_age <- rbind(yld_cum, yll_cum) %>% 
    group_by(age_group, name) %>% 
    summarise(value = sum(value), .groups = "keep") %>% 
    group_by(age_group) %>% 
    summarise(value = mean(value), .groups = "keep")
  
  dalys_age_traj <- left_join(yll_age_traj, yld_age_traj, c("age_group", "date")) %>% 
    mutate(dalys = yll + yld)
  
  dalys_traj <- left_join(yld_traj, yll_traj, c("date", "type")) %>% 
    mutate(dalys = yll + yld)
  
  list(dalys = dalys,
       dalys_age = dalys_age,
       dalys_age_traj = dalys_age_traj,
       trajectory = dalys_traj)
  
}


calculate_outpx_costs <- function(x, p, i, s) {
  
  case_nms <- grep("cases_age_mild", rownames(x$state), val = TRUE)
  D_nms <- grep("D_", rownames(x$state), value = TRUE)[1:80]
  
  hc_cost <- p$cost_outpx_consum + p$cost_outpx
  
  
  if (is.null(s)) {
    dates <- x$date[-1L]
    max_date <- max(dates)
    deaths <- x$state["deaths_cum_comm", i, -1L] 
    cases <- x$state[case_nms, i, -1L]
    d_age <- x$state[D_nms, i, -1L]
    
  } else {
    dates <- s$date
    max_date <- length(dates)
    deaths <- s$state["deaths_cum_comm", , ] 
    cases <- s$state[case_nms, , ]
    d_age <- s$state[D_nms, , ]
  }
  
  v_nms <- paste0("V", seq_len(length(i)))
  
  tot <- deaths[, max_date] %>% 
    as.data.frame() %>% 
    `colnames<-`("outpx_D") %>% 
    mutate(name = v_nms, .before = "outpx_D") %>% 
    left_join(.,
              cases[, , max_date] %>%  
                as.data.frame() %>% 
                rownames_to_column(var = "age_group") %>% 
                pivot_longer(!age_group, values_to = "outpx_R") %>% 
                group_by(name) %>% 
                summarise(outpx_R = sum(outpx_R), .groups = "keep"),
              by = "name") %>% 
    mutate(outpx_D = outpx_D * (1 - p$p_death_hosp) * p$p_outpx_tx * hc_cost,
           outpx_R = outpx_R * p$p_outpx_tx * hc_cost)
  
  age <- d_age[, , max_date] %>% 
    as.data.frame() %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(age_group = gsub("D_", "", age_group)) %>% 
    separate_wider_delim(age_group, "_", names = c("age_group", "vacc"),
                         too_few = "align_start") %>% 
    pivot_longer(!c(age_group, vacc), values_to = "outpx_D") %>% 
    group_by(age_group, name) %>% 
    summarise(outpx_D = sum(outpx_D), .groups = "keep") %>%
    group_by(age_group) %>% 
    summarise(outpx_D = mean(outpx_D), .groups = "keep") %>% 
    left_join(.,
              cases[, , max_date] %>%  
                as.data.frame() %>% 
                rownames_to_column(var = "age_group") %>% 
                pivot_longer(!age_group, values_to = "outpx_R") %>% 
                mutate(age_group = gsub("cases_age_mild_", "", age_group)) %>% 
                group_by(age_group) %>% 
                summarise(outpx_R = mean(outpx_R)),
              by = "age_group") %>% 
    fct_age_groups() %>% 
    arrange(age_group) %>% 
    mutate(outpx_D = outpx_D * (1 - p$p_death_hosp) * p$p_outpx_tx * hc_cost,
           outpx_R = outpx_R * p$p_outpx_tx * hc_cost)
  
  
  make_traj_mean_lb_ub <- function(m, d, nm) {
    data.frame(
      date = ZamCovid:::numeric_date_as_date(d),
      mean = colMeans(m),
      lb = matrixStats::colQuantiles(m, probs = 0.025),
      ub = matrixStats::colQuantiles(m, probs = 0.975)) %>% 
      pivot_longer(!date, names_to = "type", values_to = nm)
  }
  
  traj_deaths <- make_traj_mean_lb_ub(deaths, dates, "deaths")
  
  traj_cases <- apply(cases, c(2, 3), sum)
  traj_cases <- make_traj_mean_lb_ub(traj_cases, dates, "cases")
  
  traj <- left_join(traj_deaths, traj_cases, c("date", "type")) %>% 
    mutate(outpx_D = deaths * (1 - p$p_death_hosp) * p$p_outpx_tx * hc_cost,
           outpx_R = cases * p$p_outpx_tx * hc_cost,
           outpx_cost = outpx_D + outpx_R)
  
  list(total = tot,
       by_age = age,
       trajectory = traj)
}


calculate_inpx_costs <- function(x, p, i, s) {
  
  hosp_cost <- p$cost_hosp_day + p$cost_hosp_consum
  
  sev_nms <- grep("H_sev_occup", rownames(x$state), value = TRUE)
  death_nms <- grep("H_D_occup", rownames(x$state), value = TRUE)
  
  agg_to_par <- function(x) {
    apply(x, c(2, 3), sum) %>% 
      as.data.frame()
  }
  
  
  if (is.null(s)) {
    
    dates <- x$date[-1L]
    H_S <- x$state[sev_nms, i, -1L]
    H_D <- x$state[death_nms, i, -1L]
    
  } else {
    
    dates <- x$date[-1L]
    x_H_S <- x$state[sev_nms, i, -1L]
    x_H_S <- x_H_S[, , 1:(min(s$date) - 1)]
    
    x_H_D <- x$state[death_nms, i, -1L]
    x_H_D <- x_H_D[, , 1:(min(s$date) - 1)]
    
    H_S <- s$state[sev_nms, , ]
    H_S <- abind_quiet(x_H_S, H_S)
    
    H_D <- s$state[death_nms, , ]
    H_D <- abind_quiet(x_H_D, H_D)
  }
  
  tot <- H_S %>% 
    agg_to_par() %>% 
    rownames_to_column(var = "name") %>% 
    mutate(name = paste0("V", name)) %>% 
    pivot_longer(!name, names_to = "date") %>% 
    group_by(name) %>% 
    summarise(hosp_R = sum(value) * hosp_cost) %>% 
    left_join(., 
              H_D %>% 
                agg_to_par() %>% 
                rownames_to_column(var = "name") %>% 
                mutate(name = paste0("V", name)) %>% 
                pivot_longer(!name, names_to = "date") %>% 
                group_by(name) %>% 
                summarise(hosp_D = sum(value) * hosp_cost),
              by = "name")
  
  
  age <- apply(H_S, c(1, 3), mean) %>% 
    as.data.frame() %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(age_group = gsub("H_sev_occup_", "", age_group)) %>% 
    separate_wider_delim(age_group, "_", names = c("age_group", "vacc"),
                         too_few = "align_start") %>% 
    pivot_longer(!c(age_group, vacc), values_to = "hosp_R") %>% 
    group_by(age_group) %>% 
    summarise(hosp_R = sum(hosp_R) * hosp_cost) %>% 
    left_join(.,
              apply(H_D, c(1, 3), mean) %>% 
                as.data.frame() %>% 
                rownames_to_column(var = "age_group") %>% 
                mutate(age_group = gsub("H_D_occup_", "", age_group)) %>% 
                separate_wider_delim(age_group, "_", names = c("age_group", "vacc"),
                                     too_few = "align_start") %>% 
                pivot_longer(!c(age_group, vacc), values_to = "hosp_D") %>% 
                group_by(age_group) %>% 
                summarise(hosp_D = sum(hosp_D) * hosp_cost),
              by = "age_group") %>% 
    fct_age_groups() %>% 
    arrange(age_group)
  
  
  make_traj_mean_lb_ub <- function(m, d, nm) {
    data.frame(
      date = ZamCovid:::numeric_date_as_date(d),
      mean = cumsum(colMeans(m)),
      lb = cumsum(matrixStats::colQuantiles(m, probs = 0.025)),
      ub = cumsum(matrixStats::colQuantiles(m, probs = 0.975))) %>% 
      pivot_longer(!date, names_to = "type", values_to = nm)
  }
  
  
  traj_H_S <- apply(H_S, c(2, 3), sum)
  traj_H_S <- make_traj_mean_lb_ub(traj_H_S, dates, "H_S")
  
  traj_H_D <- apply(H_D, c(2, 3), sum)
  traj_H_D <- make_traj_mean_lb_ub(traj_H_D, dates, "H_D")
  
  traj <- left_join(traj_H_S, traj_H_D, c("date", "type")) %>% 
    mutate(H_S = H_S * hosp_cost,
           H_D = H_D * hosp_cost,
           inpx_cost = H_S + H_D)
  
  list(total = tot,
       by_age = age,
       trajectory = traj)
}


totals_table <- function(scens) {
  
  make_mean_cri <- function(x) {
    x %>% 
      select(where(is.numeric)) %>% 
      pivot_longer(everything()) %>% 
      group_by(name) %>% 
      summarise(mean = mean(value),
                lb = quantile(value, 0.025),
                ub = quantile(value, 0.975))
  }
  
  nms <-  names(scens)
  
  out <- NULL
  for(i in nms) {
    
    tmp <- scens[[i]]$summary %>% 
      mutate(scenario = i) %>% 
      ed_scenario_labels()
    
    cepi_start <- my("Apr_2020")
    cepi_delay <- ceiling(as.numeric(my(unique(tmp$scen_start)) - cepi_start) / 30)
    
    tmp$cepi_delay <- paste(cepi_delay, "mon")
    
    
    out <- rbind(out, tmp)
    
  }
  out
}
