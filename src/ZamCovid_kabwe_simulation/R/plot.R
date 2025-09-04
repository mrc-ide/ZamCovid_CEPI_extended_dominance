# Get model trajectories into long format tibble
traj_to_long <- function(t, tmp, dates, data) {
  data.frame(
    date = dates,
    state = t,
    mean = colMeans(tmp, na.rm = TRUE),
    lb = matrixStats::colQuantiles(tmp, probs = 0.025, na.rm = TRUE),
    ub = matrixStats::colQuantiles(tmp, probs = 0.975, na.rm = TRUE),
    data = data
  )
}

start_labels <- c("100th day roll-out", "HIC roll-out", "Factual roll-out",
                  "1st wave implementation", "2nd wave implementation",
                  "3rd wave implementation")
rate_labels <- c("HIC capacity", "Upper MIC capacity", "Lower MIC capacity", "LIC capacity",
                 "Factual capacity", "Minimal hc. improv.", "Moderate hc. improv.",
                 "Optimal hc. improv.")

vacc_scenario_labels <- function(df) {
  
  st_lab <- start_labels[1:3]
  rt_lab <- rate_labels[1:5]
  
  df <- df %>%
    mutate(scen_start = as.factor(case_when(
      str_detect(scenario, "cepi") ~ st_lab[1],
      str_detect(scenario, "high_income_") ~ st_lab[2],
      str_detect(scenario, "zambia") ~ st_lab[3])),
      
      scen_rate = as.factor(case_when(
        str_detect(scenario, "_high_income") ~ rt_lab[1],
        str_detect(scenario, "_upper_middle_income") ~ rt_lab[2],
        str_detect(scenario, "_lower_middle_income") ~ rt_lab[3],
        str_detect(scenario, "_low_income") ~ rt_lab[4],
        str_detect(scenario, "_factual") ~ rt_lab[5])))
  
  df$scen_start <- factor(df$scen_start, levels = st_lab)
  df$scen_rate <- factor(df$scen_rate, levels = rt_lab)
  
  df
}


health_scenario_labels <- function(df) {
  
  st_lab <- start_labels[4:6]
  rt_lab <- rate_labels[6:8]
  
  df <- df %>%
    mutate(scen_start = as.factor(case_when(
      str_detect(scenario, "1st") ~ st_lab[1],
      str_detect(scenario, "2nd") ~ st_lab[2],
      str_detect(scenario, "3rd") ~ st_lab[3])),
      
      scen_rate = as.factor(case_when(
        str_detect(scenario, "pessimistic") ~ rt_lab[1],
        str_detect(scenario, "central") ~ rt_lab[2],
        str_detect(scenario, "optimistic") ~ rt_lab[3])))
  
  df$scen_start <- factor(df$scen_start, levels = st_lab)
  df$scen_rate <- factor(df$scen_rate, levels = rt_lab)
  
  df
}


ed_scenario_labels <- function(df) {
  
  yrs <- c("2020", "2021")
  df %>% 
    rowwise() %>% 
    mutate(month = month.abb[which(str_detect(scenario, month.abb))],
           year = yrs[which(str_detect(scenario, yrs))],
           scen_start = paste(month, year, sep = "_"),
           scen_rate = sub(".*rate_", "", scenario),
           scen_rate = paste0(gsub("_", ".", scen_rate), "%"))
}


values <- c("royalblue", "orange3", "purple2",
            "green4", "yellow4", "red3", "grey30",
            RColorBrewer::brewer.pal(7, "Greens"))
breaks <- c(start_labels, "Fitted")
wave_breaks <- c("2020-09-15", "2021-03-15")


plot_scenario_timeseries <- function(fits, sim, outcome = "deaths_covid",
                                     per_wave = FALSE, which = "vaccination") {
  
  if (which == "vaccination") {
    sim <- sim[1:15]
  } else if (which == "healthcare") {
    sim <- sim[16:24]
  } else {
    sim <- sim
  }
  
  data <- fits$fitted
  dates_vect <- as.Date(data$date_string)
  
  # Fitted model trajectory to long format
  if (outcome == "deaths_covid") {
    model_fit <- fits$state["deaths_all_inc", , -1L] - fits$state["base_death_inc", , -1L]
  } else if (outcome == "hosp_occupancy") {
    occup_nms <- grep("H_sev_|H_D_", rownames(fits$state), value = TRUE)
    model_fit <- apply(fits$state[occup_nms, , -1L], c(2, 3), sum)
  } else {
    model_fit <- fits$state[outcome, , -1L]
  }
  
  df_fit <- traj_to_long("Fitted", model_fit,
                         dates_vect, rep(NA_real_, length(dates_vect))) %>%
    select(date, fit_mean = mean, fit_lb = lb, fit_ub = ub)
  
  # Simulated trajectories 
  df_sim <- NULL
  for (i in names(sim)) {
    tmp <- sim[[i]]
    sim_dates <- ZamCovid:::numeric_date_as_date(tmp$date)
    
    if (outcome == "deaths_covid") {
      model_sim <- tmp$state["deaths_all_inc", , ] - tmp$state["base_death_inc", , ]
    } else if (outcome == "hosp_occupancy") {
      model_sim <- apply(tmp$state[occup_nms, , ], c(2, 3), sum)
    } else {
      model_sim <- tmp$state[outcome, , ]
    }
    
    tmp <- traj_to_long("Counterfactual", model_sim,
                        sim_dates, rep(NA_real_, length(sim_dates))) %>%
      left_join(data.frame(date = dates_vect), ., by = "date") %>%
      mutate(scenario = i) %>%
      left_join(., df_fit)
    
    df_sim <- rbind(df_sim, tmp)
  }
  
  
  if (outcome == "deaths_covid") {
    gg_title <- "all-cause excess deaths"
  } else if (outcome == "hosp_occupancy") {
    gg_title <- "hospital occupancy"
  } else {
    data$mean <- NA_real_
    gg_title <- "infections"
  }
  
  
  ## Produce plot 
  if (which == "vaccination") {
    df_sim <- vacc_scenario_labels(df_sim) %>%
      filter(scen_rate != "Factual capacity")
    val <- values
    brk <- breaks
    show <- TRUE
  } else if (which == "healthcare") {
    df_sim <- health_scenario_labels(df_sim) %>%
      filter(scen_rate != "Factual capacity")
    val <- values
    brk <- breaks
    show <- TRUE
  } else{
    df_sim <- ed_scenario_labels(df_sim)
    df_sim$scen_rate <- factor(df_sim$scen_rate,
                               levels = unique(df_sim$scen_rate))
    df_sim$scen_start <- factor(df_sim$scen_start,
                                levels = unique(df_sim$scen_start))
    len_scen <- length(unique(df_sim$scen_start))
    val <- c(rep("royalblue", len_scen), "black")
    brk <- c(as.character(unique(df_sim$scen_start)), "Fitted")
    show <- FALSE
  }
  
  ggplot(df_sim, aes(x = date)) +
    geom_line(aes(y = mean, col = scen_start), linewidth = 1, linetype = 1,
              show.legend = show) +
    geom_ribbon(aes(ymin = lb, ymax = ub, fill = scen_start),
                alpha = 0.5, show.legend = FALSE) +
    geom_line(aes(y = fit_mean, col = "Fitted"), linetype = 3,
              show.legend = show) +
    geom_ribbon(aes(ymin = fit_lb, ymax = fit_ub, fill = "Fitted"),
                alpha = 0.3, show.legend = FALSE) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
    labs(x = "", y = paste("Daily new", gg_title)) +
    scale_x_date(date_breaks = "2 month", date_labels = "%b-%y") +
    scale_color_manual(values = val, breaks = brk) +
    scale_fill_manual(values = val, breaks = brk) +
    facet_grid(rows = vars(scen_rate), cols = vars(scen_start)) +
    theme_minimal() +
    theme(legend.title = element_blank(),
          legend.position = "top",
          legend.text = element_text(size = 10),
          strip.text = element_text(size = 10),
          axis.line = element_line(),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
}



plot_scenario_cumulative <- function(fits, sim, sample, outcome = "deaths_covid",
                                     which = "vaccination") {
  
  if (which == "vaccination") {
    sim <- sim[1:15]
    tit <- "Counterfactual vaccination scenarios"
  } else if (which == "healthcare") {
    sim <- sim[16:24]
    tit <- "Counterfactual healthcare improvement scenarios"
  } else {
    tit <- 
      paste0("Extended dominance vaccination scenarios for age-elegibility ", 
             gsub("ed_", "", scenario))
  }
  

  # Fitted model trajectory to long format
  if (outcome == "deaths_covid") {
    model_fit <- fits$state["deaths_cum_hosp", sample, -1L] +
      fits$state["deaths_cum_comm", sample, -1L]
  } else {
    model_fit <- fits$state[outcome, sample, -1L]
  }
  
  df_fit <- as.data.frame(model_fit[, ncol(model_fit)]) %>%
    `colnames<-`("value") %>%
    mutate(scenario = "Fitted") %>%
    select(scenario, value)
  
  # Simulated trajectories 
  df <- NULL
  for (i in names(sim)) {
    tmp <- sim[[i]]
    
    if (outcome == "deaths_covid") {
      model_sim <- tmp$state["deaths_cum_hosp", , ] + tmp$state["deaths_cum_comm", , ]
    } else {
      model_sim <- tmp$state[outcome, , ]
    }
    
    tmp <- as.data.frame(model_sim[, ncol(model_sim)]) %>%
      `colnames<-`("value") %>%
      mutate(scenario = i) %>%
      select(scenario, value)
    
    tmp$value <- tmp$value / df_fit$value
    
    df <- rbind(df, tmp)
  }
  
  if (outcome == "deaths_covid") {
    gg_title <- "deaths"
  } else {
    gg_title <- "infections"
  }
  

  ## Produce plot 
  if (which == "vaccination") {
    df <- vacc_scenario_labels(df)
  } else if (which == "healthcare") {
    df <- health_scenario_labels(df)
  } else {
    df <- ed_scenario_labels(df)
  }
  
  df <- df %>%
    filter(scen_rate != "Factual capacity")
  
  if (which == "vaccination") {
    val <- c("red2", "orange2", "yellow2", "green4")
    brk <- c("LIC", "L-MIC", "U-MIC", "HIC")
    
    df$scen_rate <- factor(df$scen_rate,
                           levels = paste(c("LIC", "Lower MIC",
                                            "Upper MIC", "HIC"), "capacity"),
                           labels = brk)
    df$scen_start <- factor(df$scen_start,
                            levels = c("100th day roll-out", "HIC roll-out",
                                       "Factual roll-out"),
                            labels = c("Apr-2020 (100-days mission)",
                                       "Dec-2020 (HIC roll-out)",
                                       "Apr-2021 (Zambia roll-out)"))
    
    legend_tit <- "Vaccination capacity (average of income setting)"
    
    lims <- c(0, 1)
    
  } else if(which == "healthcare") {
    
    val <- c("turquoise3", "blue", "purple")
    brk <- c("Minimal", "Moderate", "Optimal")
    df$scen_rate <- factor(df$scen_rate,
                           levels = c("Minimal hc. improv.", "Moderate hc. improv.",
                                      "Optimal hc. improv."),
                           labels = brk)
    df$scen_start <- factor(df$scen_start,
                            levels = c("1st wave implementation",
                                       "2nd wave implementation",
                                       "3rd wave implementation"),
                            labels = c("Trans-1st wave start",
                                       "Pre-2nd wave start",
                                       "Pre-3rd wave start"))
    
    legend_tit <- "Improvement in healthcare for severe COVID-19"
    
    lims <- c(0, 1)
    
  } else {
    
    brk <- unique(df$scen_start)
    val <- RColorBrewer::brewer.pal(length(brk), "Paired")
    
    df$scen_rate <- factor(df$scen_rate,
                           levels = unique(df$scen_rate))
    df$scen_start <- factor(df$scen_start,
                            levels = brk)
    
    legend_tit <- "Weekly vaccination capacity (% total population)"
    
    lims <- c(NA, 1)
    
  }
  
  ggplot(df) +
    geom_violin(aes(x = scen_rate, y = 1 - value, fill = scen_rate),
                alpha = 0.4) +
    geom_boxplot(width = 0.1, aes(x = scen_rate, y = 1 - value)) +
    scale_y_continuous(expand = c(0, 0), limits = lims,
                       labels = scales::percent_format()) +
    labs(x = "", y = paste("Averted", gg_title, "(% vs fitted)")) +
    scale_fill_manual(values = val, breaks = brk, name = legend_tit) +
    facet_grid(cols = vars(scen_start)) +
    theme_minimal() +
    theme(legend.title = element_text(),
          legend.position = "top",
          legend.text = element_text(size = 10),
          strip.text = element_text(size = 10),
          axis.line = element_line(),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
}



plot_infection_incidence <- function(fit, sim, pars, xlim = "2020-07-01") {
  
  dates_fit <- ZamCovid:::numeric_date_as_date(fit$date)[-1L]
  dates_sim <- ZamCovid:::numeric_date_as_date(sim$date)
  pop <- sum(pars[[1]]$N_tot_all)
  
  values <- c("darkgoldenrod3", "purple2")
  breaks <- c("Fitted", "Counterfactual")
  
  # Inferred infection incidence rates x 1,000 population
  model_fit <- fit$state["infections_inc", , -1L]
  model_sim <- sim$counterfactual["infections_inc", , ]
  
  df <- rbind(
    traj_to_long("Fitted", model_fit, dates_fit, rep(NA_real_, length(dates_fit))),
    traj_to_long("Counterfactual", model_sim, dates_sim, rep(NA_real_, length(dates_sim)))) %>%
    select(!data) %>%
    filter(date >= as.Date(xlim))
  
  ggplot(df, aes(x = date)) +
    geom_line(aes(y = (mean / pop) * 1e3, col = state)) +
    geom_ribbon(aes(ymin = (lb / pop) * 1e3,
                    ymax = (ub / pop) * 1e3, 
                    fill = state), alpha = 0.3) +
    scale_color_manual(values = values, breaks = breaks) +
    scale_fill_manual(values = values, breaks = breaks) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
    scale_x_date(date_breaks = "2 month", date_labels = "%b-%y") +
    labs(y = "Infection incidence (x 1,000 population)", x = "") +
    theme_minimal() +
    theme(legend.title = element_blank(),
          legend.position = "right",
          axis.line = element_line(),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 12))
  
}


get_immunity_levels <- function(fits, sim, pars) {
  N_age <- pars[[1]][[1]]$N_tot
  N_tot <- sum(N_age)
  
  fit_dates <- ZamCovid:::numeric_date_as_date(fits$date)
  immune_states <- c("immune_S_vacc" ,"immune_R_vacc", "immune_R_unvacc")
  factual <- traj_to_long("Inf. immunity (fit period)",
                          fits$state["immune_R_unvacc", , ],
                          fit_dates, rep(NA_real_, length(fit_dates))) %>%
    select(!data)
  
  out <- NULL
  for (i in names(sim)) {
    
    tmp <- sim[[i]]
    sim_dates <- ZamCovid:::numeric_date_as_date(tmp$date)
    
    ## Susceptible trajectories
    traj <- tmp$state[immune_states, , ]
    ret <- NULL
    for (j in rownames(traj)) {
      
      nm <- if (j == immune_states[1]) {
        "Vacc. immunity"
      } else if (j == immune_states[2]) {
        "Hybrid immunity"
      } else if (j == immune_states[3]) {
        "Inf. immunity"
      }
      
      tmp_fit <- factual %>%
        filter(date <= min(sim_dates))
      
      x <- traj_to_long(nm, traj[j, , ], sim_dates,
                        rep(NA_real_, length(sim_dates))) %>%
        select(!data) %>%
        rbind(tmp_fit, .) %>%
        mutate(scenario = i) %>%
        mutate_if(is.numeric,  ~. / N_tot)
      
      ret <- rbind(ret, x)
    }
    
    out <- rbind(out, ret)
  }
  out
}


get_cum_inf <- function(fits, sim, pars, sample, factual_only = FALSE) {
  
  inf_nm <- grep("infections_inc_age_", rownames(fits$state), value = TRUE)
  reinf_nm <- grep("reinfections_inc_age_", rownames(fits$state), value = TRUE)
  inf_nm <- setdiff(inf_nm, reinf_nm)
  
  N_tot <- sum(pars[[1]][[1]]$N_tot)
  
  fnx <- function(s) {
    a <- apply(s[inf_nm, , ], c(2:3), sum)
    b <- apply(s[reinf_nm, , ], c(2:3), sum)
    t(apply(a - b, 1, cumsum))
  }
  
  fit_dates <- ZamCovid:::numeric_date_as_date(fits$date)[-1L]
  factual <- fits$state[c(inf_nm, reinf_nm), sample, -1L]
  
  if (factual_only) {
    fnx(factual)
  } else {
    out <- NULL
    for (i in names(sim)) {
      
      tmp <- sim[[i]]
      sim_dates <- tmp$date
      tmp <- tmp$state[c(inf_nm, reinf_nm), , ]
      
      ret <- factual
      ret[, , sim_dates] <- tmp[, , ]
      
      ret <- traj_to_long("Cum. infected", fnx(ret), fit_dates,
                          rep(NA_real_, length(fit_dates))) %>%
        select(!data) %>%
        mutate_if(is.numeric,  ~. / N_tot) %>%
        mutate(scenario = i)
      
      out <- rbind(out, ret)
    }
    out
  }
}


plot_effective_immunity <- function(fits,  sim, pars, which = "vaccination",
                                    scen_plot = NULL, add_ever_infected = FALSE,
                                    sample = NULL) {
  
  
  if (which == "vaccination") {
    sim <- sim[1:15]
  } else if (which == "healthcare") {
    sim <- sim[16:24]
  } else {
    sim <- sim
  }

    
  if (!is.null(scen_plot)) {
    stopifnot(all(scen_plot %in% names(sim)))
    sim <- sim[scen_plot]
  }
  
  df <- get_immunity_levels(fits, sim, pars)
  
  ## Produce plot 
  if (which == "vaccination") {
    df <- vacc_scenario_labels(df)
  } else if (which == "healthcare") {
    df <- health_scenario_labels(df)
  } else {
    df <- ed_scenario_labels(df)
  }
  
  df$state <- factor(df$state,
                     levels = c("Vacc. immunity", "Hybrid immunity",
                                "Inf. immunity (fit period)", "Inf. immunity"),
                     labels = c("Vacc. immunity", "Hybrid immunity",
                                "Inf. immunity","Inf. immunity"))
  values <- c("darkgreen", "blue4", "orange2", "black")
  
  if (add_ever_infected) {
    stopifnot(!is.null(sample))
    
    x <- get_cum_inf(fits, sim, pars, sample)
    
    colnames(x)[3:5] <- paste0(colnames(x)[3:5], "_inf")
    x <- x %>%
      select(!state) %>%
      left_join(df, .)
    
    p <- ggplot(x, aes(x = date)) +
      geom_area(aes(y = mean, fill = state), alpha = 0.4) +
      geom_line(aes(y = mean_inf, col = "Cumulative infected"), alpha = 0.4) +
      geom_ribbon(aes(ymin = lb_inf, ymax = ub_inf, fill = "Cumulative infected"),
                  alpha = 0.2) +
      scale_y_continuous(expand = c(0, 0), limits = c(0, 1),
                         labels = scales::percent_format()) +
      scale_x_date(limits = c(as.Date("2020-03-15"), NA),
                   date_breaks = "2 month", date_labels = "%b-%y") +
      scale_fill_manual(values = values, breaks = unique(x$state)) +
      scale_color_manual(values = "black", breaks = "Cumulative infected") +
      facet_grid(rows = vars(scen_rate), cols = vars(scen_start)) +
      labs(y = "Population immune against infection (%)", x = "") +
      theme_minimal() +
      theme(legend.title = element_blank(),
            legend.position = "top",
            axis.line = element_line(),
            panel.spacing.y = unit(1, "lines"),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 12))
  } else {
    
    p <- ggplot(df, aes(x = date)) +
      geom_area(aes(y = mean, fill = state), alpha = 0.4) +
      scale_y_continuous(expand = c(0, 0), limits = c(0, 1),
                         labels = scales::percent_format()) +
      scale_x_date(limits = c(as.Date("2020-03-15"), NA),
                   date_breaks = "2 month", date_labels = "%b-%y") +
      scale_fill_manual(values = values, breaks = unique(df$state)) +
      facet_grid(rows = vars(scen_rate), cols = vars(scen_start)) +
      labs(y = "Population immune against infection (%)", x = "") +
      theme_minimal() +
      theme(legend.title = element_blank(),
            legend.position = "top",
            axis.line = element_line(),
            panel.spacing.y = unit(1, "lines"),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 12))
  }
  p
}


plot_vaccinated <- function(sim, pars) {
  
  plot_title <- "Population vaccinated"
  N_age <- pars[[1]][[1]]$N_tot
  N_tot <- sum(N_age)
  N_eligible <- sum(N_age[4:16]) + (N_age[3] / 5) * 3
  
  vacc_class <- list(
    `One dose` = 1L, `Two doses` = 3L)
  get_vacc_class <- function(i, x, d, class) {
    nm <- names(class[i])
    i <- class[[i]]
    x <- apply(x[, i, , drop = FALSE], 3, sum)
    data.frame(
      date = as.Date(d),
      dose = nm,
      value = x)
  }
  
  df <- NULL
  for (i in names(sim)) {
    
    tmp <- sim[[i]]$n_vaccinated
    sim_dates <- ZamCovid:::numeric_date_as_date(sim[[i]]$date)

    tmp_sim <- lapply(seq_along(vacc_class),
                      get_vacc_class, tmp, sim_dates, vacc_class)
    
    ret <- purrr::map_df(tmp_sim, ~as.data.frame(.x), .id = "id") %>%
      select(!id) %>%
      mutate(scenario = i)
    
    df <- rbind(df, ret)
  }
  
  df <- df %>%
    pivot_wider(names_from = dose) %>%
    mutate(`One dose` = `One dose` - `Two doses`) %>%
    pivot_longer(!c(date, scenario), names_to = "dose")

  if (scenario == "counterfactual") {
    df <- vacc_scenario_labels(df) %>%
      filter(scen_rate != "Factual capacity")
  } else {
    df <- ed_scenario_labels(df)
  }
  
  
  ggplot(df, aes(x = date)) +
    geom_area(aes(y = value / N_eligible, alpha = dose, fill = scen_start)) +
    geom_hline(yintercept = 0.7, linetype = 3, linewidth = 0.7, col = "red") +
    geom_hline(yintercept = 0.4, linetype = 3, linewidth = 0.7, col = "red") +
    scale_color_manual(values = values, breaks = breaks) +
    scale_fill_manual(values = values, breaks = breaks) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, 1),
                       labels = scales::percent_format()) +
    scale_alpha_discrete(range = c(0.2, 0.7)) +
    scale_x_date(date_breaks = "2 month", date_labels = "%b-%y") +
    facet_grid(rows = vars(scen_rate), cols = vars(scen_start)) +
    labs(y = "", x = "") +
    theme_minimal() +
    theme(legend.title = element_blank(),
          legend.position = "top",
          axis.line = element_line(),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 12))
  
}


plot_rt <- function(fits, sim, which = "vaccination") {
  
  if (which == "vaccination") {
    sim <- sim[1:15]
  } else if (which == "healthcare") {
    sim <- sim[16:24]
  } else {
    sim <- sim
  }
  
  dates_vect <- as.Date(fits$fitted$date_string)
  model_fit <- rbind(traj_to_long("Rt*", t(fits$Rt_general[-1L, 1, ]),
                                  dates_vect, rep(NA_real_, length(dates_vect))),
                     traj_to_long("Effective Rt*", t(fits$eff_Rt_general[-1L, 1, ]),
                                  dates_vect, rep(NA_real_, length(dates_vect)))) %>%
    select(!data) %>% 
    mutate(source = "Fitted",
           scenario = NA) %>%
    filter(date >= as.Date("2020-03-14"))
  
  model_sim <- NULL
  for (i in names(sim)) {
    
    tmp <- sim[[i]]
    sim_dates <- ZamCovid:::numeric_date_as_date(tmp$date)
    tmp_rt <- t(tmp[["Rt_general"]])
    tmp_eff_rt <- t(tmp[["eff_Rt_general"]])# / 2.33
    tmp <- rbind(traj_to_long("Rt*", tmp_rt, sim_dates, rep(NA_real_, length(sim_dates))),
                 traj_to_long("Effective Rt*", tmp_eff_rt, sim_dates, rep(NA_real_, length(sim_dates)))) %>%
      select(!data) %>%
      mutate(source = "Simulated",
             scenario = i) %>%
      left_join(., model_fit) %>%
      filter(date >= as.Date("2020-03-14"))
    
    tmp_fit <- model_fit %>%
      filter(date < min(tmp$date)) %>%
      mutate(scenario = i)
    
    tmp <- rbind(tmp_fit, tmp)
    
    model_sim <- rbind(model_sim, tmp)
  }
  
  ## Produce plot 
  if (which == "vaccination") {
    model_sim <- vacc_scenario_labels(model_sim) %>%
      filter(scen_rate != "Factual capacity")
  } else if (which == "healthcare") {
    model_sim <- health_scenario_labels(model_sim) %>%
      filter(scen_rate != "Factual capacity")
  } else {
    model_sim <- ed_scenario_labels(model_sim)
  }
  
  model_sim$source <- factor(model_sim$source, levels = c("Simulated", "Fitted"))
  
  ggplot(model_sim, aes(x = date)) +
    geom_line(aes(y = mean, col = state, linetype = source)) +
    geom_ribbon(aes(ymin = lb, ymax = ub, fill = state),
                alpha = 0.3) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
    scale_x_date(date_breaks = "2 month", date_labels = "%b-%y") +
    facet_grid(rows = vars(scen_rate), cols = vars(scen_start)) +
    geom_hline(yintercept = 1, linetype = 3, col = "red") +
    labs(x = "", y = "Reproduction number (Rt)") +
    theme_minimal() +
    theme(legend.position = "top",
          legend.title = element_blank(),
          legend.text = element_text(size = 10),
          axis.line = element_line(),
          axis.text.x = element_text(size = 10, angle = 45, vjust = 0.7),
          panel.spacing = unit(2, "lines"),
          strip.text = element_text(size = 10))
}


plot_severity <- function(fits, sim, which = "vaccination") {
  
  if (which == "vaccination") {
    sim <- sim[1:15]
  } else if (which == "healthcare") {
    sim <- sim[16:24]
  } else {
    sim <- sim
  }
  
  dates_vect <- as.Date(fits$fitted$date_string)
  model_fit <- traj_to_long("Effective IFR", t(fits$ifr[-1L, ]),
                            dates_vect, rep(NA_real_, length(dates_vect))) %>%
    select(!data) %>% 
    mutate(source = "Fitted",
           scenario = NA) %>%
    filter(date >= as.Date("2020-03-14"))
  
  
  model_sim <- NULL
  for (i in names(sim)) {
    tmp <- sim[[i]]
    sim_dates <- ZamCovid:::numeric_date_as_date(tmp$date)
    tmp <- tmp$ifr["ifr", , ]
    
    tmp <- traj_to_long("Effective IFR", tmp, sim_dates, rep(NA_real_, length(sim_dates))) %>%
      select(!data) %>%
      mutate(source = "Simulated",
             scenario = i) %>%
      # left_join(data.frame(date = dates_vect), ., by = "date") %>%
      left_join(., model_fit) %>%
      filter(date >= as.Date("2020-03-14"))
    
    tmp_fit <- model_fit %>%
      filter(date < min(tmp$date)) %>%
      mutate(scenario = i)
    
    tmp <- rbind(tmp_fit, tmp)
    
    model_sim <- rbind(model_sim, tmp)
    
  }
  
  ## Produce plot 
  if (which == "vaccination") {
    model_sim <- vacc_scenario_labels(model_sim) %>%
      filter(scen_rate != "Factual capacity")
  } else if (which == "healthcare") {
    model_sim <- health_scenario_labels(model_sim) %>%
      filter(scen_rate != "Factual capacity")
  } else {
    model_sim <- ed_scenario_labels(model_sim)
  }
  
  model_sim <- model_sim %>%
    mutate(source2 = case_when(
      source == "Fitted" ~ source,
      TRUE ~ scen_start))
  
  model_sim$source <- factor(model_sim$source, levels = c("Simulated", "Fitted"))
  
  ggplot(model_sim, aes(x = date)) +
    geom_line(aes(y = mean, col = source2)) +
    geom_ribbon(aes(ymin = lb, ymax = ub, fill = source2),
                alpha = 0.3) +
    geom_hline(yintercept = 0.0025, col = "red", linetype = 3) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, 0.02),
                       labels = scales::percent_format()) +
    scale_x_date(date_breaks = "2 month", date_labels = "%b-%y") +
    scale_color_manual(values = values, breaks = breaks) +
    scale_fill_manual(values = values, breaks = breaks) +
    facet_grid(rows = vars(scen_rate), cols = vars(scen_start)) +
    geom_hline(yintercept = 1, linetype = 3, col = "red") +
    labs(x = "", y = "Effective IFR") +
    theme_minimal() +
    theme(legend.position = "top",
          legend.title = element_blank(),
          legend.text = element_text(size = 10),
          axis.line = element_line(),
          axis.text.x = element_text(size = 10, angle = 45, vjust = 0.7),
          panel.spacing = unit(2, "lines"),
          strip.text = element_text(size = 10))
}


plot_age_heatmaps <- function(res, fits_real, pars,
                              roll_out = "cepi", pop_rate = 1e3,
                              plot_all = TRUE, plot_ifr = FALSE, 
                              vacc_only = FALSE, hosp_only = FALSE, 
                              inf_only = FALSE, deaths_only = FALSE,
                              leg = TRUE) {
  
  scens <- if (roll_out == "cepi") {
    names(res)[c(2, 5, 4, 3)]
  } else if (roll_out == "high_income") {
    names(res)[c(7, 10, 9, 8)]
  } else if (roll_out == "zambia") {
    names(res)[c(12, 15, 14, 13)]
  }
  
  do_scen <- function(x, nms, dt, pop, ifr = FALSE) {
    
    if (length(nms) %in% c(16, 18)) {
      
      x <- apply(x[nms, , ], c(1, 3), mean) %>% 
        as.data.frame() %>% 
        `colnames<-`(dt) %>% 
        rownames_to_column(var = "class") %>% 
        mutate(class = case_when(
          str_detect(class, "hosp_") ~ gsub("hosp_inc_age_", "", class),
          str_detect(class, "sev_") ~ gsub("H_sev_occup_", "", class),
          str_detect(class, "D_") ~ gsub("H_D_occup_", "", class),
          str_detect(class, "inf") ~ gsub("infections_inc_age_", "", class),
          str_detect(class, "ifr") ~ gsub("ifr_age_", "", class)
        )) %>% 
        separate(class, c("age", "vacc"), remove = FALSE) %>% 
        select(!class)
      
    } else {
      
      stopifnot(length(nms) == 80)
      
      x <- apply(x[nms, , ], c(1, 3), mean)
      x <- cbind(rep(0, nrow(x)), t(apply(x, 1, diff)))
      
      x <- x %>% 
        as.data.frame() %>% 
        `colnames<-`(dt) %>% 
        rownames_to_column(var = "class") %>% 
        separate_wider_delim(class, "_", names = c("class", "age", "vacc"),
                             too_few = "align_start") %>% 
        select(!class) %>% 
        mutate(vacc = ifelse(is.na(vacc), "0", vacc))
    }
      
    x <- x %>% 
      pivot_longer(!c(age, vacc), names_to = "date") %>% 
      group_by(age, date) %>% 
      summarise(value = sum(value)) %>% 
      mutate(date = ZamCovid:::numeric_date_as_date(as.numeric(date))) %>% 
      left_join(., pop, "age") 
    
    if (ifr) {
      x %>% 
        mutate(rate = value) %>% 
        drop_na(rate)
    } else {
      x %>% 
        mutate(rate = (value / n) * pop_rate) %>% 
        drop_na(rate)
    }
  }
  
  
  make_fct <- function(x, s) {
    
    x$age <- factor(x$age,
                    levels = seq(0, 75, 5),
                    labels = c(paste0(seq(0, 70, 5), " to ", seq(4, 74, 5)), "75+"))
    x$scen_rate <- factor(x$scen_rate,
                          levels = c(paste0(c("HIC", "Upper MIC", "Lower MIC", 
                                              "LIC"), 
                                            " capacity"), 
                                     "Factual (fitted)"))
    
    x
  }
  
  
  apply_theme <- function(p, nm, cols, percent = FALSE, 
                          alpha, limits, breaks) {
    
    p <- p + 
      geom_tile(aes(fill = rate), alpha = alpha) +
      desplot::geom_tileborder(aes(group = 1, grp = age), col = "white") +
      facet_grid(cols = vars(scen_rate)) +
      scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
      theme_minimal() +
      theme(axis.line = element_line(),
            axis.ticks = element_line(),
            legend.key.height = unit(1.5, "cm"),
            axis.title.y = element_text(size = 12),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
    
    if (!leg) {
      p <- p +
        theme(legend.position = "none")
    }
    
    if (percent) {
      p + 
        scale_fill_gradientn(name = nm, colours = cols,
                             na.value = "transparent",
                             labels = scales::percent_format(),
                             limits = limits,
                             breaks = breaks) 
    } else {
      p +
        scale_fill_gradientn(name = nm, colours = cols)
                             
                             # na.value = "transparent",
                             # labels = function(x) sprintf("%.f", x),
                             # limits = limits, breaks = breaks)
      
    }
  }
  
  
  ## 1. Get factual trajectories
  
  dt <- fits_real$date
  pop <- data.frame(
    age = as.character(seq(0, 75, 5)),
    n = pars[[1]][[1]]$N_tot)
  
  death_nms <- grep("D_", rownames(res[[1]]$state), 
                    value = TRUE)[1:80]
  hosp_nms <- grep("hosp_inc", rownames(res[[1]]$state), 
                   value = TRUE)
  inf_nms <- grep("infections_inc_age", rownames(res[[1]]$state), 
                  value = TRUE)[1:16]
  vacc_nms <- grep("cum_n_vaccinated", rownames(res[[1]]$state), 
                   value = TRUE)[1:nrow(pop)]
  ifr_nms <-  grep("ifr_age", rownames(res[[1]]$state), 
                   value = TRUE)
  
  get_factual <- function(st, nm, dt, pop, type) {
    do_scen(st, nm, dt, pop) %>%
      mutate(scenario = "Factual (fitted)",
             type = type,
             scen_start = "Factual (fitted)",
             scen_rate = "Factual (fitted)")
  }
  
  fct_st <- fits_real$state
  
  fact_death <- suppressMessages(suppressWarnings(
    get_factual(fct_st, death_nms, dt, pop, "Deaths")))
  
  fact_hosp <- suppressMessages(suppressWarnings(
    get_factual(fct_st, hosp_nms, dt, pop, "Hospital")))
  
  fact_inf <- suppressMessages(suppressWarnings(
    get_factual(fct_st, inf_nms, dt, pop, "Infection")))
  
  fact_vacc <- fact_inf %>% 
    mutate(value = 0, rate = 0, type = "Vaccination")
  
  fact_ifr <- suppressMessages(suppressWarnings(
    get_factual(fct_st, ifr_nms, dt, pop, "IFR")))
  
  
  ## 2. Get scenario trajectories
  
  out_hosp <- NULL
  out_vacc <- NULL
  out_inf <- NULL
  out_ifr <- NULL
  out_death <- NULL
  
  for (s in scens) {
    
    dt <- res[[s]]$date
    st <- res[[s]]$state
    min_dt <- ZamCovid:::numeric_date_as_date(min(dt))
    
    tmp <- suppressMessages(suppressWarnings(do_scen(st, hosp_nms, dt, pop))) %>%
      mutate(scenario = s,
             type = "Hospital") %>%
      rbind(.,
            fact_hosp %>%
              filter(date < min_dt)) %>%
      mutate(scenario = s) %>%
      vacc_scenario_labels()
    
    out_hosp <- rbind(out_hosp, tmp)
    
    fill_dates <- seq.Date(min(fact_inf$date), min_dt - 1, "day")
    fct_vacc_fill <- data.frame(
      age = rep(unique(tmp$age), each = length(fill_dates)),
      date = rep(fill_dates, nrow(pop)),
      value = 0)
    
    tmp <- res[[s]]$n_vaccinated[, 2, ] %>%
      as.data.frame() %>%
      `rownames<-`(pop$age) %>%
      `colnames<-`(dt) %>%
      rownames_to_column(var = "age") %>%
      pivot_longer(!age, names_to = "date") %>%
      mutate(date = ZamCovid:::numeric_date_as_date(as.numeric(date))) %>%
      rbind(fct_vacc_fill,. ) %>%
      left_join(., pop, "age") %>%
      mutate(rate = value / n,
             scenario = s,
             type = "Vaccination") %>%
      vacc_scenario_labels()
    
    out_vacc <- rbind(out_vacc, tmp)
    
    tmp <- suppressMessages(suppressWarnings(do_scen(st, inf_nms, dt, pop))) %>%
      mutate(scenario = s,
             type = "Infection") %>%
      rbind(.,
            fact_inf %>%
              filter(date < min_dt)) %>%
      mutate(scenario = s) %>%
      vacc_scenario_labels()
    
    out_inf <- rbind(out_inf, tmp)
    
    tmp <- suppressMessages(suppressWarnings(do_scen(st, death_nms, dt, pop))) %>% 
      mutate(scenario = s,
             type = "Deaths") %>% 
      rbind(.,
            fact_death %>% 
              filter(date < min_dt)) %>% 
      mutate(scenario = s) %>% 
      vacc_scenario_labels()
    
    out_death <- rbind(out_death, tmp)
    
    tmp <- suppressMessages(suppressWarnings(
      do_scen(st, ifr_nms, dt, pop, ifr = TRUE))) %>%
      mutate(scenario = s,
             type = "IFR") %>%
      rbind(.,
            fact_ifr %>%
              filter(date < min_dt)) %>%
      mutate(scenario = s) %>%
      vacc_scenario_labels()
    
    out_ifr <- rbind(out_ifr, tmp)
    
  }
  
  
  ## 3. Combine factual and scenario trajectories
  
  out_hosp <- out_hosp %>%
    rbind(fact_hosp) %>%
    make_fct(., scens)
  
  out_vacc <- out_vacc %>%
    rbind(fact_vacc) %>%
    filter(!age %in% c("0", "5")) %>% 
    make_fct(., scens)
    
  out_death <- out_death %>% 
    rbind(fact_death) %>% 
    make_fct(., scens)
  
  out_inf <- out_inf %>%
    rbind(fact_inf) %>%
    make_fct(., scens)
  
  out_ifr <- out_ifr %>%
    rbind(fact_ifr) %>%
    make_fct(., scens)
  
  
  ## 4. Plot outputs
  cols_vacc <- RColorBrewer::brewer.pal(4, "GnBu")
  cols_ifr <- RColorBrewer::brewer.pal(5, "Spectral")
  cols_rate <- c("blue3", "cyan3", "chartreuse4",
                 "yellow2", "orange1", "red4")
  scale_rate <- seq(0, 1, length.out = length(cols_rate))
  
  pop_rate <- if (pop_rate == 1e3) {
    "per-1,000 pop"
  } else if (pop_rate == 1e4) {
    "per-10,000 pop"
  } else if (pop_rate == 1e5) {
    "per-100,000 pop"
  }
  
  lims <- c(0, ceiling(max(out_inf$rate)))
  p_inf <- ggplot(out_inf, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = paste0("Daily infections "), pop_rate)
  p_inf <- apply_theme(p_inf, paste0("Inf. ", pop_rate), cols_rate, FALSE,
                       alpha = 0.8, limits = lims, 
                       breaks = seq(lims[1], lims[2], length.out = 10))
  
  lims <- c(0, ceiling(max(out_death$rate)))
  p_death <- ggplot(out_death, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = paste0("Cumulative deaths ", pop_rate))
  p_death <- apply_theme(p_death, paste0("Deaths ", pop_rate), cols_rate, FALSE,
                         alpha = 0.8, limits = lims, 
                         breaks = seq(lims[1], lims[2], length.out = 10))
  
  lims <- c(0, ceiling(max(out_hosp$rate)))
  p_hosp <- ggplot(out_hosp, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = paste0("Daily hospitalisations ", pop_rate))
  p_hosp <- apply_theme(p_hosp, paste0("Hosp. ", pop_rate), cols_rate, FALSE,
                        alpha = 0.8, limits = lims, 
                        breaks = seq(lims[1], lims[2], length.out = 10))
  
  p_vacc <- ggplot(out_vacc, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = "Vaccination coverage")
  p_vacc <- apply_theme(p_vacc, "Vacc. % of age group", cols_vacc, TRUE, 
                        alpha = 0.85, limits = c(0, 1), breaks = seq(0, 1, 0.2))
  
  p_ifr <- ggplot(out_ifr, aes(date, age)) +
    labs(x = "", y = "IFR",
         title = "Age-specific IFR")
  p_ifr <- apply_theme(p_ifr, "IFR (%)", cols_ifr, TRUE,
                       alpha = 0.8, limits = c(0, 0.15), breaks = seq(0, 0.15, 0.05))
  
  
  if(plot_all) {
    
    if (!plot_ifr) {
      p_vacc / p_inf / p_hosp
    } else {
      p_vacc / p_inf / p_hosp / p_ifr
    }
    
  } else {
    
    stopifnot(sum(vacc_only, inf_only, hosp_only, deaths_only) == 1)
    
    tit <- if (roll_out == "cepi") {
      "April 2020 roll-out (100-day mission)"
    } else if (roll_out == "high_income") {
      "December 2020 roll-out (as per some HICs)"
    } else if (roll_out == "zambia") {
      "April 2021 roll-out (earliest, targetted doses in Zambia)"
    }
    
    if (vacc_only) {
      p_vacc + labs(title = tit)
    } else if (inf_only) {
      p_inf + labs(title = tit)
    } else if (hosp_only) {
      p_hosp + labs(title = tit)
    } else if (deaths_only) {
      p_death + labs(title = tit)
    }
  }
}

