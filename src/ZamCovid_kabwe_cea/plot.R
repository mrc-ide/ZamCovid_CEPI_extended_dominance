
start_labels <- c("Apr-2020 (100-day mission)", "Dec-2020 (HIC roll-out)",
                  "Apr-2021 (Zambia roll-out)", "Trans-1st wave start",
                  "Pre-2nd wave start", "Pre-3rd wave start")
rate_labels <- c("HIC", "U-MIC", "L-MIC", "LIC", "Factual", "Minimal",
                 "Moderate", "Optimal")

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
  
  df %>% 
    filter(!str_detect(scen_rate, "Factual"))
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


plot_icer_nmb_plane <- function(res, factual, wtp, plot_max_nmb = FALSE,
                                vacc = TRUE, vacc_assumption, scale = 1e5) {
  
  res <- get_cea_scenarios(res, factual, vacc, vacc_assumption)
  
  if (vacc) {
    res <- vacc_scenario_labels(res)
    values <- c("red2", "orange2", "yellow2", "green4", "black")
    breaks <- c("LIC", "L-MIC", "U-MIC", "HIC", "WTP")
  } else {
    res <- health_scenario_labels(res)
    values <- c("turquoise3", "blue", "purple", "black")
    breaks <- c("Minimal", "Moderate", "Optimal", "WTP")
  }
  
  if (plot_max_nmb) {
    
    wtp_num <- prettyNum(round(max(wtp)), big.mark = ",", scientific = FALSE)
    cap <- ifelse(vacc, "", 
                  paste0("*NMB calculated with highest plausible opportunity-cost WTP for Zambia, at $",
                         wtp_num, " 2020-USD"))
    res <- res %>% 
      mutate(nmb = max_nmb)
    
    ylims <- c(-1e6, 35e6)
    xintercept <- max(wtp)
    
  } else {
    
    wtp_num <- prettyNum(round(min(wtp)), big.mark = ",", scientific = FALSE)
    cap <- ifelse(vacc, "", 
                  paste0(
                    "*NMB calculated with lowest plausible opportunity-cost WTP for Zambia, at $", 
                    wtp_num, " USD-2020 per-DALY averted"))
    res <- res %>% 
      mutate(nmb = min_nmb)
    
    ylims <- c(-1e6, 2e6)
    xintercept <- min(wtp)
  }
  
  xlims <- c(quantile(res$icers, 0.0275), 
             max(quantile(res$icers, 0.975), max(wtp)))
  
  ylab <- ifelse(vacc, "Net monetary benefit*", "")
  
  
  ggplot(res) +
    geom_vline(xintercept = xintercept, aes(col = "WTP"), linetype = 4,
               linewidth = 0.7) +
    geom_point(aes(icers, nmb, col = scen_rate), alpha = 0.3) +
    facet_grid(cols = vars(scen_start)) +
    scale_x_continuous(limits = xlims, 
                       transform = "log",
                       breaks = c(1, 10, 100, 1000)) +
    scale_y_continuous(labels = scales::dollar_format(),
                       limits = ylims) +
    scale_color_manual(values = values,
                       breaks = breaks) +
    labs(x = "Incremental cost-effectiveness ratio (log10)",
         y = ylab) +# caption = cap) +
    geom_vline(xintercept = 0, col = "grey50") +
    geom_hline(yintercept = 0, col = "grey50") +
    theme_minimal() +
    theme(legend.position = "none",
          legend.title = element_blank(),
          panel.spacing = unit(1, "lines"),
          plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  
  
}

plot_cea_plane <- function(dalys_scen, dalys_factual, cost_assumptions,
                           wtp, vacc_assumption = "zm_gov", vacc = TRUE,
                           scale = 1e3) {
  
  df <- get_cea_scenarios(dalys_scen, dalys_factual, vacc, vacc_assumption)
    
  
  if (vacc) {
    
    values <- c("red2", "orange2", "yellow2", "green4", "black", "grey50")
    breaks <- c("LIC", "L-MIC", "U-MIC", "HIC", "High WTP*", "Low WTP*")
    xlab_1 <- "Vaccination capacity (average of income setting)"
    
    df <- df %>% vacc_scenario_labels()
    
    cap <- ""
    
  } else {
    
    values <- c("turquoise3", "blue", "purple", "black", "grey50")
    breaks <- c("Minimal", "Moderate", "Optimal", "High WTP*", "Low WTP*")
    xlab_1 <- "Healthcare improvement"
    
    df <- df %>% health_scenario_labels()
    
    low_wtp <- prettyNum(round(min(wtp)), big.mark = ",", scientific = FALSE)
    high_wtp <- prettyNum(round(max(wtp)), big.mark = ",", scientific = FALSE)
    cap <- 
      paste0("*Lowest and highest plausible opportunity-cost WTP for Zambia at $", 
             low_wtp, " to $", high_wtp," USD-2020 per-DALY averted, respectively")
  }
  
  
  
  x <- data.frame(
    x = rep(
      seq(0, 35e3, length.out = length(unique(df$name))),
      length(unique(df$scenario))))
  x$wtp_high <- x$x * max(wtp)
  x$wtp_low <- x$x * min(wtp)
  
  
  df <- cbind(df, x) %>% 
    mutate(x = x / scale,
           dalys_avrt = dalys_avrt / scale,
           inc_cost = inc_cost / scale,
           wtp_high = wtp_high / scale,
           wtp_low = wtp_low / scale)
  
  scale_lab <- prettyNum(scale, big.mark = ",", scientific = FALSE)
    
  ggplot(df, aes(x = x)) +
    geom_vline(xintercept = 0, col = "grey50") +
    geom_hline(yintercept = 0, col = "grey50") +
    geom_line(aes(y = wtp_low, col = "Low WTP*"), linetype = 4, linewidth = 0.7) +
    geom_line(aes(y = wtp_high, col = "High WTP*"), linetype = 3, linewidth = 0.7) +
    geom_point(aes(dalys_avrt, inc_cost, 
                   col = scen_rate), alpha = 0.3) +
    facet_grid(cols = vars(scen_start)) +
    scale_x_continuous(limits = c(0, 35)) +
    scale_y_continuous(labels = scales::dollar_format(),
                       limits = c(-250, 2e3)) +
    scale_color_manual(values = values,
                       breaks = breaks) +
    labs(x = paste0("DALYs averted (x", scale_lab, ")"),
         y = paste0("Inc. costs (x", scale_lab, ")")) +
         # caption = cap) +
    facet_grid(cols = vars(scen_start)) +
    theme_minimal() +
    theme(legend.position = "top",
          legend.title = element_blank(),
          panel.spacing = unit(1, "lines"),
          plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
}


plot_tornado_vacc <- function(dalys_scen, dalys_factual, 
                              cost_assumptions, fits_real, index, 
                              sims, 
                              tornado_assumptions,
                              vacc_assum = "zm_gov",
                              vacc_scens = TRUE,
                              labs = c("Hospital costs", "Outpatient costs", 
                                       "Vaccination costs")) {
  
  icers_central <- get_cea_scenarios(dalys_scen, dalys_factual, 
                                     vacc_scens, vacc_assum)
  
  
  do_new_icers <- function(fits_real, new_assumptions, out_nm,
                           index, sims, nms) {
    
    dl_fact <- baseline_dalys_cost(fits_real, new_assumptions, index)
    
    dl_scen <- purrr::map(sims, get_dalys_scen,
                          dl_fact, fits_real, new_assumptions, index)
    
    get_cea_scenarios(dl_scen, dl_fact, vacc_scens, vacc_assum) %>% 
      mutate(assumption = out_nm)
  }
  
  
  ## Re-calculate ICERS with range of assumptions
  
  df <- NULL
  for (i in names(tornado_assumptions)) {
    
    tmp_asm <- cost_assumptions
    
    if (i == "vaccination_costs") {
      
      tmp_asm$vacc_cost[[vacc_assum]] <- 
        tmp_asm$vacc_cost[[vacc_assum]] * tornado_assumptions[[i]]$low
        
    } else if (i == "hospital_costs") {
      
      tmp_asm$cost_hosp_day <- tmp_asm$cost_hosp_day * tornado_assumptions[[i]]$low
      tmp_asm$cost_hosp_consum <- tmp_asm$cost_hosp_consum * tornado_assumptions[[i]]$low
      
    } else if (i == "outpatient_costs") {
      
      tmp_asm$cost_outpx <- tmp_asm$cost_outpx * tornado_assumptions[[i]]$low
      tmp_asm$cost_outpx_consum <- tmp_asm$cost_outpx_consum * tornado_assumptions[[i]]$low
    }
    
    
    df <- rbind(df,
                suppressMessages(do_new_icers(fits_real, tmp_asm, i, 
                                              index, sims, nms)) %>% 
                  mutate(group = "Low"))
    
    tmp_asm <- cost_assumptions
    
    if (i == "vaccination_costs") {
      
      tmp_asm$vacc_cost[[vacc_assum]] <- 
        tmp_asm$vacc_cost[[vacc_assum]] * tornado_assumptions[[i]]$high
      
    } else if (i == "hospital_costs") {

      tmp_asm$cost_hosp_day <- tmp_asm$cost_hosp_day * tornado_assumptions[[i]]$high
      tmp_asm$cost_hosp_consum <- tmp_asm$cost_hosp_consum * tornado_assumptions[[i]]$high
      
    } else if (i == "outpatient_costs") {
      
      tmp_asm$cost_outpx <- tmp_asm$cost_outpx * tornado_assumptions[[i]]$high
      tmp_asm$cost_outpx_consum <- tmp_asm$cost_outpx_consum * tornado_assumptions[[i]]$high
    }
    
    
    df <- rbind(df,
                suppressMessages(do_new_icers(fits_real, tmp_asm, i, 
                                              index, sims, nms)) %>% 
                  mutate(group = "High"))
  }
  
  data_cols <- colnames(icers_central)[-c(1:2)]
  icers_central <- rename_with(icers_central, .fn = ~paste0(., "_fact"), 
                               .cols = all_of(data_cols))
  
  df <- df %>% 
    left_join(., icers_central, c("name", "scenario")) %>% 
    mutate(icers_ratio = icers / icers_fact,
           nmb_ratio_min = min_nmb / min_nmb_fact,
           nmb_ratio_max = max_nmb / max_nmb_fact,
           # wtp_ratio = wtp / wtp_fact,
           assumption = str_to_sentence(gsub("_", " ", assumption)))
  
  icers <- df %>% 
    select(scenario, par = name, assumption, 
           name = group, value = icers_ratio) %>% 
    pivot_wider()
  
  nmb_min <- df %>% 
    select(scenario, par = name, assumption, 
           name = group, value = nmb_ratio_min) %>% 
    pivot_wider()
  
  nmb_max <- df %>% 
    select(scenario, par = name, assumption, 
           name = group, value = nmb_ratio_max) %>% 
    pivot_wider()
  
  
  make_plot <- function(x, leg, labs = NULL) {
    
    if (is.null(labs)) {
      labs <- x %>% 
        mutate(diff = High - Low) %>% 
        arrange(diff) %>% 
        filter(scenario == "cepi_high_income") %>% 
        select(assumption) %>% 
        unlist() %>% 
        unique()
    }
    
    x <- x %>% 
      pivot_longer(!c(par, scenario, assumption), names_to = "level") %>%
      group_by(scenario, assumption, level) %>% 
      summarise(value = mean(value)) %>% 
      ungroup()
    
    if (vacc_scens) {
      x <- x %>% 
        vacc_scenario_labels()
      xlims <- c(-4, 4)
    } else {
      x <- x %>% 
        health_scenario_labels()
      xlims <- c(-2, 2)
    }
    
    x <- x %>% 
      mutate(assumption = factor(assumption, levels = labs),
             xmin = pmin(value, 1) - 1,
             xmax = pmax(value, 1) - 1,
             ymin = as.numeric(assumption) - 0.95 / 2,
             ymax = as.numeric(assumption) + 0.95 / 2)
    
    lims <- c(min(x[, c("xmin", "xmax")]), max(x[, c("xmin", "xmax")]))
    
    ggplot(x) +
      geom_rect(aes(xmin = xmin, xmax = xmax, 
                    ymin = ymin, ymax = ymax, fill = level), alpha = 0.7) +
      geom_vline(xintercept = 0, linetype = 3) +
      scale_y_continuous(breaks = c(1:length(labs)),
                         labels = labs) +
      scale_x_continuous(breaks = seq(-5, 5, 1),
                         limits = xlims) +
      scale_fill_manual(values = c("red", "blue"), 
                        labels = c("20% higher costs", "20% lower costs")) +
      labs(x = paste(leg, "relative change")) +
      theme_bw() +
      facet_grid(cols = vars(scen_start), rows = vars(scen_rate), scales = "free") +
      theme(legend.position = "top",
            legend.title = element_blank(),
            panel.spacing = unit(1, "lines"),
            plot.margin = margin(0.5, 0.5, 0.5, 0.5, "cm"),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  }
  
  list(
    data = df,
    nmb_min = make_plot(nmb_min, "Net monetary benefit (low WTP)", labs),
    nmb_max = make_plot(nmb_max, "Net monetary benefit (high WTP)", labs),
    icers = make_plot(icers, "Incremental cost-effectiveness", labs)
  )
  
}


plot_icers_spread <- function(cea_res, wtp) {
  
  values_vacc <- c("red2", "orange2", "yellow2", "green4", "black")
  breaks_vacc <- c("LIC", "L-MIC", "U-MIC", "HIC", "Low WTP*")
  df_vacc <- cea_res$cea_vaccination %>% 
    vacc_scenario_labels() %>% 
    select(scen_start, scen_rate, par = name, icers) %>% 
    pivot_longer(!c(scen_start, scen_rate, par))
  
  
  
  values_hc <- c("turquoise3", "blue", "purple", "black")
  breaks_hc <- c("Minimal", "Moderate", "Optimal", "Low WTP*")
  df_hc <- cea_res$cea_healthcare %>% 
    health_scenario_labels() %>% 
    select(scen_start, scen_rate, par = name, icers) %>% 
    pivot_longer(!c(scen_start, scen_rate, par))
  
  low_wtp <- prettyNum(round(min(wtp)), big.mark = ",", scientific = FALSE)
  high_wtp <- prettyNum(round(max(wtp)), big.mark = ",", scientific = FALSE)
  cap <- 
    paste0("*NMB calculated with lowest and highest plausible opportunity-cost WTP for Zambia, at $", 
           low_wtp, " to $", high_wtp," USD-2020 per-DALY averted, respectively")
  
  
  df_vacc <- df_vacc %>% 
    group_by(scen_start, scen_rate) %>% 
    summarise(mean = mean(value),
              lb = quantile(value, 0.0275),
              ub = quantile(value, 0.975))
  
  p_vacc <- ggplot(df_vacc, aes(x = scen_rate, col = scen_rate)) +
    geom_hline(yintercept = 0, linetype = 1, linewidth = 0.3) +
    geom_hline(yintercept = min(wtp), linetype = 4, linewidth = 0.7,
               aes(col = "Low WTP*")) +
    geom_pointrange(aes(y = mean, ymin = lb, ymax = ub),
                    position = position_dodge(width = 0.5)) +
    facet_grid(cols = vars(scen_start), scales = "free_y") +
    scale_color_manual(breaks = breaks_vacc, values = values_vacc) +
    labs(x = "", y = "Incremental cost-effectiveness ratio") +
    theme_bw() +
    theme(legend.title = element_blank(),
          axis.text.x = element_text(size = 10, angle = 45, vjust = 0.7))
  
  df_hc <- df_hc %>% 
    group_by(scen_start, scen_rate) %>% 
    summarise(mean = mean(value),
              lb = quantile(value, 0.0275),
              ub = quantile(value, 0.975))
  
  p_hc <- ggplot(df_hc, aes(x = scen_rate, col = scen_rate)) +
    geom_hline(yintercept = 0, linetype = 1, linewidth = 0.3) +
    geom_hline(yintercept = min(wtp), linetype = 4, linewidth = 0.7,
               aes(col = "Low WTP*")) +
    geom_pointrange(aes(y = mean, ymin = lb, ymax = ub),
                    position = position_dodge(width = 0.5)) +
    facet_grid(cols = vars(scen_start), scales = "free_y") +
    scale_color_manual(breaks = breaks_hc, values = values_hc) +
    labs(x = "", y = "Incremental cost-effectiveness ratio") +
         # caption = cap) +
    theme_bw() +
    theme(legend.title = element_blank(),
          axis.text.x = element_text(size = 10, angle = 45, vjust = 0.7))
  
  p_vacc / p_hc
  
}


plot_nmb_density <- function(cea_res) {
  
  
  values_vacc <- c("red2", "orange2", "yellow2", "green4")
  val_wtp_vacc <- c("blue", "grey")
  breaks_vacc <- c("LIC", "L-MIC", "U-MIC", "HIC")
  df_vacc <- cea_res$cea_vaccination %>% 
    vacc_scenario_labels() %>% 
    select(scen_start, scen_rate, par = name, min_nmb, max_nmb) %>% 
    pivot_longer(!c(scen_start, scen_rate, par))
  
  
  
  values_hc <- c("turquoise3", "blue", "purple")
  val_wtp_hc <- c("red3", "grey")
  breaks_hc <- c("Minimal", "Moderate", "Optimal")
  df_hc <- cea_res$cea_healthcare %>% 
    health_scenario_labels() %>% 
    select(scen_start, scen_rate, par = name, min_nmb, max_nmb) %>% 
    pivot_longer(!c(scen_start, scen_rate, par))
    
  
  nmb_dens_theme <- function(p) {
    p +
      geom_density(aes(value, col = scen_rate, fill = name),
                   alpha = 0.3, linewidth = 0.7) +
      scale_y_continuous(expand = c(0, 0), limits = c(0, 7)) +
      scale_x_continuous(transform = "log",
                         breaks = c(0.1, 10^(1:8)),
                         limits = c(1e3, 1e8)) +
      labs(y = "Density") +
      facet_grid(cols = vars(scen_start)) +
      theme_bw() +
      theme(legend.title = element_blank())
  }
  
  p_vacc <- ggplot(df_vacc) +
    scale_color_manual(values = values_vacc, breaks = breaks_vacc) +
    scale_fill_manual(values = val_wtp_vacc, 
                      labels = c("High WTP*", "Low WTP*")) +
    labs(x = "")
  
  p_hc <- ggplot(df_hc) +
    scale_color_manual(values = values_hc, breaks = breaks_hc) +
    scale_fill_manual(values = val_wtp_hc, 
                      labels = c("High WTP*", "Low WTP*")) +
    labs(x = "Net monetary benefit (log)")
    
  (nmb_dens_theme(p_vacc) +
    theme(axis.text.x = element_blank())) / 
    (nmb_dens_theme(p_hc) +
       theme(axis.text.x = element_text(size = 10, angle = 45, vjust = 0.7)))
    
}


plot_quarterly_nmb <- function(cea_res, wtp, high_wtp = FALSE) {
  
  
  fiscal_qrt_dates <- data.frame(
    date = as.Date(c("2020-06-30", "2020-09-30", "2020-12-31",
                     "2021-03-31", "2021-06-30", "2021-09-30")),
    quarter = c(paste0("Q", 2:4, "-2020"),
                paste0("Q", 1:3, "-2021")))
  
  low_wtp <- prettyNum(round(min(wtp)), big.mark = ",", scientific = FALSE)
  high_wtp <- prettyNum(round(max(wtp)), big.mark = ",", scientific = FALSE)
  cap <- cap <- 
    paste0("*NMB calculated with lowest and highest plausible opportunity-cost WTP for Zambia, at $", 
           low_wtp, " to $", high_wtp," USD-2020 per-DALY averted, respectively")
  

  
  values_vacc <- c("red2", "orange2", "yellow2", "green4")
  breaks_vacc <- c("LIC", "L-MIC", "U-MIC", "HIC")
  
  
  values_hc <- c("turquoise3", "blue", "purple")
  breaks_hc <- c("Minimal", "Moderate", "Optimal")
  
  format_df <- function(x) {
    x <- x %>% 
      select(date, scen_start, scen_rate, name = type, value = nmb) %>% 
      pivot_wider() %>% 
      left_join(fiscal_qrt_dates, ., "date")
    
    x$quarter <- factor(x$quarter, levels = fiscal_qrt_dates$quarter)
    x
  }
  
  df_vacc <- cea_res$vacc_traj_low_wtp %>%
    vacc_scenario_labels() %>% 
    format_df() %>% 
    mutate(wtp = "Low WTP*") %>% 
    rbind(cea_res$vacc_traj_high_wtp %>%
            vacc_scenario_labels() %>% 
            format_df() %>% 
            mutate(wtp = "High WTP*"))
  
  df_hc <- cea_res$health_traj_low_wtp %>%
    health_scenario_labels() %>% 
    format_df() %>% 
    mutate(wtp = "Low WTP*") %>% 
    rbind(cea_res$health_traj_high_wtp %>%
            health_scenario_labels() %>% 
            format_df() %>% 
            mutate(wtp = "High WTP*"))
  
  p_vacc <- ggplot(df_vacc, aes(x = quarter, col = scen_rate, group = scen_rate)) +
    geom_hline(yintercept = 0, linetype = 1, linewidth = 0.3) +
    geom_pointrange(aes(y = mean, ymin = lb, ymax = ub),
                    position = position_dodge(width = 0.5)) +
    facet_grid(cols = vars(scen_start), rows = vars(wtp), scales = "free_y") +
    scale_color_manual(breaks = breaks_vacc, values = values_vacc) +
    labs(x = "", y = "Net monetary benefit") +
    theme_bw() +
    theme(legend.title = element_blank(),
          axis.text.x = element_blank())
    
  p_hc <- ggplot(df_hc, aes(x = quarter, col = scen_rate, group = scen_rate)) +
    geom_hline(yintercept = 0, linetype = 1, linewidth = 0.3) +
    geom_pointrange(aes(y = mean, ymin = lb, ymax = ub),
                    position = position_dodge(width = 0.5)) +
    facet_grid(cols = vars(scen_start)) +
    facet_grid(cols = vars(scen_start), rows = vars(wtp), scales = "free_y") +
    scale_color_manual(breaks = breaks_hc, values = values_hc) +
    labs(x = "", y = "Net monetary benefit") + #, caption = cap) +
    theme_bw() +
    theme(legend.title = element_blank(),
          axis.text.x = element_text(size = 10, angle = 45, vjust = 0.7))
  
  
  p_vacc / p_hc
}


plot_factual_dalys <- function(factual) {
  
  dalys_fct <- factual$dalys$dalys_age_traj %>% 
    mutate(age_group = gsub("_", " to ", age_group)) %>% 
    mutate(across(c(yll, yld, dalys), ~ na_if(., 0)))
  
  dalys_fct$age_group <- 
    factor(dalys_fct$age_group,
           levels = c(paste0(seq(0, 70, 5), " to ", seq(4, 74, 5)), "75+"))
  
  apl_theme <- function(p, tit, leg, cols) {
    p +
      scale_fill_gradientn(colours = cols, name = leg, 
                           na.value = "transparent") +
      labs(y = "Age-group", x = "", title = tit) +
      desplot::geom_tileborder(aes(group = 1, grp = age_group), col = "white") +
      scale_x_date(date_breaks = "2 months", date_labels = "%b %y",
                   limits = c(as.Date("2020-03-01"), as.Date("2021-09-30"))) +
      theme_minimal() +
      theme(axis.line = element_line(),
            axis.ticks = element_line(),
            legend.key.height = unit(0.7, "cm"),
            axis.title.y = element_text(size = 12),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  }
  
  
  p_dls <- ggplot(dalys_fct, aes(date, age_group)) +
    geom_tile(aes(fill = dalys))
  
  p_yll <- ggplot(dalys_fct, aes(date, age_group)) +
    geom_tile(aes(fill = yll))
  
  p_yld <- ggplot(dalys_fct, aes(date, age_group)) +
    geom_tile(aes(fill = yld))
  
  
  p <- apl_theme(p_dls, tit = "Cumulative DALYs by age", leg = "DALYs",
                 cols = c("blue3", "cyan3", "chartreuse3",
                          "yellow2", "orange1", "red4")) / 
    
    (apl_theme(p_yll, tit = "Cumulative YLLs by age", 
               leg = "YLLs", cols = c("orange1", "yellow2", "cyan3")) +
       
       apl_theme(p_yld, 
                 tit = "Cumulative YLDs by age", 
                 leg = "YLDs", cols = c("blue3", "cyan3", "orange1"))
    )
  p
}
