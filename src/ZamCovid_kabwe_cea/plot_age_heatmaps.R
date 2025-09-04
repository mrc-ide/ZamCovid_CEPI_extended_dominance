
do_scen <- function(x, nms, dt, pop, ifr = FALSE) {
  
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
    select(!class) %>% 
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
      mutate(rate = (value / n) * 1000) %>% 
      drop_na(rate)
  }
}


make_fct <- function(x, s) {
  
  x$age <- factor(x$age,
                  levels = seq(0, 75, 5),
                  labels = c(paste0(seq(0, 70, 5), " to ", seq(4, 74, 5)), "75+"))
  x$scen_rate <- factor(x$scen_rate,
                       levels = c("HIC", "U-MIC", "L-MIC", "LIC", "Factual (fitted)"))
  
  x
}


apply_theme <- function(p, nm, cols, percent = FALSE, scale) {
  p <- p + 
    geom_tile(aes(fill = rate)) +
    desplot::geom_tileborder(aes(group = 1, grp = age), col = "white") +
    facet_grid(cols = vars(scen_rate)) +
    scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
    theme_minimal() +
    theme(axis.line = element_line(),
          axis.ticks = element_line(),
          legend.key.height = unit(0.7, "cm"),
          axis.title.y = element_text(size = 12),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  
  if (percent) {
    p + 
      scale_fill_gradientn(name = nm, colours = cols,
                           labels = scales::percent_format()) 
  } else {
    if (!is.null(scale)) {
      p +
        scale_fill_gradientn(name = nm, colours = cols, 
                             values = scale, breaks = scale)
    } else {
      p +
        scale_fill_gradientn(name = nm, colours = cols)
    }
  }
}



plot_age_heatmaps <- function(dat, roll_out = "cepi",
                              plot_occupancy = TRUE, plot_infections = TRUE,
                              plot_ifr = TRUE, plot_vacc = TRUE) {
  
  scens <- if (roll_out == "cepi") {
    names(dat$simulation)[c(2, 5, 4, 3)]
  } else if (roll_out == "high_income") {
    names(dat$simulation)[c(7, 10, 9, 8)]
  } else if (roll_out == "zambia") {
    names(dat$simulation)[c(12, 15, 14, 13)]
  }
    
  
  ## 1. Get factual trajectories
  
  dt <- dat$fits_real$date
  pop <- data.frame(
    age = as.character(seq(0, 75, 5)),
    n = dat$parameters[[1]][[1]]$N_tot)
  # browser()
  hosp_nms <- grep("hosp_inc", rownames(dat[[1]][[1]]$state), 
                    value = TRUE)
  inf_nms <- grep("infections_inc_age", rownames(dat[[1]][[1]]$state), 
                  value = TRUE)[1:16]
  vacc_nms <- grep("cum_n_vaccinated", rownames(dat[[1]][[1]]$state), 
                   value = TRUE)[1:nrow(pop)]
  ifr_nms <-  grep("ifr_age", rownames(dat[[1]][[1]]$state), 
                   value = TRUE)
  
  get_factual <- function(st, nm, dt, pop, type) {
    do_scen(st, nm, dt, pop) %>%
      mutate(scenario = "Factual (fitted)",
             type = type,
             scen_start = "Factual (fitted)",
             scen_rate = "Factual (fitted)")
  }
  
  fct_st <- dat$fits_real$state
  
  fact_hosp <- get_factual(fct_st, hosp_nms, dt, pop, "Hospital")
  
  fact_inf <- get_factual(fct_st, inf_nms, dt, pop, "Infection")
  
  fact_vacc <- fact_inf %>% 
    mutate(value = 0, rate = 0, type = "Vaccination")
  
  fact_ifr <- get_factual(fct_st, ifr_nms, dt, pop, "IFR")
  
  
  ## 2. Get scenario trajectories
  
  out_hosp <- NULL
  out_vacc <- NULL
  out_inf <- NULL
  out_ifr <- NULL
  
  for (s in scens) {
    
    dt <- dat[[1]][[s]]$date
    st <- dat[[1]][[s]]$state
    min_dt <- ZamCovid:::numeric_date_as_date(min(dt))

    tmp <- do_scen(st, hosp_nms, dt, pop) %>%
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

    tmp <- dat[[1]][[s]]$n_vaccinated[, 2, ] %>%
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

    tmp <- do_scen(st, inf_nms, dt, pop) %>%
      mutate(scenario = s,
             type = "Infection") %>%
      rbind(.,
            fact_inf %>%
              filter(date < min_dt)) %>%
      mutate(scenario = s) %>%
      vacc_scenario_labels()

    out_inf <- rbind(out_inf, tmp)

    tmp <- do_scen(st, ifr_nms, dt, pop, ifr = TRUE) %>%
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
  
  p_inf <- ggplot(out_inf, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = "Daily infections per 1,000 population")
  p_inf <- apply_theme(p_inf, "per-1,000 pop", cols_rate, FALSE, NULL)

  p_hosp <- ggplot(out_hosp, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = "Daily hospitalisations per 1,000 population")
  p_hosp <- apply_theme(p_hosp, "per-1,000 pop", cols_rate, FALSE, NULL)

  p_vacc <- ggplot(out_vacc, aes(date, age)) +
    labs(x = "", y = "Age group",
         title = "Vaccination coverage")
  p_vacc <- apply_theme(p_vacc, "% of age group", cols_vacc, TRUE)

  p_ifr <- ggplot(out_ifr, aes(date, age)) +
    labs(x = "", y = "IFR",
         title = "Age-specific IFR")
  p_ifr <- apply_theme(p_ifr, "IFR (%)", cols_ifr, TRUE)


  
  p_vacc / p_inf / p_hosp / p_ifr
  
}


plot_accrued_heatmap <- function(scen, fact, costs, what = "dalys",
                                 vacc = TRUE) {
  
  
  if (what == "dalys") {
    titl <- "Disability-adjusted life-years lost by age group" 
    leg <- "Accrued DALYs"
  } else if (what == "ylls") {
    titl <- "Life-years lost by age group"
    leg <- "Accrued YLLs"
  } else if (what == "ylds") {
    titl <- "Disability-adjusted years by age group"
    leg <- "Accrued YLDs"
  }
    
 
  dalys_fct <- fact$dalys$dalys_age_traj
   
  
  out_daly <- NULL
  for (i in names(scen)) {
    
    tmp <- scen[[i]]$dalys$dalys_age_traj
    min_date <- min(tmp$date)
    
    tmp <- dalys_fct %>% 
      filter(date < min_date) %>% 
      rbind(., tmp) %>% 
      mutate(scenario = i,
             vline = min_date)
    
    out_daly <- rbind(out_daly, tmp)
    
  }
  
  if (vacc) {
    
    out_daly <- out_daly %>% 
      vacc_scenario_labels()
  } else {
    
    out_daly <- out_daly %>% 
      health_scenario_labels()
  }
  
  dalys <- out_daly %>% 
    mutate(age_group = gsub("_", " to ",age_group))
  
  dalys$age_group <- 
    factor(dalys$age_group,
           levels = c(paste0(seq(0, 70, 5), " to ", seq(4, 74, 5)), "75+"))
  
  
  dalys_fct <- dalys_fct %>% 
    mutate(age_group = gsub("_", " to ",age_group))
  
  dalys_fct$age_group <- 
    factor(dalys_fct$age_group,
           levels = c(paste0(seq(0, 70, 5), " to ", seq(4, 74, 5)), "75+"))

  
  cols_rate <- c("blue3", "cyan3", "chartreuse4",
                 "yellow2", "orange1", "red4")
  
  daly_theme <- function(p, nm) {
    p +
      labs(y = "Age group", x = "") +
      desplot::geom_tileborder(aes(group = 1, grp = age_group), col = "white") +
      facet_grid(cols = vars(scen_rate), rows = vars(scen_start)) +
      scale_x_date(date_breaks = "4 months", date_labels = "%b %y") +
      scale_fill_gradientn(colours = cols_rate, name = nm) +
      # geom_vline(xintercept = v, linetype = 3) +
      theme_minimal() +
      theme(axis.line = element_line(),
            axis.ticks = element_line(),
            # legend.key.height = unit(0.7, "cm"),
            legend.position = "none",
            axis.title.y = element_text(size = 12),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  }
  
  
  if (what == "dalys") {
    
    p_scen <- ggplot(dalys, aes(date, age_group)) +
      geom_tile(aes(fill = dalys))
    
    p_fct <- ggplot(dalys_fct, aes(date, age_group)) +
      geom_tile(aes(fill = dalys))
    
  } else if (what == "ylls") {
    
    p_scen <- ggplot(dalys, aes(date, age_group)) +
      geom_tile(aes(fill = yll))
    
    p_fct <- ggplot(dalys_fct, aes(date, age_group)) +
      geom_tile(aes(fill = yll))
    
  } else if (what == "ylds") {
    
    p_scen <- ggplot(dalys, aes(date, age_group)) +
      geom_tile(aes(fill = yld))
    
    p_fct <- ggplot(dalys_fct, aes(date, age_group)) +
      geom_tile(aes(fill = yld))
    
  }
  
  p_scen <- daly_theme(p_scen, leg)
  
  p_fct <- p_fct +
    scale_fill_gradientn(colours = cols_rate, name = leg) +
    labs(y = "", x = "", subtitle = "Factual (fitted)") +
    desplot::geom_tileborder(aes(group = 1, grp = age_group), col = "white") +
    scale_x_date(date_breaks = "4 months", date_labels = "%b %y") +
    theme_minimal() +
    theme(axis.line = element_line(),
          axis.ticks = element_line(),
          legend.key.height = unit(0.7, "cm"),
          axis.title.y = element_text(size = 12),
          axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  
  
  (p_scen + 
      (plot_spacer() / p_fct / plot_spacer())) +
    plot_layout(widths = c(1, 0.3)) +
    plot_annotation(title = titl)
  
}


plot_cea_trajectories <- function(scen, fact, costs, vacc = TRUE,
                                  gavi_cost = TRUE, gdp, plot_max_nmb = FALSE) {
  
  scens <- names(scen)
  if (vacc) {
    values <- c("red2", "orange2", "yellow2", "green4")
    breaks <- c("LIC", "L-MIC", "U-MIC", "HIC")
  } else {
    values <- c("turquoise3", "blue", "purple")
    breaks <- c("Minimal", "Moderate", "Optimal")
  }
  
  
  unpack_scen <- function(x, nm) {
    x$dalys$trajectory %>% 
      select(date, type, dalys) %>% 
      mutate(scenario = nm, .after = date) %>% 
      left_join(.,
                x$outpx_costs$trajectory %>%
                  select(date, type, outpx_cost),
                c("date", "type")) %>% 
      left_join(.,
                x$inpx_costs$trajectory %>% 
                  select(date, type, inpx_cost), 
                c("date", "type")) %>% 
      mutate(total_cost = outpx_cost + inpx_cost,
             nmv = total_cost * dalys)
  }
  
  factual <- unpack_scen(fact, "Factual (fitted)")
  
  df <- NULL
  for (i in scens) {
    
    tmp <- unpack_scen(scen[[i]], i) 
    
    if (vacc) {
      tmp <- tmp %>% 
        left_join(., scen[[i]]$vacc_traj, "date")
    }
    
    tmp <- left_join(tmp,
                     factual %>% 
                       select(date,
                              type,
                              dalys_fct = dalys, 
                              total_cost_fct = total_cost, 
                              nmv_fct = nmv),
                   c("date", "type"))
    
    df <- rbind(df, tmp)
  }
  
  
  
  if (vacc) {
    
    if (gavi_cost) {
      df <- df %>% 
        mutate(total_cost = total_cost + gavi)
    } else {
      df <- df %>% 
        mutate(total_cost = total_cost + zm_gov)
    }
    
  }
  
  
  df <- df %>% 
    mutate(dalys_avrt = dalys_fct - dalys,
           inc_cost = total_cost - total_cost_fct,
           icers = inc_cost / dalys_avrt)
  
  if (plot_max_nmb) {
    ylims <- c(-1e6, 3e7)
    wtp <- max(wtp)
    cap <- 
      ifelse(
        vacc, "", 
        paste0("*NMB calculated with highes plausible opportunity-cost WTP for Zambia, at $", 
               prettyNum(round(wtp), big.mark = ",", scientific = FALSE), 
               " USD-2020 per-DALY averted"))
  } else {
    ylims <- c(-2.5e6, 2.5e6)
    wtp <- min(wtp)
    cap <- 
      ifelse(
        vacc, "",
        paste0("*NMB calculated with lowest plausible opportunity-cost WTP for Zambia, at $", 
               prettyNum(round(wtp), big.mark = ",", scientific = FALSE), 
               " USD-2020 per-DALY averted"))
  }
  
  df <- df %>% 
    mutate(nmb = (dalys_avrt * wtp) - inc_cost)
  
    
  if (vacc) {
    
    df <- df %>% 
      vacc_scenario_labels()
    
  } else {
    
    df <- df %>% 
      health_scenario_labels()
    
  }
  
  
  nmb_theme <- function(p) {
    p +
      facet_grid(cols = vars(scen_start)) +
      scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
      scale_color_manual(values = values, breaks = breaks) +
      scale_fill_manual(values = values, breaks = breaks) +
      theme_minimal() +
      theme(axis.line = element_line(),
            axis.ticks = element_line(),
            legend.title = element_blank(),
            axis.title.y = element_text(size = 12),
            axis.text.x = element_text(angle = 45, vjust = 0.7, size = 10))
  }
  
  
  
  nmb <- df %>% 
    select(date, type, nmb, scen_rate, scen_start) %>% 
    pivot_wider(names_from = "type", values_from = "nmb")
  
  nmb_p <- ggplot(nmb, aes(x = date)) +
    geom_line(aes(y = mean, col = scen_rate)) +
    geom_ribbon(aes(ymin = lb, ymax = ub, fill = scen_rate), 
                alpha = 0.2) +
    scale_y_continuous(labels = scales::dollar_format(),
                       expand = c(0, 0),
                       limits = ylims) +
    labs(x = "", title = "Net Monetary Benefit*", y = "2020-US$",
         caption = cap)
  
  nmb_p <- nmb_theme(nmb_p) + 
    geom_hline(yintercept = 0) +
    theme(axis.line.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none")
    
  
  icer <- df %>% 
    select(date, type, icers, scen_rate, scen_start) %>% 
    pivot_wider(names_from = "type", values_from = "icers")
  
  icer_p <- ggplot(icer, aes(x = date)) +
    geom_line(aes(y = mean, col = scen_rate)) +
    # geom_ribbon(aes(ymin = lb, ymax = ub, fill = scen_rate), 
    #             alpha = 0.2) +
    scale_y_continuous(expand = c(0, 0),
                       limits = c(-1e3, 2e3)) +
    labs(x = "", title = "Incremental cost-effectiveness ratio", y = "")
  
  icer_p <- nmb_theme(icer_p) +
    geom_hline(yintercept = 0) +
    geom_hline(yintercept = wtp, linetype = 4, aes(col = "WTP")) +
    theme(axis.line.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none")
  
  
  
  dalys_avrt <- df %>% 
    select(date, type, dalys_avrt, scen_rate, scen_start) %>% 
    pivot_wider(names_from = "type", values_from = "dalys_avrt")
    
  dalys_avrt_p <- ggplot(dalys_avrt, aes(x = date)) +
    geom_line(aes(y = mean / 1e3, col = scen_rate)) +
    geom_ribbon(aes(ymin = lb / 1e3, ymax = ub / 1e3, fill = scen_rate),
                alpha = 0.2) +
    scale_y_continuous(limits = c(-2, 25), expand = c(0, 0)) +
    labs(x = "", title = "DALYs averted", y = "x1,000")
  
  dalys_avrt_p <- nmb_theme(dalys_avrt_p) + 
    geom_hline(yintercept = 0) +
    theme(axis.line.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none")
  
  
  inc_cost <- df %>% 
    mutate(inc_cost = total_cost - total_cost_fct) %>% 
    select(date, type, inc_cost, scen_rate, scen_start) %>% 
    pivot_wider(names_from = "type", values_from = "inc_cost")
  
  inc_cost_p <- ggplot(inc_cost, aes(x = date)) +
    geom_line(aes(y = mean, col = scen_rate)) +
    geom_ribbon(aes(ymin = lb, ymax = ub, fill = scen_rate),
                alpha = 0.2) +
    scale_y_continuous(labels = scales::dollar_format(),
                       expand = c(0, 0),
                       limits = c(-5e5, 2e6)) +
    labs(x = "", title = "Incremental Cost vs Factual (fitted)", y = "2020-US$")
  
  inc_cost_p <- nmb_theme(inc_cost_p) + 
    geom_hline(yintercept = 0) +
    theme(axis.line.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "bottom")
  
  
  cost <- df %>% 
    select(date, type, total_cost, scen_rate, scen_start) %>% 
    pivot_wider(names_from = "type", values_from = "total_cost")
    
  cost_p <- ggplot(cost, aes(x = date)) +
    geom_line(aes(y = mean / 1e3, col = scen_rate)) +
    geom_ribbon(aes(ymin = lb / 1e3, ymax = ub / 1e3, fill = scen_rate),
                alpha = 0.2) +
    scale_y_continuous(labels = scales::dollar_format(),
                       limits = c(-50, 3.5e3)) +
    labs(x = "", title = "Costs to the health system", y = "US$ x1,000")
  
  cost_p <- nmb_theme(cost_p) + 
    geom_hline(yintercept = 0) +
    theme(axis.line.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none")
  
    
  list(
    data = df,
    icer_p = icer_p,
    dalys_avrt_p = dalys_avrt_p,
    cost_p = cost_p,
    inc_cost_p = inc_cost_p,
    nmb_p = nmb_p
  )
}
