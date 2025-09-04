read_scen_summary <- function(x) {
  
  readRDS(paste0("res/", x))$summary %>% 
    pivot_longer(!c("scenario", "scen_start", "scen_rate", 
                    "cepi_delay", "month", "year", "name"),
                 names_to = "outcome") %>% 
    group_by(scenario, scen_start, scen_rate, cepi_delay, month, year, outcome) %>% 
    summarise(value = mean(value, na.rm = TRUE), .groups = "keep") %>% 
    pivot_wider(names_from = outcome) %>% 
    ungroup() %>% 
    mutate(min_nmb = (dalys_avrt * wtp_low) - inc_cost,
           max_nmb = (dalys_avrt * wtp_high) - inc_cost)
  
}


read_scen_pars <- function(x, nms) {
  
  x <- readRDS(paste0("res/", x))$ext_dominance_res 
  stopifnot(all(nms %in% names(x)))
  
  out <- NULL
  for (i in nms) {
    
    tmp <- x[[i]]
    
    tmp1 <- tmp$summary %>%
      mutate(scenario = i,
             vaccinated = tmp$n_vaccinated$total,
             .after = name) %>% 
      mutate(min_nmb = (dalys_avrt * wtp_low) - inc_cost,
             max_nmb = (dalys_avrt * wtp_high) - inc_cost)
             
    out <- rbind(out, tmp1)
  }
  
  # %>% 
  #   pivot_longer(!c("scenario", "scen_start", "scen_rate", 
  #                   "cepi_delay", "month", "year", "name"),
  #                names_to = "outcome") %>% 
  #   group_by(scenario, scen_start, scen_rate, cepi_delay, month, year, outcome) %>% 
  #   summarise(value = mean(value, na.rm = TRUE), .groups = "keep") %>% 
  #   pivot_wider(names_from = outcome) %>% 
  #   ungroup() %>% 
  #   mutate(min_nmb = (dalys_avrt * wtp_low) - inc_cost,
  #          max_nmb = (dalys_avrt * wtp_high) - inc_cost)
  out
}


process_sim_pars <- function(x, df) {
  
  
  age_i <- paste0(substr(x, 1, 2), "+ year-olds")
  int_i <- ifelse(str_detect(x, "comb"), "Vacc. + HC", "Vacc. only")
  
  df <- df %>% 
    filter(age_elig == age_i, intervention == int_i)
  
  nms <- df %>% 
    select(scenario) %>% 
    pull()
  
  
  read_scen_pars(x, nms) %>% 
    mutate(age_elig = age_i,
           intervention = int_i) %>% 
    left_join(.,
              df,
              by = join_by(scenario, age_elig, intervention)) %>% 
    arrange(Delay, Status, total_cost)
  
}


process_sim_results <- function(x, rates_keep = c("0.5%", "2.5%", "5%")) {
  
  ext_dom <- read_scen_summary(x)
  
  ext_dom <- ext_dom %>% 
    rowwise() %>% 
    filter(scen_rate %in% rates_keep) %>% 
    mutate(age_elig = substr(x, 1, 7),
           intervention = ifelse(str_detect(scenario, "comb"), "Vacc. + HC", "Vacc. only"),
           Coverage = scen_rate,
           idx = as.numeric(gsub(" mon", "", cepi_delay)),
           cepi_delay = case_when(
             cepi_delay == "0 mon" ~ "No delay",
             cepi_delay == "1 mon" ~ "1 month",
             TRUE ~ gsub("mon", "months", cepi_delay)
           )) %>% 
    mutate(age_elig = gsub("_plus", "+ year-olds", age_elig),
           Delay = factor(cepi_delay,
                          levels = c("No delay", "1 month", 
                                     (paste0(seq(2, 13, 1), " months")))))
  
  ext_dom
}
  

calculate_ext_dominance <- function(df) {
  
  
  delays <- unique(df$idx)
  
  
  out <- list()
  for (i in delays) {
    
    tmp <- df[df$idx == i, ] %>% 
      mutate(scenario = paste0(scenario, "_", age_elig))
    
    tmp1 <- dampack::calculate_icers(tmp[["cost"]],
                                     tmp[["dalys_avrt"]],
                                     tmp$scenario) %>%
      left_join(.,
                tmp %>%
                  mutate(Delay = case_when(
                    idx == 1 ~ "No delay",
                    TRUE ~ paste0(i - 2, " months")
                  )) %>%
                  select(Strategy = "scenario",
                         age_elig, intervention,
                         Coverage = scen_rate,
                         Delay),
                by = "Strategy") %>%
      mutate(Status = factor(Status,
                             levels = c("ND", "D", "ED")))
    
    if (i == 1) {
      nm <- "No_delay"
    } else {
      nm <- paste0("Month_", i - 2)
    }
    
    out[[nm]] <- tmp1
  }
  out
}


res_summary_distr <- function(nms) {
  
  ret <- NULL
  for (i in nms) {
    
    tmp <- readRDS(paste0("res/", i))$summary %>% 
      ungroup() %>% 
      mutate(min_nmb = (dalys_avrt * wtp_low) - inc_cost,
             max_nmb = (dalys_avrt * wtp_high) - inc_cost,
             scenario = ifelse(str_detect(i, "comb"), "Vacc. + HC", "Vacc. only"))
    
    # tmp$scenario <- 
    
    levels <- unique(tmp$cepi_delay)
    tmp$cepi_delay <- factor(tmp$cepi_delay,
                             levels = levels,
                             labels = c("No delay", "3-mo delay", "6-mo delay",
                                        "9-mo delay", "12-mo delay"))
    tmp$age_elig <- gsub("_", "-", substr(i, 1, 7)) 
    tmp <- tmp[tmp$scen_rate %in% c("0.5%", "2.5%", "5%"), ]
    tmp <- tmp[!is.na(tmp$cepi_delay), ]
    
    ret <- rbind(ret, tmp)
  }
  ret
}


res_table <- function(nms, output) {
  
  res <- res_summary_distr(nms)
  
  if (output == "dalys") {
    
    out <- res %>%
      select(name, age_elig, scenario, scen_rate, cepi_delay, value = dalys_avrt)
    
  } else if (output == "cost") {
    
    out <- res %>%
      select(name, age_elig, scenario, scen_rate, cepi_delay, value = cost) %>% 
      mutate(value = value / 1e3)
    
  } else if (output == "inc_cost") {
    
    out <- res %>%
      select(name, age_elig, scenario, scen_rate, cepi_delay, value = inc_cost) %>% 
      mutate(value = value / 1e3)
    
  } else if (output == "nmb_low") {
    
    out <- res %>%
      select(name, age_elig, scenario, scen_rate, cepi_delay, value = min_nmb) %>% 
      mutate(value = value / 1e3)
    
  } else if (output == "nmb_high") {
    
    out <- res %>%
      select(name, age_elig, scenario, scen_rate, cepi_delay, value = max_nmb) %>% 
      mutate(value = value / 1e3)
  } 
  
  out %>% 
    group_by(age_elig, scenario, scen_rate, cepi_delay) %>% 
    summarise(mean = quantile(value, 0.5),
              lb = quantile(value, 0.025),
              ub = quantile(value, 0.975)) %>% 
    mutate_if(is.numeric, round) %>% 
    mutate(value = paste0(mean, " (", lb, " - ", ub, ")")) %>% 
    select(!c(mean, lb, ub)) %>% 
    pivot_wider(names_from = cepi_delay)
}


make_regression <- function(nms, which) {
  
  df <- res_summary_distr(nms) %>% 
    select(name, age_elig, scenario, scen_rate, cepi_delay, value = one_of(which)) %>% 
    mutate(value = value / 1e3) %>% 
    group_by(age_elig, scenario, scen_rate, cepi_delay) %>% 
    summarise(mean = quantile(value, 0.5), .groups = "keep")
  
  df$scenario <- factor(df$scenario, levels = c("Vacc. only", "Vacc. + HC"))
  
  list(
    delay = lm(mean ~ cepi_delay, data = df),
    rate = lm(mean ~ scen_rate, data = df),
    age = lm(mean ~ age_elig, data = df),
    scen = lm(mean ~ scenario, data = df),
    delay_rate = lm(mean ~ cepi_delay + scen_rate, data = df),
    delay_age = lm(mean ~ cepi_delay + age_elig, data = df),
    delay_scen = lm(mean ~ cepi_delay + scenario, data = df),
    all = lm(mean ~ cepi_delay + age_elig + scen_rate + scenario, data = df)
  )
  
}


make_league_table <- function(x, y) {
  
  x <- do.call("rbind", x)
  x$Delay <- factor(x$Delay, 
                    levels = c("No delay", paste0(c(3, 6, 9, 12), " months")))
  x$Coverage <- factor(x$Coverage,
                       levels = c("0.5%", "2.5%", "5%"))
  
  y <- y %>% 
    ungroup() %>% 
    mutate(Strategy = paste0(scenario, "_", age_elig)) %>% 
    select(!Delay)
  
  x <- x %>% 
    mutate(Status = case_when(
      Status == "D" ~ "Strongly dominated",
      Status == "ED" ~ "Weakly dominated",
      Status == "ND" ~ "Not dominated"),
      
      Status = factor(Status, levels = c("Not dominated",
                                         "Weakly dominated",
                                         "Strongly dominated"))) %>% 
    select(Strategy, Delay, Status) %>% 
    left_join(., y)
  
  x
}


pretty_league_table <- function(x, y) {
  
  y <- y %>% 
    ungroup() %>% 
    mutate(Strategy = paste0(scenario, "_", age_elig)) %>% 
    select(!Delay)
  
  x <- do.call("rbind", x) %>% 
    mutate(Status = case_when(
      Status == "D" ~ "Strongly dominated",
      Status == "ED" ~ "Weakly dominated",
      Status == "ND" ~ "Not dominated"),
      
      Status = factor(Status, levels = c("Not dominated",
                                         "Weakly dominated",
                                         "Strongly dominated")),
      
      Delay = factor(Delay,
                     levels = c("No delay", paste0(c(3, 6, 9, 12), " months"))),
      
      Coverage = factor(Coverage,
                        levels = c("0.5%", "2.5%", "5%"))
      ) %>% 
    filter(Status != "Strongly dominated")
  
  left_join(x, y,
            by = join_by(Strategy, age_elig, intervention, Coverage)) %>% 
    select(Delay, age_elig, intervention, Coverage, 
           Status, total_cost = cost, total_dalys = dalys, 
           Inc_Cost_Fact = inc_cost, Inc_Effect_Fact = dalys_avrt, ICER_Fact = icers,
           Inc_Cost_ED = Inc_Cost, Inc_Effect_ED = Inc_Effect, ICER_ED = ICER,
           scenario) %>% 
    arrange(Delay, Status, total_cost)
}

