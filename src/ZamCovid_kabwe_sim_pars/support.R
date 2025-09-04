
harmonise_age_groups <- function(df, life = TRUE) {
  
  if (life) {
    df <- rbind(df,
                df %>%
                  filter(age_group %in% c("<1 year", "1-4 years")) %>%
                  summarise(life_exp = mean(life_exp)) %>%
                  mutate(age_group = "0-4", .before = life_exp)) %>%
      rbind(.,
            df %>%
              filter(age_group %in% paste0(c("75-79", "80-84", "85+"), " years")) %>% 
              summarise(life_exp = mean(life_exp)) %>%
              mutate(age_group = "75+", .before = life_exp)) %>% 
      filter(!age_group %in% c("<1 year", 
                               paste0(c("1-4", "75-79", "80-84", "85+"), " years"))) %>% 
      rowwise() %>% 
      mutate(age_group = gsub(" ", "", age_group)) %>% 
      mutate(age_group = gsub("years", "", age_group))
  } 
  
  df$age_group <- factor(df$age_group,
                         levels =
                           c(paste(seq(0, 70, 5),
                                   seq(4, 74, 5), sep = "-"), "75+"))
  df
}



prepare_vaccination_scenarios <- function(dat, scenario, uptake = 0.7,
                                          scale_ifr = c(0.15, 0.30, 0.45)) {
  
  base <- dat$parameters$base
  end_date <- ZamCovid:::numeric_date(base$date)
  
  restart_times <- dat$restart$state$time
  
  weeks <- NULL
  
  if (scenario == "counterfactual") {
    
    ## Create list of weekly date vectors for each countefactual scenario
    
    # Restart objects dates for healthcare capability scenarios
    healthcare_dates <- restart_times[c(3, 4, 6)]
    names(healthcare_dates) <- c("hc_1st_wave", "hc_2nd_wave", "hc_3rd_wave")
    
    # Restart objects dates for vaccination scenarios
    vaccine_start_dates <- restart_times[c(2, 5, 7)]
    names(vaccine_start_dates) <- c("cepi", "high_income", "zambia_real")
    
    restart_dates <- c(vaccine_start_dates, healthcare_dates)
    
    for (i in seq_along(restart_dates)) {
      ds <- ZamCovid:::numeric_date_as_date(restart_dates[i])
      de <- ZamCovid:::numeric_date_as_date(end_date)
      seq_d <- seq.Date(as.Date(ds), as.Date(de), "day")
      weeks[[i]] <- seq_d[lubridate::wday(seq_d, label = TRUE) == "Mon"]
    }
    
    names(weeks) <- names(restart_dates)
    
  } else if (str_detect(scenario, "ext_dominance")) {
    # browser()
    vacc_weekly_quota <- c(0.5, 2.5, 5)
    
    ## Create list of weekly dates for extended dominance scenarios
    ed_start <- ZamCovid:::numeric_date_as_date(restart_times[2])
    ed_end <- as.Date("2021-09-30") # ed_start + 365
    
    dates_vect <- seq.Date(ed_start, ed_end, by = "day")
    all_weeks <- dates_vect[lubridate::wday(dates_vect, label = TRUE) == "Mon"]
    first_week_month <- 
      dates_vect[
        wday(dates_vect, label = TRUE) == "Mon" & day(dates_vect) <= 7]
    
    for (i in seq_along(first_week_month)) {
      nm <- paste0(month(first_week_month[i], label = TRUE), 
                   "_", year(first_week_month[i]))
      ds <- first_week_month[i]
      de <- ZamCovid:::numeric_date_as_date(end_date)
      seq_d <- seq.Date(as.Date(ds), as.Date(de), "day")
      weeks[[nm]] <- seq_d[wday(seq_d, label = TRUE) == "Mon"]
    }
    
  } else if (scenario == "theoretical") {
    
    
  } else {
    stop("Scenario not supported")
  }
  
  
  
  shift_coverage <- function(x) {
    n <- min(which(!is.na(x)))
    x <- c(x[-(seq(n))], rep(NA, n))
    zoo::na.locf(x)
  }
  
  
  if (scenario == "counterfactual") {
    
    ## OWID weekly vaccine rates are in per-100 total population
    N_age <- base$population$n
    N_tot <- sum(N_age)
    
    ## We'll simulate vaccination scenarios based on what was achieved by income
    ## setting vs Zambia (factual). We will shift the schedules, so week one
    ## of data corresponds to the roll-out date of counterfactual simulation.
    schedules_weekly <- read_csv("data/owid-covid-data.csv") %>%
      select(date, name = location, value = total_vaccinations_per_hundred) %>%
      filter(name %in% c("Zambia", "High income", "Lower middle income",
                         "Low income", "Upper middle income")) %>%
      mutate(name = gsub("Zambia", "factual", name)) %>%
      mutate(date = lubridate::floor_date(as.Date(date), "week", week_start = 3),
             name = tolower(gsub(" ", "_", name))) %>%
      group_by(date, name) %>%
      summarise(value = mean(value, na.rm = TRUE) * 0.01, .groups = "keep") %>%
      ungroup() %>%
      pivot_wider() %>%
      filter(date >= as.Date("2021-01-10"), date < as.Date("2022-08-01")) %>%
      mutate(week_number = row_number(), .before = date) %>%
      select(!date) %>%
      mutate(across(!week_number, shift_coverage)) %>%
      filter(week_number <= length(weeks$cepi)) %>%
      pivot_longer(!week_number) %>%
      group_by(name) %>%
      mutate(value = c(diff(value), 0)) %>%
      pivot_wider()
    
  } else if (str_detect(scenario, "ext_dominance")) {
    
    ## OWID weekly vaccine rates are in per-100 total population
    N_age <- base$population$n
    N_tot <- sum(N_age)
    
  } else if (scenario == "theoretical") {
    
    browser()
    
    N_age <- base$population$n
    N_tot <- sum(N_age)
  }
  
  
  
  ## We assume:
  # People aged 12+ can get vaccinated
  # A 70% uptake amongst eligible
  # Age-decreasing prioritisation
  # A 2-dose course for full vaccination effect
  # A 12-week gap between doses
  vaccine_eligibility_min_age <- 12
  age_priority <- list(16, 15, 14, 13, 12, 11, 10:9, 8:7, 6:1)
  days_between_doses <- 7 * 12
  
  uptake_by_age <- list(
    ed_12_plus = c(rep(0, 2),        # no vaccination in <12
                   (3 / 5) * uptake, 
                   rep(uptake, 13)),
    
    ed_20_plus = c(rep(0, 4),        # no vaccination in <20
                   rep(uptake, 12)),
    
    ed_30_plus = c(rep(0, 6),        # no vaccination in <30
                   rep(uptake, 10)),
    
    ed_40_plus = c(rep(0, 8),        # no vaccination in <40
                   rep(uptake, 8)),
    
    ed_50_plus = c(rep(0, 10),        # no vaccination in <50
                   rep(uptake, 6)),
    
    ed_65_plus = c(rep(0, 13),        # no vaccination in <65
                   rep(uptake, 3))
  )
  
  
  
  scenarios <- NULL
  
  if (scenario == "counterfactual") {
    
    for (i in seq_along(weeks)) {
      
      nm <- names(weeks)[i]
      start_date <- min(weeks[[i]])
      
      
      ret <- NULL
      if (nm %in% c("cepi", "high_income", "zambia_real")) {
        for (j in colnames(schedules_weekly)[-1L]) {
          
          # Vaccine scenario dates correspond to restart indexes 1, 4, 6
          st_index <- ifelse(i == 1, i, i * 2) + 1
          nm1 <- paste(nm, j, sep = "_")
          
          times <- seq(1, length(weeks[[i]]))
          values <- round(c(data.frame(schedules_weekly[, j]))[[1]] * N_tot)
          
          scenarios[[nm1]] <- list(doses = values,
                                   uptake_by_age = uptake_by_age$ed_12_plus,
                                   age_priority = age_priority,
                                   days_between_doses = days_between_doses,
                                   start_date = ZamCovid:::numeric_date(start_date),
                                   st_index = st_index,
                                   beta_index = i,
                                   n_days = as.integer(max(weeks[[i]]) - min(weeks[[i]])))
        }
        
      } else {
        
        for (j in scale_ifr) {
          
          # Healthcare scenario dates correspond to restart indexes 2, 3, 5
          st_index <- ifelse(i == 4, i - 1, i * 2 - 6)

          nm1 <- if (j == scale_ifr[1]) {
            paste(nm, "pessimistic", sep = "_")
          } else if (j == scale_ifr[2]) {
            paste(nm, "central", sep = "_")
          } else if (j == scale_ifr[3]) {
            paste(nm, "optimistic", sep = "_")
          }
          
          scenarios[[nm1]] <- list(start_date = ZamCovid:::numeric_date(start_date),
                                   st_index = st_index,
                                   beta_index = i,
                                   n_days = as.integer(max(weeks[[i]]) - min(weeks[[i]])),
                                   scale_ifr = j)
        }
      }
    }
    
  } else if (str_detect(scenario, "ext_dominance")) {
    # browser()
    
    # if (str_detect(scenario, "comb")) {
    weeks <- weeks[c(1, c(3, 6, 9, 12) + 1)] # No delay from 100-day mission and 
                                             # 3, 6, 9, 12-mo delay
    # }
    
    for (i in seq_along(weeks)) {        # per monthly delay from 100d mission
      
      for (j in vacc_weekly_quota) {       # per weekly vaccine quota % of pop
        
        nm <- paste0(scenario, "_", names(weeks)[i])
        nm <- paste0(nm, "_rate_", gsub("\\.", "_", j))
        
        start_date <- min(all_weeks)
        
        add_weeks <- all_weeks[all_weeks < min(weeks[[i]])]
        values <- c(rep(0, length(add_weeks)), 
                    rep(j / 100, length(weeks[[i]])))
        values <- round(values * N_tot)
        tmp_weeks <- c(add_weeks, weeks[[i]])
        
        scenarios[[nm]] <- 
          list(start_date = ZamCovid:::numeric_date(start_date),
               doses = values,
               uptake_by_age = uptake_by_age[[min_age_vacc]],
               age_priority = age_priority,
               days_between_doses = days_between_doses,
               st_index = 2L, # all ED scenarios will use 2020-04-20 restart
               beta_index = 2L,
               n_days = as.integer(max(tmp_weeks) - min(tmp_weeks)))
        
        if (str_detect(scenario, "comb")) {
          scenarios[[nm]]$scale_ifr <- 0.3
        }
      }
    }
  } else if (scenario == "theoretical") {
    
    browser()
  }
  
  rt_scenarios <- read_csv("data/rt_scenarios.csv")
  rt_scenarios$date <- NULL
  
  list(scenarios = scenarios,
       end_date = end_date,
       rt_scenarios = rt_scenarios)
  
}



get_cost_data <- function(scenario, location, ppp_elasticity) {
  
  
  ## 1. We'll get a life table by age and income from UN, WHO and WB data ----
  
  # UN's World Population Prospects
  # We're only interested in the population by sex and country in 2019 to use
  # as weights to aggregate life expectancy by income setting
  
  un_wpp <- suppressMessages(
    rio::import("data/WPP2022_GEN_F01_DEMOGRAPHIC_INDICATORS_REV1.xlsx",
                sheet = "Estimates")[-c(1:11), ]) %>%
    janitor::row_to_names(row_number = 1) %>%
    janitor::clean_names(.) %>%
    select(country = "region_subregion_country_or_area",
           pop_tot = "total_population_as_of_1_july_thousands",
           pop_male = "male_population_as_of_1_july_thousands",
           pop_female = "female_population_as_of_1_july_thousands",
           median_age = "median_age_as_of_1_july_years",
           year) %>% 
    filter(year == "2019") %>% 
    select(!year)
  
  ## WHO's life expectancy table by country
  # Again, only interested in 2019 (latest update) to calculate YLL
  who_life_tab <- rio::import("data/who_life_table_country.csv") %>%
    janitor::clean_names(.) %>%
    filter(indicator == "ex - expectation of life at age x") %>%
    filter(period == 2019) %>%
    select(region = "parent_location",
           country = "location",
           sex = "dim1",
           age_group = "dim2",
           life_exp = "fact_value_numeric") %>%
    mutate(country = case_when(
      country == "The former Yugoslav Republic of Macedonia" ~ "North Macedonia",
      country == "United Kingdom of Great Britain and Northern Ireland" ~ "United Kingdom",
      country == "Democratic People's Republic of Korea" ~ "Dem. People's Republic of Korea",
      country == "Micronesia (Federated States of)" ~ "Micronesia (Fed. States of)",
      country == "Côte d’Ivoire" ~ "Côte d'Ivoire",
      TRUE ~ country))
  
  ## World Bank's classification of countries by income
  wb_class <- rio::import("data/world_bank_class.xlsx") %>%
    select(country = "Economy",
           country_code = "Code",
           income_group = "Income group") %>%
    mutate(country = case_when(
      country == "Bahamas, The" ~ "Bahamas",
      country == "Venezuela, RB" ~ "Venezuela (Bolivarian Republic of)",
      country == "Moldova" ~ "Republic of Moldova",
      country == "Congo, Dem. Rep." ~ "Democratic Republic of the Congo",
      country == "Congo, Rep." ~ "Congo",
      country == "Gambia, The" ~ "Gambia",
      country == "Côte d’Ivoire" ~ "Côte d'Ivoire",
      country == "Lao PRD" ~ "Lao People's Democratic Republic",
      country == "Korea, Dem. People's Rep." ~ "Dem. People's Republic of Korea",
      country == "Korea, Rep." ~ "Republic of Korea",
      country == "Kyrgyz Republic" ~ "Kyrgyzstan",
      country == "Iran, Islamic Rep." ~ "Iran (Islamic Republic of)",
      country == "Vietnam" ~ "Viet Nam",
      country == "St. Vincent and the Grenadines" ~ "Saint Vincent and the Grenadines",
      country == "Yemen, Rep." ~ "Yemen",
      country == "Egypt, Arab Rep." ~ "Egypt",
      country == "Tanzania" ~ "United Republic of Tanzania",
      country == "Micronesia, Fed. Sts." ~ "Micronesia (Fed. States of)",
      country == "Bolivia" ~ "Bolivia (Plurinational State of)",
      country == "United States" ~ "United States of America",
      country == "St. Lucia" ~ "Saint Lucia",
      country == "Slovak Republic" ~ "Slovakia",
      TRUE ~ country))
  
  
  life_exp_pop <- left_join(who_life_tab, un_wpp, by = "country")
    
    
  if (scenario %in% c("counterfactual", "ext_dominance", "ext_dominance_comb")) {
    
    life_table <- life_exp_pop %>%
      filter(country == location) %>% 
      mutate_at(c('pop_tot', 'pop_male', 'pop_female', 'median_age'), as.numeric) %>% 
      select(sex, age_group, life_exp, pop_female, pop_male, pop_tot) %>% 
      pivot_wider(names_from = sex, values_from = life_exp) %>% 
      janitor::clean_names() %>% 
      mutate(life_exp = (female * pop_female + male * pop_male) / pop_tot) %>% 
      select(age_group, life_exp) %>% 
      harmonise_age_groups()
    
  } else if (scenario == "theoretical") {
    
    life_table <- life_exp_pop %>%
      left_join(., wb_class, by = "country") %>% 
      mutate(income_group = case_when(
        country %in% c("Sao Tome and Principe", "Lao People's Democratic Republic",
                       "Venezuela (Bolivarian Republic of)") ~ "Lower middle income",
        TRUE ~ income_group),
        country_code = case_when(
          country == "Sao Tome and Principe" ~ "STP",
          TRUE ~ country_code)) %>%
      select(country, sex, age_group, income_group, 
             life_exp, pop_tot, pop_female, pop_male, median_age) %>% 
      mutate_at(c('pop_tot', 'pop_male', 'pop_female', 'median_age'), as.numeric) %>% 
      # group_by(sex, age_group, income_group) %>% 
      pivot_wider(names_from = sex, values_from = life_exp) %>% 
      clean_names() %>% 
      mutate(weight = pop_tot * median_age,
             life_exp = (female * pop_female + male * pop_male) / pop_tot) %>% 
      select(age_group, income_group, life_exp, weight) %>% 
      group_by(age_group, income_group) %>% 
      summarise(life_exp = weighted.mean(life_exp, weight)) %>% 
      ungroup() %>% 
      pivot_wider(names_from = income_group, values_from = life_exp) %>% 
      clean_names()
    
    life_table <- life_table[, c("age_group", location)]
    colnames(life_table)[2] <- "life_exp"
    
    life_table <- harmonise_age_groups(life_table)
  }
  
  #----
  
  
  ## 2. WHO CHOICE - Hotel-based hospital & outpatient per-patient-day costs ----
  
  # These are in 2021 USD; we'll apply a 1% effective increase, given WB info of
  # 8% inflation and 7% deflation factor from 2021 to 2022 as per this link
  # https://wdi.worldbank.org/table/4.16
  # For counterfactual, though, we need to account for a 3% discounting that 
  # would have applied between 2020 to 2021
  who_choice <- rio::import("data/who_choice.csv") %>%
    mutate(country = case_when(
      country == "Cabo Verde Republic of" ~ "Cabo Verde",
      country == "C?te d'Ivoire" ~ "Côte d'Ivoire",
      country == "Democratic People's Republic of Korea" ~ "Dem. People's Republic of Korea",
      country == "Turkey" ~ "Türkiye",
      country == "Czech Republic" ~ "Czechia",
      country == "The former Yugoslav Republic of Macedonia" ~ "North Macedonia",
      country == "Bolivia Plurinational States ofÊ" ~ "Bolivia (Plurinational State of)",
      country == "Micronesia (Federated States of)" ~ "Micronesia (Fed. States of)",
      TRUE ~ country)) %>% 
    # mutate_at(c("value", "mean", "ub", "lb"), ~ . * 1.001) %>% 
    mutate_at(c("value", "mean", "ub", "lb"), ~ . * 1.003)
  
  if (scenario %in% c("counterfactual", "ext_dominance", "ext_dominance_comb")) {
    
    health_service_cost <- who_choice %>% 
      filter(country == location) %>% 
      select(level, type, mean, lb, ub) %>% 
      pivot_longer(!c(level, type))
    
  } else if (scenario == "theoretical") {
    
    health_service_cost <- left_join(un_wpp, who_choice) %>% 
      left_join(wb_class) %>% 
      filter(!is.na(value), !is.na(income_group)) %>% 
      select(country, income_group, type, level, mean, lb, ub, pop_tot) %>% 
      pivot_longer(!c(country, income_group, type, level, pop_tot)) %>% 
      group_by(income_group, type, level, name) %>% 
      summarise(value = weighted.mean(value, as.numeric(pop_tot))) %>% 
      ungroup() %>% 
      mutate(income_group = tolower(gsub(" ", "_", income_group))) %>% 
      filter(income_group == location) %>% 
      select(level, type, name, value)
  }
    
  #----
  
  
  ## 3. World Bank GDP per capita ----
  
  # https://data.worldbank.org/indicator/NY.GDP.PCAP.CD
  wb_gdp <- rio::import("data/API_NY.GDP.PCAP.CD_DS2_en_csv_v2_31681.csv") %>% 
    row_to_names(1) %>% 
    clean_names() %>% 
    select(country = country_name,
           country_code,
           starts_with("x")) %>% 
    pivot_longer(!c(country, country_code), names_to = "year") %>% 
    mutate(year = as.numeric(gsub("x", "", year))) %>% 
    filter(year %in% c(2020)) %>% 
    mutate(country = case_when(
      country == "Bahamas, The" ~ "Bahamas",
      country == "Venezuela, RB" ~ "Venezuela (Bolivarian Republic of)",
      country == "Moldova" ~ "Republic of Moldova",
      country == "Congo, Dem. Rep." ~ "Democratic Republic of the Congo",
      country == "Congo, Rep." ~ "Congo",
      country == "Gambia, The" ~ "Gambia",
      country == "Côte d’Ivoire" ~ "Côte d'Ivoire",
      country == "Lao PRD" ~ "Lao People's Democratic Republic",
      country == "Korea, Dem. People's Rep." ~ "Dem. People's Republic of Korea",
      country == "Korea, Rep." ~ "Republic of Korea",
      country == "Kyrgyz Republic" ~ "Kyrgyzstan",
      country == "Iran, Islamic Rep." ~ "Iran (Islamic Republic of)",
      country == "Vietnam" ~ "Viet Nam",
      country == "St. Vincent and the Grenadines" ~ "Saint Vincent and the Grenadines",
      country == "Yemen, Rep." ~ "Yemen",
      country == "Egypt, Arab Rep." ~ "Egypt",
      country == "Tanzania" ~ "United Republic of Tanzania",
      country == "Micronesia, Fed. Sts." ~ "Micronesia (Fed. States of)",
      country == "Bolivia" ~ "Bolivia (Plurinational State of)",
      country == "United States" ~ "United States of America",
      country == "St. Lucia" ~ "Saint Lucia",
      country == "Slovak Republic" ~ "Slovakia",
      TRUE ~ country))
  
  
  if (scenario %in% c("counterfactual", "ext_dominance", "ext_dominance_comb")) {
    
    wtp <- wb_gdp %>%
      filter(country %in% c("United Kingdom", location)) %>% 
      get_wtp(., location, ppp_elasticity)
    
  } else if (scenario == "theoretical") {
    
    wtp <- wb_gdp %>%
      filter(country %in% c("United Kingdom", 
                            str_to_sentence(gsub("_", " ", location)))) %>% 
      get_wtp(., location, ppp_elasticity)
  }
  
  
  #----
  
  
  ## 4. Contact matrix and population age distribution from squire ----
  
  if (scenario %in% c("counterfactual", "ext_dominance", "ext_dominance_comb")) {
    
    population <- NULL
    contact_matrix <- NULL
    
  } else if (scenario == "theoretical") {
    
    population <- squire::population %>%
      left_join(un_wpp, "country") %>% 
      left_join(wb_class, "country") %>% 
      select(income_group, age_group, n, pop_tot, matrix) %>% 
      filter(!is.na(income_group), !is.na(pop_tot)) %>% 
      group_by(income_group, age_group) %>% 
      summarise(n = weighted.mean(n, as.numeric(pop_tot)),
                matrix = round(weighted.mean(matrix, as.numeric(pop_tot))),
                .groups = "keep") %>% 
      ungroup() %>% 
      mutate(income_group = tolower(gsub(" ", "_", income_group))) %>% 
      filter(income_group == location)
    
    i <- unique(population$matrix)
    contact_matrix <- squire::contact_matrices[[i]]
    
    population <- population %>% 
      select(!c(income_group, matrix))
    
    population <- rbind(population,
          population %>% 
            ungroup() %>% 
            filter(age_group %in% c("75-79", "80+")) %>% 
            summarise(n = sum(n)) %>% 
            mutate(age_group = "75+", .before = n)) %>% 
      filter(!age_group %in% c("75-79", "80+")) %>% 
      harmonise_age_groups(life = FALSE)
    
    population$n <- population$n / sum(population$n)
    
  }
  
  
  #----
  
  
  ## 5. Disability weights from GBD2019 ----
  
  gbd <- suppressMessages(suppressWarnings(
    rio::import("data/IHME_GBD_2019_DISABILITY_WEIGHTS_Y2020M010D15.xlsx"))) %>%
    janitor::row_to_names(row_number = 1) %>%
    janitor::clean_names() %>%
    filter(str_detect(sequela, "lower respir"),
           str_detect(health_state_name, "Infectious disease, acute episode")) %>%
    select(state = "health_state_name", disability_weight) %>%
    mutate(state = gsub("Infectious disease, acute episode, ", "", state),
           mean = as.numeric(str_sub(disability_weight, 1, 5)),
           range = sub("\\).*", "", sub(".*\\(", "", disability_weight))) %>%
    mutate(ub = as.numeric(sub(".*\\-", "", range)),
           lb = as.numeric(sub("\\-.*", "", range))) %>%
    select(state, mean, lb, ub)
  
  # ----
  
  
  ## 6. Price of COVID-19 vaccine per dose ----
  
  # GAVI reported a cost of US$3.11 per person vaccinated with 2 doses
  # or 3.11 / 2 = US$1.56 per jab-in-arm. However, CARE reports the Zambian
  # government estimated a cost of US$7.30 per jab. The latter will be our 
  # central assumption.
  vacc_cost <- list(gavi = 1.56, zm_gov = 7.3)
  
  if (scenario %in% c("counterfactual", "ext_dominance", "ext_dominance_comb")) {
    
    vacc_cost <- vacc_cost[["zm_gov"]]
    
  } else if (scenario == "theoretical") {
    
    if (location == "high_income") {
      
      # Fu et al 2022 https://onlinelibrary.wiley.com/doi/abs/10.1111/jebm.12525
      # Conducted a SR of per-dose costs for several MICs and HICs
      vacc_cost <- rio::import("data/cost_per_cose_fu_2022.csv") %>%
        mutate(country = case_when(
          country == "United States" ~ "United States of America",
          country == "Iran" ~ "Iran (Islamic Republic of)",
          country == "Turkey" ~ "Türkiye",
          TRUE ~ country)) %>% 
        filter(currency == "usd", !is.na(country)) %>% 
        select(country, cost) %>% 
        left_join(wb_class, "country") %>% 
        filter(income_group == "High income")
      
      vacc_cost <- quantile(vacc_cost$cost, c(0.5, 0.025, 0.975))
      
    } else if (location == "low_income") {
      
      # Assume a range between GAVI's and ZMgov's 
      vacc_cost <- unlist(vacc_cost)
    }
    
  }
  
  
  #----
  
  
  # Output economic evaluation data
  
  list(wtp = wtp,
       population = population,
       contact_matrix = contact_matrix,
       disability_weight = gbd,
       vacc_cost = vacc_cost,
       life_table = life_table,
       health_service_cost = health_service_cost
  )
  
}



make_cost_assumptions <- function(
    pars,                           # Fit parameters
    econ,                           # Economic data
    disability = "mean",            # Use mean / lb / ub - fro GBD
    treatment_cost = "mean",        # Use mean / lb / ub - from WHO-CHOICE
    outpx_level = "health_centre",  # health_centre / primary / secondary
    inpx_level = "secondary",       # primary / secondary / tertiary
    consum_hosp = 1,                # Cost ratio of consumables to bed-day
    consum_outpx = 1,               # Cost ratio of consumables to facility
    p_death_hosp = 1,               # Proportion of deaths treated in hospital
    p_outpx_tx = 1.                 # Proportion of cases treated as outpatient
  ) {
  
  
  ## Disability weights associated with disease states
  disab_mild <- econ$disability_weight[1, disability] * (14 / 365)
  disab_severe <- econ$disability_weight[2, disability] * (21 / 365)
  
  
  ## Cost of hospital and outpatient treatment
  cost_tx <- econ$health_service_cost
  
  cost_outpx <- as.numeric(cost_tx %>% 
                             filter(level == outpx_level,
                                    type == "outpatient",
                                    name == treatment_cost) %>% 
                             select(value))
  
  cost_hosp_day <- as.numeric(cost_tx %>% 
                                filter(level == inpx_level,
                                       type == "inpatient",
                                       name == treatment_cost) %>% 
                                select(value))
  
  cost_hosp_consum <- cost_hosp_day * consum_hosp
  cost_outpx_consum <- cost_outpx * consum_outpx
  
  
  
  ## Length of stay
  gammas <- pars$progression_data
  gamma_H_D <- gammas[gammas$parameter == "gamma_H_D", 2]
  gamma_H_sev <- gammas[gammas$parameter == "gamma_H_sev", 2]
  
  
  ## Cost per vaccine dose administered
  vacc_cost <- econ$vacc_cost
  
  
  ## Population and contact matrix
  population <- econ$population
  contact_matrix <- econ$contact_matrix
  
  list(
    population = population,
    contact_matrix = contact_matrix,
    wtp = econ$wtp,
    
    vacc_cost = vacc_cost,
    cost_hosp_day = cost_hosp_day,
    cost_hosp_consum = cost_hosp_consum,
    cost_outpx = cost_outpx,
    cost_outpx_consum = cost_outpx_consum,
    
    disab_severe = disab_severe,
    disab_mild = disab_mild,
    p_death_hosp = p_death_hosp,
    p_outpx_tx = p_outpx_tx,
    gamma_H_sev = gamma_H_sev,
    gamma_H_D = gamma_H_D
  )
}



get_wtp <- function(x, location, ppp_elasticity) {
  
  # UK's opportunity cost-based CET from Woods et al. with VSL approach
  uk_opp_cost_wtp <- 0.39 
  
  wtp <- NULL
  for (i in ppp_elasticity) {
    tmp <- x %>%
      select(!c(year, country_code)) %>% 
      mutate(country = ifelse(country == "United Kingdom", "reference", "target")) %>% 
      pivot_wider(names_from = country) %>% 
      mutate(uk_wtp = reference * uk_opp_cost_wtp,
             ratio = (target / reference)^i,
             wtp = uk_wtp * ratio,
             value = ifelse(i == min(ppp_elasticity), "high_wtp", "low_wtp"))
    wtp <- rbind(wtp, tmp)
  }
  wtp
}
