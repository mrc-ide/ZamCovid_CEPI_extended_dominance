
get_cost_data <- function(location = "Zambia") {
  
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
    filter(year == "2019",
           country == location) %>% 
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
      TRUE ~ country)) %>% 
    filter(country == location)
  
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
      TRUE ~ country)) %>% 
    filter(country == location)
  
  
  life_exp_pop <- left_join(who_life_tab, un_wpp, by = "country") %>%
    left_join(., wb_class, by = "country") %>%
    mutate(income_group = case_when(
      country %in% c("Sao Tome and Principe", "Lao People's Democratic Republic",
                     "Venezuela (Bolivarian Republic of)") ~ "Lower middle income",
      TRUE ~ income_group),
      country_code = case_when(
        country == "Sao Tome and Principe" ~ "STP",
        TRUE ~ country_code)) %>%
    mutate_at(c('pop_tot', 'pop_male', 'pop_female', 'median_age'), as.numeric)# %>% 
  # mutate(sex_ratio = pop_female / pop_male,
  # age_group = gsub(" years", "", age_group))
  
  # life_table <- life_exp_pop %>%
  #   group_by(sex, age_group, income_group) %>%
  #   summarise(life_exp = weighted.mean(life_exp, pop_tot * median_age),
  #             sex_ratio = weighted.mean(sex_ratio, pop_tot * median_age)) %>%
  #   mutate(life_exp = case_when(
  #     sex == "Female" ~ life_exp * sex_ratio,
  #     TRUE ~ life_exp * (1 / sex_ratio))) %>%
  #   group_by(age_group, income_group) %>%
  #   summarise(life_exp = mean(life_exp))
  
  #----
  
  
  ## 2. WHO CHOICE - Hotel-based hospital & outpatient per-patient-day costs ----
  
  # These are in 2021 USD; we'll apply a 1% effective increase, given WB info of
  # 8% inflation and 7% deflation factor from 2021 to 2022
  # https://wdi.worldbank.org/table/4.16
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
    mutate_at(c("value", "mean", "ub", "lb"), ~ . * 1.001) %>% 
    filter(country == location) 
    
  
  health_service_cost <- left_join(un_wpp, who_choice) %>%
    left_join(., wb_class) %>%
    filter(!is.na(value), !is.na(income_group)) %>%
    select(country, income_group, type, level, mean, lb, ub, pop_tot) %>%
    pivot_longer(!c(country, income_group, type, level, pop_tot)) %>%
    group_by(income_group, type, level, name) %>%
    summarise(value = weighted.mean(value, as.numeric(pop_tot)), .groups = "keep")
  
  #----
  
  
  ## 3. IMF GDP per capita ----
  
  imf <- rio::import("data/imf-dm-export.xls") %>%
    janitor::clean_names(.) %>%
    rename(country = gdp_per_capita_current_prices_u_s_dollars_per_capita,
           gdp = x2022) %>%
    select(country, gdp) %>%
    mutate(gdp = as.numeric(gdp)) %>%
    filter(!is.na(country), !is.na(gdp)) %>%
    mutate(country = case_when(
      country == "Bahamas, The" ~ "Bahamas",
      country == "Bolivia" ~ "Bolivia (Plurinational State of)",
      country == "China, People's Republic of" ~ "China",
      country == "Congo, Dem. Rep. of the" ~ "Democratic Republic of the Congo",
      country == "Congo, Republic of" ~ "Congo",
      country == "Czech Republic" ~ "Czechia",
      country == "Gambia, The" ~ "Gambia",
      country == "Hong Kong SAR" ~ "China, Hong Kong SAR",
      country == "Iran" ~ "Iran (Islamic Republic of)",
      country == "Korea, Republic of" ~ "Republic of Korea",
      country == "Kosovo" ~ "Kosovo (under UNSC res. 1244)",
      country == "Kyrgyz Republic" ~ "Kyrgyzstan",
      country == "Lao P.D.R." ~ "Lao People's Democratic Republic",
      country == "Macao SAR" ~ "China, Macao SAR",
      country == "Micronesia, Fed. States of" ~ "Micronesia (Fed. States of)",
      country == "Moldova" ~ "Republic of Moldova",
      country == "Slovak Republic" ~ "Slovakia",
      country == "South Sudan, Republic of" ~ "South Sudan",
      country == "São Tomé and Príncipe" ~ "Sao Tome and Principe",
      country == "Taiwan Province of China" ~ "China, Taiwan Province of China",
      country == "Tanzania" ~ "United Republic of Tanzania",
      country == "Türkiye, Republic of" ~ "Türkiye",
      country == "United States" ~ "United States of America",
      country == "Venezuela" ~ "Venezuela (Bolivarian Republic of)",
      country == "Vietnam" ~ "Viet Nam",
      TRUE ~ country
    )) %>% 
    filter(country == location)
  
  #----
  
  
  ## 4. Summarise above data in one data frame ----
  
  df <- un_wpp %>% 
    select(country, pop_tot, pop_male, pop_female) %>% 
    pivot_longer(!c(country, pop_tot)) %>%
    mutate(sex = str_to_sentence(gsub("pop_", "", name))) %>%
    select(country, sex, pop_tot, pop = value) %>% 
    mutate_at(c("pop", "pop_tot"), as.numeric) %>% 
    left_join(who_life_tab, ., by = c("country", "sex")) %>% 
    group_by(region, country, age_group, pop_tot) %>% 
    summarise(life_exp = weighted.mean(life_exp, pop), .groups = "keep") %>% 
    left_join(., imf) %>% 
    left_join(., who_choice) %>% 
    left_join(., wb_class) %>% 
    select(!c(value, sd, country_code)) %>% 
    rename(cost_mean = mean, cost_lb = lb, cost_ub = ub) %>% 
    filter(!is.na(gdp), !is.na(type), !is.na(cost_mean)) %>% 
    mutate(
      # These names will match contact and population data
      country = case_when(
        country == "Congo" ~ "Republic of the Congo",
        country == "Côte d'Ivoire" ~ "Cote d'Ivoire",
        country == "Democratic Republic of the Congo" ~ "Democratic Republic of Congo",
        country == "United Republic of Tanzania" ~ "Tanzania",
        country == "Bolivia (Plurinational State of)" ~ "Bolivia",
        country == "Saint Lucia" ~ "St. Lucia",
        country == "Saint Vincent and the Grenadines" ~ "St. Vincent and the Grenadines",
        country == "United States of America" ~ "United States",
        country == "Venezuela (Bolivarian Republic of)" ~ "Venezuela",
        country == "Iran (Islamic Republic of)" ~ "Iran",
        country == "Kyrgyzstan" ~ "Kyrgyz Republic",
        country == "Republic of Moldova" ~ "Moldova",
        country == "Russian Federation" ~ "Russia",
        country == "Türkiye" ~ "Turkey",
        country == "Lao People's Democratic Republic" ~ "Lao PDR",
        country == "Micronesia (Fed. States of)" ~ "Micronesia",
        country == "Republic of Korea" ~ "South Korea",
        country == "Viet Nam" ~ "Vietnam",
        TRUE ~ country),
      
      # These age groups will match contact and population data  
      age_group = gsub(" years", "", age_group)) %>% 
    mutate(age_group = gsub(" ", "", age_group)) %>% 
    filter(country == location)
  
  
  df <- rbind(df, 
              df %>% 
                filter(age_group %in% c("<1year", "1-4")) %>% 
                group_by(across(-c(life_exp, age_group))) %>% 
                summarise(life_exp = mean(life_exp), .groups = "keep") %>% 
                mutate(age_group = "0-4", .after = country)) %>% 
    rbind(., 
          df %>% 
            filter(age_group %in% c("75-79", "80-84", "85+")) %>% 
            group_by(across(-c(life_exp, age_group))) %>% 
            summarise(life_exp = mean(life_exp), .groups = "keep") %>% 
            mutate(age_group = "75+", .after = country)) %>% 
    
    filter(!age_group %in% c("<1year", "1-4", "75-79", "80-84", "85+"))
  
  df$age_group <- factor(df$age_group,
                         levels =
                           c(paste(seq(0, 70, 5),
                                   seq(4, 74, 5), sep = "-"), "75+"))
  
  
  #----
  
  
  ## 5. Contact matrix and population age distribution from squire ----
  
  population <- squire::population
  contact_matrix <- squire::contact_matrices
  
  #----
  
  
  ## 5. Disability weights from GBD2019 ----
  gbd <- suppressWarnings(
    rio::import("data/IHME_GBD_2019_DISABILITY_WEIGHTS_Y2020M010D15.xlsx")) %>%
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
  
  
  ## 5. Price of COVID-19 vaccine per dose ----
  
  # Form AMC91 countries in IMF's "nudge" list https://www.google.com/url?sa=t&source=web&rct=j&opi=89978449&url=https://www.imf.org/en/Topics/imf-and-covid19/-/media/Files/Topics/COVID/pandemic/nudge-list-public.ashx&ved=2ahUKEwixg-DmmuyFAxUBXEEAHR19AxIQFnoECAsQAQ&usg=AOvVaw0dHghGKRRBq1vnuMAYCBQ4
  # we will assume Pf COVAX price https://www.unicef.org/supply/media/21046/file/Covid-vaccine-prices-15032024.pdf
  # Dose cost is from 2024, so will apply 3% inflation per year (6% total), 
  # to assume remove discounting to 2022 prices
  # amc91 <- rio::import("data/nudge-list-public.xlsx",
  #                      sheet = "nudge_list")[-c(1:3), ] %>% 
  #   janitor::row_to_names(row_number = 1) %>%
  #   janitor::clean_names(.) %>% 
  #   rename(country = countries_and_areas,
  #          iso3c = iso3) %>% 
  #   filter(amc91 == 1) %>% 
  #   select(iso3c,
  #          covax,
  #          purchased = bilateral_deals,
  #          donated = bilateral_donations) %>% 
  #   mutate(dose_cost = (6.75 / 6) * 1.006) %>% 
  #   # we will assume low / med / high overheads based on cost of dose
  #   mutate(ovhead_low = dose_cost,
  #          ovhead_med = dose_cost * 2,
  #          ovhead_high = 17)
  
  # GAVI reported a cost of US$3.11 per person vaccinated with 2 doses
  # or 3.11 / 2 = US$1.56 per jab-in-arm. However, CARE reports the Zambian
  # government estimated a cost of US$7.30 per jab. The latter will be our 
  # central assumption.
  vacc_cost <- list(
    gavi = 1.56,
    zm_gov = 7.3
  )
  
  # Fu et al 2022 https://onlinelibrary.wiley.com/doi/abs/10.1111/jebm.12525
  # vacc_per_dose <- data.frame(
  #   study =   c("fernandes_2022",      "fernandes_2022",      "fernandes_2022",
  #               "kirwin_2021",         "li_2022",             "lopez_2022",
  #               "lopez_2022",          "lopez_2022",          "lopez_2022",
  #               "morales_zamora_2022", "morales_zamora_2022", "siqueira_2022",
  #               "siqueira_2022",       "siqueira_2022",       "suphanchaimat_2021",
  #               "vaezi_2022",          "vaezi_2022",          "vaezi_2022",
  #               "vaezi_2022",          "vaezi_2022",          "vaezi_2022",
  #               "vaezi_2022",          "xiong_2022",          "debrabant_2021",
  #               "debrabant_2021",      "volodymyrovych_2021", "hagens_2021",
  #               "hagens_2021",         "hagens_2021",         "pearson_2021",
  #               "pearson_2021",        "pearson_2021",        "sharker_2021",
  #               "wang_2021",           "wang_2021",           "wang_2021",
  #               "jiang_2021",          "bartsch_2021",        "bartsch_2021",
  #               "padula_2021",         "bartsch_2021",        "kohli_2021",
  #               "marco_franco_2021",   "orlewska_2022",       "orangi_2022",
  #               "fu_2022",             "sandmann_2021"),
  #   
  #   country = c("Brazil",              "Brazil",              "Brazil",
  #               "Canada",              "United States",       "Spain",
  #               "Spain",               "Spain",               "Spain",
  #               "Colombia",            "Colombia",            "Brazil",
  #               "Brazil",              "Brazil",              "Thailand",
  #               "Iran",                "Iran",                "Iran",
  #               "Iran",                "Iran",                "Iran",
  #               "Iran",                "China",               "Denmark",
  #               "Denmark",             "Ukraine",             "Turkey",
  #               "Turkey",              "Turkey",              "Pakistan",
  #               "Pakistan",            "Pakistan",            "United States",
  #               "China",               "China",               "China",
  #               NA_real_,              "United States",       "United States",
  #               "United States",       "United States",       "United States",
  #               "Italy",               "Poland",              "Kenya",
  #               "China",               "United Kingdom"),
  #   
  #   type =    c("AZ",                  "coronavac",           "janssen",
  #               NA_real_,              NA_real_,              "Pf",
  #               "moderna",             "janssen",             "AZ",
  #               NA_real_,              NA_real_,              "coronavac",
  #               "AZ",                  "Pf",                  NA_real_,
  #               "coronavac",           "bbibp_corv",          "mrna_1273",
  #               "bnt162b2",            "rAd26-S_rAd5-S",      "ChAdOx1-S",
  #               "Ad26COV2S",           NA_real_,              NA_real_,
  #               NA_real_,              NA_real_,              NA_real_,
  #               NA_real_,              NA_real_,              NA_real_,
  #               NA_real_,              NA_real_,              NA_real_,
  #               "moderna",             "Pf",                  "AZ",
  #               NA_real_,              NA_real_,              NA_real_,
  #               NA_real_,              NA_real_,              NA_real_,
  #               NA_real_,              NA_real_,              NA_real_,
  #               NA_real_,              NA_real_),
  #   
  #   currency = c("usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "eur",
  #                "eur",                "eur",                 "eur",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "bhat",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "hkd",                 "dkk",
  #                "dkk",                "uah",                 "usd",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "usd",
  #                "usd",                "usd",                 "usd",
  #                "eur",                "pln",                 "usd",
  #                "usd",                "gbp"),
  #   
  #   cost =    c(3.16,                  10.31,                 10,
  #               40,                    19.50,                 15,
  #               20,                    7,                     3.5,
  #               5,                     10,                    11.2,
  #               3.16,                  12,                    600,
  #               30,                    36,                    37,
  #               19.5,                  10,                    5.5,
  #               10,                    369,                   150,
  #               250,                   504,                   10,
  #               20,                    30,                    3,
  #               6,                     10,                    5.5,
  #               31,                    14,                    5,
  #               16.34,                 22.5,                  62.5,
  #               35,                    42.5,                  35,
  #               30,                    38.05,                 7,
  #               4,                     15)
  # )
  # 
  #----
  
  # Output it all in one list object
  list(country_data = df,
       population = population,
       contact_matrix = contact_matrix,
       disability_weight = gbd,
       vacc_cost = vacc_cost)
         # list(amc91 = amc91,
                           # other = vacc_per_dose))
  
}


traj_to_long <- function(name, tmp, dates) {
  data.frame(
    date = dates,
    state = name,
    mean = colMeans(tmp, na.rm = TRUE),
    lb = matrixStats::colQuantiles(tmp, probs = 0.025, na.rm = TRUE),
    ub = matrixStats::colQuantiles(tmp, probs = 0.975, na.rm = TRUE)
  )
}


make_cost_assumptions <- function(
    pars,                           # Parameters for simulated scenarios
    dat,                            # Economic data from literature
    disability = "mean",            # mean / lb / ub - as per GBD
    treatment_cost = "mean",        # mean / lb / ub - as per WHO-CHOICE
    outpx_level = "health_centre",  # health_centre / primary / secondary
    inpx_level = "secondary",       # primary / secondary / tertiary
    consum_hosp = 1.5, # Assume cost of tx consumables proportional to tx_cost
    consum_outpx = 1, # Assume cost of tx consumables proportional to tx_cost
    vsl_level = "LIC",              # LIC / Africa
    # Assume VSL decreases from 30 years of age onward (vector of length 16)
    vsl_gradient = c(rep(1, 7), rep(0.6, 6), 0.5, 0.4, 0.2),
    participation = 1,  # Proportion of dead that would have had economic participation
    p_death_hosp = 0.2,  # Proportion of deaths treated in hospital
    p_outpx_tx = 0.665, # Proportion of moderate cases treated as outpatients
    p_severe_hosp = 1 # Proportion of severe cases (to R) treated in hospital
    # vacc_cost = "gavi"            # gavi / zm_gov
    # covax_scale = 1,                # Scale cost per dose administered further
    # wtp = 3                         # X-times GDPpc
  ) {
  
  
  ## Disability weights associated with disease states
  disab_mild <- dat$disability_weight[1, disability] * (14 / 365)
  disab_severe <- dat$disability_weight[2, disability] * (21 / 365)
  
  
  ## Cost of hospital and outpatient treatment
  cost_tx <- dat$country_data %>% 
    ungroup() %>% 
    select(type, level, cost_mean, cost_ub, cost_lb) %>% 
    distinct() %>% 
    pivot_longer(!c(type, level), names_to = "treatment_cost") %>% 
    mutate(treatment_cost = gsub("cost_", "", treatment_cost))
  
  cost_hosp_day <- 
    as.numeric(cost_tx[cost_tx$type == "inpatient" &
                         cost_tx$level == inpx_level &
                         cost_tx$treatment_cost == treatment_cost, "value"])
  cost_outpx <- 
    as.numeric(cost_tx[cost_tx$type == "outpatient" &
                         cost_tx$level == outpx_level &
                         cost_tx$treatment_cost == treatment_cost, "value"])
  
  cost_hosp_consum <- cost_hosp_day * consum_hosp
  cost_outpx_consum <- cost_outpx * consum_outpx
  
  
  ## VSL values for LICs and Africa from Saluja et al. BMJ Global Health 2020
  vsl <- c("LIC" = 41756, "Africa" = 204998)
  vsl <- data.frame(age_group = as.factor(c(paste(seq(0, 70, 5),
                                                  seq(4, 74, 5),
                                                  sep = "_"), "75+")),
                    vsl = vsl[[vsl_level]] * vsl_gradient)
  
  
  ## Length of stay
  gamma_H_D <- 1 / pars$gamma_H_D_step
  gamma_H_R <- 1 / pars$gamma_H_R_step
  
  
  ## Cost per vaccine dose administered
  # covax_cost <- dat$vaccine_cost$amc91 %>%
  #   filter(iso3c == "ZMB")
  # dose_cost <- covax_cost$dose_cost
  # 
  vacc_cost <- dat$vacc_cost
  # %>%
  #   select(contains("ovhead")) %>%
  #   pivot_longer(everything(),
  #                names_to = "assumption",
  #                values_to = "cost_per_dose") %>%
  #   mutate(assumption = str_replace(assumption, "ovhead", "covax"),
  #          cost_per_dose = cost_per_dose + dose_cost * covax_scale) %>% 
  #   filter(assumption == vacc_cost)
  
  ## Willingness to pay threshold
  gdp_pc <- unique(dat$country_data$gdp)
  
  list(
    disab_severe = disab_severe,
    disab_mild = disab_mild,
    cost_hosp_day = cost_hosp_day,
    cost_hosp_consum = cost_hosp_consum,
    cost_outpx = cost_outpx,
    cost_outpx_consum = cost_outpx_consum,
    vsl = vsl,
    participation = participation,
    p_death_hosp = p_death_hosp,
    p_severe_hosp = p_severe_hosp,
    p_outpx_tx = p_outpx_tx,
    # gamma_H_R = gamma_H_R,
    # gamma_H_D = gamma_H_D,
    vacc_cost = vacc_cost,
    gdp_pc = gdp_pc
  )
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
    
    # yll_tot <- data.frame(name = par_nms,
    #                       yll = s$state["yll_tot", , length(s$date)])
    # round(colSums(yll[, , length(s$date)])) == round(yll_tot$yll)
     
    cases <- s$state[case_nms, , ]
    dimnames(cases)[[2]] <- par_nms
    
    cases_sev <- s$state[case_nms[1:16], , ]
    cases_mild <- s$state[case_nms[17:32], , ]
     
    dates <- ZamCovid:::numeric_date_as_date(s$date)
    max_date <- length(s$date)
    
  } else {
    
    yll <- x$state[yll_nms, idx, -1L]
    dimnames(yll)[[2]] <- par_nms
    
    # yll_tot <- data.frame(name = par_nms,
    #                       yll = x$state["yll_tot", idx, max(fit_dates)])
    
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
  
  # dalys_traj %>%
  #   select(date, type, dalys) %>%
  #   pivot_wider(names_from = "type", values_from = "dalys") %>%
  #   ggplot(aes(x = date)) +
  #   geom_line(aes(y = mean)) +
  #   geom_ribbon(aes(ymin = lb, ymax = ub), alpha = 0.2)
  # 
  # ggplot(dalys_age_traj, aes(date, dalys)) +
  #   geom_line() +
  #   facet_wrap(~age_group)
  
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
                summarise(outpx_R = mean(outpx_R), .groups = "keep"),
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
  
  # traj %>% 
  #   select(date, type, outpx_cost) %>% 
  #   pivot_wider(names_from = "type", values_from = "outpx_cost") %>% 
  #   ggplot(aes(x = date)) +
  #   geom_line(aes(y = mean)) +
  #   geom_ribbon(aes(ymin = lb, ymax = ub), alpha = 0.2)
  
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
    summarise(hosp_R = sum(value) * hosp_cost, .groups = "keep") %>% 
    left_join(., 
              H_D %>% 
                agg_to_par() %>% 
                rownames_to_column(var = "name") %>% 
                mutate(name = paste0("V", name)) %>% 
                pivot_longer(!name, names_to = "date") %>% 
                group_by(name) %>% 
                summarise(hosp_D = sum(value) * hosp_cost, .groups = "keep"),
              by = "name")
  
  
  age <- apply(H_S, c(1, 3), mean) %>% 
    as.data.frame() %>% 
    rownames_to_column(var = "age_group") %>% 
    mutate(age_group = gsub("H_sev_occup_", "", age_group)) %>% 
    separate_wider_delim(age_group, "_", names = c("age_group", "vacc"),
                         too_few = "align_start") %>% 
    pivot_longer(!c(age_group, vacc), values_to = "hosp_R") %>% 
    group_by(age_group) %>% 
    summarise(hosp_R = sum(hosp_R) * hosp_cost, .groups = "keep") %>% 
    left_join(.,
              apply(H_D, c(1, 3), mean) %>% 
                as.data.frame() %>% 
                rownames_to_column(var = "age_group") %>% 
                mutate(age_group = gsub("H_D_occup_", "", age_group)) %>% 
                separate_wider_delim(age_group, "_", names = c("age_group", "vacc"),
                                     too_few = "align_start") %>% 
                pivot_longer(!c(age_group, vacc), values_to = "hosp_D") %>% 
                group_by(age_group) %>% 
                summarise(hosp_D = sum(hosp_D) * hosp_cost, .groups = "keep"),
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
  
  # traj %>% 
  #   select(date, type, inpx_cost) %>% 
  #   pivot_wider(values_from = "inpx_cost", names_from = "type") %>% 
  #   ggplot(aes(x = date)) +
  #   geom_line(aes(y = mean, col = "Inpx cost")) +
  #   geom_ribbon(aes(ymin = lb, ymax = ub, fill = "Inpx cost"), alpha = 0.2, show.legend = FALSE)
  # 
  
  list(total = tot,
       by_age = age,
       trajectory = traj)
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


get_dalys_scen <- function(scen, factual, fit, he_pars, index) {
  
  dalys <- calculate_dalys(fit, he_pars, index, scen)
  
  outpx_costs <- calculate_outpx_costs(fit, he_pars, index, scen)
  
  inpx_costs <- calculate_inpx_costs(fit, he_pars, index, scen)
  
  vacc_cost <- unlist(he_pars$vacc_cost)

  
  vacc_traj <- data.frame(
    date = ZamCovid:::numeric_date_as_date(scen$date),
    n_vacc = apply(scen$n_vaccinated[, c(1, 3), ], 3, sum)) %>% 
    mutate(gavi = n_vacc * vacc_cost[1],
           zm_gov = n_vacc * vacc_cost[2])
  
  vacc_age <- data.frame(
    age_group = seq(0, 75, 5),
    n_vacc = scen$n_vaccinated[, c(1, 3), length(scen$date)] %>% 
      rowSums()) %>% 
    mutate(gavi = n_vacc * vacc_cost[1],
           zm_gov = n_vacc * vacc_cost[2])
  
  n_vaccinated <- list(
    total = sum(vacc_age$n_vacc),
    age = vacc_age)
  
  
  vacc_cost <- vacc_cost * n_vaccinated$total
  
  list(dalys = dalys,
       outpx_costs = outpx_costs,
       inpx_costs = inpx_costs,
       n_vaccinated = n_vaccinated,
       vacc_cost = vacc_cost,
       vacc_traj = vacc_traj)
}


sens_vacc_assumptions <- function(dat, which, num = FALSE, range = NULL) {
  browser()
  if (which == "cost_hosp_day") {
    if (num) {
      stopifnot(!is.null(range))
      stopifnot(is.vector(range))
      stopifnot(length(range) == 2)
      dat$cost_hosp_day <- dat$cost_hosp_day * range
    }
  }
  dat
  # disability = "mean",            # mean / lb / ub - as per GBD
  # treatment_cost = "mean",        # mean / lb / ub - as per WHO-CHOICE
  # outpx_level = "health_centre",  # health_centre / primary / secondary
  # inpx_level = "secondary",       # primary / secondary / tertiary
  # consum_hosp = 0.7, # Assume cost of tx consumables proportional to tx_cost
  # consum_outpx = 0.6, # Assume cost of tx consumables proportional to tx_cost
  # vsl_level = "LIC",              # LIC / Africa
  # # Assume VSL decreases from 30 years of age onward (vector of length 16)
  # vsl_gradient = c(rep(1, 7), rep(0.6, 6), 0.5, 0.4, 0.2),
  # participation = 1,  # Proportion of dead that would have had economic participation
  # p_death_hosp = 0.2,  # Proportion of deaths treated in hospital
  # p_outpx_tx = 0.2, # Proportion of moderate cases treated as outpatients
  # p_severe_hosp = 1, # Proportion of severe cases (to R) treated in hospital
  # ## Vaccination programme costs, assuming COVAX prices and overheads
  # ## at 1x (low), 2x (med) or 3x (high) the price of the dose 1.25 USD
  # covax = "covax_low",            # covax_low / covax_med / covax_high
  # covax_scale = 1,                # Scale cost per dose administered further
  # wtp = 3                         # X-times GDPpc
  
}



totals_table <- function(res, nm) {
  
  tmp_vacc <- res$cea_vaccination %>% 
    pivot_longer(!c(scenario, name), names_to = "output") %>% 
    group_by(scenario, output) %>% 
    summarise(mean = round(quantile(value, 0.5)),
              lb = round(quantile(value, 0.025)),
              ub = round(quantile(value, 0.975)),
              .groups = "keep") %>% 
    filter(str_detect(output, nm)) %>% 
    vacc_scenario_labels() %>% 
    mutate(Result = paste0(
      prettyNum(mean, big.mark = ",", scientific = FALSE),
      " (", prettyNum(lb, big.mark = ",", scientific = FALSE),
      " to ", prettyNum(ub, big.mark = ",", scientific = FALSE), ")"
    )) %>% 
    ungroup() %>% 
    select(Start = scen_start, Rate = scen_rate, output, Result) %>% 
    pivot_wider(names_from = output, values_from = Result) %>% 
    arrange(Start, Rate)
  
  
  tmp_health <- res$cea_healthcare %>% 
    pivot_longer(!c(scenario, name), names_to = "output") %>% 
    group_by(scenario, output) %>% 
    summarise(mean = round(quantile(value, 0.5)),
              lb = round(quantile(value, 0.025)),
              ub = round(quantile(value, 0.975)),
              .groups = "keep") %>% 
    filter(str_detect(output, nm)) %>% 
    health_scenario_labels() %>% 
    mutate(Result = paste0(
      prettyNum(mean, big.mark = ",", scientific = FALSE),
      " (", prettyNum(lb, big.mark = ",", scientific = FALSE),
      " to ", prettyNum(ub, big.mark = ",", scientific = FALSE), ")"
    )) %>% 
    ungroup() %>% 
    select(Start = scen_start, Rate = scen_rate, output, Result) %>% 
    pivot_wider(names_from = output, values_from = Result) %>% 
    arrange(Start, Rate)
  
  
  rbind(tmp_vacc, tmp_health)
}


totals_factual <- function(factual) {
  
  factual$dalys$dalys %>% 
    left_join(factual$outpx_costs$total %>% 
                mutate(outpx = outpx_D + outpx_R) %>% 
                select(name, outpx),
              by = "name") %>% 
    left_join(factual$inpx_costs$total %>% 
                mutate(inpx = hosp_R + hosp_D) %>% 
                select(name, inpx),
              by = "name") %>% 
    mutate(tot_cost = outpx + inpx) %>% 
    pivot_longer(!name, names_to = "output") %>% 
    group_by(output) %>% 
    summarise(mean = round(quantile(value, 0.5)),
              lb = round(quantile(value, 0.025)),
              ub = round(quantile(value, 0.975)),
              .groups = "keep") %>%
    mutate(Result = paste0(
      prettyNum(mean, big.mark = ",", scientific = FALSE),
      " (", prettyNum(lb, big.mark = ",", scientific = FALSE),
      " to ", prettyNum(ub, big.mark = ",", scientific = FALSE), ")"
    )) %>% 
    ungroup() %>% 
    select(output, Result)
  
  
}



get_cea_scenarios <- function(scens, factual, vacc, vacc_assumption) {
  
  fact <- factual$outpx_costs$total %>% 
    mutate(outpx_tot = outpx_D + outpx_R) %>% 
    select(name, outpx_tot) %>% 
    left_join(.,
              factual$inpx_costs$total %>% 
                mutate(hosp_tot = hosp_D + hosp_R) %>% 
                select(name, hosp_tot), "name") %>% 
    mutate(fact_cost = hosp_tot + outpx_tot) %>% 
    select(name, fact_cost) %>% 
    left_join(factual$dalys$dalys, "name") %>% 
    rename(fact_dalys = dalys) %>% 
    mutate(fact_nmv = fact_cost * fact_dalys)
  
  nms <- names(scens)
  
  res <- NULL
  for (i in nms) {
    
    if (vacc) {
      vacc_cost <- scens[[i]]$vacc_cost[[vacc_assumption]]
    } else {
      vacc_cost <- 0
    }
    
    tmp <- scens[[i]]$outpx_costs$total %>% 
      mutate(outpx_tot = outpx_D + outpx_R) %>% 
      select(name, outpx_tot) %>% 
      left_join(.,
                scens[[i]]$inpx_costs$total %>% 
                  mutate(hosp_tot = hosp_D + hosp_R) %>% 
                  select(name, hosp_tot), "name") %>% 
      mutate(total_cost = hosp_tot + outpx_tot + vacc_cost) %>% 
      select(name, total_cost) %>% 
      left_join(scens[[i]]$dalys$dalys, "name") %>% 
      left_join(fact, "name") %>% 
      mutate(scenario = i,
             inc_cost = total_cost - fact_cost,
             dalys_avrt = fact_dalys - dalys,
             # min_wtp = dalys_avrt * min(wtp),
             # max_wtp = dalys_avrt * max(wtp),
             icers = inc_cost / dalys_avrt,
             min_nmb = (dalys_avrt * min(wtp)) - inc_cost,
             max_nmb = (dalys_avrt * max(wtp)) - inc_cost) %>% 
             # nmv = dalys * total_cost,
             # nmb = (fact_nmv - nmv)) %>% 
      select(scenario, name, dalys, total_cost, dalys_avrt, 
             inc_cost, icers, min_nmb, max_nmb)# min_wtp, max_wtp)
    
    res <- rbind(res, tmp)
  }
  res
}


get_wtp <- function(location = "Zambia",
                    ppp_elasticity = c(1.5, 1, 0.7)) {
  
  
  # Work out WTP as per Woods (Claxton) et al.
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
      TRUE ~ country)) %>% 
    filter(country %in% c("United Kingdom", location))
  
  # Opportunity cost CET from Claxton et al. with VSL approach
  uk_opp_cost_wtp <- 0.39 
  
  wtp <- NULL
  for (i in ppp_elasticity) {
    tmp <- wb_gdp %>% 
      select(!country) %>% 
      pivot_wider(names_from = country_code) %>%  
      mutate(uk_wtp = GBR * uk_opp_cost_wtp,
             ratio = (ZMB / GBR)^i,
             zm_wtp = uk_wtp * ratio)
    wtp <- c(wtp, tmp$zm_wtp)
  }
  wtp
}
