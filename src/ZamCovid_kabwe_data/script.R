source("util.R")

# Read in parsed data, as used in Perez-Guzman et. al. 2024
# https://linkinghub.elsevier.com/retrieve/pii/S1201-9712(24)00253-4
# Note that:
# - Serology is weekly
# - Deaths are "ALL DEATHS", not just Covid-19, including health facility and community
# - Historic deaths are monthly, and only from health facilities
data <- readRDS("input_data.rds")
historic_deaths <- readRDS("historic_deaths.rds")

# Mulenga et al. report Kabwe prevalence of 6% in July (all ages) n = 646
# https://doi.org/10.1016/S2214-109X(21)00053-X
data$sero_pos_all <- NA_real_
data$sero_tot_all <- NA_real_
data[data$date == "2020-07-15",
     c("sero_pos_all", "sero_tot_all")] <- c(39, 646)

data <- list(
  data = data,
  historic = historic_deaths)

saveRDS(data, "data_timeseries.rds")
