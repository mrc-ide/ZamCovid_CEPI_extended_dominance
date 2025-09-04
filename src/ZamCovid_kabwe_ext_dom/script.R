source("util.R")

## TODO: Hardcoded WTP values for now
wtp_low <- 57.7
wtp_high <- 1147


## Load extended dominance scenarios
nms <- list.files("res")
scenarios <- purrr::map(nms, function(x) process_sim_results(x))
names(scenarios) <- gsub(".rds", "", nms)


## Make ED result data frames
df_all <- do.call("rbind", scenarios)
df_combined <- df_all[df_all$intervention == "Vacc. + HC", ]
df_vacc <- df_all[df_all$intervention != "Vacc. + HC", ]

res_all <- calculate_ext_dominance(df_all)
res_vacc <- calculate_ext_dominance(df_vacc)
res_comb <- calculate_ext_dominance(df_combined)



## Make league table and PSA
league_table <- pretty_league_table(res_all, df_all)
scenario_pars <- purrr::map(nms, function(x) process_sim_pars(x, league_table))
names(scenario_pars) <- gsub(".rds", "", nms)



## Plot ED results
plot_all <- plot_ext_dom_month(res_all, TRUE)

png("ext_dominance_all.png", units = "in", width = 16, height = 6, res = 300)
plot_all$No_delay | plot_all$Month_3 | plot_all$Month_6 | 
  plot_all$Month_9 | plot_all$Month_12
dev.off()


plot_vacc <- plot_ext_dom_month(res_vacc)

png("ext_dominance_vacc.png", units = "in", width = 16, height = 6, res = 300)
plot_vacc$No_delay | plot_vacc$Month_3 | plot_vacc$Month_6 | 
  plot_vacc$Month_9 | plot_vacc$Month_12
dev.off()


plot_comb <- plot_ext_dom_month(res_comb)

png("ext_dominance_comb.png", units = "in", width = 16, height = 6, res = 300)
plot_comb$No_delay | plot_comb$Month_3 | plot_comb$Month_6 | 
  plot_comb$Month_9 | plot_comb$Month_12
dev.off()



## CEA planes by dominance status

png("cea_plane_dominated.png", units = "in", width = 12, height = 12, res = 300)
plot_cea_plane_non_dom(res_all, df_all)
dev.off()



uncertainty <- plot_uncertainty(scenario_pars)

png("cea_uncertainty.png", units = "in", width = 14, height = 12, res = 300)
uncertainty$cep_ceac
dev.off()


png("cea_incremental_nmb.png", units = "in", width = 16, height = 6, res = 300)
uncertainty$aug_nmb
dev.off()


png("cea_incremental_nmb_facet.png", units = "in", width = 14, height = 12, res = 300)
uncertainty$aug_nmb_facet
dev.off()


## Boxplots of incremental cost and DALYs averted

res_violin <- plot_distributions(nms)


png("violin_nmb_low.png", units = "in", width = 16, height = 8, res = 300)
res_violin$nmb_low
dev.off()

png("violin_nmb_high.png", units = "in", width = 16, height = 8, res = 300)
res_violin$nmb_high
dev.off()

png("violin_dalys.png", units = "in", width = 16, height = 8, res = 300)
res_violin$dalys_avrt
dev.off()

png("violin_inc_cost.png", units = "in", width = 16, height = 8, res = 300)
res_violin$inc_cost
dev.off()

png("violin_cost.png", units = "in", width = 16, height = 8, res = 300)
res_violin$cost
dev.off()




## Export LaTeX result tables
rmarkdown::render("summary_tables.Rmd")


## Regression 

low_nmb <- make_regression(nms, "min_nmb")
high_nmb <- make_regression(nms, "max_nmb")

jtools::export_summs(low_nmb$scen, low_nmb$delay, low_nmb$rate, low_nmb$age, 
                     low_nmb$delay_scen, low_nmb$delay_rate, low_nmb$delay_age, 
                     low_nmb$all,
                     error_format = "[{conf.low}, {conf.high}]",
                     model.names = c(
                       "Intervention", "Delay", "Rate", "Age-eligible",  
                       "Delay + intervention", "Delay + rate", "Delay + age", "All"),
                     to.file = "xlsx",
                     file.name = "regression_nmb_low.xlsx")

jtools::export_summs(high_nmb$scen, high_nmb$delay, high_nmb$rate, high_nmb$age, 
                     high_nmb$delay_scen, high_nmb$delay_rate, high_nmb$delay_age, 
                     high_nmb$all,
                     error_format = "[{conf.low}, {conf.high}]",
                     model.names = c(
                       "Intervention", "Delay", "Rate", "Age-eligible",  
                       "Delay + intervention", "Delay + rate", "Delay + age", "All"),
                     to.file = "xlsx",
                     file.name = "regression_nmb_high.xlsx")
