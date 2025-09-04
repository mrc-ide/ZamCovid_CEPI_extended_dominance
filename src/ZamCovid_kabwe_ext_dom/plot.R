plot_distributions <- function (nms) {
  
  res <- res_summary_distr(nms)
  
  
  nmb_low <- ggplot(res, aes(cepi_delay, min_nmb / 1e3)) +
    geom_hline(yintercept = 0, col = "grey") +
    geom_violin(aes(fill = scenario), alpha = 0.7, col = "grey40",
                draw_quantiles = 0.5) +
    scale_y_continuous(expand = c(0, 0),
                       labels = scales::dollar_format()) +
    labs(x = "", y = "Net-monetary benefit (2022-USD x1,000)") +
    facet_grid(cols = vars(scen_rate), rows = vars(age_elig)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.7),
          legend.title = element_blank())
  
  nmb_high <- ggplot(res, aes(cepi_delay, max_nmb / 1e3)) +
    geom_hline(yintercept = 0, col = "grey") +
    geom_violin(aes(fill = scenario), alpha = 0.7, col = "grey40",
                draw_quantiles = 0.5) +
    scale_y_continuous(expand = c(0, 0),
                       labels = scales::dollar_format()) +
    labs(x = "", y = "Net-monetary benefit (2022-USD x1,000)") +
    facet_grid(cols = vars(scen_rate), rows = vars(age_elig)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.7),
          legend.title = element_blank())
  
  inc_cost <- ggplot(res, aes(cepi_delay, inc_cost / 1e3)) +
    geom_hline(yintercept = 0, col = "grey") +
    # geom_boxplot(aes(cepi_delay, inc_cost / 1e3, col = scenario)) +
    geom_violin(aes(fill = scenario), alpha = 0.7, col = "grey40",
                draw_quantiles = 0.5) +
    scale_y_continuous(expand = c(0, 0),
                       labels = scales::dollar_format()) +
    labs(x = "", y = "Incremental cost (2022-USD x1,000)") +
    facet_grid(cols = vars(scen_rate), rows = vars(age_elig)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.7),
          legend.title = element_blank())
  
  
  
  cost <- ggplot(res, aes(cepi_delay, cost / 1e3)) +
    geom_hline(yintercept = 0, col = "grey") +
    geom_violin(aes(fill = scenario), alpha = 0.7, col = "grey40",
                draw_quantiles = 0.5) +
    scale_y_continuous(expand = c(0, 0),
                       labels = scales::dollar_format()) +
    labs(x = "", y = "Total cost to health system (2022-USD x1,000)") +
    facet_grid(cols = vars(scen_rate), rows = vars(age_elig)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.7),
          legend.title = element_blank())
  
  
  
  dalys_avrt <- ggplot(res, aes(cepi_delay, dalys_avrt / 1e3)) +
    geom_hline(yintercept = 0, col = "grey") +
    # geom_boxplot(aes(cepi_delay, dalys_avrt / 1e3, col = scenario)) +
    geom_violin(aes(fill = scenario), alpha = 0.7, col = "grey40",
                draw_quantiles = 0.5) +
    scale_y_continuous(expand = c(0, 0)) +
    labs(x = "", y = "Dalys averted x1,000") +
    facet_grid(cols = vars(scen_rate), rows = vars(age_elig)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.7),
          legend.title = element_blank())
  
  
  list(inc_cost = inc_cost,
       cost = cost,
       dalys_avrt = dalys_avrt,
       nmb_low = nmb_low,
       nmb_high = nmb_high)
}


plot_ext_dom_month <- function(res, plot_all = FALSE,
                               ymax = NULL, ymin = NULL, xmax = NULL, xmin = NULL,
                               y_scale = NULL, xlab = TRUE, ylab = TRUE,
                               leg = FALSE) {
  
  y_scale <- ifelse(is.null(y_scale), 1e3, y_scale)
  ymax <- ifelse(is.null(ymax), 3500, ymax)
  ymin <- ifelse(is.null(ymin), -500, ymin)
  xmax <- ifelse(is.null(xmax), 30, xmax)
  xmin <- ifelse(is.null(xmin), 0, xmin)
  
  keep <- list()
  for (i in names(res)) {
    
    tmp <- res[[i]] %>% 
      select(Status, age_elig, intervention, Effect, Cost, Coverage)
    
    if (i == "No_delay") {
      ylab <- TRUE
      nm <- gsub("_", " ", i)
      
    } else {
      
      ylab <- FALSE
      if (i == "Month_12") {
        leg <- TRUE
      } else {
        leg <- FALSE
      }
      
      nm <- as.numeric(str_split(i, "_")[[1]][2])
      nm <- paste0(nm, "-mo post 100th-day")
    }
    
    keep[[i]] <- 
      make_plot(tmp, nm, y_scale, ymax, ymin, xmax, xmin, leg, xlab, ylab, plot_all)
    
  }
  
  keep
}

make_plot <- function(x, nm, y_scale, ymax, ymin, xmax, xmin, leg, xlab, ylab, plot_all) {
  
  nd <- x[x$Status == "ND", ]
  values <- paletteer_dynamic("cartography::multi.pal", 
                              length(unique(x$age_elig)) + 2)
  
  if (xlab) {
    xlab <- "DALYs averted (x 1,000)"
  } else {
    xlab <- ""
  }
  
  if (ylab) {
    ylab <- "Total costs to the health system (2020 USD x 1,000)"
  } else {
    ylab <- ""
  }
  
  
  
  p <- ggplot(x, aes(Effect / 1e3, Cost / y_scale)) +
    geom_vline(xintercept = 0, linetype = 3) +
    geom_hline(yintercept = 0, linetype = 3) +
    geom_path(data = nd, aes(col = "Efficient Frontier"),
              linetype = 2, size = 0.5) 
    # geom_abline(intercept = 0, slope = wtp_low, linetype = 2,
    #             col = "blue4") +
    # annotate("text", x = 26.5, y = 1250, size = 2.6, label = "Low WTP") +
    # geom_abline(intercept = 0, slope = wtp_high, linetype = 2,
    #             col = "blue4") +
    # annotate("text", x = 9, y = 3500, size = 2.6, label = "High WTP")
    
  
  if (plot_all) {
    p <- p +
      geom_point(aes(col = age_elig, alpha = Coverage, 
                     shape = intervention), size = 5) +
      scale_shape_manual(name = "Intervention", values = 16:18)
  } else {
    p <- p +
      geom_point(aes(col = age_elig, alpha = Coverage), size = 5)
  }
  
  p <- p +
    scale_x_continuous(limits = c(xmin, xmax)) +
    scale_y_continuous(limits = c(ymin, ymax),
                       labels = scales::dollar_format()) +
    scale_size_manual(values = c(3, 4.5, 7)) +
    scale_alpha_manual(values = c(0.2, 0.5, 1)) +
    scale_color_manual(name = "Target population",
                       values = values) +
    labs(x = xlab, y = ylab, title = nm) +
    theme_minimal()
  
  
  if (leg) {
    p <- p +
      theme(legend.position = "right")
  } else {
    p <- p +
      theme(legend.position = "none")
  }
  p
}



plot_cea_plane_non_dom <- function(x, y) {
  
  
  x <- make_league_table(x, y)
  
  values <- paletteer_dynamic("cartography::multi.pal", 
                              length(unique(x$age_elig)) + 2)
  xlab <- "DALYs averted (x 1,000)"
  ylab <- "Incremental costs (2020 USD x 1,000)"
  
  
  
  ggplot(x, aes(dalys_avrt / 1e3, inc_cost / 1e3)) +
    geom_point(aes(col = age_elig, alpha = Coverage, 
                   shape = intervention), size = 5) +
    scale_shape_manual(name = "Intervention", values = 16:18) +
    geom_vline(xintercept = 0, linetype = 3) +
    geom_hline(yintercept = 0, linetype = 3) +
    geom_abline(intercept = 0, slope = wtp_low, linetype = 2,
                col = "blue4") +
    annotate("text", x = 22, y = 1000, size = 2.6, label = "Low WTP") +
    geom_abline(intercept = 0, slope = wtp_high, linetype = 2,
                col = "blue4") +
    annotate("text", x = 5.5, y = 2000, size = 2.6, label = "High WTP") +
    scale_y_continuous(labels = scales::dollar_format()) +
    scale_size_manual(values = c(3, 4.5, 7)) +
    scale_alpha_manual(values = c(0.2, 0.5, 1)) +
    scale_color_manual(name = "Target population",
                       values = values) +
    labs(x = xlab, y = ylab) +
    theme_minimal() +
    facet_grid(cols = vars(Delay),
               rows = vars(Status))
  
}


plot_uncertainty <- function(pars) {
  
  x <- do.call("rbind", pars)
  
  x <- x[x$Status == "Not dominated", ]
  
  values <- paletteer_dynamic("cartography::multi.pal", 
                              length(unique(x$age_elig)) + 2)
  
  xlab <- "DALYs averted (x 1,000)"
  ylab <- "Incremental costs (2020 USD x 1,000)"
  
  cea <- ggplot(x, aes(dalys_avrt / 1e3, inc_cost / 1e3)) +
    geom_point(aes(col = age_elig, alpha = Coverage,
                   shape = intervention), size = 2) +
    scale_shape_manual(name = "Intervention", values = 16:18) +
    geom_vline(xintercept = 0, linetype = 3) +
    geom_hline(yintercept = 0, linetype = 3) +
    
    geom_abline(intercept = 0, slope = wtp_low, linetype = 2,
                col = "blue4") +
    annotate("text", x = 22.5, y = 1000, size = 2.9, label = "Low ocWTP") +
    
    geom_abline(intercept = 0, slope = wtp_high, linetype = 2,
                col = "blue4") +
    annotate("text", x = 8, y = 2000, size = 2.9, label = "High ocWTP") +
    
    geom_path(aes(Inc_Effect_Fact / 1e3, Inc_Cost_Fact / 1e3,
                             col = "Frontier (median)"),
              linetype = 2, size = 0.5) +
    
    scale_y_continuous(labels = scales::dollar_format()) +
    scale_alpha_manual(values = c(0.2, 0.5, 1)) +
    scale_color_manual(name = "Target population",
                       values = values) +
    labs(x = xlab, y = ylab,
         title = "Cost-effectiveness probability clouds") +
    theme_minimal() +
    facet_grid(cols = vars(Delay)) +
    theme(axis.title = element_text(size = 12),
          axis.text = element_text(size = 12),
          legend.text = element_text(size = 10),
          legend.title = element_text(size = 12),
          legend.position = "top"
          )
  
  
  
  
  x$s <- paste0(x$scenario, "_", x$age_elig)
  wtp_vect <- seq(0, signif(wtp_high * 2, 1), ifelse(short_run, 100, 5))
  
  out_ceac <- NULL
  out_aug_nmb <- NULL
  for (dly in unique(x$Delay)) {
    
    tmp <- x %>% 
      filter(Delay == dly) %>%
      select(name, Delay, scenario, age_elig, Coverage, intervention, dalys_avrt,
             inc_cost)
    
    
    ret_ceac <- NULL
    ret_aug_nmb <- NULL
    for (wtp in wtp_vect) {
      tmp1 <- tmp %>% 
        mutate(strategy = paste0(scenario, "_", age_elig),
               value = dalys_avrt * wtp - inc_cost)
      
      N <- length(unique(tmp1$name))
      
      
      ## Calculating CEAC
      
      tmp2 <- tmp1 %>% 
        select(name, Delay, age_elig, Coverage, intervention, strategy, value) %>% 
        slice_max(value) %>% 
        group_by(Delay, age_elig, Coverage, intervention) %>% 
        summarise(value = n() / N, .groups = "keep") %>% 
        mutate(wtp = wtp)
        
      ret_ceac <- rbind(ret_ceac, tmp2)
      
      
      ## Calculating augmented NMB
      tmp3 <- tmp1 %>%
        select(name, Delay, age_elig, Coverage, intervention, strategy, value) %>% 
        group_by(Delay, age_elig, Coverage, intervention, strategy) %>% 
        summarise(mean = mean(value),
                  lb = quantile(value, 0.025),
                  ub = quantile(value, 0.975),
                  .groups = "keep") %>% 
        mutate(wtp = wtp)
      
      ret_aug_nmb <- rbind(ret_aug_nmb, tmp3)
    }
    
    out_ceac <- rbind(out_ceac, ret_ceac)
    out_aug_nmb <- rbind(out_aug_nmb, ret_aug_nmb)
  }
  
  
  ceac <- ggplot(out_ceac, aes(wtp, value)) +
    geom_line(aes(col = age_elig, size = Coverage,
                  linetype = intervention)) +
    scale_linetype_manual(name = "Intervention", values = 1:2) +
    geom_vline(xintercept = 0, linetype = 3) +
    geom_hline(yintercept = 0, linetype = 3) +
    
    scale_y_continuous(labels = scales::percent,
                       limits = c(0, 1)) +
    scale_x_continuous(labels = scales::dollar,
                       # transform = "log10",
                       limits = c(1, 2e3)) +
    
    geom_vline(xintercept = wtp_low, linetype = 4) +
    annotate("text", x = wtp_low * 8, y = 0.75, size = 2.9, label = "Low ocWTP") +
    
    geom_vline(xintercept = wtp_high, linetype = 4) +
    annotate("text", x = wtp_high * 1.06, y = 0.95, size = 2.9, label = "High ocWTP") +
    
    scale_size_manual(values = c(0.4, 0.8, 1)) +
    scale_color_manual(name = "Target population",
                       values = values) +
    labs(x = "WTP value in 2022-USD", 
         y = "% with highest NMB",
         title = "Cost-effectiveness acceptability curve") +
    theme_minimal() +
    facet_grid(cols = vars(Delay)) +
    theme(axis.title = element_text(size = 12),
          axis.text.y = element_text(size = 12),
          axis.text.x = element_text(size = 12, angle = 45),
          legend.text = element_text(size = 10),
          legend.title = element_text(size = 12),
          legend.position = "bottom",
          strip.text = element_text(size = 12)
    )
  
  
  aug_nmb <- ggplot(out_aug_nmb, aes(x = wtp)) +
    geom_line(aes(y = mean / 1e3, col = age_elig, size = Coverage,
                  linetype = intervention)) +
    geom_ribbon(aes(ymin = lb / 1e3, ymax = ub / 1e3, 
                    fill = age_elig), alpha = 0.3) +
    scale_linetype_manual(name = "Intervention", values = 1:2) +
    
    geom_hline(yintercept = 0, linetype = 3) +
    
    scale_y_continuous(labels = scales::dollar) +
                      
    scale_x_continuous(labels = scales::dollar) +
    
    geom_vline(xintercept = wtp_low, linetype = 4) +
    annotate("text", x = wtp_low * 6.5, y = 3e4, size = 2.9, label = "Low ocWTP") +
    
    geom_vline(xintercept = wtp_high, linetype = 4) +
    annotate("text", x = wtp_high * 1.3, y = 4.5e4, size = 2.9, label = "High ocWTP") +
  
    scale_size_manual(values = c(0.4, 0.8, 1)) +
    scale_color_manual(name = "Target population",
                       values = values) +
    scale_fill_manual(name = "Target population",
                       values = values) +
    labs(x = "WTP value in 2022-USD", 
         y = "Incremental NMB in 2022-USD x 1,000") +
         
    theme_minimal() +
    facet_grid(cols = vars(Delay)) +
    
    theme(axis.title = element_text(size = 12),
          axis.text.y = element_text(size = 10),
          axis.text.x = element_text(size = 10, angle = 45),
          legend.text = element_text(size = 10),
          legend.title = element_text(size = 12)
    )
  
  
  aug_nmb_facet <- aug_nmb +
    facet_grid(cols = vars(Delay),
               rows = vars(age_elig)) +
    theme(legend.position = "bottom")
  
  cep_ceac <- (cea / ceac) +
    plot_annotation(tag_levels = "A")
  
  
  list(
    cep_ceac = cep_ceac,
    aug_nmb = aug_nmb,
    aug_nmb_facet = aug_nmb_facet
  )
  
}

