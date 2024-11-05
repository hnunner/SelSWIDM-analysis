# packages required to define the pipeline:
library(targets)
library(tarchetypes)

# additional packages
library(tidyverse)
library(nortest)
library(lme4)
library(ggeffects)
library(viridis)
library(ggpubr)


# tun the R scripts in the R/ folder
tar_source()


# target list when working with raw open data
list(
  
  # data wrangling ----
  ## simulation summary data ----
  # import complete simulation summary data
  tar_target(
    ss_data_complete,
    read_ss_data_complete()
  ),
  # import filtered simulation summary data
  tar_target(
    ss_data_filtered,
    read_ss_data_filtered()
  ),
  ## round summary data ----
  tar_target(
    rs_data_complete,
    read_rs_data_complete()
  ),
  tar_target(
    rs_data_filtered,
    read_rs_data_filtered()
  ),
  
  
  # numerical ----
  ## C1: difference of assortativity between selective and random contact reduction ----
  tar_target(
    test_c1,
    compare_groups(
      # group 1: risk perception homophily at last time step of epidemic within networks with selective contact reduction
      rs_data_filtered %>% 
        filter(nb.isselective == 1) %>% 
        filter(sim.stage == "active-epidemic") %>% 
        group_by(sim.cnt) %>% 
        filter(sim.round == max(sim.round)) %>%
        ungroup() %>%
        pull(net.assortativity.risk.perception),
      # group 2: risk perception homophily at last time step of epidemic within networks with random contact reduction
      rs_data_filtered %>% 
        filter(nb.isselective == 0) %>% 
        filter(sim.stage == "active-epidemic") %>% 
        group_by(sim.cnt) %>% 
        filter(sim.round == max(sim.round)) %>%
        ungroup() %>%
        pull(net.assortativity.risk.perception),
      # comparing two correlations
      is_correlation = TRUE
    )
  ),
  ## C2: difference of final outbreak size between selective and random contact reduction ----
  tar_target(
    test_c2,
    compare_groups(
      # group 1: final outbreak size of networks with selective contact reduction
      ss_data_filtered %>% 
        filter(nb.isselective == 1) %>% 
        pull(net.dynamic.pct.rec),
      # group 2: final outbreak size of networks with random contact reduction
      ss_data_filtered %>% 
        filter(nb.isselective == 0) %>% 
        pull(net.dynamic.pct.rec)
    )
  ),
  ## C3: effect of clustering and health behavior homophily on final outbreak size ----
  tar_target(
    test_c3,
    regression_analyses(
      ss_data_filtered %>%
        mutate(
          net.dynamic.pct.rec = net.dynamic.pct.rec/100,
          nb.isselective_scaled = scale(nb.isselective)
        )
    )
  ),

  
  # visualizations ----
  ## C1: change of homophily over time between conditions ----
  tar_target(
    plot_c1_change_homophily,
    rs_data_filtered %>% plot_change_homophily()
  ),
  tar_target(
    export_plot_change_homophily,
    plot_c1_change_homophily %>% export_plots("c1_change_homophily", 2400, 1000)
  ),
  ## C2: final oubtreak size by reduction type ----
  tar_target(
    plot_c2_final_size,
    ss_data_filtered %>% plot_violin(x_var    = "nb.selective",
                                     y_var    = "net.dynamic.pct.rec",
                                     x_name   = "Contact reduction", 
                                     y_name   = "Final size of epidemic",
                                     show_p   = FALSE) 
  ),
  tar_target(
    export_plot_final_size_by_reduction,
    plot_c2_final_size %>% export_plots("c2_final_size", 1200, 1000)
  ),
  ## C3: marginal effects for regression analysis ----
  ### local vs. global information x network size ----
  tar_target(
    plot_c3_me_01_dN,
    test_c3$models[["model7"]] %>% plot_marginal_effects(pred = "nb.d1", 
                                                       mod = "nb.N",
                                                       mod_bins = seq(80, 480, 80),
                                                       labels = list("x" = "Weight of local risk perception (d)",
                                                                     "y" = "Final outbreak size",
                                                                     "color" = "Network\nsize (N)"))
  ),
  tar_target(
    export_plot_me_01_dN,
    plot_c3_me_01_dN %>% export_plots("c3_me_01_dN", 2500, 1000)
  ),
  ### local vs. global information x infectivity ----
  tar_target(
    plot_c3_me_02_dgamma,
    test_c3$models[["model7"]] %>% plot_marginal_effects(pred = "nb.d1", 
                                                       mod = "nb.gamma",
                                                       mod_bins = seq(0.1, 0.4, 0.05),
                                                       labels = list("x" = "Weight of local risk perception (d)",
                                                                     "y" = "Final outbreak size",
                                                                     "color" = "Disease\ninfectivity (γ)"))
  ),
  tar_target(
    export_plot_me_02_dgamma,
    plot_c3_me_02_dgamma %>% export_plots("c3_me_02_dgamma", 2500, 1000)
  ),
  ### clustering x infectivity ----
  tar_target(
    plot_c3_me_03_alphagamma,
    test_c3$models[["model7"]] %>% plot_marginal_effects(pred = "nb.alpha", 
                                                       mod = "nb.gamma",
                                                       mod_bins = seq(0.1, 0.4, 0.05),
                                                       labels = list("x" = "Preferred proportion of closed triads (α)",
                                                                     "y" = "Final outbreak size",
                                                                     "color" = "Disease\ninfectivity (γ)"))
  ),
  tar_target(
    export_plot_c3_me_03_alphagamma,
    plot_c3_me_03_alphagamma %>% export_plots("c3_me_03_alphagamma", 2500, 1000)
  ),
  ### homophily x infectivity ----
  tar_target(
    plot_c3_me_04_omegagamma,
    test_c3$models[["model7"]] %>% plot_marginal_effects(pred = "nb.omega", 
                                                       mod = "nb.gamma",
                                                       mod_bins = seq(0.1, 0.4, 0.05),
                                                       labels = list("x" = "Likelihood of ties similar in risk perception (ω)",
                                                                     "y" = "Final outbreak size",
                                                                     "color" = "Disease\ninfectivity (γ)"))
  ),
  tar_target(
    export_plot_c3_me_04_omegagamma,
    plot_c3_me_04_omegagamma %>% export_plots("c3_me_04_omegagamma", 2500, 1000)
  ),
  ## A1.X: effect of alpha on clustering ----
  tar_target(
    plot_alpha_clustering_filtered,
    ss_data_filtered %>% plot_scatter(x_var  = "nb.alpha",
                                      y_var  = "net.clustering.pre.epidemic.av",
                                      x_name = "Preferred Proportion of Closed Triads (α)", 
                                      y_name = expression("Clustering Coefficient at "~t["outbreak-1"]))
  ),
  tar_target(
    plot_alpha_clustering_complete,
    ss_data_complete %>% plot_scatter(x_var  = "nb.alpha",
                                      y_var  = "net.clustering.pre.epidemic.av",
                                      x_name = "Preferred Proportion of Closed Triads (α)", 
                                      y_name = expression("Clustering Coefficient at "~t["outbreak-1"]))
  ),
  tar_target(
    export_plot_alpha_clustering_filtered,
    plot_alpha_clustering_filtered %>% export_plots("z_app_a11_alpha_clustering_filtered", 1500, 1000)
  ),
  tar_target(
    export_plot_alpha_clustering_complete,
    plot_alpha_clustering_complete %>% export_plots("z_app_a12_alpha_clustering_complete", 1500, 1000)
  ),
  ## A2.X: effect of alpha on average path length ----
  tar_target(
    plot_alpha_pathlength_filtered,
    ss_data_filtered %>% plot_scatter(x_var  = "nb.alpha",
                                      y_var  = "net.pathlength.pre.epidemic.av",
                                      x_name = "Preferred Proportion of Closed Triads (α)", 
                                      y_name = expression("Average path length at "~t["outbreak-1"]))
  ),
  tar_target(
    plot_alpha_pathlength_complete,
    ss_data_complete %>% plot_scatter(x_var  = "nb.alpha",
                                      y_var  = "net.pathlength.pre.epidemic.av",
                                      x_name = "Preferred Proportion of Closed Triads (α)", 
                                      y_name = expression("Average path length at "~t["outbreak-1"]))
  ),
  tar_target(
    export_plot_alpha_pathlength_filtered,
    plot_alpha_pathlength_filtered %>% export_plots("z_app_a21_alpha_pathlength_filtered", 1500, 1000)
  ),
  tar_target(
    export_plot_alpha_pathlength_complete,
    plot_alpha_pathlength_complete %>% export_plots("z_app_a22_alpha_pathlength_complete", 1500, 1000)
  ),
  ## A3.X: effect of omega on homophily ----
  tar_target(
    plot_omega_homophily_filtered,
    ss_data_filtered %>% plot_scatter(x_var  = "nb.omega",
                                      y_var  = "net.assortativity.risk.perception.pre.epidemic",
                                      x_name = "Likelihood of ties similar in risk perception (ω)", 
                                      y_name = expression("Homophily at "~t["outbreak-1"]))
  ),
  tar_target(
    plot_omega_homophily_complete,
    ss_data_complete %>% plot_scatter(x_var  = "nb.omega",
                                      y_var  = "net.assortativity.risk.perception.pre.epidemic",
                                      x_name = "Likelihood of ties similar in risk perception (ω)", 
                                      y_name = expression("Homophily at "~t["outbreak-1"]))
  ),
  tar_target(
    export_plot_omega_homophily_filtered,
    plot_omega_homophily_filtered %>% export_plots("z_app_a31_omega_homophily_filtered", 1500, 1000)
  ),
  tar_target(
    export_plot_omega_homophily_complete,
    plot_omega_homophily_complete %>% export_plots("z_app_a32_omega_homophily_complete", 1500, 1000)
  ),
  ## A4: effect of selective contact reduction and network size on final outbreak size ----
  tar_target(
    plot_N_fos,
    ss_data_filtered %>% plot_violin(x_var    = "nb.selective",
                                     y_var    = "net.dynamic.pct.rec",
                                     x_name   = "Contact reduction", 
                                     y_name   = "Final size of epidemic",
                                     wrap_var = "nb.N")
  ),
  tar_target(
    export_plot_N_fos,
    plot_N_fos %>% export_plots("z_app_a40_N_fos", 2500, 1000)
  ),
  ## A5: effect of infectivity on final outbreak size ----
  tar_target(
    plot_gamma_fos,
    ss_data_filtered %>% 
      mutate(
        nb.gamma.bin = cut(nb.gamma, 
                           breaks = seq(0.1, 0.40, length.out = 7), 
                           include.lowest = TRUE,
                           labels = c("γ = 0.10-0.15",
                                      "γ = 0.15-0.20",
                                      "γ = 0.20-0.25",
                                      "γ = 0.25-0.30",
                                      "γ = 0.30-0.35",
                                      "γ = 0.35-0.40"))
      ) %>% 
      plot_violin(x_var    = "nb.selective",
                  y_var    = "net.dynamic.pct.rec",
                  x_name   = "Contact reduction", 
                  y_name   = "Final size of epidemic",
                  wrap_var = "nb.gamma.bin")
  ),
  tar_target(
    export_plot_gamma_fos,
    plot_gamma_fos %>% export_plots("z_app_a50_gamma_fos", 2500, 1000)
  ),
  ## A6: effect of disease severity on final outbreak size ----
  tar_target(
    plot_sigma_fos,
    ss_data_filtered %>% 
      mutate(
        nb.sigma.bin = cut(nb.sigma, 
                           breaks = seq(1, 3, length.out = 5), 
                           include.lowest = TRUE,
                           labels = c("σ = 1.0-1.5", 
                                      "σ = 1.5-2.0", 
                                      "σ = 2.0-2.5", 
                                      "σ = 2.5-3.0"))
      ) %>% 
      plot_violin(x_var    = "nb.selective",
                  y_var    = "net.dynamic.pct.rec",
                  x_name   = "Contact reduction", 
                  y_name   = "Final size of epidemic",
                  wrap_var = "nb.sigma.bin")
  ),
  tar_target(
    export_plot_sigma_fos,
    plot_sigma_fos %>% export_plots("z_app_a60_sigma_fos", 2500, 1000)
  ),
  ## A7: combined effect of infectivity and disease severity on final outbreak size ----
  tar_target(
    plot_gamma_sigma_fos,
    ss_data_filtered %>% 
      mutate(
        nb.gamma.bin = cut(nb.gamma, 
                           breaks = seq(0.1, 0.40, length.out = 7), 
                           include.lowest = TRUE,
                           labels = c("γ = 0.10-0.15",
                                      "γ = 0.15-0.20",
                                      "γ = 0.20-0.25",
                                      "γ = 0.25-0.30",
                                      "γ = 0.30-0.35",
                                      "γ = 0.35-0.40")),
        nb.sigma.bin = cut(nb.sigma, 
                           breaks = seq(1, 3, length.out = 5), 
                           include.lowest = TRUE,
                           labels = c("σ = 1.0-1.5", 
                                      "σ = 1.5-2.0", 
                                      "σ = 2.0-2.5", 
                                      "σ = 2.5-3.0"))
      ) %>% 
      plot_violin(x_var    = "nb.selective",
                  y_var    = "net.dynamic.pct.rec",
                  x_name   = "Contact reduction", 
                  y_name   = "Final size of epidemic",
                  wrap_var = "nb.gamma.bin ~ nb.sigma.bin")
  ),
  tar_target(
    export_plot_gamma_sigma_fos,
    plot_gamma_sigma_fos %>% export_plots("z_app_a70_gamma_sigma_fos", 4500, 4500)
  ),

    
  # render the report ----
  tar_render(report_analysis, "reports/01_analysis.qmd")
  
)
