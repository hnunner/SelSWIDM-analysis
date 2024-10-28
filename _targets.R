# packages required to define the pipeline:
library(targets)
library(tarchetypes)

# additional packages
library(tidyverse)
library(nortest)
library(lme4)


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

  
  # visualizations ----
  ## change of homophily ----
  tar_target(
    plot_c1_change_homophily,
    rs_data_filtered %>% plot_change_homophily()
  ),
  tar_target(
    export_plot_change_homophily,
    plot_c1_change_homophily %>% export_plots("c1_change_homophily", 2400, 1000)
  ),
  ## final oubtreak size by reduction type ----
  tar_target(
    plot_c2_final_size,
    ss_data_filtered %>% plot_final_size_by_reduction()
  ),
  tar_target(
    export_plot_final_size_by_reduction,
    plot_c2_final_size %>% export_plots("c2_final_size", 1500, 1000)
  ),
  ## effect of gamma on clustering ----
  tar_target(
    plot_gamma_clustering_filtered,
    ss_data_filtered %>% plot_scatter(x_data = ss_data_filtered$nb.alpha,
                                      y_data = ss_data_filtered$net.clustering.pre.epidemic.av,
                                      x_name = "Preferred Proportion of Closed Triads (α)", 
                                      y_name = expression("Clustering Coefficient at "~t["outbreak"]-1))
  ),
  tar_target(
    plot_gamma_clustering_complete,
    ss_data_complete %>% plot_scatter(x_data = ss_data_complete$nb.alpha,
                                      y_data = ss_data_complete$net.clustering.pre.epidemic.av,
                                      x_name = "Preferred Proportion of Closed Triads (α)", 
                                      y_name = expression("Clustering Coefficient at "~t["outbreak"]-1))
  ),
  tar_target(
    export_plot_gamma_clustering_filtered,
    plot_gamma_clustering_filtered %>% export_plots("z_app_b1_gamma_clustering_filtered", 1500, 1000)
  ),
  tar_target(
    export_plot_gamma_clustering_complete,
    plot_gamma_clustering_complete %>% export_plots("z_app_b2_gamma_clustering_complete", 1500, 1000)
  ),

  
  # numerical ----
  ## C1 difference of assortativity between selective and random contact reduction ----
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
  ## C2 difference of final outbreak size between selective and random contact reduction ----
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
  ## C3 effect of clustering and health behavior homophily on final outbreak size ----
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

    
  # render the report ----
  tar_render(report_analysis, "reports/01_analysis.qmd")
  
)
