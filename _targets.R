# packages required to define the pipeline:
library(targets)

# additional packages
library(dplyr)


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
  )
  
  # # numerical analyses ----
  # ## t-tests ----
  # tar_target(
  #   test_h1,
  #   data_complete %>% paired_t_test("accuracy_eva", "accuracy_rd")
  # ),
  # tar_target(
  #   test_h2,
  #   data_complete %>% paired_t_test("mean_interactions_eva", "mean_interactions_rd")
  # ),
  # # visualizations ----
  # ## distributions ----
  # tar_target(
  #   dist_accuracy,
  #   data_complete %>% plot_distribution("accuracy_eva", "accuracy_rd", "Accuracy", 0.0, 1.0, 5)
  # ),
  # # export plots as PNGs
  # tar_target(
  #   export_plot_h1_dist,
  #   dist_accuracy %>% export_plots("h1_dist")
  # ),
  # # rendering the report
  # tar_render(report_analysis, "reports/01_analysis.qmd")
)