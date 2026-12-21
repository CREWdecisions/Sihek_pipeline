#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

used_in_index <- c("all_groups", "convert_table", "colors_group_cap", "format_table")

used_in_summary <- c(
  "params",

  "most_seen", "least_seen", "most_large_individuals", "least_large_individuals", "most_abundant",
  "least_abundant", "global_statistic", "processed_percent_data",

  "all_plots", "normalized_mean_data", "sihek_palette", "percent_all_islands", "colors_island",
  "all_islands", "binomial_model_coefficients", "poisson_model_coefficients"
)

used_in_current <- c(
  "observers_number", "observers_names", "monitoring_end", "monitoring_start",
  "mean_duration_summary", "patch_count", "missing_patches", "cleaned_ACO_data", "missing_ACO",
  "ACO_summary", "weather",

  "island_max", "island_min"
)

used_in_history <- c()

used_in_notes <- c("cleaned_meta_data", "cleaned_taxa_data")

used_in_maintenance <- c(
  "nr_ground_ACO", "replacement_counts",
  "nr_arboreal_ACO",
  "ground_ACO_replacement", "arboreal_ACO_replacement"
)

used_in_appendix <- c(
  "colors_logic",
  "processed_summary_data", "colors_size",
  "taxa_data_abundance", "model_list_binomial", "model_list_poisson"
)

used_in_master <- c(
  "ui", "groups_names", "island_names", "render_report", "run_data_prep", "server",
  "setup_directories", "output_dir"
)

rm(list = setdiff(ls(), c(
  used_in_index, used_in_summary, used_in_current, used_in_history, used_in_notes,
  used_in_maintenance, used_in_appendix, used_in_master
)))
