#   ________________________________________________________________________________________________
#   Axis Icon Mapping & Theme Integration                                                       ####
#   ________________________________________________________________________________________________

# Plain text axis labels render consistently in HTML and PDF.
# Keep the taxon icons in the legend; avoid HTML image tags on axes.
x_axis_icons <- setNames(
  stringr::str_wrap(tools::toTitleCase(gsub("_", " ", all_groups)), width = 13), all_groups
)
x_axis_icons_color <- x_axis_icons
x_axis_icons_islands <- setNames(
  stringr::str_wrap(names(all_islands), width = 18), unname(all_islands)
)

current_monitoring_theme <- legend_theme +
  theme(axis.text.x = element_text(size = 13, angle = 90,
                                  hjust = 1, vjust = 0.5,
                                  margin = margin(t = 8)),
        axis.title.x = element_text(margin = margin(t = 12)),
        plot.margin = margin(10, 15, 15, 10))

#   ________________________________________________________________________________________________
#   ACO and meta data                                                                           ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Observers                                                                                   ####
##  ................................................................................................

# Parse unique observer names (extracts alphabetic characters only)
observers_list <- str_extract_all(
  unique(cleaned_meta_data$observers[!is.na(cleaned_meta_data$observers)]), "[a-zA-Z]{1,}"
)

# Determine the range of team sizes (e.g., "1 to 3 observers") for report text
observers_number <- sort(unique(lengths(observers_list)))
if (length(observers_number) > 1) {
  observers_number <- paste0(min(observers_number), " to ", max(observers_number))
}
observers_names <- unique(unlist(observers_list))

##  ................................................................................................
##  Dates and duration                                                                          ####
##  ................................................................................................

# look for start and end date
monitoring_start <- format(min(cleaned_meta_data$date, na.rm = TRUE), "%d-%m-%Y")
monitoring_end <- format(max(cleaned_meta_data$date, na.rm = TRUE), "%d-%m-%Y")

# Calculate average survey time per site (filtering out erroneous negative durations)
mean_duration_summary <- cleaned_meta_data %>%
  filter(end > start) %>%
  mutate(duration = difftime(end, start, units = "mins")) %>%
  summarise(duration = mean(duration, na.rm = TRUE))

##  ................................................................................................
##  Patches and ACO                                                                             ####
##  ................................................................................................

# Identify patches listed in meta-data but missing a valid survey date
missing_patches <- cleaned_meta_data$patch[is.na(cleaned_meta_data$date)]
patch_count <- length(unique(cleaned_meta_data$patch)) - length(missing_patches)

if (length(missing_patches) == 0) {missing_patches <- "none"}

# Count ACOs that were completely unvisited (all maintenance columns are NA)
missing_ACO <- cleaned_ACO_data %>%
  filter(if_all(c(surveyed, moved, repaired, replaced), is.na)) %>%
  nrow()

# Summarize maintenance actions; converts numeric counts to "all" or "none" for text readability
ACO_summary <- cleaned_ACO_data %>%
  summarise(across(
    c(surveyed, moved, repaired, replaced),
    ~ sum(!is.na(.))
  )) %>%
  mutate(across(
    c(surveyed, moved, repaired, replaced),
    ~ case_when(
      . == (nrow(cleaned_ACO_data) - missing_ACO) ~ "all",
      . == 0 ~ "none",
      TRUE ~ as.character(.)
    )
  ))


##  ................................................................................................
##  Weather                                                                                     ####
##  ................................................................................................

# Create the weather summary without an artificial missing row when all entries exist.
create_survey_weather_table <- function(df, data_column) {
  conditions <- df[[data_column]]
  missing <- is.na(conditions) | trimws(as.character(conditions)) == ""
  count_table <- as.data.frame(table(conditions[!missing]))
  names(count_table) <- c("Condition", "Count")
  count_table$Condition <- as.character(count_table$Condition)

  if (any(missing)) {
    count_table <- add_row(count_table,
      Condition = "Not specified", Count = sum(missing)
    )
  }

  # Preserve the report's subdued styling for zero counts of valid conditions.
  count_table %>%
    mutate(Count = ifelse(Count == 0,
      kableExtra::cell_spec("0", color = "#A3ACB9", italic = TRUE,
        format = if (knitr::is_latex_output()) "latex" else "html"),
      as.character(Count)
    ))
}

# Aggregate weather variables into a single long-format table for reporting
clouds <- create_survey_weather_table(cleaned_meta_data, "clouds") %>%
  add_column(Weather = "clouds", .before = 1)

rain <- create_survey_weather_table(cleaned_meta_data, "rain") %>%
  add_column(Weather = "rain", .before = 1)

wind <- create_survey_weather_table(cleaned_meta_data, "wind") %>%
  add_column(Weather = "wind", .before = 1)

weather <- rbind(clouds, rain, wind)

#   ________________________________________________________________________________________________
#   Presence and size proportion                                                                ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Presence                                                                                    ####
##  ................................................................................................

# ACOs with or without individuals
# take all the entries that are either "P" or have a "count"
# and the groups present in the analysis
# make a bar plot with the proportion of presence and absence
# choose the right colors
# change the x- and y-axis labels
plot_presence_proportion <- processed_summary_data %>%
  filter(size == "either") %>%
  ggplot(aes(
    x = group, y = count,
    fill = detected
  )) +
  geom_bar(stat = "identity", position = "fill") +
  scale_fill_manual(values = colors_logic, labels = c("No", "Yes")) +
  scale_x_discrete(labels = x_axis_icons) +
  scale_y_continuous(labels = label_percent()) +
  current_monitoring_theme +
  labs(
    x = "Group", y = "Proportion",
    title = "Proportion of ACO in which\nany individuals were detected",
    fill = "Detected"
  )

# add the legend of the x-axis icons to the plot
plot_presence_proportion <- add_second_legend(plot_presence_proportion, legend_black_group)

##  ................................................................................................
##  Size                                                                                        ####
##  ................................................................................................

# size composition per group
# take all but the entries that are either "P" or have a "count" and filter for the presence
# and groups present in the analysis
# make a stacked bar plot with the percentage of the taxa
# choose the right colors
# change the x- and y-axis labels
plot_size_proportion <- processed_summary_data %>%
  filter(size != "either", detected == TRUE) %>%
  ggplot(aes(
    x = group, y = count,
    fill = size
  )) +
  geom_bar(stat = "identity", position = "fill") +
  scale_fill_manual(
    values = colors_size,
    labels = str_to_title(names(colors_size))
  ) +
  scale_x_discrete(labels = x_axis_icons) +
  scale_y_continuous(labels = label_percent()) +
  current_monitoring_theme +
  labs(
    x = "Group", y = "Proportion",
    title = "Relative abundance of individual size",
    fill = "Size"
  )

# add the legend of the x-axis icons to the plot
plot_size_proportion <- add_second_legend(plot_size_proportion, legend_black_group)

#   ________________________________________________________________________________________________
#   Absolute Numbers                                                                            ####
#   ________________________________________________________________________________________________

# absolute counts of individuals
# filter for groups present in the analysis
# overlay a box plot and horizontally jittered individual counts
# choose the right colors
# change the x-axis labels
plot_absolute_numbers <- processed_long_data %>%
  ggplot(aes(
    x = group, y = Number,
    fill = group
  )) +
  geom_boxplot(width = 0.45, outlier.shape = NA, alpha = 0.35) +
  geom_point(aes(color = group),
    position = position_jitter(width = 0.125, height = 0, seed = 8),
    alpha = 0.6, size = 1.5
  ) +
  scale_fill_manual(values = colors_group) +
  scale_color_manual(values = colors_group) +
  scale_x_discrete(labels = x_axis_icons_color) +
  current_monitoring_theme +
  labs(
    x = "Group", y = "Count",
    title = 'Counts of large (> 1") individuals per ACO'
  )

# change key of legend to icons
plot_absolute_numbers <- add_special_legend(plot_absolute_numbers, legend_color_group)

#   ________________________________________________________________________________________________
#   Relative abundance                                                                          ####
#   ________________________________________________________________________________________________

# relative abundance of groups by island
# filter for islands present in the analysis
# make a stacked bar plot with the percentage of the taxa
# add white icons of the groups
# choose the right colors
# change the x- and y-axis labels
plot_population_structure <- processed_percent_data %>%
  ggplot(aes(
    x = island, y = sum_percent,
    fill = group
  )) +
  geom_bar(stat = "identity", position = "stack") +
  geom_image(
    aes(
      x = island, y = icon_place,
      image = icon_path
    ),
    size = processed_percent_data$icon_size
  ) +
  scale_fill_manual(
    values = colors_group,
    labels = str_to_title(str_replace(names(colors_group), "_", " "))
  ) +
  scale_x_discrete(labels = x_axis_icons_islands) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  current_monitoring_theme +
  labs(
    x = "Island", y = "Proportion",
    title = "Relative abundance of groups by island",
    fill = "Group"
  )

# add the legend of the x-axis icons to the plot
plot_population_structure <- add_second_legend(plot_population_structure, legend_black_island)

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Save plots                                                                                  ####
##  ................................................................................................

# add all plots to the list
all_plots$current_monitoring <- c(
  all_plots$current_monitoring,
  list(
    "plot_presence_proportion" = plot_presence_proportion,
    "plot_absolute_numbers" = plot_absolute_numbers,
    "plot_population_structure" = plot_population_structure,
    "plot_size_proportion" = plot_size_proportion
  )
)

##  ................................................................................................
##  Remove variables                                                                            ####
##  ................................................................................................

rm(observers_list)
rm(clouds, create_count_table, create_survey_weather_table, rain, wind)
rm(plot_presence_proportion)
rm(plot_absolute_numbers)
rm(plot_population_structure)
rm(plot_size_proportion)
rm(x_axis_icons, x_axis_icons_color, x_axis_icons_islands, current_monitoring_theme)

##  ................................................................................................
##  Variables in text                                                                           ####
##  ................................................................................................

# ## ACO and meta data
# observers_number
# observers_names
# difftime(dmy(monitoring_end), dmy(monitoring_start))
# monitoring_start
# monitoring_end
# round(as.numeric(mean_duration_summary$duration), 2)
# patch_count
# missing_patches
# nrow(cleaned_ACO_data) - missing_ACO
# ACO_summary$surveyed
# ACO_summary$repaired
# ACO_summary$replaced
# ACO_summary$moved
#
# ## Presence and size proportion
# ### Presence
# str_to_title(str_replace(most_seen$group,  "_", " "))
# most_seen$percent
# str_to_title(str_replace(least_seen$group,  "_", " "))
# least_seen$percent
#
# ### Size
# str_to_title(str_replace(most_large_individuals$group,  "_", " "))
# most_large_individuals$percent
# str_to_title(str_replace(least_large_individuals$group,  "_", " "))
# least_large_individuals$percent
#
# ## Absolute numbers
# str_to_title(str_replace(most_abundant$group,  "_", " "))
# most_abundant$max
# most_abundant$mean
# most_abundant$sd
# str_to_title(str_replace(least_abundant$group,  "_", " "))
# least_abundant$max
# least_abundant$mean
# least_abundant$sd
# global_statistic$global_mean
# global_statistic$global_sd
#
# ## Relative abundance
# names(which(all_islands == island_max$island))
# str_to_title(str_replace(island_max$group,  "_", " "))
# round(island_max$sum_percent, 2)
# str_to_title(str_replace(island_min$group,  "_", " "))
# round(island_min$sum_percent, 2)
