#   ________________________________________________________________________________________________
#   General variables                                                                           ####
#   ________________________________________________________________________________________________

# Initialize containers for model outputs (Binomial/Poisson)
model_list_binomial <- list(
  model_data = list(),
  model_summary = list(),
  model_coefficients = list()
)

model_list_poisson <- list(
  model_data = list(),
  model_summary = list(),
  model_coefficients = list()
)

# Shared plot theme: Rotated x-axis labels for dense time-series data
history_theme <- legend_theme +
  theme(text = element_text(size = 16),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 16),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 14),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 15),
        plot.title = element_text(size = 16, hjust = 0, margin = margin(b = 14)),
        plot.title.position = "plot", plot.margin = margin(12, 16, 12, 12))

##  ................................................................................................
##  V-line and x-axis                                                                           ####
##  ................................................................................................

# history_calendar_coordinates_v2
# Rebuild all history positions from calendar dates here, rather than inheriting
# unit-dependent coordinates from an earlier setup script. Update every plotted
# dataset together so labels, points, rectangles and models share one time axis.
history_calendar <- date_df %>%
  ungroup() %>%
  transmute(round_nr = as.numeric(round_nr), date = as.Date(date)) %>%
  filter(!is.na(date), !is.na(round_nr)) %>%
  group_by(round_nr) %>%
  summarise(date = min(date), .groups = "drop") %>%
  arrange(round_nr)
if (!nrow(history_calendar)) stop("No valid calendar dates are available for history plots.")
history_origin <- min(history_calendar$date)
history_calendar <- history_calendar %>%
  mutate(
    # difftime explicitly returns days for both Date and POSIXct source data.
    weeks_numeric = as.numeric(difftime(date, history_origin, units = "days")) / 7,
    weeks_numeric_min = if_else(is.na(lag(weeks_numeric)), weeks_numeric - 7,
                               (lag(weeks_numeric) + weeks_numeric) / 2),
    weeks_numeric_max = if_else(is.na(lead(weeks_numeric)), weeks_numeric + 7,
                               (weeks_numeric + lead(weeks_numeric)) / 2),
    round_nr_min = if_else(is.na(lag(round_nr)), round_nr - 0.5,
                          (lag(round_nr) + round_nr) / 2),
    round_nr_max = if_else(is.na(lead(round_nr)), round_nr + 0.5,
                          (round_nr + lead(round_nr)) / 2),
    date_numeric = as.numeric(date) / 7,
    date_numeric_min = as.numeric(history_origin) / 7 + weeks_numeric_min,
    date_numeric_max = as.numeric(history_origin) / 7 + weeks_numeric_max,
    date_min = as.Date(date_numeric_min * 7, origin = "1970-01-01"),
    date_max = as.Date(date_numeric_max * 7, origin = "1970-01-01")
  )
# Guard against the days/seconds mistake recurring silently.
history_expected_span <- as.numeric(difftime(max(history_calendar$date),
                                            min(history_calendar$date), units = "days")) / 7
stopifnot(isTRUE(all.equal(diff(range(history_calendar$weeks_numeric)),
                           history_expected_span, tolerance = 1e-8)))
date_df <- history_calendar
normalized_mean_data <- normalized_mean_data %>%
  ungroup() %>%
  select(-any_of(c("weeks_numeric", "weeks_numeric_min", "weeks_numeric_max"))) %>%
  mutate(round_nr = as.numeric(round_nr)) %>%
  left_join(date_df %>% select(round_nr, weeks_numeric), by = "round_nr")
percent_all_islands <- percent_all_islands %>%
  ungroup() %>%
  select(-any_of(c("weeks_numeric", "weeks_numeric_min", "weeks_numeric_max"))) %>%
  mutate(round_nr = as.numeric(round_nr)) %>%
  left_join(date_df %>% select(round_nr, weeks_numeric, weeks_numeric_min,
                              weeks_numeric_max), by = "round_nr")
rm(history_calendar, history_origin, history_expected_span)

# Create vertical reference lines for each monitoring round
v_line <- list(geom_vline(
  xintercept = date_df$weeks_numeric[date_df$round_nr %in% params$monitoring_history],
  linetype = "dashed", color = sihek_palette[22]
))

# Show a tick at each selected survey's real date, using the same week
# coordinates as the points, vertical lines and composition rectangles.
x_lim_min <- min(date_df$weeks_numeric_min[date_df$round_nr %in% params$monitoring_history])
x_lim_max <- max(date_df$weeks_numeric_max[date_df$round_nr %in% params$monitoring_history])
x_breaks <- date_df$weeks_numeric[date_df$round_nr %in% params$monitoring_history]
x_labels <- format(as.Date(date_df$date[date_df$round_nr %in% params$monitoring_history]),
                   "%b %Y")

x_limits <- scale_x_continuous(
  limits = c(x_lim_min, x_lim_max),
  breaks = x_breaks, labels = x_labels
)

#   ________________________________________________________________________________________________
#   Relative abundance by Island                                                                ####
#   ________________________________________________________________________________________________

# Iterate through each island to create stacked-composition plots
for (isle in params$island) {
  percent_one_island <- percent_all_islands %>%
    filter(island == isle, round_nr %in% params$monitoring_history)

  # species composition per island
  # create rectangles to mimic a stacked bar plot
  # add a line where the monitoring rounds took place and add their labels
  # add white icons of the groups
  # choose the right colors
  # change the y-axis labels
  # add the x-axis limits and labels, and the history_theme
  plot_percent_island <- percent_one_island %>%
    ggplot(aes(
      ymin = sum_percent_min, ymax = sum_percent_max,
      fill = group
    )) +
    geom_rect(aes(xmin = weeks_numeric_min, xmax = weeks_numeric_max)) +
    v_line +
    add_label(nrow(percent_one_island) - length(params$monitoring_history)) +
    geom_image(aes(x = weeks_numeric, y = icon_place, image = icon_path),
      size = percent_one_island$icon_size
    ) +
    scale_fill_manual(
      values = colors_group,
      labels = str_to_title(str_replace(names(colors_group), "_", " "))
    ) +
    scale_y_continuous(labels = label_percent(scale = 1)) +
    x_limits +
    history_theme +
    labs(
      x = "Date", y = "Proportion",
      title = paste0("Relative abundance of groups\non ", names(which(all_islands == isle))),
      fill = "Group"
    )

  # add the plot to the list of plots
  all_plots$history$island_plots[[isle]] <- plot_percent_island
}

#   ________________________________________________________________________________________________
#   Normalized mean abundance                                                                   ####
#   ________________________________________________________________________________________________

# normalized mean abundance per group - mean of mean per patch
# create a line plot with points
# add a line where the monitoring rounds took place and add their labels
# choose the right colors
# change the y-axis limits to include 0
# add the x-axis limits and labels, and the history_theme
plot_normalized_mean <- normalized_mean_data %>%
  ggplot(aes(
    x = weeks_numeric, y = normalized_mean,
    color = group, group = group
  )) +
  geom_line() +
  geom_point(size = 3) +
  v_line +
  add_label(nrow(normalized_mean_data) - length(params$monitoring_history)) +
  scale_color_manual(values = colors_group) +
  scale_y_continuous(limits = c(0, NA)) +
  x_limits +
  history_theme +
  labs(
    x = "Date", y = "Normalized mean",
    color = "Group",
    title = "Mean abundance relative to Sihek introduction"
  )

# change key of legend to icons
plot_normalized_mean <- add_special_legend(plot_normalized_mean, legend_color_group)

# add the plot to the list of plots
all_plots$history[["plot_normalized_mean"]] <- plot_normalized_mean

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

rm(percent_one_island, plot_percent_island, isle)
rm(plot_normalized_mean)
rm(time_buffer, x_lim_min, x_lim_max, x_breaks, x_labels)
