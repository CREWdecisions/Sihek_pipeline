#   ________________________________________________________________________________________________
#   Plot theme and color palettes                                                               ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Base theme                                                                                  ####
##  ................................................................................................

# Standardized theme for all Sihek monitoring plots
legend_theme <- theme_minimal(base_size = 16) +
  theme(
    legend.position = "right",
    axis.text = element_text(size = 14),
    axis.title = element_text(size = 16),
    legend.text = element_text(size = 14),
    legend.title = element_text(face = "bold", size = 15),
    strip.text = element_text(size = 15),
    plot.caption = element_text(size = 12),
    panel.grid.major = element_line(colour = "darkgray", linetype = "dashed"),
    panel.grid.minor = element_line(colour = "gray", linetype = "dotted"),
    plot.title.position = "plot",
    plot.margin = margin(12, 16, 12, 12),
    plot.title = element_text(face = "bold", hjust = 0, size = 16,
                              margin = margin(b = 14))
  )

##  ................................................................................................
##  Variables                                                                                   ####
##  ................................................................................................

# Hierarchical list to store plot outputs for the final report
all_plots <- list(
  current_monitoring = list(),
  history = list(
    island_plots = list(),
    model_plots = list(
      binomial_model_plots = list(),
      poisson_model_plots = list()
    )
  )
)

# Reference vectors for filtering and mapping
all_groups <- c(
  "cane_spiders", "carnivorous_crabs", "cockroaches", "flying_arthropods",
  "geckos", "others", "terrestrial_arthropods", "terrestrial_crabs"
)

all_islands <- c(
  "East Cooper" = "ECooper", "Holei & Eastern" = "Holei_Eastern",
  "Kaula & Paradise" = "Kaula_Paradise", "Sand" = "Sand", "West Cooper" = "WCooper"
)

##  ................................................................................................
##  Create the color palettes                                                                   ####
##  ................................................................................................

# sihek_palette: Custom palette inspired by the Sihek (Guam Kingfisher)
sihek_palette <- c(
  # 3x brown, 2x blue,
  "#693829", "#C85200", "#FFBC79", "#27408B", "#5FA2CE",
  # 2x turqoise, 2x gray, 1x green
  "#067E79", "#54BFB7", "#262626", "#C8D0D9", "#388E3C",
  # 2x brown, 2x blue,
  "#A0522D", "#FFA54F", "#104E8B", "#5480B5",
  # 2x turqoise, 2x gray, 2x green
  "#0A9086", "#71D1CC", "#57606C", "#A3ACB9", "#1B5E20", "#4CAF50",
  # 2x brown, 3x blue,
  "#894B33", "#FC7D0B", "#3D619D", "#1170AA", "#A3CCE9",
  # 2x turqoise, 1x gray, 2x green
  "#00688B", "#0AA398", "#7B848F", "#2E7D32", "#81C784"
)

# Map specific hex codes to taxa and island categories
colors_group <- setNames(sihek_palette[1:8], all_groups)

  # Version of group colors with "Clean Title" names for plot labels
  colors_group_cap <- colors_group
  names(colors_group_cap) <- str_to_title(str_replace(names(colors_group_cap), "_", " "))

colors_island <- setNames(sihek_palette[c(11, 14, 16, 18, 19)], all_islands)

colors_logic <- c(
  "TRUE"  = sihek_palette[15],
  "FALSE" = sihek_palette[12]
)

colors_size <- c(
  "none"  = sihek_palette[12],
  "small" = sihek_palette[27],
  "both"  = sihek_palette[18],
  "large" = sihek_palette[26]
)

#   ________________________________________________________________________________________________
#   Load data                                                                                   ####
#   ________________________________________________________________________________________________

# cleaned_ACO_data  - 02/04/06
# cleaned_meta_data - 02/04/06
# cleaned_taxa_data - 04
file_current_rdata <- paste0(
  "./data/cleaned/data_round_", params$monitoring_round_nr, "_cleaned.RData"
)
load(file_current_rdata)

# processed_long_data    - 02/06
# processed_percent_data - 02/06
# processed_summary_data - 02/06
file_processed_rdata <- paste0(
  "./data/processed/processed_data_round_", params$monitoring_round_nr, ".RData"
)
load(file_processed_rdata)

# Subset data based on user-defined parameters for current report scope
processed_long_data <- processed_long_data %>%
  filter(group %in% params$group)
processed_percent_data <- processed_percent_data %>%
  filter(island %in% params$island)
processed_summary_data <- processed_summary_data %>%
  filter(group %in% params$group)

# history_long_data - 03/06
load("./data/history/history_long.RData")
history_long_data <- history_data

# history_percent_data - 03
load("./data/history/history_percent.RData")
history_percent_data <- history_data

# history_summary_data - 03/06
load("./data/history/history_summary.RData")
history_summary_data <- history_data

#   ________________________________________________________________________________________________
#   Create legends                                                                              ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Group legends                                                                               ####
##  ................................................................................................

# create a dummy data frame with the groups and the black and colored icons
legend_data <- data.frame(
  group            = all_groups,
  group_name       = str_to_title(str_replace(all_groups, "_", " ")),
  group_icon_color = paste0("./labels/legend/", all_groups, "_color.png"),
  group_icon_small = paste0("./labels/legend/", all_groups, ".png")
)

# filter data frame for only groups that are analysed
legend_plot_data <- legend_data %>%
  filter(group %in% params$group)

# create a base plot with the data and the legend theme
# from this plot the legend is extracted and modified
legend_plot <- legend_plot_data %>%
  ggplot(aes(
    x = group, y = group,
    color = group
  )) +
  geom_point(size = 5) +
  legend_theme +
  scale_color_manual(
    values = colors_group,
    labels = str_to_title(str_replace(legend_plot_data$group, "_", " "))
  ) +
  labs(color = "Group")

# extract the legend twice (once for black icons, once for colored icons)
legend_black_group <- get_legend(legend_plot)
legend_color_group <- get_legend(legend_plot)

# the legend keys are points at the moment - extract number of grobs that are points
grobs_all <- which(grepl("points", legend_black_group$grobs[[1]]$grobs))

# replace the points with the icons
for (grob in 1:length(grobs_all)) {
  grob_number <- grobs_all[grob]

  # load icon and convert to rasterGrob
  key_icon_small <- rasterGrob(image_read(legend_plot_data$group_icon_small[grob]))
  key_icon_color <- rasterGrob(image_read(legend_plot_data$group_icon_color[grob]))

  # replace the point with the icon
  legend_black_group$grobs[[1]]$grobs[[grob_number]] <- key_icon_small
  legend_color_group$grobs[[1]]$grobs[[grob_number]] <- key_icon_color
}

##  ................................................................................................
##  Island legend                                                                               ####
##  ................................................................................................

### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..
### Colored legend                                                                              ####
### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..

# create a dummy data frame with the groups and the colors
legend_data <- data.frame(
  island            = all_islands,
  island_icon_color = paste0("./labels/Islands/", all_islands, "_color.png"),
  island_icon_small = paste0("./labels/Islands/", all_islands, ".png")
)

# create a base plot with the data and the legend theme
# from this plot the legend is extracted and modified
# the legend with the color icons will be used with all islands and not just the ones included in
# the analysis
legend_plot <- legend_data %>%
  ggplot(aes(
    x = island, y = island,
    color = island
  )) +
  geom_point(size = 5) +
  legend_theme +
  scale_color_manual(
    values = colors_island,
    labels = names(all_islands)
  ) +
  labs(color = "Island")

# extract the legend
legend_color_island <- get_legend(legend_plot)

# the legend keys are points at the moment - extract number of grobs that are points
grobs_all <- which(grepl("points", legend_color_island$grobs[[1]]$grobs))

# replace the points with the icons
for (grob in 1:length(grobs_all)) {
  grob_number <- grobs_all[grob]

  # load icon and convert to rasterGrob
  key_icon_color <- rasterGrob(image_read(legend_data$island_icon_color[grob]))

  # replace the point with the icon
  legend_color_island$grobs[[1]]$grobs[[grob_number]] <- key_icon_color
}

### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..
### Black legend                                                                                ####
### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..

# filter data frame for only islands that are analysed
legend_plot_data <- legend_data %>%
  filter(island %in% params$island)

# create a base plot with the data and the legend theme
# from this plot the legend is extracted and modified
legend_plot <- legend_plot_data %>%
  ggplot(aes(
    x = island, y = island,
    color = island
  )) +
  geom_point(size = 5) +
  legend_theme +
  scale_color_manual(
    values = colors_island,
    labels = names(all_islands)
  ) +
  labs(color = "Island")

# extract the legend
legend_black_island <- get_legend(legend_plot)

# the legend keys are points at the moment - extract number of grobs that are points
grobs_all <- which(grepl("points", legend_black_island$grobs[[1]]$grobs))

# replace the points with the icons
for (grob in 1:length(grobs_all)) {
  grob_number <- grobs_all[grob]

  # load icon and convert to rasterGrob
  key_icon_small <- rasterGrob(image_read(legend_plot_data$island_icon_small[grob]))

  # replace the point with the icon
  legend_black_island$grobs[[1]]$grobs[[grob_number]] <- key_icon_small
}

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

rm(history_data, file_current_rdata, file_processed_rdata)
rm(
  key_icon_small, key_icon_color, legend_data, legend_plot,
  legend_plot_data, grobs_all, grob_number, grob
)
