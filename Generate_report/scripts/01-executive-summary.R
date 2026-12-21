#   ________________________________________________________________________________________________
#   Current Monitoring Round                                                                    ####
#   ________________________________________________________________________________________________

##  ................................................................................................
## Presence and size proportion statistics                                                     ####
##  ................................................................................................

# Summarize detection counts and calculate percentage of size classes per group.
# 'either' and 'FALSE' detections are excluded to focus on confirmed size traits.
statistics_summary_data <- processed_summary_data %>%
  filter(size != "either", detected == TRUE) %>%
  group_by(group, size) %>%
  summarise(group_sum = sum(count, na.rm = TRUE)) %>%
  group_by(group) %>%
  mutate(
    new_group_sum = sum(group_sum, na.rm = TRUE),
    percent = (group_sum / new_group_sum) * 100,
    percent = round(percent, 2)
  ) %>%
  ungroup()

# Identify extremes for reporting (Most/Least seen overall and specifically Large individuals)
# Note: 'with_ties = TRUE' ensures we don't arbitrarily drop groups with identical stats.
most_seen <- statistics_summary_data %>%
  filter(size != "none") %>%
  group_by(group) %>%
  summarize(percent = sum(percent)) %>%
  slice_max(order_by = percent, n = 1, with_ties = TRUE)

least_seen <- statistics_summary_data %>%
  filter(size != "none") %>%
  group_by(group) %>%
  summarize(percent = sum(percent)) %>%
  slice_min(order_by = percent, n = 1, with_ties = TRUE)

most_large_individuals <- statistics_summary_data %>%
  filter(size %in% c("large", "both")) %>%
  group_by(group) %>%
  summarize(percent = sum(percent)) %>%
  slice_max(order_by = percent, n = 1, with_ties = TRUE)

least_large_individuals <- statistics_summary_data %>%
  filter(size %in% c("large", "both")) %>%
  group_by(group) %>%
  summarize(percent = sum(percent)) %>%
  slice_min(order_by = percent, n = 1, with_ties = TRUE)

##  ................................................................................................
## Absolute numbers statistics                                                                 ####
##  ................................................................................................

# Generate descriptive statistics for abundance across all groups
taxa_data_abundance <- processed_long_data %>%
  group_by(group) %>%
  summarize(
    median = median(Number, na.rm = TRUE),
    mean = round(mean(Number, na.rm = TRUE), 2),
    sd = round(sd(Number, na.rm = TRUE), 2),
    quantile_25 = quantile(Number, 0.25, na.rm = TRUE),
    quantile_75 = quantile(Number, 0.75, na.rm = TRUE),
    min = min(Number, na.rm = TRUE),
    max = max(Number, na.rm = TRUE),
    n = n(),
    na = sum(is.na(Number))
  )

most_abundant <- taxa_data_abundance %>%
  slice_max(order_by = mean, n = 1, with_ties = TRUE)

least_abundant <- taxa_data_abundance %>%
  slice_min(order_by = mean, n = 1, with_ties = TRUE)

# Calculate global benchmark averages across all taxa groups
global_statistic <- taxa_data_abundance %>%
  summarise(
    global_mean = round(mean(mean, na.rm = TRUE), 2),
    global_sd = round(sd(mean, na.rm = TRUE), 2)
  )

##  ................................................................................................
## Species composition statistics                                                              ####
##  ................................................................................................

# extract row of most abundant group on an island
island_max <- processed_percent_data %>%
  filter(island == params$island[1]) %>%
  slice_max(order_by = sum_percent, n = 1, with_ties = TRUE)

# extract row of least abundant group on an island
island_min <- processed_percent_data %>%
  filter(island == params$island[1]) %>%
  slice_min(order_by = sum_percent, n = 1, with_ties = TRUE)

#   ________________________________________________________________________________________________
#   History                                                                                     ####
#   ________________________________________________________________________________________________

# Config: Defines the temporal 'padding' for plot x-axes (7 days = 1 week)
time_buffer <- 7

##  ................................................................................................
##  Date data frame                                                                             ####
##  ................................................................................................

# create data frame that contains the date information for the x-axis of the plots
# calculate the points between two monitoring rounds
# the '_min' columns are points between time_buffer-1, 1-2, 2-3, 3-4, etc.
# the '_max' columns are points between 1-2, 2-3, 3-4, ..., n-time_buffer
# at beginning of the '_min' and end of '_max' a time buffer is added/subtracted
# date_numeric: is the time since 1970-01-01 in weeks
# weeks_numeric: is the time since the first monitoring round in weeks
date_df <- history_long_data %>%
  select(starts_with("date_")) %>%
  pivot_longer(everything(),
    names_to = c(".value", "round_nr"), names_pattern = "(.*)_(.*)"
  ) %>%
  filter(!is.na(date)) %>%
  distinct() %>%
  mutate(round_nr = as.numeric(round_nr)) %>% 
  arrange(round_nr) %>%
  mutate(
    round_nr_min = generate_range(round_nr, 0.5, "min"),
    round_nr_max = generate_range(round_nr, 0.5, "max"),
    date_numeric = as.numeric(date) / (60 * 60 * 24 * time_buffer),
    date_numeric_min = generate_range(date_numeric, time_buffer, "min"),
    date_numeric_max = generate_range(date_numeric, time_buffer, "max"),
    weeks_numeric = date_numeric - date_numeric[round_nr == 1],
    weeks_numeric_min = generate_range(weeks_numeric, time_buffer, "min"),
    weeks_numeric_max = generate_range(weeks_numeric, time_buffer, "max"),
    date_min = floor_date(
      as.POSIXct(date_numeric_min * (60 * 60 * 24 * time_buffer), tz = "UTC"), "month"
    ),
    date_max = floor_date(
      as.POSIXct(date_numeric_max * (60 * 60 * 24 * time_buffer), tz = "UTC"), "month"
    )
  )

##  ................................................................................................
##   Normalized mean abundance                                                                   ####
##  ................................................................................................

# Calculate mean abundance per patch, then aggregate to a group mean.
# NOTE: Abundance is normalized relative to Round 5.
  #pivot table so the dates and Numbers are underneath each other
  #remove the rows where there is no date
  #group by monitoring number, patch and group
  #calculate the mean of this grouping and add the date
  #group by monitoring number and group
  #calculate the mean of the mean and add the date
  #group by group
  #normalize the mean by the mean of the 5th monitoring round
  #filter for the analyzed groups and monitoring rounds
  #join the date_df to get the weeks_numeric
normalized_mean_data <- history_long_data %>%
  pivot_longer(starts_with(c("date_", "Number_")),
    names_to = c(".value", "round_nr"), names_pattern = "(.*)_(.*)") %>%
  filter(!is.na(date)) %>%
  group_by(round_nr, patch, group) %>%
  summarise(
    time_patch_group_mean = mean(Number, na.rm = TRUE),
    time_patch_group_sd = sd(Number, na.rm = TRUE),
    date = first(date)) %>%
  group_by(round_nr, group) %>%
  summarise(
    time_group_mean = mean(time_patch_group_mean, na.rm = TRUE),
    time_group_sd = sd(time_patch_group_mean, na.rm = TRUE),
    date = first(date)) %>%
  group_by(group) %>%
  mutate(
    round_nr = as.numeric(round_nr),
    normalized_mean = time_group_mean / time_group_mean[round_nr == 5],
    normalized_sd = time_group_sd / time_group_sd[round_nr == 5]) %>%
  filter(group %in% params$group, round_nr %in% params$monitoring_history) %>%
  left_join(date_df %>% select(round_nr, weeks_numeric),
    by = "round_nr")

##  ................................................................................................
## Relative abundance by Island                                                                ####
##  ................................................................................................

# this is the long version of the history_percent_data data frame
  #remove unnecessary columns - we do not need the sum or the cumulative sum
  #pivot the table so the dates, percentages and all icon columns are underneath each other
  #remove the rows where there is no date
  #arrange the data by island and group
  #group data by island and date
  #calculate the cumulative sum of the percentage and subtract the current percentage
  #calculate the cumulative sum of the percentage
  #remove icon_size, icon_path and icon_place of all but the last monitoring rounds
  #ungroup for further use
  #join the date_df to get the weeks_numeric
  #filter for the island and the analyzed monitoring rounds
percent_all_islands <- history_percent_data %>%
  select(-c(starts_with("group_sum_"), starts_with("cumulative_sum_"))) %>%
  pivot_longer(starts_with(c("date_", "sum_percent_", "icon_")),
    names_to = c(".value", "round_nr"), names_pattern = "(.*)_(.*)") %>%
  filter(!is.na(date)) %>%
  arrange(island, round_nr, desc(group)) %>%
  group_by(island, date) %>%
  mutate(
    round_nr = as.numeric(round_nr),
    sum_percent_min = cumsum(sum_percent) - sum_percent,
    sum_percent_max = cumsum(sum_percent),
    icon_size = ifelse(round_nr == max(params$monitoring_history), icon_size, NA),
    icon_path = ifelse(round_nr == max(params$monitoring_history), icon_path, NA),
    icon_place = ifelse(round_nr == max(params$monitoring_history), icon_place, NA)) %>%
  ungroup() %>%
  left_join(date_df %>% select(round_nr, weeks_numeric, weeks_numeric_min, weeks_numeric_max),
    by = "round_nr")

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Remove variables                                                                            ####
##  ................................................................................................

rm(statistics_summary_data)
rm(generate_range)

##  ................................................................................................
##  Variables in text                                                                           ####
##  ................................................................................................

# # The Parameters
# params$group
# params$include_model
# params$island
# params$monitoring_round_nr
# params$monitoring_history
#
# ## Current Monitoring Round
# str_to_title(str_replace(most_seen$group, "_", " "))
#   most_seen$percent
#
# str_to_title(str_replace(least_seen$group, "_", " "))
#   least_seen$percent
#
# str_to_title(str_replace(most_large_individuals$group, "_", " "))
#   most_large_individuals$percent
#
# str_to_title(str_replace(least_large_individuals$group, "_", " "))
#   least_large_individuals$percent
#
# str_to_title(str_replace(most_abundant$group, "_", " "))
#   most_abundant$max
#   most_abundant$mean
#   most_abundant$sd
#
# str_to_title(str_replace(least_abundant$group, "_", " "))
#   least_abundant$max
#   least_abundant$mean
#   least_abundant$sd
#
# global_statistic$global_mean
# global_statistic$global_sd
