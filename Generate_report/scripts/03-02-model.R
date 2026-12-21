#   ________________________________________________________________________________________________
#   Prepare the data frames                                                                     ####
#   ________________________________________________________________________________________________

# Reshape summary and raw count data into long format for glmer modeling.

# summary data
# remove the date columns
# pivot the count data frame to long format
# mutate the round_nr column to numeric and set the island to a factor
# join the date_df to get the weeks_numeric
history_summary_long <- history_summary_data %>%
  select(-c(starts_with("date_"))) %>%
  pivot_longer(starts_with("count_"),
    names_to = c(".value", "round_nr"), names_sep = "_"
  ) %>%
  mutate(
    round_nr = as.numeric(round_nr),
    island = as.factor(island)
  ) %>%
  left_join(date_df %>% select(round_nr, weeks_numeric, date),
    by = "round_nr"
  )

# count data
# select the columns of interest
# pivot the count data frame to long format
# mutate the round_nr column to numeric and set the island to a factor
# join the date_df to get the weeks_numeric
history_long_long <- history_long_data %>%
  select(group, island, starts_with("Number_")) %>%
  pivot_longer(starts_with("Number_"),
    names_to = c(".value", "round_nr"), names_sep = "_"
  ) %>%
  mutate(
    round_nr = as.numeric(round_nr),
    island = as.factor(island)
  ) %>%
  left_join(date_df %>% select(round_nr, weeks_numeric, date),
    by = "round_nr"
  )

#   ________________________________________________________________________________________________
#   Statistical Modeling (GLMM)                                                                 ####
#   ________________________________________________________________________________________________

# We use a two-pronged approach for each phylum:
# 1. Binomial GLMM: Models the probability of detection (Presence/Absence).
# 2. Poisson GLMM: Models the abundance/intensity (Counts) where detected.
# Random effect (1 | island) accounts for spatial autocorrelation and site-specific variance.

for (phylum in params$group) {
  # filter for the group, all the entries that are either "P" or have a "count" and remove NAs
  # uncount the data frame to get the number of rows equal to the count
  history_summary_filtered <- history_summary_long %>%
    filter(group == phylum, size == "either", !is.na(count)) %>%
    uncount(count)

  # filter for the group and remove NAs
  history_long_filtered <- history_long_long %>%
    filter(group == phylum, !is.na(Number))

  # fit the models
  model_binomial <- lme4::glmer(detected ~ weeks_numeric + (1 | island),
    data = history_summary_filtered, family = binomial
  )
  model_poisson <- lme4::glmer(Number ~ weeks_numeric + (1 | island),
    data = history_long_filtered, family = poisson
  )

  ##  ..............................................................................................
  ##  Prediction Grid Generation                                                                ####
  ##  ..............................................................................................

  # filter the date_df to only include the weeks_numeric of the analyzed surveys
  date_df_filtered <- date_df %>%
    filter(round_nr %in% history_long_filtered$round_nr)

  # get the unique weeks and dates for the predictions
  # middle points between two surveys and time buffer at the beginning and end
  rep_length <- length(unique(history_long_filtered$island))
  new_weeks <- unique(c(date_df_filtered$weeks_numeric_min, date_df_filtered$weeks_numeric_max))
  new_weeks <- new_weeks[2:(length(new_weeks) - 1)]
  new_date <- unique(c(date_df_filtered$date_min, date_df_filtered$date_max))
  new_date <- new_date[2:(length(new_date) - 1)]

  # add the new weeks and dates to the original data frame
  model_prediction_binomial <- history_summary_filtered %>%
    add_row(
      weeks_numeric = rep(new_weeks, times = rep_length),
      island = rep(unique(history_summary_filtered$island), each = length(new_weeks)),
      date = rep(new_date, times = rep_length)
    )

  model_prediction_poisson <- history_long_filtered %>%
    add_row(
      weeks_numeric = rep(new_weeks, times = rep_length),
      island = rep(unique(history_long_filtered$island), each = length(new_weeks)),
      date = rep(new_date, times = rep_length)
    )

  # predictions and confidence intervals
  model_prediction_binomial <- predict_glmer_ci(
    model_binomial,
    model_prediction_binomial,
    "binomial"
  )

  model_prediction_poisson <- predict_glmer_ci(
    model_poisson,
    model_prediction_poisson,
    "poisson"
  )

  ##  ..............................................................................................
  ##  Plotting                                                                                  ####
  ##  ..............................................................................................

  # presence/absence model
  # bar plot of the percentages of ACOs with or without individuals
  # remove NA since these are the predictions
  # ribbon of the confidence interval
  # line of the fitted values
  # add a line where the surveys took place and add their labels
  # choose the right colors
  # change the y-axis limits to include 0
  # add the x-axis limits and labels, and the history_theme
  plot_model_binomial <- model_prediction_binomial %>%
    ggplot(aes(x = weeks_numeric)) +
    geom_bar(
      data = model_prediction_binomial %>%
        filter(!is.na(detected)),
      aes(fill = detected),
      position = "fill", alpha = 0.75
    ) +
    geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper),
      fill = sihek_palette[15], alpha = 0.2
    ) +
    geom_line(aes(y = fit_response),
      color = sihek_palette[12], linewidth = 1
    ) +
    v_line +
    add_label(nrow(model_prediction_binomial) - length(params$monitoring_history)) +
    scale_fill_manual(values = colors_logic, labels = c("No", "Yes")) +
    x_limits +
    scale_y_continuous(labels = label_percent()) +
    history_theme +
    labs(
      x = "Date", y = "Probability",
      title = paste0(
        "Model: probability of detection of ",
        str_to_title(str_replace(phylum, "_", " "))
      ),
      fill = "Detection"
    )

  # Absolut counts model
  # plot all counts as points
  # ribbon of the confidence interval
  # line of the fitted values
  # add a line where the surveys took place and add their labels
  # choose the right colors
  # change the y-axis limits to include 0
  # add the x-axis limits and labels, and the history_theme
  plot_model_poisson <- model_prediction_poisson %>%
    ggplot(aes(x = weeks_numeric, y = Number)) +
    geom_jitter(aes(color = island),
      position = position_jitter(height = 0), size = 3
    ) +
    geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper),
      fill = sihek_palette[15], alpha = 0.2
    ) +
    geom_line(aes(y = fit_response),
      color = sihek_palette[12], linewidth = 1
    ) +
    v_line +
    add_label(nrow(model_prediction_poisson) - length(params$monitoring_history)) +
    scale_color_manual(values = colors_island) +
    scale_y_continuous(limits = c(0, NA)) +
    x_limits +
    history_theme +
    labs(
      x = "Date", y = "Abundance",
      title = paste0(
        "Model: abundance of ",
        str_to_title(str_replace(phylum, "_", " ")), " (where detected)"
      ),
      color = "Island"
    )

  # change key of legend to icons
  plot_model_poisson <- add_special_legend(plot_model_poisson, legend_color_island)

  ##  ..............................................................................................
  ##  Save data                                                                                 ####
  ##  ..............................................................................................

  # add the model data to the list
  model_list_binomial$model_data[[phylum]] <- model_prediction_binomial %>%
    select(c(round_nr, date, fit_response, ci_lower, ci_upper))

  model_list_poisson$model_data[[phylum]] <- model_prediction_poisson %>%
    select(c(round_nr, date, fit_response, ci_lower, ci_upper))

  # add the model summary to the list
  model_list_binomial$model_summary[[phylum]] <- summary(model_binomial)
  model_list_poisson$model_summary[[phylum]] <- summary(model_poisson)

  # add the coefficients to the list
  model_list_binomial$model_coefficients[[phylum]] <-
    model_list_binomial$model_summary[[phylum]]$coefficients
  model_list_poisson$model_coefficients[[phylum]] <-
    model_list_poisson$model_summary[[phylum]]$coefficients

  # add the plots to the list
  all_plots$history$model_plots$binomial_model_plots[[phylum]] <- plot_model_binomial
  all_plots$history$model_plots$poisson_model_plots[[phylum]] <- plot_model_poisson
}

#   ________________________________________________________________________________________________
#   Create data frame for coefficients                                                          ####
#   ________________________________________________________________________________________________

# bind the rows from the list to a data frame
# put the row names into a column and separate them
# choose only the weeks coefficients
# rename column
# calculate percentage change from the coefficient
binomial_model_coefficients <- do.call(
  rbind.data.frame,
  model_list_binomial$model_coefficients
) %>%
  rownames_to_column("temp_name") %>%
  separate(
    col = temp_name,
    into = c("group", "term"), sep = "\\."
  ) %>%
  filter(term == "weeks_numeric") %>%
  rename(estimate = "Estimate", SE = "Std. Error", zval = "z value", pval = "Pr(>|z|)") %>%
  mutate(percentage_change = (exp(estimate) - 1) * 100)

poisson_model_coefficients <- do.call(
  rbind.data.frame,
  model_list_poisson$model_coefficients
) %>%
  rownames_to_column("temp_name") %>%
  separate(
    col = temp_name,
    into = c("group", "term"), sep = "\\."
  ) %>%
  filter(term == "weeks_numeric") %>%
  rename(estimate = "Estimate", SE = "Std. Error", zval = "z value", pval = "Pr(>|z|)") %>%
  mutate(percentage_change = (exp(estimate) - 1) * 100)

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

# clean up
rm(date_df_filtered, rep_length, new_weeks, new_date, phylum)
rm(history_summary_long, history_long_long)
rm(history_long_filtered, model_poisson, model_prediction_poisson, plot_model_poisson)
rm(history_summary_filtered, model_binomial, model_prediction_binomial, plot_model_binomial)
