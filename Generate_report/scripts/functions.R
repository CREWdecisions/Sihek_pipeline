#   ________________________________________________________________________________________________
#   Create Weather Condition Count Tables                                                       ####
#   ________________________________________________________________________________________________
#' Create Weather Condition Count Tables
#'
#' @description
#' Generates a frequency table for weather-related columns (e.g., clouds, rain, wind) 
#' and calculates a "Missing/NA" row based on the total number of expected patches.
#'
#' @param df A data frame containing the weather observation data.
#' @param data_column Character. The name of the column to summarize (e.g., \code{"clouds"}, 
#' \code{"rain"}, or \code{"wind"}).
#' 
#' @details
#' The function summarizes the frequency of each condition and then appends a row 
#' representing missing observations. The number of missing observations is calculated 
#' by subtracting the sum of existing counts from the total number of unique patches 
#' found in the meta-data.
#'
#' @note 
#' This function relies on a global object \code{cleaned_meta_data}. Ensure this 
#' data frame is loaded in your environment before calling the function.
#'
#' @return 
#' A data frame with two columns: \code{Condition} and \code{Count}. The "NA" and "0" 
#' values are styled using \code{kableExtra::cell_spec} for consistent reporting.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' # Requires cleaned_meta_data to be present in the environment
#' rain_stats <- create_count_table(weather_df, "rain")
#' }
create_count_table <- function(df, data_column) {
  count_table <- as.data.frame(table(df[[data_column]]))
  names(count_table) <- c("Condition", "Count")
  count_table <- add_row(count_table,
    Condition = cell_spec(NA, color = "#A3ACB9", italic = TRUE),
    Count = (length(unique(cleaned_meta_data$patch)) - sum(count_table$Count))
  ) %>%
    mutate(Count = ifelse(Count == 0, cell_spec(0, color = "#A3ACB9", italic = TRUE), Count))
  return(count_table)
}

#   ________________________________________________________________________________________________
#   Generate Buffered or Midpoint-Shifted Ranges                                                ####
#   ________________________________________________________________________________________________
#' Generate Buffered or Midpoint-Shifted Ranges
#'
#' @description
#' Calculates dynamic range boundaries by either shifting forward (to find a maximum-like 
#' value) or backward (to find a minimum-like value). It uses midpoints between 
#' observations or a fixed buffer for terminal values.
#'
#' @param data_column A numeric vector (usually a time or coordinate column).
#' @param time_buffer Numeric. The buffer to add/subtract when no adjacent observation 
#' exists (i.e., at the start or end of the vector).
#' @param statistic Character. Either \code{"max"} for a forward shift (lead) or 
#' \code{"min"} for a backward shift (lag).
#' 
#' @details
#' For \code{"max"}: Uses the midpoint between the current value and the next value 
#' (\code{lead}). If no next value exists, it adds the \code{time_buffer}.
#' 
#' For \code{"min"}: Uses the midpoint between the current value and the previous value 
#' (\code{lag}). If no previous value exists, it subtracts the \code{time_buffer}.
#'
#' @return 
#' A numeric vector of the same length as \code{data_column} containing the shifted values.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' dates <- c(10, 20, 30)
#' # Returns midpoints 15, 25 and end-buffer 35
#' generate_range(dates, time_buffer = 5, statistic = "max")
#' }
generate_range <- function(data_column, time_buffer, statistic) {
  if (statistic == "max") {
    shifted_value <- data.table::shift(data_column, n = 1, fill = NA, type = "lead")
    result <- ifelse(is.na(shifted_value),
      data_column + time_buffer,
      shifted_value + (data_column - shifted_value) / 2
    )
  } else if (statistic == "min") {
    shifted_value <- data.table::shift(data_column, n = 1, fill = NA, type = "lag")
    result <- ifelse(is.na(shifted_value),
      data_column - time_buffer,
      shifted_value + (data_column - shifted_value) / 2
    )
  }
  return(result)
}

#   ________________________________________________________________________________________________
#   Add Monitoring Round Labels to a ggplot Layer                                               ####
#   ________________________________________________________________________________________________
#' Add Monitoring Round Labels to a ggplot Layer
#'
#' @description
#' Creates a \code{ggplot2::geom_label} layer specifically designed to display monitoring 
#' round numbers at their respective historical dates.
#'
#' @param rep_length Integer. The number of \code{NA} values to append to the labels and 
#' x-coordinates. This is typically used to align lengths with other plot aesthetics.
#' 
#' @details
#' This function filters \code{date_df} based on the rounds present in 
#' \code{params$monitoring_history}. It places labels at \code{y = 0} with a gray 
#' background and white text.
#'
#' @note 
#' This function relies on the global objects \code{date_df} (containing columns 
#' \code{round_nr} and \code{weeks_numeric}) and \code{params} (containing 
#' \code{monitoring_history}).
#'
#' @return 
#' A \code{ggplot2} layer object (\code{GeomLabel}) that can be added to a plot 
#' using the \code{+} operator.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' # Assuming date_df and params are in the environment:
#' ggplot(df, aes(x = weeks_numeric, y = value)) +
#'   geom_line() +
#'   add_label(rep_length = 5)
#' }
add_label <- function(rep_length) {
  new_label <- geom_label(
    label = c(date_df$round_nr[date_df$round_nr %in% params$monitoring_history], rep(NA, rep_length)),
    x = c(date_df$weeks_numeric[date_df$round_nr %in% params$monitoring_history], rep(NA, rep_length)),
    # Anchor the label bottom at zero so the whole box lies inside the panel.
    y = 0, vjust = 0, color = "white", fill = "gray", na.rm = TRUE
  )
  return(new_label)
}

#   ________________________________________________________________________________________________
#   Add a Second Legend to a ggplot Figure                                                      ####
#   ________________________________________________________________________________________________
#' Add a Second Legend to a ggplot Figure
#'
#' @description
#' This function manually combines two separate legend grobs and inserts them into a 
#' ggplot object's layout. It handles centering by calculating widths and heights 
#' dynamically using \code{gtable}. Used to add a legend with black or colored icons to a plot.
#'
#' @param figure A \code{ggplot} object that contains the primary legend.
#' @param additional_legend A grob (typically extracted via \code{get_legend}) representing 
#' the second legend to be added.
#' 
#' @details
#' The function extracts the underlying \code{grob} structure of the figure, calculates 
#' the bounding boxes for both legends, and creates a new \code{gtable} to house both. 
#' It adjusts the layout of the final figure to accommodate the expanded legend space.
#'
#' @return 
#' A \code{gtable} object (grob). Note: This is no longer a ggplot object and 
#' should be drawn using \code{grid.draw()} or saved via \code{ggsave()}.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' library(cowplot)
#' 
#' p1 <- ggplot(mtcars, aes(mpg, disp, color = factor(cyl))) + geom_point()
#' p2 <- ggplot(mtcars, aes(mpg, disp, fill = factor(am))) + geom_tile()
#' 
#' leg2 <- get_legend(p2)
#' final_grob <- add_second_legend(p1, leg2)
#' 
#' grid::grid.newpage()
#' grid::grid.draw(final_grob)
#' }
# Compose the complete plot and legends without depending on ggplot grob indices.
# A separate full-width title row prevents titles colliding with the legend.
compose_report_figure <- function(figure, legends) {
  figure_title <- figure$labels$title
  body <- figure + ggplot2::labs(title = NULL) +
    ggplot2::theme(legend.position = "none",
                   plot.margin = ggplot2::margin(8, 8, 8, 8))
  legends <- Filter(function(x) !is.null(x), legends)
  if (length(legends)) {
    legend_panel <- cowplot::plot_grid(plotlist = legends, ncol = 1,
      rel_heights = vapply(legends, function(x) {
        max(1, grid::convertHeight(sum(x$heights), "cm", valueOnly = TRUE))
      }, numeric(1)))
    body <- cowplot::plot_grid(body, legend_panel, nrow = 1,
                              rel_widths = c(0.62, 0.38))
  }
  if (is.null(figure_title) || !nzchar(figure_title)) return(body)
  figure_title <- stringr::str_wrap(figure_title, width = 64)
  title_panel <- cowplot::ggdraw() + cowplot::draw_label(
    figure_title, x = 0.02, hjust = 0, fontface = "bold", size = 17)
  cowplot::plot_grid(title_panel, body, ncol = 1,
    rel_heights = c(0.10 + 0.035 * lengths(regmatches(figure_title,
      gregexpr("\n", figure_title, fixed = TRUE))), 1))
}

add_second_legend <- function(figure, additional_legend) {
  original_legend <- cowplot::get_legend(figure)
  compose_report_figure(figure, list(original_legend, additional_legend))
}

#   ________________________________________________________________________________________________
#   Replace a Plot Legend with a Custom Special Legend                                          ####
#   ________________________________________________________________________________________________
#' Replace a Plot Legend with a Custom Special Legend
#'
#' @description
#' This function takes a ggplot object and replaces its existing legend (grob 15) with a 
#' pre-constructed \code{gtable} object. It also adds a fixed margin between the plot 
#' panel and the new legend.
#'
#' @param figure A \code{ggplot} object. The plot should ideally already have a legend 
#' placeholder to ensure the internal \code{gtable} indices align.
#' @param special_legend A \code{gtable} or \code{grob} object representing the new 
#' legend to be inserted.
#' 
#' @details
#' This function performs direct manipulation on the underlying \code{gtable} of the 
#' ggplot object. Legacy implementation notes (the current implementation uses composition):
#' \itemize{
#'   \item \code{widths[10]}: Set to a fixed 11 points to provide padding.
#'   \item \code{widths[11]}: Set to the total width of the \code{special_legend}.
#'   \item \code{grobs[[15]]}: Replaced with the \code{special_legend}.
#' }
#'
#' @return 
#' A \code{gtable} object (grob) containing the modified plot. This object can be 
#' rendered using \code{grid::grid.draw()} or saved with \code{ggplot2::ggsave()}.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' p1 <- ggplot(mtcars, aes(mpg, disp, color = factor(cyl))) + geom_point()
#' 
#' # Assuming 'my_custom_gtable' was created elsewhere
#' final_plot <- add_special_legend(p1, my_custom_gtable)
#' 
#' plot(final_plot)
#' }
add_special_legend <- function(figure, special_legend) {
  compose_report_figure(figure, list(special_legend))
}

#   ________________________________________________________________________________________________
#   Stylize Data Frame Columns for Kable Output                                                 ####
#   ________________________________________________________________________________________________
#' Stylize Data Frame Columns for Kable Reports
#'
#' @description
#' This function applies conditional styling to a data column using \code{kableExtra::cell_spec}. 
#' It handles formatting for NAs, dates, and specific categorical types with color mapping.
#'
#' @param data_column A vector (column) from a data frame to be formatted.
#' @param type Character. The format type to apply. Must be one of: 
#' \code{"na"}, \code{"date"}, \code{"logic"}, \code{"group"}, \code{"island"}, or \code{"size"}.
#' @param colors A named character vector where names match unique values in the column 
#' and values are hex colors (e.g., \code{c("Active" = "#00FF00")}). Default is \code{NULL}.
#'
#' @details
#' \itemize{
#'   \item \code{"na"}: Missing values become grey and italic.
#'   \item \code{"date"}: Dates are formatted to \code{"%d-%m-%Y"} and NAs are styled.
#'   \item \code{"group"}: Replaces underscores with spaces and converts to title case.
#'   \item \code{"logic", "island", "size"}: Maps values directly to the \code{colors} argument.
#' }
#' 
#' @note 
#' When using this function, you must set \code{escape = FALSE} in your final 
#' \code{kbl()} or \code{kable()} call to render the HTML/LaTeX styling correctly.
#'
#' @return 
#' A character vector containing the formatted strings (HTML/LaTeX code) for the column.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' df$status <- convert_table(df$status, type = "logic", colors = c("Yes" = "green", "No" = "red"))
#' knitr::kable(df, escape = FALSE)
#' }
convert_table <- function(data_column, type, colors = NULL) {
  # when the column has NA they should be italic and grey
  if (type == "na") {
    data_column <- ifelse(is.na(data_column),
      cell_spec(NA, color = "#A3ACB9", italic = TRUE),
      cell_spec(data_column, italic = FALSE)
    )

    # when there are NA in a date column they should also be italic and grey
    # but the other entries should be of a date format
  } else if (type == "date") {
    data_column <- ifelse(is.na(data_column),
      cell_spec(NA, color = "#A3ACB9", italic = TRUE),
      cell_spec(format(data_column, "%d-%m-%Y"), italic = FALSE)
    )

    # when there are specific colors for the entries change them
    # for the group also change the entry to a nice display
  } else if (type %in% c("logic", "group", "island", "size")) {
    if (type == "group") {
      data_column <- str_to_title(str_replace(data_column, "_", " "))
    }
    data_column <- map_chr(data_column, ~ cell_spec(.x, color = colors[.x]))
  }
  return(data_column)
}

#   ________________________________________________________________________________________________
#   Format and Style Data Frames                                                                ####
#   ________________________________________________________________________________________________
#' Format and Style Data Frames
#'
#' @description
#' A wrapper for \code{kableExtra::kbl} that applies a standardized "minimal" style to 
#' tables. It supports row collapsing, custom headers, and scrolling boxes while ensuring LaTeX
#' compatibility for long tables.
#'
#' @param df The data frame to be displayed.
#' @param col_names Character vector. Specific names for the columns. Defaults to \code{NULL}.
#' @param collapse_columns Numeric vector. The indices of columns to collapse 
#' (via \code{collapse_rows}). Defaults to \code{NULL}.
#' @param scroll_box Logical. If \code{NULL} (default), adds a 500px scroll box. Set to \code{FALSE}
#' to disable the scroll box.
#' @param header_above A named numeric vector for \code{add_header_above}. Defaults to \code{NULL}.
#' @param caption Character. The table caption. Defaults to \code{NULL}.
#' @param fixed_width_cols Numeric. The index of the column with specific width.
#' @param col_width String. The size of the specified column.
#'
#' @details
#' The function forces \code{escape = FALSE}, which is necessary if you have pre-styled 
#' your columns using the \code{convert_table} function. It also includes 
#' \code{repeat_header} for LaTeX, ensuring headers appear on every page of a \code{longtable}.
#'
#' @return 
#' A \code{kable} object styled for HTML or LaTeX output.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' format_table(mtcars, col_names = toupper(names(mtcars)), caption = "Motor Trend Car Road Tests")
#' }
format_table <- function(
  df,
  col_names = NULL,
  collapse_columns = NULL,
  scroll_box = NULL,
  header_above = NULL,
  caption = NULL,
  fixed_width_cols = NULL,
  col_width = NULL
) {
  row.names(df) <- NULL

  is_latex <- knitr::is_latex_output()

  # basic kbl output
  kbl_output <- kbl(df,
    col.names = col_names,
    booktabs = TRUE,
    longtable = TRUE,
    escape = FALSE,
    caption = caption,
    format = if(is_latex) "latex" else "html"
  )

  # collaps columns
  if (!is.null(collapse_columns)) {
    kbl_output <- kbl_output %>%
      collapse_rows(
        columns = collapse_columns, valign = "top",
        row_group_label_position = "first", 
        latex_hline = "custom", 
        custom_latex_hline = collapse_columns
      )
  }

  # add styling to the kbl table
  if (is_latex) {
    kbl_output <- kableExtra::kable_styling(kbl_output,
      latex_options = "repeat_header", font_size = 8)
    heading_names <- if (is.null(col_names)) names(df) else col_names
    column_weights <- ifelse(grepl("notes|photo|taxon|group|island|observers",
      heading_names, ignore.case = TRUE), 2, 1)
    # Use plain cm widths: kableExtra re-parses the alignment after every
    # column_spec() call and can fail on widths containing LaTeX commands.
    in_landscape <- isTRUE(get0("sihek_appendix_landscape", inherits = TRUE,
                                ifnotfound = FALSE))
    table_budget_cm <- if (in_landscape) 22 else 14
    content_budget_cm <- max(4, table_budget_cm - 0.43 * ncol(df))
    for (column in seq_len(ncol(df))) {
      column_width <- sprintf("%.3fcm", content_budget_cm *
        column_weights[column] / sum(column_weights))
      kbl_output <- kableExtra::column_spec(kbl_output, column, width = column_width)
    }
  } else {
    kbl_output <- kbl_output %>% kable_minimal()
  }


  if (!is_latex) {
    sb_height <- if(is.null(scroll_box)) "500px" else scroll_box
    kbl_output <- kbl_output %>% scroll_box(height = sb_height)
  }

  # add a additional header
  if (!is.null(header_above)) {
    kbl_output <- kbl_output %>%
      add_header_above(header_above)
  }

  return(kbl_output)
}

#   ________________________________________________________________________________________________
#   Predict and Calculate Confidence Intervals for GLMER Models                                 ####
#   ________________________________________________________________________________________________
#' Predict and Calculate Confidence Intervals for GLMER Models
#'
#' @description
#' Calculates predicted values and confidence intervals for \code{glmer} models. 
#' Uses the delta method (link scale) for Poisson models and parametric 
#' bootstrapping for Binomial models.
#'
#' @param model A fitted \code{glmerMod} object from the \code{lme4} package.
#' @param newdata A data frame containing the predictor values for which to predict.
#' @param model_type Character. Either \code{"poisson"} or \code{"binomial"}.
#' @param level Numeric. The confidence level (e.g., 0.95). Defaults to 0.95.
#' @param nsim Integer. Number of bootstrap simulations (used for binomial only). 
#' Defaults to 1000.
#' @param seed Integer. Seed for reproducibility during bootstrapping. Defaults to 8.
#'
#' @details
#' For \code{"poisson"}, CIs are calculated on the link scale using standard errors 
#' and then back-transformed. For \code{"binomial"}, \code{lme4::bootMer} performs 
#' parametric bootstrapping to estimate quantiles. Note: \code{re.form = NA} is 
#' used to provide population-level predictions (ignoring random effects).
#'
#' @return 
#' A data frame combining \code{newdata} with predicted values (\code{fit_response}) 
#' and confidence limits (\code{ci_lower}, \code{ci_upper}).
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' # Poisson example
#' results <- predict_glmer_ci(mod_pois, new_data, model_type = "poisson")
#' }
predict_glmer_ci <- function(model, newdata, model_type, level = 0.95, nsim = 1000, seed = 8) {
  # Check model class
  if (!inherits(model, "glmerMod")) stop("Model must be a glmer() fit")

  # Confidence level
  alpha <- (1 - level) / 2
  probs <- c(alpha, 1 - alpha)
  z_value <- qnorm(1 - alpha)

  # Set seed for reproducibility
  set.seed(seed)

  if (model_type == "poisson") {
    preds <- predict(model, newdata, re.form = NA, type = "link", se.fit = TRUE)

    out <- newdata %>%
      mutate(
        fit_link = preds$fit,
        se_fit = preds$se.fit,
        fit_response = exp(fit_link),
        ci_lower = exp(fit_link - z_value * se_fit),
        ci_upper = exp(fit_link + z_value * se_fit),
        Number = ifelse(round_nr %in% params$monitoring_history, Number, NA),
        round_nr = ifelse(round_nr %in% params$monitoring_history, round_nr, NA)
      )
  } else if (model_type == "binomial") {
    # Prediction function (returns predicted probabilities on response scale)
    pred_fun <- function(fit) {
      predict(fit, newdata = newdata, type = "response", re.form = NA)
    }

    # Bootstrap simulation
    boot_out <- lme4::bootMer(model, pred_fun,
      nsim = nsim, use.u = FALSE, type = "parametric", parallel = "multicore"
    )

    # Calculate predicted mean + CI
    preds <- pred_fun(model) # original predictions
    ci_mat <- apply(boot_out$t, 2, quantile, probs = probs)

    # Combine into data.frame
    out <- cbind(newdata, fit_response = preds, ci_lower = ci_mat[1, ], ci_upper = ci_mat[2, ])
  }
  return(out)
}
