# This script processes the excel files from the monitoring on Palmyra Atoll
# REQUIRED GLOBAL VARIABLES (from masterscript.R): 
#   - monitoring_round_nr (int): e.g., 1, 2, 3
#   - all_groups (vector): Names corresponding to the taxa list in 'group_taxa'
# REQUIRED PACKAGES: tidyverse (dplyr, readr, stringr, tidyr, lubridate), readxl, cli, janitor, hms

#   ________________________________________________________________________________________________
#   Variables                                                                                   ####
#   ________________________________________________________________________________________________

##  ............................................................................
##  Translation table                                                                           ####
##  ................................................................................................

# Create a lookup table with TRUE/FALSE and YES/NO values across multiple languages in case excel
# was set to a different language.
# NOTE: If adding a new language, update the rep() counts to match the new vector length.
translation_table <- data.frame(
  original = c(
    # english, german, french, portuguese,   italian, spanish
    "TRUE",    "WAHR", "VRAI", "VERDADEIRO", "VERO",  "VERDADERO",
    # english, german, french, portuguese, {italian, spanish}
    "YES",     "JA",   "OUI",  "SIM",      "SI",
    # english, german,   french, {portuguese, italian, spanish}
    "FALSE",   "FALSCH", "FAUX", "FALSO",
    # english, german, french, portuguese, {italian, spanish}
    "NO",      "NEIN", "NON",  "NAO",      "NO"
  ),
  english = c(rep("TRUE", 11), rep("FALSE", 9))
)

##  ................................................................................................
##  Taxa groups table                                                                           ####
##  ................................................................................................

# Nested list defining which taxa belong to which broader ecological group
group_taxa <- list(
  "Araneae",
  c("COCO", "PHC", "SHC"),
  "Blattodea",
  c("Diptera", "Hemiptera", "Hymenoptera", "Lepidoptera", "Odonata", "Orthoptera"),
  "Geckos",
  c("Gastropoda", "Hirudinea", "Worms"),
  c("Coleoptera", "Decapoda", "Dermaptera", "Diplopoda", "Geophilomorpha", "Isopoda", "Scorpiones"),
  c("Crin", "Gray", "OLC", "PLC")
)

# Map abbreviations to groups. Requires 'all_groups' to be pre-defined (in masterscript.R)
group_df <- data.frame(
  group         = rep(all_groups, lengths(group_taxa)),
  taxa          = unlist(group_taxa),
  abbreviations = str_sub(unlist(group_taxa), 1, 4)
)

##  ................................................................................................
##  Islands table                                                                               ####
##  ................................................................................................

# Static mapping of the 30 monitoring patches to their respective island locations
island_df <- data.frame(
  patch = 1:30,
  island = c(
    "Holei_Eastern",  "Holei_Eastern",  "Sand",          "Kaula_Paradise", "Kaula_Paradise",
    "Kaula_Paradise", "Kaula_Paradise", "Holei_Eastern", "Sand",           "Holei_Eastern",
    "Holei_Eastern",  "Holei_Eastern",  "Holei_Eastern", "ECooper",        "Holei_Eastern",
    "Holei_Eastern",  "ECooper",        "ECooper",       "ECooper",        "WCooper",
    "WCooper",        "WCooper",        "WCooper",       "ECooper",        "ECooper",
    "ECooper",        "ECooper",        "ECooper",       "ECooper",        "ECooper"
  )
)

#   ________________________________________________________________________________________________
#   Functions                                                                                   ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Save CSV                                                                                    ####
##  ................................................................................................
#' Save a Data Frame as CSV if it Does Not Exist
#'
#' @description
#' This function saves a data frame to a specified path using \code{readr::write_csv2}, 
#' but only if a file does not already exist at that location. This prevents accidental 
#' overwriting of existing data.
#'
#' @param df The data frame to be saved.
#' @param path Character. The full file path (including filename and extension) where the 
#' CSV should be created.
#' 
#' @details
#' The function uses \code{write_csv2}, which defaults to a semicolon (\code{;}) as a 
#' delimiter and a comma (\code{,}) as a decimal mark—standard in many European regions. 
#' It provides console feedback using \code{cli} symbols to indicate success or if the 
#' file was skipped.
#'
#' @return 
#' None. The function is called for its side effects (file creation and console messaging).
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' save_csv(my_data, "data/cleaned/round_1.csv")
#' }
save_csv <- function(df, path) {
  if (!file.exists(path)) {
    write_csv2(df, path)
    cli_inform(c("v" = "{.file {path}} successfully created."))
  } else {
    cli_inform(c("i" = "{.file {path}} already exists. No changes were made."))
  }
}

##  ................................................................................................
##  Save history                                                                                ####
##  ................................................................................................
#' Save and Update Monitoring History (RData and CSV)
#'
#' @description
#' Manages a persistent history of monitoring data by creating or updating RData and 
#' CSV files. It checks if the current round's data already exists in the history 
#' and appends it if missing.
#'
#' @param df The data frame containing the current round's data.
#' @param rdata_path Character. Path to the \code{.RData} file used for long-term storage.
#' @param path Character. Path to the \code{.csv} file used for easy access.
#' 
#' @details
#' The function follows these logical steps:
#' \itemize{
#'   \item Identifies columns that do not belong to the current \code{monitoring_round_nr}.
#'   \item If the RData file is missing, it creates it with the current round's data.
#'   \item If the RData file exists, it loads it into the environment.
#'   \item If the CSV file is missing, it creates it.
#'   \item Finally, it checks if the current round's specific columns exist in the 
#'   loaded history. If not, it \code{left_join}s the new data and overwrites both files.
#' }
#'
#' @note 
#' This function relies on the global variable \code{monitoring_round_nr} to identify 
#' and filter round-specific columns.
#'
#' @return 
#' None. The function is called for its side effects (loading, saving, and updating files).
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' save_history(current_data, "data/history.RData", "data/history.csv")
#' }
save_history <- function(df, rdata_path, path) {
  # which columns do not contain the current round number
  column_names <- which(!str_detect(names(df), as.character(monitoring_round_nr)))

  if (!file.exists(rdata_path)) {
    history_data <- df %>%
      select(all_of(column_names), ends_with(paste0("_", monitoring_round_nr)))
    save(history_data, file = rdata_path)
    cli_inform(c("v" = "{.file {rdata_path}} successfully created."))
  } else {
    load(rdata_path)
    cli_inform(c("v" = "{.file {rdata_path}} successfully loaded."))
  }

  if (!file.exists(path)) {
    history_data <- df %>%
      select(all_of(column_names), ends_with(paste0("_", monitoring_round_nr)))
    save_csv(history_data, path)
    cli_inform(c("v" = "{.file {path}} successfully created."))
  }

  if (!any(str_detect(names(history_data), as.character(monitoring_round_nr)))) {
    history_data <- history_data %>%
      left_join(df, by = names(df[column_names]))
    save(history_data, file = rdata_path)
    write_csv2(history_data, path)
    cli_inform(c("v" = "{.file {rdata_path}} and {.file {path}} successfully updated."))
  } else {
    cli_inform(c("i" = "{.file {rdata_path}} and {.file {path}} already contain this data.
                        No changes were made."))
  }
}

# Convert dates consistently across monitoring rounds. Excel may supply Date,
# POSIXct, numeric serial dates, or text depending on the workbook's cell formats.
parse_monitoring_dates <- function(x, field_name = "date") {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (all(is.na(x))) return(as.Date(rep(NA_character_, length(x))))
  if (is.numeric(x)) return(as.Date(janitor::excel_numeric_to_date(x)))

  text <- trimws(as.character(x))
  text[text == ""] <- NA_character_
  result <- as.Date(rep(NA_character_, length(text)))
  present <- !is.na(text)

  # Parse only the matching entries, rather than evaluating every case_when
  # branch on the entire column. Decimal serials can include a time fraction.
  serial <- present & grepl("^[0-9]+([.][0-9]+)?$", text)
  result[serial] <- as.Date(janitor::excel_numeric_to_date(as.numeric(text[serial])))

  iso <- present & !serial & grepl("^[0-9]{4}[-/.]", text)
  result[iso] <- as.Date(lubridate::ymd(text[iso], quiet = TRUE))

  dmy_text <- present & !serial & !iso
  result[dmy_text] <- as.Date(lubridate::dmy(text[dmy_text], quiet = TRUE))

  invalid <- present & is.na(result)
  if (any(invalid)) {
    stop(paste0("Unrecognised date(s) in ", field_name, ": ",
                paste(head(unique(text[invalid]), 5), collapse = ", "),
                ". Use day-month-year, year-month-day, or Excel serial dates."),
         call. = FALSE)
  }
  result
}

#   ________________________________________________________________________________________________
#   ACO data                                                                                    ####
#   ________________________________________________________________________________________________

# Load ACO (Artificial Cover Object) data
file_ACO <- paste0("./data/ACO_data/ACO_round_", monitoring_round_nr, ".xlsx")
raw_ACO_data <- readxl::read_excel(file_ACO, trim_ws = TRUE, skip = 1, range = "A3:L302",
  col_names = c(
    "patch", "ID",
    "surveyed", "repaired", "replaced", "moved",
    "none", "light", "medium", "heavy",
    "notes", "photo"
  )
)

# Clean data
cleaned_ACO_data <- raw_ACO_data %>%
  mutate(
    patch = as.integer(patch),
    across(c("ID", "notes", "photo"), as.character),
    across(c("surveyed", "repaired", "replaced", "moved"), as.Date.POSIXct),
    across(
      c("none", "light", "medium", "heavy"),
      ~ translation_table$english[match(.x, translation_table$original)]
    ),
    across(c("none", "light", "medium", "heavy"), as.logical)
  )

#   ________________________________________________________________________________________________
#   Meta data                                                                                   ####
#   ________________________________________________________________________________________________

# Load Meta data (Weather, Observers, Times)
file_meta <- paste0("./data/meta_data/meta_data_round_", monitoring_round_nr, ".xlsx")
raw_meta_data <- readxl::read_excel(file_meta, trim_ws = TRUE, skip = 1, range = "A3:J32",
  col_names = c(
    "patch", "date",
    "start", "end", "calculated",
    "observers",
    "clouds", "rain", "wind",
    "notes"
  )
)

# Clean data
cleaned_meta_data <- raw_meta_data %>%
  mutate(
    patch = as.integer(patch),
    across(c("start", "end", "calculated"), hms::as_hms),
    across(c("observers", "notes"), as.character),
    clouds = factor(clouds, levels = c("clear", "partly cloudy", "overcast")),
    rain = factor(rain, levels = c("no rain", "light rain", "heavy rain")),
    wind = factor(wind, levels = c("no wind", "light wind", "strong wind"))
  )

# Convert Excel serial numbers or text to Date objects
cleaned_meta_data <- cleaned_meta_data %>%
  mutate(date = parse_monitoring_dates(date, paste0("meta data, round ", monitoring_round_nr)))

#   ________________________________________________________________________________________________
#   Taxa data                                                                                   ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Cleaned                                                                                     ####
##  ................................................................................................

# Load Taxa data
file_taxa <- paste0("./data/taxa_data/taxa_data_round_", monitoring_round_nr, ".xlsx")
raw_taxa_data <- readxl::read_excel(file_taxa, trim_ws = TRUE, skip = 1, range = "A2:CF422")

# clean data
cleaned_taxa_data <- raw_taxa_data %>%
  rename(
    "patch" = "...1", "date" = "...2", "survey.type" = "...3", "ID" = "...4",
    "other" = "...83", "notes" = "...84"
  ) %>%
  mutate(
    across(c("patch", starts_with("Number_")), as.integer),
    across(
      c(starts_with("P_"), starts_with("Approx_")),
      ~ translation_table$english[match(.x, translation_table$original)]
    ),
    across(c(starts_with("P_"), starts_with("Approx_")), as.logical)
  )

# Convert Excel serial numbers or text to Date objects
cleaned_taxa_data <- cleaned_taxa_data %>%
  mutate(date = parse_monitoring_dates(date, paste0("taxa data, round ", monitoring_round_nr)))

##  ................................................................................................
##  Processed                                                                                   ####
##  ................................................................................................

### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..
### Long                                                                                        ####
### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..

# create a data frame with the raw data in long format
processed_long_data <- cleaned_taxa_data %>%
  select(patch, date, ID, starts_with("P_"), starts_with("Approx_"), starts_with("Number_")) %>%
  pivot_longer(
    cols = -c(patch, date, ID),
    names_to = c(".value", "abbreviations"),
    names_sep = "_"
  ) %>%
  left_join(group_df, by = "abbreviations") %>%
  left_join(island_df, by = "patch") %>%
  select(ID, date, patch, island, taxa, abbreviations, group, P, Approx, Number) %>%
  mutate(date = case_when(
    is.na(date) ~ as.Date(NA_character_),
    TRUE ~ floor_date(mean(date, na.rm = TRUE), unit = "month")
  ))

### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..
### Percent                                                                                     ####
### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..

# calculate the percentage of each group per island and add the icon size/path/place
processed_percent_data <- processed_long_data %>%
  filter(!is.na(date)) %>%
  arrange(island, group) %>%
  group_by(island, group) %>%
  mutate(group_sum = sum(Number, na.rm = TRUE)) %>%
  select(date, island, group, group_sum) %>%
  distinct() %>%
  group_by(island) %>%
  mutate(
    sum_percent = (group_sum / sum(group_sum)) * 100,
    cumulative_sum = cumsum(sum_percent),
    icon_size = sum_percent / 200,
    icon_path = paste0("./labels/white/", group, ".png"),
    icon_place = 100 - (cumulative_sum - (sum_percent / 2))
  )

### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..
### Summary                                                                                     ####
### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..

# create a data frame with how often each size was found - count occurrence of
# either - either P is TRUE or Number has a value; or both
# none   - the opposite of either
# both   - both P is TRUE and Number has a value
# small  - P is TRUE and Number has no value
# large  - P is FALSE and Number has a value
processed_summary_data <- processed_long_data %>%
  mutate(
    either = replace_na(P | Number, FALSE),
    none = !either,
    both = replace_na(P & Number, FALSE),
    small = replace_na(P & !both, FALSE),
    large = replace_na(Number & !both, FALSE)
  ) %>%
  select(date, island, group, either, none, both, small, large) %>%
  pivot_longer(
    cols = -c(date, island, group),
    names_to = "size",
    values_to = "detected"
  ) %>%
  group_by(group, island, size, detected) %>%
  mutate(count = n()) %>%
  ungroup() %>%
  distinct() %>%
  filter(!is.na(date)) %>%
  complete(date, group, size, detected, island, fill = list(count = 0)) %>%
  mutate(size = factor(size,
    levels = c("none", "small", "both", "large", "either"), ordered = TRUE
  )) %>%
  arrange(size)

### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..
### Save the processed data                                                                     ####
### . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . ..

# CSV files
prefix <- "./data/processed/"
affix <- "/processed_data_round_"
  file_processed_long <- paste0(prefix, "long", affix, monitoring_round_nr, "_long.csv")
  file_processed_percent <- paste0(prefix, "percent", affix, monitoring_round_nr, "_percent.csv")
  file_processed_summary <- paste0(prefix, "summary", affix, monitoring_round_nr, "_summary.csv")

# Save data
save_csv(processed_long_data, file_processed_long)
save_csv(processed_percent_data, file_processed_percent)
save_csv(processed_summary_data, file_processed_summary)

# RData
file_history_percent_rdata <- paste0(prefix, affix, monitoring_round_nr, ".RData")

# if the file does not exist, save it, otherwise do nothing
if (!file.exists(file_history_percent_rdata)) {
  save(processed_long_data, processed_summary_data, processed_percent_data,
    file = file_history_percent_rdata
  )
  cli_inform(c("v" = "{.file {file_history_percent_rdata}} successfully created."))
} else {
  cli_inform(
    c("i" = "{.file {file_history_percent_rdata}} already exists. No changes were made.")
  )
}

##  ................................................................................................
##  Save the cleaned data                                                                       ####
##  ................................................................................................

# CSV files
prefix <- "./data/cleaned/"
suffix <- "_cleaned."
  file_cleaned_ACO <- paste0(prefix, "ACO_data/ACO_round_", monitoring_round_nr, suffix, "csv")
  file_cleaned_meta <- paste0(
    prefix, "meta_data/meta_data_round_", monitoring_round_nr, suffix, "csv"
  )
  file_cleaned_taxa <- paste0(
    prefix, "taxa_data/taxa_data_round_", monitoring_round_nr, suffix, "csv"
  )

# Save data
save_csv(cleaned_ACO_data, file_cleaned_ACO)
save_csv(cleaned_meta_data, file_cleaned_meta)
save_csv(cleaned_taxa_data, file_cleaned_taxa)

# RData
file_current_rdata <- paste0(prefix, "data_round_", monitoring_round_nr, suffix, "RData")

# if the file does not exist save it, otherwise do nothing
if (!file.exists(file_current_rdata)) {
  save(cleaned_ACO_data, cleaned_meta_data, cleaned_taxa_data, file = file_current_rdata)
  cli_inform(c("v" = "{.file {file_current_rdata}} successfully created."))
} else {
  cli_inform(c("i" = "{.file {file_current_rdata}} already exists. No changes were made."))
}

#   ________________________________________________________________________________________________
#   History                                                                                     ####
#   ________________________________________________________________________________________________

##  ................................................................................................
##  Rename columns                                                                              ####
##  ................................................................................................

# Preparing for History Join: Rename columns to include the specific round number
column_nr_long <- which(names(processed_long_data) %in% c("date", "P", "Approx", "Number"))
column_nr_percent <- which(names(processed_percent_data) %in%
  c("date", "group_sum", "sum_percent", "cumulative_sum", "icon_size", "icon_path", "icon_place"))
column_nr_summary <- which(names(processed_summary_data) %in% c("date", "count"))

names(processed_long_data)[column_nr_long] <-
  c(paste0(names(processed_long_data)[column_nr_long], "_", monitoring_round_nr))
names(processed_percent_data)[column_nr_percent] <-
  c(paste0(names(processed_percent_data)[column_nr_percent], "_", monitoring_round_nr))
names(processed_summary_data)[column_nr_summary] <-
  c(paste0(names(processed_summary_data)[column_nr_summary], "_", monitoring_round_nr))

##  ................................................................................................
##  Save the history data                                                                       ####
##  ................................................................................................

# Save data
prefix <- "./data/history/history_"
suffix_RData <- ".RData"
suffix_csv <- ".csv"
  file_history_long_rdata <- paste0(prefix, "long", suffix_RData)
  file_history_long <- paste0(prefix, "long", suffix_csv)
  file_history_percent_rdata <- paste0(prefix, "percent", suffix_RData)
  file_history_percent <- paste0(prefix, "percent", suffix_csv)
  file_history_summary_rdata <- paste0(prefix, "summary", suffix_RData)
  file_history_summary <- paste0(prefix, "summary", suffix_csv)

# Save data
save_history(processed_long_data, file_history_long_rdata, file_history_long)
save_history(processed_percent_data, file_history_percent_rdata, file_history_percent)
save_history(processed_summary_data, file_history_summary_rdata, file_history_summary)

#   ________________________________________________________________________________________________
#   Clean up                                                                                    ####
#   ________________________________________________________________________________________________

# Data frames
rm(group_taxa)

# ACO data
rm(file_ACO, raw_ACO_data)

# Meta data
rm(file_meta, raw_meta_data)

# Taxa data
rm(file_taxa, raw_taxa_data, translation_table)

# Processed long
rm(group_df, island_df)

# Save processed data
rm(affix, file_processed_long, file_processed_percent, file_processed_summary)

# Save cleaned data
rm(suffix, file_cleaned_ACO, file_cleaned_meta, file_cleaned_taxa, file_current_rdata)
rm(cleaned_ACO_data, cleaned_meta_data, cleaned_taxa_data)

# Rename columns
rm(column_nr_long, column_nr_percent, column_nr_summary)

# Save history data
rm(prefix, suffix_RData, suffix_csv)
rm(file_history_long_rdata, file_history_percent_rdata, file_history_summary_rdata)
rm(file_history_long, file_history_percent, file_history_summary)
rm(processed_long_data, processed_percent_data, processed_summary_data)
rm(save_csv, save_history, monitoring_round_nr)
