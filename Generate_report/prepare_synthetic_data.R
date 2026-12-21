# Prepare all fictional rounds from the supplied raw spreadsheets.
# Run from a CLEAN copy of the report project (beside masterscript.R):
# source("prepare_synthetic_data.R")
local({
  if (!file.exists("data/SYNTHETIC_DATA.txt") ||
      !any(grepl("SYNTHETIC DEMONSTRATION DATA ONLY",
                 readLines("data/SYNTHETIC_DATA.txt", warn = FALSE), fixed = TRUE))) {
    stop("Synthetic-data marker missing. Run only in the synthetic demonstration project.")
  }
  if (!file.exists("scripts/datapreparation.R")) stop("scripts/datapreparation.R is missing.")
  # Never silently reuse real or stale derived files: the original preparation
  # script intentionally skips files which already exist.
  derived <- unlist(lapply(c("data/cleaned", "data/processed", "data/history"),
    function(path) list.files(path, recursive = TRUE, full.names = TRUE,
                             pattern = "\\.(csv|rdata)$", ignore.case = TRUE)))
  if (length(derived)) {
    stop("Derived data already exist. Use a fresh project copy with ONLY the synthetic data folder. Nothing was overwritten.")
  }
  required <- c("tidyverse", "readxl", "cli", "janitor", "hms")
  absent <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) stop("Missing R packages: ", paste(absent, collapse = ", "),
                           ". Set up the supplied project environment first.")
  suppressPackageStartupMessages(library(tidyverse))
  suppressPackageStartupMessages(library(cli))
  directories <- c("data/history", "data/cleaned/ACO_data", "data/cleaned/meta_data",
    "data/cleaned/taxa_data", "data/processed/long", "data/processed/percent", "data/processed/summary")
  invisible(lapply(directories, dir.create, recursive = TRUE, showWarnings = FALSE))
  all_groups <- c("cane_spiders", "carnivorous_crabs", "cockroaches", "flying_arthropods",
    "geckos", "others", "terrestrial_arthropods", "terrestrial_crabs")
  for (demo_round in 1:8) {
    message("Preparing SYNTHETIC round ", demo_round, " of 8")
    prep_environment <- new.env(parent = environment())
    prep_environment$monitoring_round_nr <- demo_round
    source("scripts/datapreparation.R", local = prep_environment, keep.source = TRUE)
  }
  # Check the object names/classes used by index.R and report chapters.
  for (demo_round in 1:8) {
    clean_environment <- new.env(parent = baseenv())
    load(sprintf("data/cleaned/data_round_%d_cleaned.RData", demo_round), envir = clean_environment)
    stopifnot(nrow(clean_environment$cleaned_ACO_data) == 300L,
              nrow(clean_environment$cleaned_meta_data) == 30L,
              nrow(clean_environment$cleaned_taxa_data) == 420L,
              inherits(clean_environment$cleaned_meta_data$date, "Date"))
    processed_environment <- new.env(parent = baseenv())
    load(sprintf("data/processed/processed_data_round_%d.RData", demo_round), envir = processed_environment)
    stopifnot(nrow(processed_environment$processed_long_data) == 10920L,
              all(c("processed_long_data", "processed_summary_data", "processed_percent_data") %in%
                  ls(processed_environment)))
  }
  history_environment <- new.env(parent = baseenv())
  load("data/history/history_long.RData", envir = history_environment)
  stopifnot(all(paste0("Number_", 1:8) %in% names(history_environment$history_data)))
  message("Synthetic data prepared and structural checks passed. Run masterscript.R; choose round 8 and all groups/islands/rounds. Data preparation can now be left unchecked.")
})
