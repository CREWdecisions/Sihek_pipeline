#' Report Configuration and Data Pipeline Gadget
#'
#' @description
#' This Shiny Gadget provides a graphical interface for managing the monitoring 
#' report lifecycle. It handles directory initialization, raw data cleaning 
#' via external scripts, and final report rendering using Bookdown.
#'
#' @section Project Structure:
#' The script assumes a standard directory layout:
#' - `/data`: Raw .xlsx files (e.g., "Round_5_Data.xlsx")
#' - `/scripts/datapreparation.R`: The processing engine for raw data.
#' - `/index.Rmd`: (Implicit) The root of the Bookdown project.
#'
#' @author [Sabrina Rasch]
#' @date 01-01-2026

# load libraries
library(tidyverse)
library(shiny)
library(cli)

#   ________________________________________________________________________________________________
#   Variables                                                                                   ####
#   ________________________________________________________________________________________________

# Mapping of taxa group and island names to user-friendly display names
all_groups <- c(
  "cane_spiders", "carnivorous_crabs", "cockroaches", "flying_arthropods",
  "geckos", "others", "terrestrial_arthropods", "terrestrial_crabs"
)

group_names <- setNames(all_groups, str_to_title(str_replace_all(all_groups, "_", " ")))

island_names <- c(
  "East Cooper" = "ECooper", "Holei & Eastern" = "Holei_Eastern",
  "Kaula & Paradise" = "Kaula_Paradise", "Sand" = "Sand", "West Cooper" = "WCooper"
)

#   ________________________________________________________________________________________________
#   Functions                                                                                   ####
#   ________________________________________________________________________________________________

# Print the complete condition chain and save diagnostics before Shiny catches it.
# The saved condition can also be inspected with print(sihek_last_error).
report_pipeline_error <- function(e, stage, calls) {
  assign("sihek_last_error", e, envir = .GlobalEnv)
  assign("sihek_last_error_calls", calls, envir = .GlobalEnv)

  details <- capture.output({
    cat("Sihek pipeline error\n")
    cat("Time:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
    cat("Stage:", stage, "\n")
    cat("Working directory:", getwd(), "\n\n")
    cat("Complete error message:\n", conditionMessage(e), "\n\n", sep = "")
    print(e)

    # Print nested causes explicitly; e$message alone drops this information.
    cause <- e$parent
    cause_number <- 1L
    while (inherits(cause, "condition") && cause_number <= 20L) {
      cat("\nUnderlying cause", cause_number, ":\n")
      cat(conditionMessage(cause), "\n")
      print(conditionCall(cause))
      cause <- cause$parent
      cause_number <- cause_number + 1L
    }

    if (!is.null(e$trace)) {
      cat("\nFull condition trace:\n")
      print(e$trace, simplify = "none")
    }
    if (length(calls)) {
      cat("\nCalls captured at the point of failure:\n")
      for (i in seq_along(calls)) {
        cat(i, ": ", paste(deparse(calls[[i]]), collapse = " "), "\n", sep = "")
      }
    }
    cat("\nSession information:\n")
    print(sessionInfo())
  })

  cat(paste(details, collapse = "\n"), "\n")
  log_file <- file.path(getwd(), "sihek-last-error.txt")
  tryCatch({
    writeLines(details, log_file, useBytes = TRUE)
    message("Error details saved to: ", log_file)
  }, error = function(log_error) {
    message("Could not save error log: ", conditionMessage(log_error))
  })
  invisible(NULL)
}

##  ................................................................................................
##  Initialize Project Directory Structure                                                      ####
##  ................................................................................................
#' Initialize Project Directory Structure
#'
#' This function creates a predefined directory structure for the project, if one does not already
#' exist. It divides the data workflow into History, Cleaned, and Processed.
#'
#' @details 
#' The function checks for each directory's existence before creating it. It uses 'cli' for styled
#' console feedback and 'purrr::walk' for clean iteration through the folder paths.
#'
#' Created directories include:
#' \itemize{
#'   \item \code{data/history}: For files with data from all previous monitoring rounds.
#'   \item \code{data/cleaned}: Cleaned raw data with subfolders for ACO, meta and taxa data.
#'   \item \code{data/processed}: Process data as long-format, percentages, and summaries.
#' }
#'
#' No return value. This function is called for its side effect
#' (creating directories on the file system).
#' #' @export
#'
#' @examples
#' \dontrun{
#' # Used in the masterscript to create the directories.
#' setup_directories()
#' }
setup_directories <- function() {
  cli_h1("Directory structure")
  directories <- c(
    "./data/history",
    "./data/cleaned/ACO_data", "./data/cleaned/meta_data", "./data/cleaned/taxa_data",
    "./data/processed/long", "./data/processed/percent", "./data/processed/summary"
  )
  walk(directories, ~ {
    if (!dir.exists(.x)) {
      dir.create(.x, recursive = TRUE)
      cli_alert_success("Created directory: {.file {.x}}")
    }
  })
  cli_h2("Finished directory structure")
}

##  ................................................................................................
##  Automate Data Preparation for New Monitoring Rounds                                         ####
##  ................................................................................................
#' Automate Data Preparation for New Monitoring Rounds
#'
#' @description
#' This function identifies monitoring rounds that have raw Excel data but lack corresponding 
#' cleaned CSV files. It then iteratively sources a preparation script for each missing round.
#' 
#' @details
#' The function follows a specific workflow:
#' \enumerate{
#'   \item Scans the `data/` directory for `.xlsx` files and `data/cleaned/` for `.csv` files.
#'   \item Extracts numeric round identifiers from the filenames using regex.
#'   \item Identifies "new" rounds present in raw data but missing from cleaned data.
#'   \item For each new round, it sets a `monitoring_round_nr` variable and sources 
#'   `./scripts/datapreparation.R`.
#' }
#' 
#' @note 
#' This function expects a `./scripts/datapreparation.R` file that utilizes the 
#' `monitoring_round_nr` object to process the specific round.
#'
#' @return 
#' None. The function is called for its side effects: printing status messages 
#' to the console via the `cli` package and executing the data preparation script.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' # Ensure your directory structure is set up before running:
#' # ./data/
#' # ./data/cleaned/
#' # ./scripts/datapreparation.R
#' 
#' run_data_prep()
#' }
run_data_prep <- function() {
  cli_h1("Data preparation")
  # get name of all excel and csv files
  all_original <- fs::dir_ls("data", recurse = 1, glob = "*.xlsx")
  all_cleaned <- fs::dir_ls("data/cleaned", recurse = 1, glob = "*.csv")

  # extract the round numbers
  original_rounds <- all_original %>%
    str_extract("\\d+") %>%
    unique()
  cleaned_rounds <- all_cleaned %>%
    str_extract("\\d+") %>%
    unique()

  # figure out for which rounds the data is not yet cleaned
  new_rounds <- setdiff(original_rounds, cleaned_rounds) %>%
    na.omit()

  cli_inform("The data will be prepared for round {.emph {new_rounds}}.")

  # run datapreparation script
  for (round_nr in new_rounds) {
    monitoring_round_nr <- round_nr
    cli_h2("Currently preparing data of monitoring round: {.strong {round_nr}}")
    cli_inform("Started data preparation at: {.emph {format(Sys.time(), '%T')}}")
    source("./scripts/datapreparation.R", local = TRUE, keep.source = TRUE)
    cli_alert_success("Data for round {.strong {round_nr}} successfully prepared.")
    cli_inform("Finished data preparation at: {.emph {format(Sys.time(), '%T')}}")
  }
  cli_alert_success("Finished data preparation")
}

##  ................................................................................................
##  Render a Bookdown Report with Custom Parameters                                             ####
##  ................................................................................................
#' Render a Bookdown Report with Custom Parameters
#'
#' @description
#' This function automates the rendering of a bookdown project using specified parameters,
#' output formats, and target directories, while providing detailed console feedback.
#'
#' @param report_params A named list of parameters to be passed to the report (accessible via 
#' \code{params$name} in the Rmd files).
#' @param output_dir Character. The directory where the rendered report files should be saved.
#' @param format Character. The bookdown/rmarkdown output format (e.g., 
#' \code{'bookdown::gitbook'} or \code{'bookdown::pdf_book'}).
#'
#' @return 
#' None. The function is called for its side effect of rendering a document to the
#' specified \code{output_dir}.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' report_params <- list(region = "North", year = 2024)
#' render_report(
#'   params = report_params, 
#'   output_dir = "outputs/reports", 
#'   format = "bookdown::gitbook"
#' )
#' }
render_report <- function(report_params, output_dir, format) {
  cli_h1("Rendering report")
  cli_inform("Started report rendering at: {.emph {format(Sys.time(), '%T')}}")
  # Isolate knitted objects from Shiny and from the calling function's arguments.
  report_environment <- new.env(parent = globalenv())
  bookdown::render_book(
    output_format = format,
    output_dir    = output_dir,
    params        = report_params,
    envir         = report_environment
  )
  cli_alert_success("Report successfully saved in {.file {output_dir}}!")
  cli_inform("Finished rendering report at: {.emph {format(Sys.time(), '%T')}} in the directory
    {.file {output_dir}}.")
  cli_alert_success("Finished rendering report")
}

#   ________________________________________________________________________________________________
#   UI                                                                                          ####
#   ________________________________________________________________________________________________

ui <- fluidPage(
  titlePanel("Report configuration"),
  wellPanel(
    checkboxInput("directory_structure",
      "Should the directory structure be created?",
      value = FALSE
    ),
    checkboxInput("run_datapreparation",
      "Does the data need to be prepared?",
      value = FALSE
    ),
    
    hr(), # Visual separator
    
    textInput("report_creator_name", "Report creator: name", value = ""),
    textInput("report_creator_email", "Report creator: email", value = ""),
    hr(),
    selectInput("current_output_format",
      "The report should be created in the format:",
      choices = c("Both" = "all", "HTML" = "bookdown::gitbook", "PDF" = "bookdown::pdf_book"),
      selected = "bookdown::gitbook"
    ),
    textInput("output_directory",
      "Enter the name for the output directory in which the report should be created:",
      value = "",
      placeholder = "e.g. report"
    ),
    selectizeInput("group",
      "For which group(s) do you want to create the report?",
      choices = c("All" = "all", group_names),
      multiple = TRUE,
      selected = "all",
      options = list(plugins = list("remove_button"))
    ),
    selectizeInput("island",
      "For which island(s) do you want to create the report?",
      choices = c("All" = "all", island_names),
      multiple = TRUE,
      selected = "all",
      options = list(plugins = list("remove_button"))
    ),
    numericInput("monitoring_round",
      "For which round do you want to render the report?",
      value = 5,
      min = 5
    ),
    uiOutput("history_ui"),
    checkboxInput("include_model",
      "Do you want to run the GLMM for presence and abundance?",
      value = FALSE
    ),
  ),
  actionButton("go", "Create report", class = "btn-primary", width = "100%")
)

#   ________________________________________________________________________________________________
#   Server                                                                                      ####
#   ________________________________________________________________________________________________

server <- function(input, output, session) {
  # --- UI Logic: "All" Selection Toggle ---
  # If the user selects "All", clear other individual selections.
  # If the user selects an individual item while "All" is active, remove "All".
  observe({
    lapply(c("group", "island", "monitoring_history"), function(id) {
      observeEvent(input[[id]],
        {
          val <- input[[id]]
          if ("all" %in% val && length(val) > 1) {
            if (val[length(val)] == "all") {
              updateSelectizeInput(session, id, selected = "all")
            } else {
              updateSelectizeInput(session, id, selected = setdiff(val, "all"))
            }
          }
        },
        ignoreNULL = FALSE
      )
    })
  })

  # Dynamically generate history options based on selected round
  output$history_ui <- renderUI({
    max_val <- input$monitoring_round %||% 1
    selectizeInput("monitoring_history",
      "Which monitoring rounds do you want in the plots (at least 2)?",
      choices = c("All" = "all", as.character(seq_len(max_val))),
      selected = "all",
      multiple = TRUE,
      options = list(plugins = list("remove_button"))
    )
  })

  # --- Execution Logic ---
  observeEvent(input$go, {
    # Validation checks
    if (nchar(trimws(input$output_directory)) == 0) {
      showNotification("Error: Output directory not specified!", type = "error")
      return()
    }

    if (!nzchar(trimws(input$report_creator_name)) ||
        !nzchar(trimws(input$report_creator_email))) {
      showNotification("Please enter the report creator's name and email.", type = "error")
      return()
    }

    # Ensure temporal comparison is possible
    history_val <- input$monitoring_history
    if (!"all" %in% history_val && length(history_val) < 2) {
      showNotification("Error: Please chose 'all' or at least two monitoring rounds.",
        type = "error"
      )
      return()
    }

    # Prepare parameter list for Bookdown YAML
    final_params <- list(
      report_creator_name = trimws(input$report_creator_name),
      report_creator_email = trimws(input$report_creator_email),
      group = if ("all" %in% input$group) all_groups else input$group,
      include_model = input$include_model,
      island = if ("all" %in% input$island) unname(island_names) else input$island,
      monitoring_round_nr = input$monitoring_round,
      monitoring_history = if ("all" %in% input$monitoring_history) {
        seq_len(input$monitoring_round)
      } else {
        sort(as.numeric(input$monitoring_history))
      }
    )

    run_succeeded <- FALSE
    pipeline_stage <- "Starting report creation"
    pipeline_calls <- NULL

    withProgress(message = "Creating report...", value = 0, {
      tryCatch(
        withCallingHandlers({
          if (input$directory_structure) {
            incProgress(0.05, detail = "Directories are created...")
            pipeline_stage <- "Creating directories"
            setup_directories()
          } else {
            cli_h1("Skipping directory structure")
          }

          if (input$run_datapreparation) {
            incProgress(0.1, detail = "Data is prepared...")
            pipeline_stage <- "Preparing monitoring data"
            run_data_prep()
          } else {
            cli_h1("Skipping data preparation")
          }

          incProgress(0.4, detail = "Report is generated...")
          pipeline_stage <- paste("Rendering report for round", input$monitoring_round)
          render_report(final_params, input$output_directory, input$current_output_format)

          incProgress(0.1, detail = "Finished!")
          showNotification("Finished!", type = "message")
          run_succeeded <- TRUE
        }, error = function(e) {
          # Capture the stack before tryCatch unwinds the failing function.
          pipeline_calls <<- sys.calls()
        }),
        error = function(e) {
          report_pipeline_error(e, pipeline_stage, pipeline_calls)
          showNotification(
            paste("Error:", conditionMessage(e),
                  "See the R console and sihek-last-error.txt for full details."),
            type = "error", duration = NULL
          )
        }
      )
    })

    # Keep the app open on failure; do not close it as if rendering succeeded.
    if (!run_succeeded) return(invisible(NULL))

    # Wait 2 seconds then stop app after successful rendering.
    Sys.sleep(2)
    stopApp(final_params)
  })
}

#   ________________________________________________________________________________________________
#   Execute app                                                                                 ####
#   ________________________________________________________________________________________________

runGadget(ui, server, viewer = dialogViewer("Setup", width = 600, height = 800))
