# Sihek monitoring: automated data processing and reporting

This repository provides supporting information for the manuscript:

**Developing a data and reporting pipeline for adaptive management of a species recovery program**

**Authors:** Sabrina M. Rasch, Stephan Peischl, Maude Vernet, Caitlin E. Andrews, Kayla Baker, John G. Ewen, Jonathan Shepherd, Stefan Kropidlowski, Megan Laut, Jeffrey S. Quitugua, Alex S. Wegmann and Stefano Canessa.

## Overview

The manuscript describes a workflow linking standardised data entry, data preparation, analysis and automated reporting for environmental monitoring associated with the conservation introduction of Sihek (*Todiramphus cinnamominus*, Guam kingfisher) to Palmyra Atoll.

The workflow uses R, bookdown and a local Shiny interface to generate configurable HTML and PDF reports. Outputs support the Sihek Recovery Team’s review of monitoring evidence and maintenance requirements; they do not automatically prescribe management actions.

## Repository contents

The repository contains two main folders:

- **Report generation:** source code, report templates, configuration files, images, synthetic input data, prepared datasets and instructions for generating reports.
- **Simulated report:** an example report generated from the synthetic data, illustrating the workflow’s outputs.

Each folder contains a README with specific instructions. Keep the supplied folder structures intact.

## Important: fictional demonstration data

**The supplied monitoring observations and maintenance measurements are fictional.**

To protect confidential operational records, the demonstration dataset retains the input structure required by the workflow but replaces observation values, survey dates, weather, observer names, notes and maintenance measurements with simulated examples.

These materials allow users to run the workflow and examine the report structure. **They do not reproduce the original numerical results, ecological trends or conclusions of confidential operational reports.** Generated findings and matters for review must not be interpreted as evidence about Sihek or Palmyra’s fauna.

## Viewing the example report

In the simulated-report folder:

- Open `index.html` in a web browser to view the navigable HTML report.
- Open the PDF version, if included, using a standard PDF reader.

Retain all HTML chapters and supporting folders together. R, RStudio and Python are not required to view the generated report.

## Generating a report

1. Download and extract the complete repository.
2. Open the `.Rproj` file in the report-generation folder using RStudio.
3. On first use, install the recorded R dependencies:

   ```r
   renv::restore()
   ```
   
4. Generate a report using the prepared synthetic data:

   ```r
   source("masterscript.R")
   ```

In the Shiny interface, select monitoring round **8**, all groups, all islands and historical rounds **1–8**. Leave data preparation unchecked when using the supplied prepared datasets.

For a quick demonstration, choose HTML and leave statistical models disabled. PDF output requires a working LaTeX installation. Optional models and bootstrapping require substantially longer computation.

See the report-generation README for full setup and troubleshooting instructions.

## Rebuilding or regenerating the synthetic data

Two scripts serve different purposes:

- **`prepare_synthetic_data.R`** rebuilds the cleaned, processed and historical datasets from the supplied synthetic spreadsheets using the report’s data-preparation workflow. Follow the folder README before running it: the helper intentionally refuses to overwrite existing derived datasets.
- **`generate_synthetic_data.py`** regenerates the fictional raw spreadsheets using a fixed random seed. It is included for transparency and requires Python, NumPy and openpyxl.

Python is not required to use the prepared datasets, rebuild them from the supplied spreadsheets, or generate reports.

## Software environment

The report-generation folder includes `renv.lock`, which records the R version and package dependencies used for the supplied release. Using the recorded R version is recommended.

LaTeX dependencies are managed separately from the R package environment.

## Contact

For questions about the workflow or associated manuscript:

**Stefano Canessa**  
stefano.canessa@unimi.it
