SIHEK MONITORING: AUTOMATED REPORT-GENERATION WORKFLOW
===================================================

This folder contains the code, configuration files and synthetic
demonstration data needed to generate the Sihek environmental
monitoring report.

IMPORTANT: All supplied observations and maintenance measurements are
fictional. They illustrate the workflow and report structure but do
not reproduce the numerical results, ecological trends or conclusions
of confidential operational reports.


1. REQUIREMENTS
---------------

- R and RStudio.
- Internet access for the initial installation of R packages.
- A working LaTeX installation, such as TinyTeX, for PDF output.
  LaTeX is not required for HTML output.

The supplied renv.lock records the R version and package versions
used for this release. Using the recorded R version is recommended.


2. INITIAL SETUP
----------------

1. Extract the complete archive into a writable folder.

2. Open the supplied .Rproj file in RStudio. This sets the working
   directory and activates the project's renv environment.

3. On first use, install the recorded R packages by running:

   renv::restore()

4. If requested, restart RStudio and reopen the project.


3. GENERATE A REPORT USING THE PREPARED DATA
-------------------------------------------

The supplied prepared synthetic datasets allow report generation
without repeating data preparation.

Run:

   source("masterscript.R")

In the Shiny interface:

- Leave directory creation and data preparation unchecked.
- Select monitoring round 8.
- Select all taxonomic groups, all islands and historical rounds 1-8.
- Enter a new output-directory name.
- Enter report-creator details. Placeholders such as "Demo User" and
  "demo@example.org" are sufficient.
- Choose HTML or PDF.
- Click "Create report".

For a quick demonstration, choose HTML and leave statistical models
disabled. Model fitting and bootstrapping can require several hours.

Reports are saved in the selected output directory.


4. OPTIONAL: REBUILD THE PREPARED DATASETS
-----------------------------------------

To check the complete preparation workflow, work in a separate copy
of the project.

Move the following generated-data folders to a backup location
outside that copy:

   data/cleaned/
   data/processed/
   data/history/

Retain the synthetic spreadsheets in:

   data/ACO_data/
   data/meta_data/
   data/taxa_data/

Also retain data/SYNTHETIC_DATA.txt.

Run:

   source("prepare_synthetic_data.R")

This processes all eight rounds using scripts/datapreparation.R,
recreates the derived datasets and checks their structure. It
intentionally refuses to overwrite existing derived datasets.

After preparation finishes, run:

   source("masterscript.R")

Use the settings described in Section 3, leaving data preparation
unchecked because it has already been completed.


5. FILES AND FOLDERS
-------------------

masterscript.R
   Launches the report-configuration interface and rendering workflow.

index.Rmd and numbered .Rmd files
   Define the report's content and chapter structure.

scripts/
   Contains data preparation, analysis, plotting and maintenance code.
   The supplied demonstration version of 05-maintenance.R uses
   fictional tree-circumference measurements.

data/
   Contains raw synthetic spreadsheets and prepared demonstration data.

labels/
   Contains images, icons and diagrams required by the report.

prepare_synthetic_data.R
   Rebuilds the prepared datasets from the synthetic spreadsheets.

generate_synthetic_data.py
   Optionally regenerates the fictional raw spreadsheets using a fixed
   seed. Requires Python, NumPy and openpyxl. It does not prepare the
   R datasets or generate the report.

_bookdown.yml and _output.yml
   Define report ordering and output settings.

style.css and preamble.tex
   Define HTML and PDF formatting.

book.bib and packages.bib
   Contain bibliographic references.

.Rprofile, renv.lock and renv/
   Support environment activation and package dependency management.

Python is NOT required to prepare the supplied spreadsheets or to
generate reports.


6. INTERPRETATION
-----------------

Generated outputs should be labelled:

   SYNTHETIC DEMONSTRATION REPORT

Findings and matters for review arise from fictional observations.
They must not be interpreted as evidence about Sihek or Palmyra's
fauna.


7. TROUBLESHOOTING
------------------

Run commands from the project root and retain the supplied folder
structure.

Do not mix synthetic inputs with operational data or previously
generated real-data caches.

If report generation fails, consult the R console and
sihek-last-error.txt. PDF compilation errors may also be documented
in _main.log.


8. CONTACT
----------

Stefano Canessa
stefano.canessa@unimi.it
