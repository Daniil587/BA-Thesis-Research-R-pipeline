# Monetary Policy Effectiveness in Hungary: Evidence from Local Projections

Replication Package — "Monetary Policy Effectiveness in Hungary: Evidence from Local Projections", by Daniil Yarovoy, 2026, Project 3 

This replication package contains all original data and code necessary to reproduce the empirical results, tables, and figures reported in the paper.

Requirements:

R (version 4.3.0 or later recommended)
RStudio (any recent version)

All required R packages are installed automatically when the script is run for the first time. An active internet connection is required for the initial package installation.
On Windows, the Times New Roman font must be available on the machine (it is installed by default on all Windows systems). On first run on a new machine, you may need to run extrafont::font_import() once manually in the R console before running the full script.


Download and unzip the replication package into a single folder
Open Project 3 script.R in RStudio
Run the script from top to bottom
The script will automatically set the working directory, install any missing packages, and produce all figures and tables sequentially

Notes

All file paths in the script are relative, so all files must remain in the same folder as the script
Figures are displayed in the RStudio Plots pane; to save them use the Export button or add ggsave() calls as needed
Tables are rendered in the RStudio Viewer pane as formatted HTML tables

Data Sources

Inflation: Eurostat, Harmonised Index of Consumer Prices (HICP), monthly, aggregated to quarterly averages
GDP: Eurostat, chain-linked volumes (2020 prices), millions of euros, quarterly
Policy Rate: National Bank of Hungary (MNB), end-of-quarter values
Exchange Rate: European Central Bank Statistical Data Warehouse, series EXR.Q.HUF.EUR.SP00.A
CBI Index: Romelli (2025), Central Bank Independence dataset
