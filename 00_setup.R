#=============================================================================
# 00_setup.R
# Central Configuration File for Replication Package
#
# PURPOSE: This file defines all directory paths and shared settings used
#          across the analysis scripts. Users must modify the paths below
#          to match their local file system before running any scripts.
#
# INSTRUCTIONS:
#   1. Set 'root_dir' to the path where you have placed this replication package.
#   2. Place the required raw data files in the data/raw/ subdirectory.
#   3. Place the auxiliary/formatting files in the auxiliary/ subdirectory.
#   4. All other paths are derived automatically from root_dir.
#
# REQUIRED INPUT FILES (place in data/raw/):
#   - hale_decomp_input_data_dex_gbd_aggregate_death_avg.csv
#   - spending_decomp_input_data_dex_gdp_aggegate_death_agg.csv
#   - spending_not_cause_replaced_mort_rates.csv
#
# REQUIRED AUXILIARY FILES (place in auxiliary/):
#   - Table 1_v3_formatted_add_cause_id.xlsx
#   - Table1_V4_calvin_9_6_24_with_cause_id_for_formatting.csv
#   - arrow_hale_spending_combined_superset.csv
#=============================================================================

#-----------------------------------------------------------------------------
# USER MUST MODIFY: Set root_dir to the location of this replication package
#-----------------------------------------------------------------------------
root_dir <- "~/Dropbox/projects/IHME_quality_adjustment/calvin/for_IHME_release/replication_package_clean"

#-----------------------------------------------------------------------------
# Derived directory paths (do not modify)
#-----------------------------------------------------------------------------
data_raw_dir   <- file.path(root_dir, "data", "raw")
data_proc_dir  <- file.path(root_dir, "data", "processed")
auxiliary_dir  <- file.path(root_dir, "auxiliary")
macros_dir     <- file.path(root_dir, "macros")
out_tables_dir <- file.path(root_dir, "output", "tables")
out_figures_dir <- file.path(root_dir, "output", "figures")

#-----------------------------------------------------------------------------
# Raw data file names
#-----------------------------------------------------------------------------
hale_raw_file  <- "hale_decomp_input_data_dex_gbd_aggregate_death_avg.csv"
spend_raw_file <- "spending_decomp_input_data_dex_gdp_aggegate_death_agg.csv"
spend_ncr_file <- "spending_not_cause_replaced_mort_rates.csv"

#-----------------------------------------------------------------------------
# Auxiliary/formatting file names
#-----------------------------------------------------------------------------
exhibit_format_file <- "Table 1_v3_formatted_add_cause_id.xlsx"
cause_format_file   <- "Table1_V4_calvin_9_6_24_with_cause_id_for_formatting.csv"
subset_file         <- "arrow_hale_spending_combined_superset.csv"

#-----------------------------------------------------------------------------
# Processed data file names (created by 01_process_hale_and_spending.R)
#-----------------------------------------------------------------------------
processed_output_file <- "final_hale_and_spending_output.csv"

#-----------------------------------------------------------------------------
# Analysis parameters
#-----------------------------------------------------------------------------
year1 <- 1996
year2 <- 2016
terminal_age_length <- 25  # Length of the terminal age interval

#-----------------------------------------------------------------------------
# Install required packages if not already installed
#-----------------------------------------------------------------------------
required_packages <- c(
  "tidyr", "dplyr", "data.table", "stringr",
  "ggplot2", "cowplot", "ggthemes", "ggrepel",
  "readxl", "openxlsx", "scales", "twopartm"
)

missing_packages <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
if (length(missing_packages) > 0) {
  message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages)
}

#-----------------------------------------------------------------------------
# Load commonly used packages
#-----------------------------------------------------------------------------
library(tidyr)
library(dplyr)
library(data.table)
library(stringr)

#-----------------------------------------------------------------------------
# Helper: notin operator
#-----------------------------------------------------------------------------
`%notin%` <- Negate(`%in%`)

#-----------------------------------------------------------------------------
# Verify directory structure exists
#-----------------------------------------------------------------------------
dirs_to_check <- c(data_raw_dir, data_proc_dir, auxiliary_dir,
                    macros_dir, out_tables_dir, out_figures_dir)
for (d in dirs_to_check) {
  if (!dir.exists(d)) {
    dir.create(d, recursive = TRUE)
    message("Created directory: ", d)
  }
}

message("Setup complete. Root directory: ", root_dir)
