# Replication Package: Quality-Adjusted Health Spending Analysis

## Overview

This replication package contains all programs needed to reproduce the tables and figures in the manuscript. The analysis computes cause-replaced Health-Adjusted Life Expectancy (HALE), Life Expectancy (LE), and lifetime spending effects for health conditions in the United States between 1996 and 2016.

## Software Requirements

- **R** (version 4.0 or later recommended)
- Required R packages (automatically installed by `00_setup.R` if missing):
  - `tidyr`, `dplyr`, `data.table`, `stringr`
  - `ggplot2`, `cowplot`, `ggthemes`, `ggrepel`, `scales`
  - `readxl`, `openxlsx`
  - `twopartm` (for Fieller confidence intervals)

## Directory Structure

```
replication_package_clean/
|-- 00_setup.R                       # Configuration file (edit paths here)
|-- 01_process_hale_and_spending.R   # Main data processing
|-- 02_make_table1.R                 # Table 1
|-- 03_make_table2.R                 # Table 2
|-- 04_make_figure1.R                # Figure 1
|-- 05_make_figure2.R                # Figure 2
|-- 06_make_etable7.R                # eTable 7
|-- 07_make_etable8a_spending_decomp.R  # eTable 8 (spending)
|-- 08_make_etable8b_health_decomp.R    # eTable 8 (deaths/YLDs)
|-- 09_make_etables9_10.R           # eTables 9 and 10
|-- macros/
|   |-- cause_replacement_function.R   # Cause replacement analysis function
|   |-- plotting_helpers.R             # Shared plotting theme and colors
|-- data/
|   |-- raw/        # Place raw input data files here
|   |-- processed/  # Intermediate outputs (created by scripts)
|-- auxiliary/      # Formatting and metadata files
|-- output/
    |-- tables/     # Output tables (Excel files)
    |-- figures/    # Output figures (PDF files)
```

## Setup Instructions

### Step 1: Place input data files

Copy the following files into the `data/raw/` directory:

- `hale_decomp_input_data_dex_gbd_aggregate_death_avg.csv` -- HALE decomposition input data with cause-specific cases, deaths, YLDs, and population by age, sex, draw, and year
- `spending_decomp_input_data_dex_gdp_aggegate_death_agg.csv` -- Spending decomposition input data with cause-specific and all-cause spending by age, sex, draw, and year
- `spending_not_cause_replaced_mort_rates.csv` -- Non-cause-replaced spending mortality rates

### Step 2: Place auxiliary files

Copy the following files into the `auxiliary/` directory:

- `Table 1_v3_formatted_add_cause_id.xlsx` -- Exhibit formatting metadata (cause names, fatal/non-fatal classification)
- `Table1_V4_calvin_9_6_24_with_cause_id_for_formatting.csv` -- Cause ID crosswalk for formatting
- `arrow_hale_spending_combined_superset.csv` -- Subset of conditions for Figure 2

### Step 3: Edit file paths

Open `00_setup.R` and set `root_dir` to the full path of this replication package directory on your computer. For example:

```r
root_dir <- "C:/Users/yourname/Documents/replication_package_clean"
```

All other paths are derived automatically from `root_dir`.

### Step 4: Run the scripts in order

Each script begins with `source("00_setup.R")` which loads the configuration and required packages. **Set your R working directory to the replication package folder before running the scripts**, or use `setwd()`:

```r
setwd("path/to/replication_package_clean")
```

Then run the scripts in numerical order:

## Script Descriptions and Execution Order

### Stage 1: Data Processing (must run first)

| Script | Description | Output |
|--------|-------------|--------|
| `01_process_hale_and_spending.R` | Processes raw HALE and spending data. Computes cause-replaced mortality rates, life tables, HALE, and lifetime spending effects. | `data/processed/final_hale_and_spending_output.csv` |

### Stage 2: Tables and Figures (run after Stage 1, any order)

| Script | Exhibit | Description | Output |
|--------|---------|-------------|--------|
| `02_make_table1.R` | Table 1 | Summary of HALE, LE, and spending effects by condition with 95% uncertainty intervals and Fieller CIs | `output/tables/Table1.xlsx` |
| `03_make_table2.R` | Table 2 | All-cause effects by age (0, 15, 30, 45, 55, 65), with and without drug use disorders | `output/tables/Table2.xlsx` |
| `04_make_figure1.R` | Figure 1 | HALE and spending effects by age for 8 selected conditions (line plots) | `output/figures/Figure1_hale_and_spending_effects.pdf` |
| `05_make_figure2.R` | Figure 2 | Spending and HALE effects decomposed into age 0-64 vs. 65+ portions (stacked bar charts) | `output/figures/Figure2_spending_hale_age_shares.pdf` |
| `06_make_etable7.R` | eTable 7 | Descriptive statistics: cases, deaths, YLDs, and spending by condition (absolute and per capita) | `output/tables/eTable7_descriptive_statistics.xlsx` |
| `07_make_etable8a_spending_decomp.R` | eTable 8 | Spending decomposition: prevalence vs. cost-per-case effects | `output/tables/eTable8a_spending_decomposition.xlsx` |
| `08_make_etable8b_health_decomp.R` | eTable 8 | Health decomposition: prevalence vs. intensity effects for deaths and YLDs | `output/tables/eTable8b_health_decomposition.xlsx` |
| `09_make_etables9_10.R` | eTables 9-10 | Sensitivity analyses with alternative prevalence scenarios and dynamic spending effects | `output/tables/eTable9_sensitivity_analysis.xlsx`, `output/tables/eTable10_dynamic_spending.xlsx` |

### Dependencies

- Scripts 02-08 all depend on the processed output from script 01.
- Script 09 reads raw data directly and uses the cause replacement function from `macros/cause_replacement_function.R`.
- Scripts 04 and 05 use plotting functions from `macros/plotting_helpers.R`.

## Notes

- All spending values in the output are in 2016 US dollars.
- HALE and LE effects are measured in years.
- Uncertainty intervals are computed from 1,000 bootstrap draws in the input data.
- The Fieller method is used for confidence intervals on ratios (spending per HALE year gained).
- The analysis covers the US population for years 1996 and 2016.
