#=============================================================================
# 08_make_etable8b_health_decomp.R
# Produces eTable 8b: Deaths and YLDs decomposition (prevalence vs intensity).
#
# Decomposes changes in condition-specific deaths and YLDs per person into a
# prevalence (quantity) effect and an intensity (per-case) effect.
#
# Output: eTable8b_health_decomposition.xlsx
#=============================================================================

source("00_setup.R")

library(readxl)
library(openxlsx)

#-----------------------------------------------------------------------------
# Load exhibit formatting file (defines the subset of conditions)
#-----------------------------------------------------------------------------

dat_esh <- read_excel(
  file.path(auxiliary_dir, exhibit_format_file),
  sheet = "Median ratio_96_16_avg",
  skip  = 1
)

#-----------------------------------------------------------------------------
# Load raw HALE data
#-----------------------------------------------------------------------------

hdat <- fread(file.path(data_raw_dir, hale_raw_file))

#-----------------------------------------------------------------------------
# Subset to conditions in the exhibit
#-----------------------------------------------------------------------------

dat_edit <- hdat %>%
  semi_join(dat_esh, by = c("dex_cause_name" = "Cause/condition"))

#-----------------------------------------------------------------------------
# Summarise by draw and condition
#-----------------------------------------------------------------------------

dat_draw_cond <- dat_edit %>%
  group_by(draw, cause_id, dex_cause_id, dex_cause_name, year_id) %>%
  summarise(
    cases      = sum(cases),
    population = sum(population),
    cs_deaths  = sum(cs_deaths),
    cs_ylds    = sum(cs_ylds)
  )

#-----------------------------------------------------------------------------
# Average across draws
#-----------------------------------------------------------------------------

dat_cond <- dat_draw_cond %>%
  group_by(cause_id, dex_cause_id, dex_cause_name, year_id) %>%
  summarise(
    across(any_of(c("cases", "population", "cs_deaths", "cs_ylds")),
           ~mean(.x, na.rm = TRUE))
  ) %>%
  mutate(
    deaths_per_case   = cs_deaths / cases,
    ylds_per_case     = cs_ylds / cases,
    case_rate         = 100000 * cases / population,
    deaths_per_person = cs_deaths / population,
    ylds_per_person   = cs_ylds / population
  )

#-----------------------------------------------------------------------------
# Decomposition: prevalence effect vs intensity effect (deaths and YLDs)
#-----------------------------------------------------------------------------

decomp_by_cond <- dat_cond %>%
  pivot_wider(
    names_from  = year_id,
    values_from = c("cases", "population", "cs_deaths", "deaths_per_case",
                    "case_rate", "deaths_per_person",
                    "cs_ylds", "ylds_per_case", "ylds_per_person")
  ) %>%
  filter(cases_1996 > 0, cases_2016 > 0) %>%
  mutate(
    across(ends_with("_1996"), ~ifelse(is.na(.x), 0, .x)),
    across(ends_with("_2016"), ~ifelse(is.na(.x), 0, .x)),
    # Death decomposition
    new_spend_old_prices = case_rate_2016 * deaths_per_case_1996,
    new_spend_new_prices = case_rate_2016 * deaths_per_case_2016,
    old_spend_old_prices = case_rate_1996 * deaths_per_case_1996,
    case_rate_change     = case_rate_2016 - case_rate_1996,
    quantity_effect       = new_spend_old_prices - old_spend_old_prices,
    price_effect          = new_spend_new_prices - new_spend_old_prices,
    total_effect          = new_spend_new_prices - old_spend_old_prices,
    total_effect_perc_deaths     = total_effect / old_spend_old_prices,
    price_effect_share_deaths    = price_effect / total_effect,
    quantity_effect_share_deaths = quantity_effect / total_effect,
    # YLD decomposition
    new_spend_old_prices = case_rate_2016 * ylds_per_case_1996,
    new_spend_new_prices = case_rate_2016 * ylds_per_case_2016,
    old_spend_old_prices = case_rate_1996 * ylds_per_case_1996,
    quantity_effect       = new_spend_old_prices - old_spend_old_prices,
    price_effect          = new_spend_new_prices - new_spend_old_prices,
    total_effect          = new_spend_new_prices - old_spend_old_prices,
    total_effect_perc_ylds     = total_effect / old_spend_old_prices,
    price_effect_share_ylds    = price_effect / total_effect,
    quantity_effect_share_ylds = quantity_effect / total_effect
  ) %>%
  arrange(cause_id)

#-----------------------------------------------------------------------------
# Format output table
#-----------------------------------------------------------------------------

output_table <- decomp_by_cond %>%
  ungroup() %>%
  mutate(
    pct_change_case_rate        = ((case_rate_2016 - case_rate_1996) / case_rate_1996) * 100,
    pct_change_deaths_per_person = ((deaths_per_person_2016 - deaths_per_person_1996) / deaths_per_person_1996) * 100,
    pct_change_deaths_per_case  = ((deaths_per_case_2016 - deaths_per_case_1996) / deaths_per_case_1996) * 100,
    pct_change_ylds_per_person  = ((ylds_per_person_2016 - ylds_per_person_1996) / ylds_per_person_1996) * 100,
    pct_change_ylds_per_case    = ((ylds_per_case_2016 - ylds_per_case_1996) / ylds_per_case_1996) * 100,
    price_effect_share_deaths_pct    = price_effect_share_deaths * 100,
    quantity_effect_share_deaths_pct = quantity_effect_share_deaths * 100,
    price_effect_share_ylds_pct      = price_effect_share_ylds * 100,
    quantity_effect_share_ylds_pct   = quantity_effect_share_ylds * 100,
    # Round deaths/YLDs per person to 6 decimal places (very small values that round to 0 at 2 dp)
    across(matches("^(deaths|ylds)_per_person_\\d"), ~round(.x, 6)),
    # Round all other numeric variables to 2 decimal places
    across(c(where(is.numeric), -matches("^(deaths|ylds)_per_person_\\d")), ~round(.x, 2))
  ) %>%
  select(
    `Cause/Condition`                    = dex_cause_name,
    `Case Rate 1996`                     = case_rate_1996,
    `Case Rate 2016`                     = case_rate_2016,
    `% Change in Case Rate`              = pct_change_case_rate,
    `Deaths per Person 1996`             = deaths_per_person_1996,
    `Deaths per Person 2016`             = deaths_per_person_2016,
    `% Change in Deaths per Person`      = pct_change_deaths_per_person,
    `Deaths per Case 1996`               = deaths_per_case_1996,
    `Deaths per Case 2016`               = deaths_per_case_2016,
    `% Change in Deaths per Case`        = pct_change_deaths_per_case,
    `Prevalence Effect Share Deaths (%)`  = quantity_effect_share_deaths_pct,
    `Intensity Effect Share Deaths (%)`   = price_effect_share_deaths_pct,
    `YLDs per Person 1996`               = ylds_per_person_1996,
    `YLDs per Person 2016`               = ylds_per_person_2016,
    `% Change in YLDs per Person`        = pct_change_ylds_per_person,
    `YLDs per Case 1996`                 = ylds_per_case_1996,
    `YLDs per Case 2016`                 = ylds_per_case_2016,
    `% Change in YLDs per Case`          = pct_change_ylds_per_case,
    `Prevalence Effect Share YLDs (%)`    = quantity_effect_share_ylds_pct,
    `Intensity Effect Share YLDs (%)`     = price_effect_share_ylds_pct
  )

#=============================================================================
# Write output workbook
#=============================================================================

wb <- createWorkbook()
addWorksheet(wb, "Sheet1")
writeData(wb, "Sheet1", output_table, startRow = 1, startCol = 1)
setRowHeights(wb, "Sheet1", rows = 1:(nrow(output_table) + 1), heights = 40)

wrapStyle <- createStyle(wrapText = TRUE)
addStyle(wb, "Sheet1", wrapStyle,
         rows = 2:(nrow(output_table) + 1),
         cols = 1:ncol(output_table),
         gridExpand = TRUE)

saveWorkbook(wb, file.path(out_tables_dir, "eTable8b_health_decomposition.xlsx"), overwrite = TRUE)

message("Done: eTable 8b written to ", file.path(out_tables_dir, "eTable8b_health_decomposition.xlsx"))
