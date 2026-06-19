#=============================================================================
# 07_make_etable8a_spending_decomp.R
# Produces eTable 8a: Spending decomposition (prevalence vs cost per case).
#
# Decomposes changes in condition-specific spending per person into a
# prevalence (quantity) effect and a cost-per-case (price) effect.
#
# Output: eTable8a_spending_decomposition.xlsx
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
# Load processed output and raw spending data
#-----------------------------------------------------------------------------

dat_hale_spend <- fread(file.path(data_proc_dir, processed_output_file))

sdat <- fread(file.path(data_raw_dir, spend_raw_file))

#-----------------------------------------------------------------------------
# Subset to conditions in the exhibit
#-----------------------------------------------------------------------------

dat_edit <- sdat %>%
  semi_join(dat_esh, by = c("dex_cause_name" = "Cause/condition"))

#-----------------------------------------------------------------------------
# Summarise by draw and condition
#-----------------------------------------------------------------------------

dat_draw_cond <- dat_edit %>%
  mutate(
    cs_spending = 1000000 * cs_spending,
    ac_spending = 1000000 * ac_spending
  ) %>%
  group_by(draw, cause_id, dex_cause_id, dex_cause_name, year_id) %>%
  summarise(
    cases        = sum(cases),
    population   = sum(population),
    cs_spending  = sum(cs_spending)
  )

#-----------------------------------------------------------------------------
# Average across draws
#-----------------------------------------------------------------------------

dat_cond <- dat_draw_cond %>%
  group_by(cause_id, dex_cause_id, dex_cause_name, year_id) %>%
  summarise(
    across(any_of(c("cases", "population", "cs_spending")), ~mean(.x, na.rm = TRUE))
  ) %>%
  mutate(
    spend_per_case   = cs_spending / cases,
    case_rate        = 100000 * cases / population,
    spend_per_person = cs_spending / population
  )

#-----------------------------------------------------------------------------
# Decomposition: prevalence effect vs price effect
#-----------------------------------------------------------------------------

decomp_by_cond <- dat_cond %>%
  pivot_wider(
    names_from  = year_id,
    values_from = c("cases", "population", "cs_spending",
                    "spend_per_case", "case_rate", "spend_per_person")
  ) %>%
  filter(cases_1996 > 0, cases_2016 > 0,
         cs_spending_1996 > 0, cs_spending_2016 > 0) %>%
  mutate(
    across(ends_with("_1996"), ~ifelse(is.na(.x), 0, .x)),
    across(ends_with("_2016"), ~ifelse(is.na(.x), 0, .x)),
    new_spend_old_prices = case_rate_2016 * spend_per_case_1996,
    new_spend_new_prices = case_rate_2016 * spend_per_case_2016,
    old_spend_old_prices = case_rate_1996 * spend_per_case_1996,
    case_rate_change     = case_rate_2016 - case_rate_1996,
    quantity_effect       = new_spend_old_prices - old_spend_old_prices,
    price_effect          = new_spend_new_prices - new_spend_old_prices,
    total_effect          = new_spend_new_prices - old_spend_old_prices,
    total_effect_perc     = total_effect / old_spend_old_prices,
    price_effect_share    = price_effect / total_effect,
    quantity_effect_share = quantity_effect / total_effect
  ) %>%
  arrange(cause_id)

#-----------------------------------------------------------------------------
# Format output table
#-----------------------------------------------------------------------------

output_table <- decomp_by_cond %>%
  ungroup() %>%
  select(
    dex_cause_name,
    case_rate_1996, spend_per_person_1996, spend_per_case_1996,
    case_rate_2016, spend_per_person_2016, spend_per_case_2016,
    price_effect_share, quantity_effect_share
  ) %>%
  mutate(
    pct_change_case_rate        = ((case_rate_2016 - case_rate_1996) / case_rate_1996) * 100,
    pct_change_spend_per_person = ((spend_per_person_2016 - spend_per_person_1996) / spend_per_person_1996) * 100,
    pct_change_cost_per_case    = ((spend_per_case_2016 - spend_per_case_1996) / spend_per_case_1996) * 100,
    price_effect_share          = price_effect_share * 100,
    quantity_effect_share       = quantity_effect_share * 100,
    across(where(is.numeric), ~round(.x, 2))
  ) %>%
  rename(
    `Cause/Condition`                    = dex_cause_name,
    `Case Rate 1996`                     = case_rate_1996,
    `Case Rate 2016`                     = case_rate_2016,
    `Spending per Person 1996 ($)`       = spend_per_person_1996,
    `Spending per Person 2016 ($)`       = spend_per_person_2016,
    `Cost per Case 1996 ($)`             = spend_per_case_1996,
    `Cost per Case 2016 ($)`             = spend_per_case_2016,
    `% Change in Case Rate`              = pct_change_case_rate,
    `% Change in Spending per Person`    = pct_change_spend_per_person,
    `% Change in Cost per Case`          = pct_change_cost_per_case,
    `Price Effect (% of Total Change)`   = price_effect_share,
    `Prevalence Effect (% of Total Change)` = quantity_effect_share
  ) %>%
  select(
    `Cause/Condition`,
    `Case Rate 1996`, `Case Rate 2016`, `% Change in Case Rate`,
    `Cost per Case 1996 ($)`, `Cost per Case 2016 ($)`, `% Change in Cost per Case`,
    `Spending per Person 1996 ($)`, `Spending per Person 2016 ($)`, `% Change in Spending per Person`,
    `Prevalence Effect (% of Total Change)`, `Price Effect (% of Total Change)`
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

saveWorkbook(wb, file.path(out_tables_dir, "eTable8a_spending_decomposition.xlsx"), overwrite = TRUE)

message("Done: eTable 8a written to ", file.path(out_tables_dir, "eTable8a_spending_decomposition.xlsx"))
