#=============================================================================
# 09_make_etables9_10.R
# Produce eTables 9 and 10
#
# PURPOSE:
#   eTable 9:  Sensitivity analysis -- cause replacement results under
#              alternative prevalence scenarios (+/-5%, +/-10% in 2016).
#   eTable 10: Dynamic spending effects by condition (spending effects
#              computed using cause-replaced survivorship).
#
# INPUTS:
#   - Raw HALE data (hale_raw_file)
#   - Raw spending data (spend_raw_file)
#   - Exhibit formatting file (exhibit_format_file)
#   - Cause replacement function (macros/cause_replacement_function.R)
#
# OUTPUTS:
#   - eTable9_sensitivity_analysis.xlsx
#   - eTable10_dynamic_spending.xlsx
#=============================================================================

source("00_setup.R")
library(readxl)
library(openxlsx)

#-----------------------------------------------------------------------------
# Load exhibit formatting data and define join variables
#-----------------------------------------------------------------------------
dat_esh <- read_excel(file.path(auxiliary_dir, exhibit_format_file),
                      sheet = 'Median ratio_96_16_avg', skip = 1)

join_vars_cause <- c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw')
join_vars_cause_year <- c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw', 'year_id')

#-----------------------------------------------------------------------------
# Load raw data
#-----------------------------------------------------------------------------
dat_hale_raw <- fread(file.path(data_raw_dir, hale_raw_file))
dat_spend_raw <- fread(file.path(data_raw_dir, spend_raw_file))

#-----------------------------------------------------------------------------
# Compute per-case technology rates for each year
#-----------------------------------------------------------------------------
tech_dat_1996 <- dat_hale_raw %>%
  filter(year_id == 1996) %>%
  mutate(
    deaths_per_case_1996 = cs_deaths / cases,
    deaths_per_case_1996 = ifelse(cases == 0, 0, deaths_per_case_1996),
    ylds_per_case_1996 = cs_ylds / cases,
    ylds_per_case_1996 = ifelse(cases == 0, 0, ylds_per_case_1996)
  ) %>%
  select(cause_id, dex_cause_id, age_group_id, sex_id, draw, contains("per_case_1996"))

tech_dat_2016 <- dat_hale_raw %>%
  filter(year_id == 2016) %>%
  mutate(
    deaths_per_case_2016 = cs_deaths / cases,
    deaths_per_case_2016 = ifelse(cases == 0, 0, deaths_per_case_2016),
    ylds_per_case_2016 = cs_ylds / cases,
    ylds_per_case_2016 = ifelse(cases == 0, 0, ylds_per_case_2016)
  ) %>%
  select(cause_id, dex_cause_id, age_group_id, sex_id, draw, contains("per_case_2016"))

tech_dat_comb <- inner_join(tech_dat_1996, tech_dat_2016,
                            by = c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw'))

#-----------------------------------------------------------------------------
# Compute per-case cost rates for each year
#-----------------------------------------------------------------------------
cost_dat_1996 <- dat_spend_raw %>%
  filter(year_id == 1996) %>%
  mutate(
    cost_per_case_1996 = cs_spending / cases,
    cost_per_case_1996 = ifelse(cases == 0, 0, cost_per_case_1996)
  ) %>%
  select(cause_id, dex_cause_id, age_group_id, sex_id, draw, contains("per_case_1996"))

cost_dat_2016 <- dat_spend_raw %>%
  filter(year_id == 2016) %>%
  mutate(
    cost_per_case_2016 = cs_spending / cases,
    cost_per_case_2016 = ifelse(cases == 0, 0, cost_per_case_2016)
  ) %>%
  select(cause_id, dex_cause_id, age_group_id, sex_id, draw, contains("per_case_2016"))

cost_dat_comb <- inner_join(cost_dat_1996, cost_dat_2016,
                            by = c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw'))

#-----------------------------------------------------------------------------
# Source cause replacement function
#-----------------------------------------------------------------------------
source(file.path(macros_dir, "cause_replacement_function.R"))

#-----------------------------------------------------------------------------
# Define prevalence scenarios
#-----------------------------------------------------------------------------
pop_health_orig <- dat_hale_raw %>%
  select(year_id, cause_id, dex_cause_id, age_group_id, sex_id, draw, cases, population) %>%
  mutate(case_rate = cases / population)

pop_health_alt1 <- pop_health_orig %>%
  mutate(case_rate = ifelse(year_id == 2016, case_rate * 1.05, case_rate))

pop_health_alt2 <- pop_health_orig %>%
  mutate(case_rate = ifelse(year_id == 2016, case_rate * 1.1, case_rate))

pop_health_alt3 <- pop_health_orig %>%
  mutate(case_rate = ifelse(year_id == 2016, case_rate * 0.95, case_rate))

pop_health_alt4 <- pop_health_orig %>%
  mutate(case_rate = ifelse(year_id == 2016, case_rate * 0.9, case_rate))

remove(cost_dat_1996, cost_dat_2016, tech_dat_1996, tech_dat_2016)
gc()

#-----------------------------------------------------------------------------
# Run cause replacement under each prevalence scenario
#-----------------------------------------------------------------------------
results_simorig <- compute_cause_replacement_fixdeath(
  raw_health_dta = dat_hale_raw,
  raw_spending_dta = dat_spend_raw,
  prev_dta = pop_health_orig,
  tech_dat_comb = tech_dat_comb,
  cost_dat_comb = cost_dat_comb,
  recompute_deaths = TRUE,
  effects_only = TRUE
)
gc()

# Use effects_only=FALSE to retain draw-level data for uncertainty intervals
results_dynspend_full <- compute_cause_replacement_fixdeath(
  raw_health_dta = dat_hale_raw,
  raw_spending_dta = dat_spend_raw,
  prev_dta = pop_health_orig,
  tech_dat_comb = tech_dat_comb,
  cost_dat_comb = cost_dat_comb,
  recompute_deaths = TRUE,
  effects_only = FALSE,
  dyn_spend_effects = TRUE
)
results_dynspend_draws <- results_dynspend_full[[1]]
results_dynspend <- results_dynspend_full[[2]]

results_sim_alt1 <- compute_cause_replacement_fixdeath(
  raw_health_dta = dat_hale_raw,
  raw_spending_dta = dat_spend_raw,
  prev_dta = pop_health_alt1,
  tech_dat_comb = tech_dat_comb,
  cost_dat_comb = cost_dat_comb,
  recompute_deaths = TRUE,
  effects_only = TRUE
)

results_sim_alt2 <- compute_cause_replacement_fixdeath(
  raw_health_dta = dat_hale_raw,
  raw_spending_dta = dat_spend_raw,
  prev_dta = pop_health_alt2,
  tech_dat_comb = tech_dat_comb,
  cost_dat_comb = cost_dat_comb,
  recompute_deaths = TRUE,
  effects_only = TRUE
)

results_sim_alt3 <- compute_cause_replacement_fixdeath(
  raw_health_dta = dat_hale_raw,
  raw_spending_dta = dat_spend_raw,
  prev_dta = pop_health_alt3,
  tech_dat_comb = tech_dat_comb,
  cost_dat_comb = cost_dat_comb,
  recompute_deaths = TRUE,
  effects_only = TRUE
)

results_sim_alt4 <- compute_cause_replacement_fixdeath(
  raw_health_dta = dat_hale_raw,
  raw_spending_dta = dat_spend_raw,
  prev_dta = pop_health_alt4,
  tech_dat_comb = tech_dat_comb,
  cost_dat_comb = cost_dat_comb,
  recompute_deaths = TRUE,
  effects_only = TRUE
)

#-----------------------------------------------------------------------------
# Combine results across scenarios
#-----------------------------------------------------------------------------
results_comb <- bind_rows(
  results_simorig %>% mutate(population_health = 'Original'),
  results_sim_alt1 %>% mutate(population_health = '2016 +5% prevalence'),
  results_sim_alt2 %>% mutate(population_health = '2016 +10% prevalence'),
  results_sim_alt3 %>% mutate(population_health = '2016 -5% prevalence'),
  results_sim_alt4 %>% mutate(population_health = '2016 -10% prevalence')
) %>% filter(gbd_cause_name == "All cause")

#=============================================================================
# eTable 9: Sensitivity to prevalence changes
#=============================================================================
output_table <- results_comb %>%
  mutate(
    across(any_of(c("ac_spend_to_hale", "ac_lt_spending_effect")), ~ round(.x, 2)),
    across(any_of(c("ac_le_effect", "ac_hale_effect")), ~ round(.x, 2)),
  ) %>%
  select(
    `Population Health Scenario` = population_health,
    `Base Year for Cause Replacement` = year_id,
    `Lifetime Spending Effect` = ac_lt_spending_effect,
    `HALE Effect` = ac_hale_effect,
    `Life Expectancy Effect` = ac_le_effect,
    `Spending per HALE Year` = ac_spend_to_hale
  )

wb <- createWorkbook()
addWorksheet(wb, "Sheet1")
writeData(wb, "Sheet1", output_table, startRow = 1, startCol = 1)
setRowHeights(wb, "Sheet1", rows = 1:(nrow(output_table) + 1), heights = 40)
wrapStyle <- createStyle(wrapText = TRUE)
addStyle(wb, "Sheet1", wrapStyle,
         rows = 2:(nrow(output_table) + 1),
         cols = 1:ncol(output_table),
         gridExpand = TRUE)
saveWorkbook(wb, file.path(out_tables_dir, "eTable9_sensitivity_analysis.xlsx"), overwrite = TRUE)

#=============================================================================
# eTable 10: Dynamic spending effects by condition
# Includes uncertainty intervals (2.5th-97.5th percentile) and quadrant
#=============================================================================

# Filter draw-level data to age 0, valid causes
dynspend_draws <- results_dynspend_draws %>%
  filter(
    age == 0,
    !(cause_id %in% c("375", "376", "501", "405")),
    dex_cause_name %in% dat_esh$`Cause/condition`
  )

# Condition-level: average across years at draw level, then compute UIs
cond_by_draw <- dynspend_draws %>%
  group_by(draw, cause_id, gbd_cause_name, dex_cause_id, dex_cause_name) %>%
  summarise(
    across(any_of(c('lt_spending_effect', 'hale_effect', 'le_effect', 'spend_to_hale')),
           ~mean(.x, na.rm = TRUE)),
    .groups = 'drop'
  )

cond_summary <- cond_by_draw %>%
  group_by(cause_id, gbd_cause_name, dex_cause_id, dex_cause_name) %>%
  summarise(
    across(c(lt_spending_effect, hale_effect, le_effect, spend_to_hale),
           list(
             mean = ~mean(.x, na.rm = TRUE),
             lower = ~quantile(.x, 0.025, na.rm = TRUE),
             upper = ~quantile(.x, 0.975, na.rm = TRUE)
           )),
    .groups = 'drop'
  )

# All-cause: sum across conditions at draw level, average across years, then compute UIs
ac_by_draw <- dynspend_draws %>%
  group_by(year_id, draw) %>%
  summarise(
    lt_spending_effect = sum(lt_spending_effect, na.rm = TRUE),
    hale_effect = sum(hale_effect, na.rm = TRUE),
    le_effect = sum(le_effect, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(spend_to_hale = lt_spending_effect / hale_effect) %>%
  group_by(draw) %>%
  summarise(
    across(c(lt_spending_effect, hale_effect, le_effect, spend_to_hale),
           ~mean(.x, na.rm = TRUE)),
    .groups = 'drop'
  )

ac_summary <- ac_by_draw %>%
  summarise(
    across(c(lt_spending_effect, hale_effect, le_effect, spend_to_hale),
           list(
             mean = ~mean(.x, na.rm = TRUE),
             lower = ~quantile(.x, 0.025, na.rm = TRUE),
             upper = ~quantile(.x, 0.975, na.rm = TRUE)
           ))
  ) %>%
  mutate(
    cause_id = '1',
    gbd_cause_name = 'All cause',
    dex_cause_id = NA_real_,
    dex_cause_name = 'All cause'
  )

# Combine all-cause (first row) and condition-level
output_table2 <- bind_rows(ac_summary, cond_summary) %>%
  mutate(
    # Quadrant classification based on spending and HALE effect signs
    Quadrant = case_when(
      lt_spending_effect_mean > 0 & hale_effect_mean > 0 ~ "I",
      lt_spending_effect_mean < 0 & hale_effect_mean > 0 ~ "II",
      lt_spending_effect_mean < 0 & hale_effect_mean < 0 ~ "III",
      lt_spending_effect_mean > 0 & hale_effect_mean < 0 ~ "IV",
      TRUE ~ "On axis"
    ),
    # Round spending and ratio columns to 0 decimal places
    across(matches("^(lt_spending_effect|spend_to_hale)"), ~ round(.x, 0)),
    # Round HALE and LE columns to 3 decimal places
    across(matches("^(hale_effect|le_effect)"), ~ round(.x, 3))
  ) %>%
  select(
    `Cause Name` = dex_cause_name,
    `Lifetime Spending Effect` = lt_spending_effect_mean,
    `Lifetime Spending Effect Lower` = lt_spending_effect_lower,
    `Lifetime Spending Effect Upper` = lt_spending_effect_upper,
    `HALE Effect` = hale_effect_mean,
    `HALE Effect Lower` = hale_effect_lower,
    `HALE Effect Upper` = hale_effect_upper,
    `Life Expectancy Effect` = le_effect_mean,
    `Life Expectancy Effect Lower` = le_effect_lower,
    `Life Expectancy Effect Upper` = le_effect_upper,
    `Spending per HALE Year` = spend_to_hale_mean,
    `Spending per HALE Year Lower` = spend_to_hale_lower,
    `Spending per HALE Year Upper` = spend_to_hale_upper,
    Quadrant
  )

wb <- createWorkbook()
addWorksheet(wb, "Sheet1")
writeData(wb, "Sheet1", output_table2, startRow = 1, startCol = 1)
setRowHeights(wb, "Sheet1", rows = 1:(nrow(output_table2) + 1), heights = 40)
wrapStyle <- createStyle(wrapText = TRUE)
addStyle(wb, "Sheet1", wrapStyle,
         rows = 2:(nrow(output_table2) + 1),
         cols = 1:ncol(output_table2),
         gridExpand = TRUE)
saveWorkbook(wb, file.path(out_tables_dir, "eTable10_dynamic_spending.xlsx"), overwrite = TRUE)
