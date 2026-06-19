#=============================================================================
# 01_process_hale_and_spending.R
#
# PURPOSE: Compute cause-replaced HALE and lifetime spending effects by cause.
#
# This script performs four main steps:
#   1. Compute cause-replaced mortality and YLD rates
#   2. Build life tables and compute HALE (Health-Adjusted Life Expectancy)
#   3. Compute cause-replaced lifetime spending measures
#   4. Combine HALE and spending results into a single output dataset
#
# INPUTS (from data/raw/):
#   - hale_decomp_input_data_dex_gbd_aggregate_death_avg.csv
#   - spending_decomp_input_data_dex_gdp_aggegate_death_agg.csv
#   - spending_not_cause_replaced_mort_rates.csv
#
# OUTPUT (to data/processed/):
#   - final_hale_and_spending_output.csv
#=============================================================================

# Load configuration (paths, parameters, packages)
source("00_setup.R")

#=============================================================================
# Read raw HALE input data
# This csv should have columns for cause_id, age_group_id, year_id,
# population, cases, deaths, all_cause_deaths, and ylds
#=============================================================================

dt_raw <- fread(file.path(data_raw_dir, hale_raw_file))

#=============================================================================
# Part 1: Compute cause-replaced mortality and YLD rates
#=============================================================================

# Compute case rates, deaths per case, and all-cause mortality rate
dt <- dt_raw %>%
  mutate(
    case_rate = cases / population,
    deaths_per_case = cs_deaths / cases,
    deaths_per_case = ifelse(cases == 0, 0, deaths_per_case),
    ac_mr = ac_deaths / population
  )

# Create cause-deleted rates by subtracting cause-specific from all-cause
dt <- dt %>%
  mutate(
    cause_del_deaths = ac_deaths - cs_deaths,
    cause_del_mr = cause_del_deaths / population,
    cause_del_ylds = ac_ylds - cs_ylds,
    cs_ylds_per_case = cs_ylds / cases,
    cs_ylds_per_case = ifelse(cases == 0, 0, cs_ylds_per_case)
  )

# Sort for ease of inspection
dt <- dt %>% arrange(cause_id, age_group_id, year_id)

# Compute cause-replaced mortality rates and YLDs
# For each cause-age-draw group, swap the deaths_per_case and ylds_per_case
# between 1996 and 2016 to construct counterfactual rates
dt_crm <- dt %>%
  arrange(cause_id, dex_cause_id, age_group_id, sex_id, location_id, draw, year_id) %>%
  group_by(cause_id, dex_cause_id, age_group_id, sex_id, location_id, draw) %>%
  mutate(
    deaths_per_case_1996 = deaths_per_case[1],
    deaths_per_case_2016 = deaths_per_case[2],
    cs_ylds_per_case_1996 = cs_ylds_per_case[1],
    cs_ylds_per_case_2016 = cs_ylds_per_case[2],
    tn = n()
  ) %>% ungroup() %>%
  mutate(
    crmr_1996_swap_2016 = cause_del_mr + case_rate * deaths_per_case_2016,
    crmr_2016_swap_1996 = cause_del_mr + case_rate * deaths_per_case_1996,

    cr_ylds_1996_swap_2016 = cause_del_ylds + cases * cs_ylds_per_case_2016,
    cr_ylds_2016_swap_1996 = cause_del_ylds + cases * cs_ylds_per_case_1996,

    cr_ac_mr = ifelse(year_id == 1996, crmr_1996_swap_2016, crmr_2016_swap_1996),
    cr_ac_ylds = ifelse(year_id == 1996, cr_ylds_1996_swap_2016, cr_ylds_2016_swap_1996)
  ) %>% select(-any_of(contains('swap')))

#=============================================================================
# Part 2: Build life tables and compute HALE
#=============================================================================

# Set age-length parameters
dt1 <- dt_crm %>%
  mutate(age = age_group_years_start)
ages <- sort(unique(dt1$age))
terminal_age <- max(ages)

dt1 <- dt1 %>%
  mutate(
    age_length = age_group_years_end - age_group_years_start,
    age_length = ifelse(age == terminal_age, terminal_age_length, age_length)
  )

# Generate cause-replaced dataset
dt_cr <- dt1 %>%
  select(cause_id, draw, sex_id, year_id, age_group_id, age, age_length, cr_ac_ylds, cr_ac_mr, population) %>%
  rename(mx = cr_ac_mr, ylds = cr_ac_ylds) %>% mutate(cause_replaced = 1)

# Generate non-cause-replaced dataset
dt_ncr <- dt1 %>%
  select(cause_id, draw, sex_id, year_id, age_group_id, age, age_length, ac_ylds, ac_mr, population) %>%
  rename(mx = ac_mr, ylds = ac_ylds) %>% mutate(cause_replaced = 0)

# Compute life table elements (ax, qx, px)
dt_comb <- bind_rows(dt_cr, dt_ncr) %>%
  arrange(cause_id, draw, cause_replaced, year_id, age_group_id) %>%
  mutate(
    ax = age_length + 1 / mx - (age_length / (1 - exp(-1 * age_length * mx))),
    qx = (age_length * mx) / (1 + (age_length - ax) * mx),
    qx = ifelse(age == terminal_age, 1, qx),
    px = 1 - qx
  )

# Compute survivorship (lx), deaths (dx), and person-years (nLx)
dt_comb_edit <- dt_comb %>%
  group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
  arrange(age, age_group_id, .by_group = TRUE) %>%
  mutate(
    lx = cumprod(px) / px,
    cum_px = cumprod(px),
    lagged_cum_px = lag(cum_px, 1),
    lx = ifelse(age == terminal_age, lagged_cum_px, lx),
    dx = lx - lead(lx, 1),
    dx = ifelse(age == terminal_age, lx, dx),
    nLx = age_length * lead(lx, 1) + ax * dx,
    nLx = ifelse(age == terminal_age, lx / mx, nLx)
  )

# Compute life expectancy at each age (ex = Tx / lx)
dt_comb_edit <- dt_comb_edit %>%
  group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
  arrange(desc(age), desc(age_group_id), .by_group = TRUE) %>%
  mutate(Tx = cumsum(nLx)) %>% ungroup() %>%
  mutate(ex = Tx / lx) %>%
  group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
  arrange(age, age_group_id, .by_group = TRUE)

# Compute HALE using Sullivan's method
dt_hale <- dt_comb_edit %>%
  ungroup() %>%
  mutate(hale_ly_interval = nLx * (1 - (ylds / population))) %>%
  group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
  arrange(desc(age), desc(age_group_id), .by_group = TRUE) %>%
  mutate(hale_ex = cumsum(hale_ly_interval) / lx) %>%
  ungroup() %>%
  mutate(hale_ex_interval = hale_ly_interval / lx)

# Compute HALE effect by comparing cause-replaced vs. non-cause-replaced
dt_hale_effect <- dt_hale %>% ungroup() %>%
  select(cause_id, draw, sex_id, year_id, cause_replaced, contains('age'), starts_with('hale_ex')) %>%
  pivot_wider(., id_cols = c(cause_id, draw, sex_id, year_id, contains('age')), names_from = cause_replaced,
              values_from = starts_with('hale_ex'),
              names_prefix = 'CR_') %>%
  mutate(
    hale_effect = ifelse(year_id == 1996, hale_ex_CR_1 - hale_ex_CR_0, hale_ex_CR_0 - hale_ex_CR_1)
  )

# Arrange life expectancy and YLD effects into wide format (one row per cause-age-draw)
id_cols_bycr <- c('cause_id', 'draw', 'age_group_id', 'age', 'age_length', 'sex_id', 'year_id')
cause_names <- dt %>% distinct(cause_id, gbd_cause_name, dex_cause_id, dex_cause_name)

dt_comb_bycr <- dt_comb_edit %>%
  pivot_wider(., id_cols = c(cause_id, draw, contains('age'), sex_id, year_id),
              names_from = cause_replaced,
              names_prefix = 'CR_',
              values_from = c('ex', 'nLx', 'Tx', 'population', 'ylds', 'lx', 'mx')
  ) %>% select(any_of(id_cols_bycr), contains('ex'), contains('ylds'), contains('population_CR_0')) %>%
  mutate(
    le_effect = ifelse(year_id == 1996, ex_CR_1 - ex_CR_0, ex_CR_0 - ex_CR_1),
    ylds_effect = ifelse(year_id == 1996, ylds_CR_1 - ylds_CR_0, ylds_CR_0 - ylds_CR_1),
    ylds_effect = ylds_effect / population_CR_0
  )

# Combine HALE effects with life expectancy effects and cause names
dt_hale_final <- dt_hale_effect %>%
  left_join(., dt_comb_bycr, by = id_cols_bycr) %>% arrange(cause_id, draw, year_id, age) %>%
  left_join(., cause_names, by = 'cause_id')

#=============================================================================
# Part 3: Compute cause-replaced lifetime spending measures
#=============================================================================

# Read spending data
sdat <- fread(file.path(data_raw_dir, spend_raw_file))
sdat_non_cr <- fread(file.path(data_raw_dir, spend_ncr_file))

# Pivot spending data wide by year
sdat_wide <- sdat %>%
  select(year_id, cause_id, draw, age_group_id, sex_id, cases, cs_spending, ac_spending, ac_deaths) %>%
  pivot_wider(., id_cols = c(cause_id, draw, age_group_id, sex_id),
              names_from = 'year_id',
              values_from = c('cases', 'cs_spending', 'ac_spending', 'ac_deaths'),
              names_prefix = '')

# Compute expenditure per case in each year and construct cause-replaced spending
sdat_edit <- sdat %>%
  left_join(., sdat_wide, by = c('cause_id', 'draw', 'age_group_id', 'sex_id')) %>%
  mutate(
    expenditure_per_case_1996 = cs_spending_1996 / cases_1996,
    expenditure_per_case_1996 = ifelse(cases_1996 == 0, 0, expenditure_per_case_1996),
    expenditure_per_case_2016 = cs_spending_2016 / cases_2016,
    expenditure_per_case_2016 = ifelse(cases_2016 == 0, 0, expenditure_per_case_2016),

    cr_ac_spending = ifelse(year_id == 1996,
                            ac_spending_1996 - cs_spending_1996 + cases_1996 * expenditure_per_case_2016,
                            ac_spending_2016 - cs_spending_2016 + cases_2016 * expenditure_per_case_1996
    )
  ) %>% arrange(cause_id, draw, age_group_id)

# Generate cause-replaced spending dataset
sdat_cr <- sdat_edit %>%
  select(cause_id, draw, sex_id, year_id, age_group_id, population, cr_ac_spending) %>%
  rename(ac_spending = cr_ac_spending) %>% mutate(cause_replaced = 1)

# Generate non-cause-replaced spending dataset
sdat_ncr <- sdat_edit %>%
  select(cause_id, draw, sex_id, year_id, age_group_id, population, ac_spending) %>%
  mutate(cause_replaced = 0)

# Combine and merge with life table elements to compute health-adjusted spending
sdat_comb <- bind_rows(sdat_cr, sdat_ncr) %>%
  left_join(., dt_comb_edit %>% ungroup() %>% filter(cause_replaced == 0) %>%
              select(cause_id, draw, year_id, age_group_id, lx, nLx), by = c('cause_id', 'draw', 'year_id', 'age_group_id')) %>%
  mutate(haL = nLx * ac_spending / population,
         avg_spending = ac_spending / population)

# Compute lifetime spending using life table cumulative sums
sdat_comb <- sdat_comb %>%
  group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
  arrange(desc(age_group_id), .by_group = TRUE) %>%
  mutate(
    lt_spending = cumsum(haL) / lx
  ) %>%
  arrange(cause_id, draw, age_group_id, year_id, cause_replaced)

# Compute spending effects by comparing cause-replaced vs. non-cause-replaced
sdat_final <- sdat_comb %>% ungroup() %>%
  select(cause_id, draw, sex_id, year_id, cause_replaced, contains('age'), lt_spending, ac_spending, avg_spending) %>%
  pivot_wider(., id_cols = c(cause_id, draw, sex_id, year_id, contains('age')), names_from = cause_replaced,
              values_from = c('lt_spending', 'ac_spending', 'avg_spending'),
              names_prefix = 'CR_') %>%
  mutate(
    spending_effect_1996 = lt_spending_CR_1 - lt_spending_CR_0,
    spending_effect_2016 = lt_spending_CR_0 - lt_spending_CR_1,
    lt_spending_effect = ifelse(year_id == 1996, spending_effect_1996, spending_effect_2016)
  )

# Regenerate cause names lookup
cause_names <- dt %>% distinct(cause_id, gbd_cause_name, dex_cause_id, dex_cause_name)

#=============================================================================
# Part 4: Combine HALE and spending results
#=============================================================================

dat_hale_spend <-
  left_join(dt_hale_final, sdat_final, by = c('cause_id', 'draw', 'sex_id', 'age_group_id', 'year_id')) %>%
  mutate(spend_to_hale = lt_spending_effect / hale_effect,
         spend_to_le = lt_spending_effect / le_effect,
         hale_to_spend = hale_effect / lt_spending_effect)

#=============================================================================
# Write output
#=============================================================================

fwrite(dat_hale_spend, file = file.path(data_proc_dir, processed_output_file))
message("Output written to: ", file.path(data_proc_dir, processed_output_file))
