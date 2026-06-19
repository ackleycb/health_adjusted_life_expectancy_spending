#=============================================================================
# cause_replacement_function.R
# Cause Replacement Decomposition Function (Without Confidence Intervals)
#
# PURPOSE: Implements the cause replacement method to decompose changes in
#          life expectancy, HALE, and lifetime spending into cause-specific
#          contributions. This version returns point estimates only (no CIs).
#
# USAGE: Called by 09_make_etables9_10.R to produce sensitivity analyses
#        under alternative prevalence scenarios.
#
# IMPORTANT - GLOBAL ENVIRONMENT DEPENDENCIES:
#   The following objects must be defined in the global environment before
#   calling this function:
#     - dat_hale_raw : raw HALE data (data.table/data.frame)
#     - dat_esh      : exhibit/formatting data read from Excel
#     - join_vars_cause      : character vector of cause-level join keys
#     - join_vars_cause_year : character vector of cause-year join keys
#=============================================================================

compute_cause_replacement_fixdeath <- function(raw_health_dta, raw_spending_dta, prev_dta,
                                                tech_dat_comb, cost_dat_comb,
                                                recompute_deaths = TRUE,
                                                effects_only = FALSE,
                                                dyn_spend_effects = FALSE) {

  #---------------------------------------------------------------------------
  # Step 1: Prepare counterfactual prevalence and merge with health data
  #---------------------------------------------------------------------------
  pop_health_star <- prev_dta %>%
    rename(case_rate_star = case_rate) %>%
    select(year_id, cause_id, dex_cause_id, age_group_id, sex_id, draw, case_rate_star)

  # NOTE: This line overrides the raw_health_dta function parameter with the

  # global variable dat_hale_raw. This is a bug in the original code but is
  # preserved here to maintain identical behavior.
  raw_health_dta <- dat_hale_raw

  #---------------------------------------------------------------------------
  # Step 2: Build synthetic dataset with counterfactual cases and outcomes
  #---------------------------------------------------------------------------
  dt_synth <- raw_health_dta %>%
    left_join(pop_health_star, by = c('year_id', 'cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw')) %>%
    left_join(tech_dat_comb, by = c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw')) %>%
    mutate(
      cases_star = case_rate_star * population,
      deaths_per_case_orig = ifelse(year_id == 1996, deaths_per_case_1996, deaths_per_case_2016),
      ylds_per_case_orig = ifelse(year_id == 1996, ylds_per_case_1996, ylds_per_case_2016),
      cs_deaths_star = cases_star * deaths_per_case_orig,
      cs_ylds_star = cases_star * ylds_per_case_orig,
      deaths_per_case_recompute = ifelse(cases_star == 0, 0, cs_deaths / cases_star),
      ylds_per_case_recompute = ifelse(cases_star == 0, 0, cs_ylds / cases_star)
    ) %>%
    group_by(year_id, age_group_id, sex_id, draw) %>%
    mutate(
      ac_deaths = sum(cs_deaths),
      ac_ylds = sum(cs_ylds),
      ac_deaths_star = sum(cs_deaths_star),
      ac_ylds_star = sum(cs_ylds_star)
    ) %>%
    ungroup()

  #---------------------------------------------------------------------------
  # Step 3: Handle recompute_deaths option
  # When FALSE, recompute death/YLD rates from counterfactual cases
  #---------------------------------------------------------------------------
  if (recompute_deaths == FALSE) {
    tech_dat_recompute <- dt_synth %>%
      select(cause_id, year_id, dex_cause_id, age_group_id, sex_id,
             draw, deaths_per_case_recompute, ylds_per_case_recompute)
    tech_dat_comb_recompute <- inner_join(
      tech_dat_recompute %>% filter(year_id == 1996) %>%
        rename(deaths_per_case_1996 = deaths_per_case_recompute,
               ylds_per_case_1996 = ylds_per_case_recompute),
      tech_dat_recompute %>% filter(year_id == 2016) %>%
        rename(deaths_per_case_2016 = deaths_per_case_recompute,
               ylds_per_case_2016 = ylds_per_case_recompute),
      by = c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw')
    )
    dt_synth <- dt_synth %>%
      mutate(
        ac_deaths_star = ac_deaths,
        ac_ylds_star = ac_ylds,
        cs_deaths_star = cs_deaths,
        cs_ylds_star = cs_ylds
      ) %>% select(-deaths_per_case_1996, -deaths_per_case_2016,
                    -ylds_per_case_1996, -ylds_per_case_2016) %>%
      left_join(., tech_dat_comb_recompute, by = c('cause_id', 'dex_cause_id', 'age_group_id', 'sex_id', 'draw'))
  }

  #---------------------------------------------------------------------------
  # Step 4: Compute cause-deleted mortality and YLD rates
  #---------------------------------------------------------------------------
  dt_synth <- dt_synth %>%
    mutate(
      ac_mr_star = ac_deaths_star / population,
      cause_del_deaths_star = ac_deaths_star - cs_deaths_star,
      cause_del_mr_star = cause_del_deaths_star / population,
      cause_del_ylds_star = ac_ylds_star - cs_ylds_star
    )

  #---------------------------------------------------------------------------
  # Step 5: Cause replacement -- swap technology across years
  #---------------------------------------------------------------------------
  dt_crm <- dt_synth %>%
    mutate(
      crmr_1996_swap_2016 = cause_del_mr_star + case_rate_star * deaths_per_case_2016,
      crmr_2016_swap_1996 = cause_del_mr_star + case_rate_star * deaths_per_case_1996,
      cr_ylds_1996_swap_2016 = cause_del_ylds_star + cases_star * ylds_per_case_2016,
      cr_ylds_2016_swap_1996 = cause_del_ylds_star + cases_star * ylds_per_case_1996,
      cr_ac_mr_star = ifelse(year_id == 1996, crmr_1996_swap_2016, crmr_2016_swap_1996),
      cr_ac_ylds_star = ifelse(year_id == 1996, cr_ylds_1996_swap_2016, cr_ylds_2016_swap_1996)
    ) %>%
    select(-contains('swap'))

  dt_crm_edit <- dt_crm %>%
    mutate(
      ac_mr = ac_mr_star,
      ac_ylds = ac_ylds_star,
      cr_ac_mr = cr_ac_mr_star,
      cr_ac_ylds = cr_ac_ylds_star
    )
  remove(dt_crm)
  gc()

  #---------------------------------------------------------------------------
  # Step 6: Build life table
  #---------------------------------------------------------------------------
  dt1 <- dt_crm_edit %>%
    mutate(age = age_group_years_start)
  ages <- sort(unique(dt1$age))
  terminal_age <- max(ages)
  terminal_length <- 25
  dt1 <- dt1 %>%
    mutate(
      age_length = age_group_years_end - age_group_years_start,
      age_length = ifelse(age == terminal_age, terminal_length, age_length)
    )

  # Separate cause-replaced and non-cause-replaced stacks
  dt_cr <- dt1 %>%
    select(cause_id, draw, sex_id, year_id, age_group_id, age, age_length,
           cr_ac_ylds, cr_ac_mr, population) %>%
    rename(mx = cr_ac_mr, ylds = cr_ac_ylds) %>%
    mutate(cause_replaced = 1)

  dt_ncr <- dt1 %>%
    select(cause_id, draw, sex_id, year_id, age_group_id, age, age_length,
           ac_ylds, ac_mr, population) %>%
    rename(mx = ac_mr, ylds = ac_ylds) %>%
    mutate(cause_replaced = 0)

  dt_comb <- bind_rows(dt_cr, dt_ncr) %>%
    arrange(cause_id, draw, cause_replaced, year_id, age_group_id) %>%
    mutate(
      ax = age_length + 1/mx - (age_length / (1 - exp(-1 * age_length * mx))),
      qx = (age_length * mx) / (1 + (age_length - ax) * mx),
      qx = ifelse(age == terminal_age, 1, qx),
      px = 1 - qx
    )

  #---------------------------------------------------------------------------
  # Step 7: Compute survivorship, person-years, and life expectancy
  #---------------------------------------------------------------------------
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

  dt_comb_edit <- dt_comb_edit %>%
    group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
    arrange(desc(age), desc(age_group_id), .by_group = TRUE) %>%
    mutate(Tx = cumsum(nLx)) %>%
    ungroup() %>%
    mutate(ex = Tx / lx) %>%
    group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
    arrange(age, age_group_id, .by_group = TRUE)

  #---------------------------------------------------------------------------
  # Step 8: Compute HALE
  #---------------------------------------------------------------------------
  dt_hale <- dt_comb_edit %>%
    ungroup() %>%
    mutate(hale_ly_interval = nLx * (1 - (ylds / population))) %>%
    group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
    arrange(desc(age), desc(age_group_id), .by_group = TRUE) %>%
    mutate(hale_ex = cumsum(hale_ly_interval) / lx) %>%
    ungroup() %>%
    mutate(hale_ex_interval = hale_ly_interval / lx)

  #---------------------------------------------------------------------------
  # Step 9: Compute HALE effect of cause replacement
  #---------------------------------------------------------------------------
  dt_hale_effect <- dt_hale %>%
    ungroup() %>%
    select(cause_id, draw, sex_id, year_id, cause_replaced, contains('age'),
           starts_with('hale_ex')) %>%
    pivot_wider(
      id_cols = c(cause_id, draw, sex_id, year_id, contains('age')),
      names_from = cause_replaced,
      values_from = starts_with('hale_ex'),
      names_prefix = 'CR_'
    ) %>%
    mutate(
      hale_effect = ifelse(year_id == 1996, hale_ex_CR_1 - hale_ex_CR_0, hale_ex_CR_0 - hale_ex_CR_1)
    )

  remove(dt_hale, dt_comb, dt_cr, dt_ncr, dt_crm_edit)
  gc()

  #---------------------------------------------------------------------------
  # Step 10: Compute LE effect of cause replacement
  #---------------------------------------------------------------------------
  id_cols_bycr <- c('cause_id', 'draw', 'age_group_id', 'age', 'age_length', 'sex_id', 'year_id')

  dt_comb_bycr <- dt_comb_edit %>%
    pivot_wider(
      id_cols = c(cause_id, draw, contains('age'), sex_id, year_id),
      names_from = cause_replaced,
      names_prefix = 'CR_',
      values_from = c('ex', 'nLx', 'Tx', 'population', 'ylds', 'lx', 'mx')
    ) %>%
    select(any_of(id_cols_bycr), contains('ex'), contains('ylds'), contains('population_CR_0')) %>%
    mutate(
      le_effect = ifelse(year_id == 1996, ex_CR_1 - ex_CR_0, ex_CR_0 - ex_CR_1),
      ylds_effect = ifelse(year_id == 1996, ylds_CR_1 - ylds_CR_0, ylds_CR_0 - ylds_CR_1),
      ylds_effect = ylds_effect / population_CR_0
    )

  #---------------------------------------------------------------------------
  # Step 11: Compute spending effects via cause replacement
  #---------------------------------------------------------------------------
  sdat_synth <- raw_spending_dta %>%
    left_join(
      dt_synth %>% select(any_of(join_vars_cause_year), cases_star, case_rate_star),
      by = join_vars_cause_year
    ) %>%
    left_join(cost_dat_comb, by = join_vars_cause) %>%
    mutate(
      cost_per_case = ifelse(year_id == 1996, cost_per_case_1996, cost_per_case_2016),
      cs_spending_star = cost_per_case * cases_star
    ) %>%
    group_by(year_id, age_group_id, sex_id, draw) %>%
    mutate(
      ac_spending_star = sum(cs_spending_star)
    ) %>%
    ungroup()

  sdat_synth <- sdat_synth %>%
    mutate(
      cause_del_spending_star = ac_spending_star - cs_spending_star
    )

  sdat_edit <- sdat_synth %>%
    mutate(
      crspend_1996_swap_2016 = cause_del_spending_star + cases_star * cost_per_case_2016,
      crspend_2016_swap_1996 = cause_del_spending_star + cases_star * cost_per_case_1996,
      cr_ac_spending_star = ifelse(year_id == 1996, crspend_1996_swap_2016, crspend_2016_swap_1996),
      ac_spending = ac_spending_star
    ) %>%
    select(-contains('swap'))

  sdat_edit <- sdat_edit %>%
    mutate(
      ac_spending = ac_spending_star,
      cr_ac_spending = cr_ac_spending_star
    )

  sdat_cr <- sdat_edit %>%
    select(cause_id, draw, sex_id, year_id, age_group_id, population, cr_ac_spending) %>%
    rename(ac_spending = cr_ac_spending) %>%
    mutate(cause_replaced = 1)

  sdat_ncr <- sdat_edit %>%
    select(cause_id, draw, sex_id, year_id, age_group_id, population, ac_spending) %>%
    mutate(cause_replaced = 0)

  #---------------------------------------------------------------------------
  # Step 12: Compute lifetime spending using life table survivorship
  # When dyn_spend_effects = FALSE, use non-cause-replaced survivorship only.
  # When dyn_spend_effects = TRUE, use matched cause-replaced survivorship.
  #---------------------------------------------------------------------------
  if (dyn_spend_effects == FALSE) {
    sdat_comb <- bind_rows(sdat_cr, sdat_ncr) %>%
      left_join(
        dt_comb_edit %>%
          ungroup() %>%
          filter(cause_replaced == 0) %>%
          select(cause_id, draw, year_id, age_group_id, lx, nLx),
        by = c('cause_id', 'draw', 'year_id', 'age_group_id')
      ) %>%
      mutate(
        haL = nLx * ac_spending / population,
        avg_spending = ac_spending / population
      )
  }

  if (dyn_spend_effects == TRUE) {
    sdat_comb <- bind_rows(sdat_cr, sdat_ncr) %>%
      left_join(
        dt_comb_edit %>%
          ungroup() %>%
          select(cause_id, draw, year_id, age_group_id, lx, nLx, cause_replaced),
        by = c('cause_id', 'draw', 'year_id', 'age_group_id', 'cause_replaced')
      ) %>%
      mutate(
        haL = nLx * ac_spending / population,
        avg_spending = ac_spending / population
      )
  }

  sdat_comb <- sdat_comb %>%
    group_by(cause_id, draw, sex_id, year_id, cause_replaced) %>%
    arrange(desc(age_group_id), .by_group = TRUE) %>%
    mutate(
      lt_spending = cumsum(haL) / lx
    ) %>%
    arrange(cause_id, draw, age_group_id, year_id, cause_replaced)

  #---------------------------------------------------------------------------
  # Step 13: Pivot spending to wide and compute spending effect
  #---------------------------------------------------------------------------
  sdat_final <- sdat_comb %>%
    ungroup() %>%
    select(cause_id, draw, sex_id, year_id, cause_replaced, contains('age'),
           lt_spending, ac_spending, avg_spending) %>%
    pivot_wider(
      id_cols = c(cause_id, draw, sex_id, year_id, contains('age')),
      names_from = cause_replaced,
      values_from = c('lt_spending', 'ac_spending', 'avg_spending'),
      names_prefix = 'CR_'
    ) %>%
    mutate(
      spending_effect_1996 = lt_spending_CR_1 - lt_spending_CR_0,
      spending_effect_2016 = lt_spending_CR_0 - lt_spending_CR_1,
      lt_spending_effect = ifelse(year_id == 1996, spending_effect_1996, spending_effect_2016)
    )

  remove(sdat_comb, sdat_cr, sdat_ncr, sdat_crm_edit)
  gc()

  #---------------------------------------------------------------------------
  # Step 14: Combine all effects and compute cost-effectiveness ratios
  #---------------------------------------------------------------------------
  cause_names <- dt_synth %>%
    distinct(cause_id, gbd_cause_name, dex_cause_id, dex_cause_name)

  dt_hale_final <- dt_hale_effect %>%
    left_join(dt_comb_bycr, by = id_cols_bycr) %>%
    arrange(cause_id, draw, year_id, age) %>%
    left_join(cause_names, by = 'cause_id')

  dat_final <- left_join(
    dt_hale_final,
    sdat_final,
    by = c('cause_id', 'draw', 'sex_id', 'age_group_id', 'year_id')
  ) %>%
    mutate(
      spend_to_hale = lt_spending_effect / hale_effect,
      spend_to_le = lt_spending_effect / le_effect,
      hale_to_spend = hale_effect / lt_spending_effect,
      across(any_of(c("lt_spending_effect", "spending_effect_1996", "spending_effect_2016",
                       "spend_to_hale", "spend_to_le")), ~.x * 1000000)
    ) %>%
    ungroup()

  gc()

  #---------------------------------------------------------------------------
  # Step 15: Aggregate to all-cause totals and format output
  #---------------------------------------------------------------------------
  dat_effects_agg <- dat_final %>%
    filter(
      age == 0,
      !(cause_id %in% c("375", "376", "501", "405")),
      dex_cause_name %in% dat_esh$`Cause/condition`
    ) %>%
    group_by(year_id, draw) %>%
    summarise(
      ac_lt_spending_effect = sum(lt_spending_effect, na.rm = TRUE),
      ac_hale_effect = sum(hale_effect, na.rm = TRUE),
      ac_le_effect = sum(le_effect, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    mutate(
      ac_lt_spending_effect = ac_lt_spending_effect,
      ac_spend_to_hale = ac_lt_spending_effect / ac_hale_effect
    ) %>% group_by(year_id) %>%
    summarise(
      across(starts_with("ac_"), ~mean(.x, na.rm = TRUE))
    )

  d_effects_out <- dat_final %>%
    filter(
      age == 0,
      !(cause_id %in% c("375", "376", "501", "405")),
      dex_cause_name %in% dat_esh$`Cause/condition`
    ) %>%
    group_by(year_id, cause_id, gbd_cause_name, dex_cause_id, dex_cause_name, sex_id) %>%
    summarise(
      across(any_of(c('lt_spending_effect', 'hale_effect', 'spend_to_hale', 'le_effect')), ~mean(.x, na.rm = TRUE))
    ) %>% ungroup() %>%
    mutate(lt_spending_effect = lt_spending_effect) %>%
    bind_rows(., dat_effects_agg %>%
                mutate(gbd_cause_name = 'All cause', dex_cause_name = 'All cause', cause_id = '1')
    )

  print('501')

  remove(sdat_final, dt_synth)
  gc()

  #---------------------------------------------------------------------------
  # Step 16: Return results
  #---------------------------------------------------------------------------
  if (effects_only == FALSE) {
    return(list(dat_final, d_effects_out))
  }

  if (effects_only == TRUE) {
    return(d_effects_out)
  }
}
