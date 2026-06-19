#=============================================================================
# 03_make_table2.R
# Produces Table 2: Effects by age with and without drug use disorders
#=============================================================================

source("00_setup.R")

library(readxl)
library(openxlsx)
library(twopartm)

#-----------------------------------------------------------------------------
# Load formatting info and processed data
#-----------------------------------------------------------------------------
dat_esh <- read_excel(file.path(auxiliary_dir, exhibit_format_file),
                      sheet = 'Median ratio_96_16_avg', skip = 1)

dat_hale_spend <- fread(file = file.path(data_proc_dir, processed_output_file),
                        stringsAsFactors = FALSE)

# Make sure spending results are in $ per person
dat_hale_spend <- dat_hale_spend %>%
  mutate(
    across(any_of(c("lt_spending_effect","spending_effect_1996","spending_effect_2016",
                    "spend_to_hale","spend_to_le")), ~.x*1000000)
  )

#-----------------------------------------------------------------------------
# All cause by age (including drug use disorders)
#-----------------------------------------------------------------------------
cond_age_sum_all_cause_lt <- dat_hale_spend %>%
  semi_join(.,dat_esh,by=c('dex_cause_name'="Cause/condition")) %>%
  filter(age%in%c(0,15,30,45,55,65),!(cause_id %in% c("375", "376", "501"))) %>%
  group_by(age,year_id,draw) %>%
  summarise(
    ac_lt_spending_effect = sum(lt_spending_effect, na.rm = TRUE),
    ac_hale_effect = sum(hale_effect, na.rm = TRUE),
    ac_le_effect = sum(le_effect, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    ac_spend_to_hale = ac_lt_spending_effect/ac_hale_effect
  ) %>% group_by(age,draw) %>%
  summarise(
    across(starts_with("ac_"), ~mean(.x,na.rm=TRUE))
  )

#-----------------------------------------------------------------------------
# Fieller CI function
#-----------------------------------------------------------------------------
get_fieller_ci <- function(x_vec,y_vec){
  mat_in <- tibble(x = x_vec,y=y_vec) %>% filter(!is.na(x),!is.na(y))
  near_zero <- abs(mean(mat_in$y)) < 1e-4
  if(near_zero) {
    mat_out <-  tibble(
      ratio = mean(mat_in$x)/mean(mat_in$y),
      fieller_lower = -Inf,
      fieller_upper = Inf,
      near_zero_denom = TRUE
    )
  } else {
    fi_result <-  twopartm::FiellerRatio(mean(mat_in$x), mean(mat_in$y), V = cov(as.matrix(mat_in))/nrow(mat_in))
    mat_out <- tibble(
      ratio = fi_result[1],
      fieller_lower = fi_result[2],
      fieller_upper = fi_result[3],
      near_zero_denom = FALSE
    )
  }
  return( mat_out)
}

#-----------------------------------------------------------------------------
# Fieller CIs by age (all causes)
#-----------------------------------------------------------------------------
fieller_data <- cond_age_sum_all_cause_lt %>%
  ungroup() %>%
  group_by(age) %>%
  group_modify(~ {
    result <- tryCatch({
      get_fieller_ci(.x$ac_lt_spending_effect,.x$ac_hale_effect)
    },
    error = function(e) {
      tibble(
        ratio = NA_real_,
        fieller_lower = NA_real_,
        fieller_upper = NA_real_,
        near_zero_denom = TRUE,
        error_msg = as.character(e)
      )
    })
    return(result)
  })

cond_age_sum_all_cause_lt <- cond_age_sum_all_cause_lt %>%
  ungroup() %>%
  group_by(age) %>%
  summarise(across(starts_with("ac_"),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        lower = ~quantile(.x, 0.025, na.rm = TRUE),
                        upper = ~quantile(.x, 0.975, na.rm = TRUE))
                   ),
            ac_spend_to_hale_SD = sqrt(var(ac_spend_to_hale,na.rm = TRUE))
  ) %>% ungroup() %>%
  rename_with(~str_remove(., 'ac_')) %>%
  left_join(fieller_data %>% select(-any_of(c('ratio','near_zero_denom'))),by='age') %>%
  mutate(
    spend_to_hale_intable_mean = lt_spending_effect_mean/hale_effect_mean
  ) %>%
  select(-any_of(c('spend_to_hale_mean','spend_to_hale_SD','spend_to_hale_lower','spend_to_hale_upper')))

#-----------------------------------------------------------------------------
# All cause by age, net of drug use disorders
#-----------------------------------------------------------------------------
cond_age_sum_all_cause_lt_NETDA <- dat_hale_spend %>%
  semi_join(.,dat_esh,by=c('dex_cause_name'="Cause/condition")) %>%
  filter(age%in%c(0,15,30,45,55,65),
         !(cause_id %in% c("375", "376", "501")),
         dex_cause_name %notin% c("Drug use disorders")) %>%
  group_by(age,year_id,draw) %>%
  summarise(
    ac_lt_spending_effect = sum(lt_spending_effect, na.rm = TRUE),
    ac_hale_effect = sum(hale_effect, na.rm = TRUE),
    ac_le_effect = sum(le_effect, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    ac_spend_to_hale = ac_lt_spending_effect/ac_hale_effect
  ) %>% group_by(age,draw) %>%
  summarise(
    across(starts_with("ac_"), ~mean(.x,na.rm=TRUE))
  )

fieller_data_NETDA <- cond_age_sum_all_cause_lt_NETDA %>%
  ungroup() %>%
  group_by(age) %>%
  group_modify(~ {
    result <- tryCatch({
      get_fieller_ci(.x$ac_lt_spending_effect,.x$ac_hale_effect)
    },
    error = function(e) {
      tibble(
        ratio = NA_real_,
        fieller_lower = NA_real_,
        fieller_upper = NA_real_,
        near_zero_denom = TRUE,
        error_msg = as.character(e)
      )
    })
    return(result)
  })

cond_age_sum_all_cause_lt_NETDA <- cond_age_sum_all_cause_lt_NETDA %>%
  ungroup() %>%
  group_by(age) %>%
  summarise(across(starts_with("ac_"),
                   list(mean = ~mean(.x, na.rm = TRUE),
                        lower = ~quantile(.x, 0.025, na.rm = TRUE),
                        upper = ~quantile(.x, 0.975, na.rm = TRUE))),
            ac_spend_to_hale_SD = sqrt(var(ac_spend_to_hale,na.rm = TRUE))
  ) %>% ungroup() %>%
  rename_with(~str_remove(., 'ac_'))  %>%
  left_join(fieller_data_NETDA %>% select(-any_of(c('ratio','near_zero_denom'))),by='age') %>%
  mutate(
    spend_to_hale_intable_mean = lt_spending_effect_mean/hale_effect_mean
  ) %>%
  select(-any_of(c('spend_to_hale_mean','spend_to_hale_SD','spend_to_hale_lower','spend_to_hale_upper')))

#-----------------------------------------------------------------------------
# Format for manuscript table
#-----------------------------------------------------------------------------
dat_manu <- cond_age_sum_all_cause_lt %>%
  left_join(.,cond_age_sum_all_cause_lt_NETDA %>% select(age,spend_to_hale_intable_mean,fieller_lower,fieller_upper),by='age') %>%
  mutate(
    across(contains('spending_effect'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),
    across(contains('hale_effect'), ~formatC(.x, format = "f", digits = 3, big.mark = ",")),
    across(starts_with('le_effect'), ~formatC(.x, format = "f", digits = 3, big.mark = ",")),
    across(starts_with('spend_to_hale'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),
    across(contains('fieller'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),
    across(starts_with('ratio_in'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),

    spend_effect_format = paste(paste0(lt_spending_effect_mean),
                                paste0("(",lt_spending_effect_lower,", ",lt_spending_effect_upper,")")
                                ,sep = "\n"),
    hale_effect_format = paste(paste0(hale_effect_mean),
                               paste0("(",hale_effect_lower,", ",hale_effect_upper,")")
                               ,sep = "\n"),
    le_effect_format = paste(paste0(le_effect_mean),
                               paste0("(",le_effect_lower,", ",le_effect_upper,")")
                               ,sep = "\n"),
    spend_to_hale_ci1 = paste(paste0(spend_to_hale_intable_mean.x),
                             paste0("(",fieller_lower.x,", ",fieller_upper.x,")")
                             ,sep = "\n"),
    spend_to_hale_format1 = ifelse(fieller_lower.x%in%c(NA,Inf,-Inf),paste0(spend_to_hale_intable_mean.x), spend_to_hale_ci1),
    spend_to_hale_ci2 = paste(paste0(spend_to_hale_intable_mean.y),
                              paste0("(",fieller_lower.y,", ",fieller_upper.y,")")
                              ,sep = "\n"),
    spend_to_hale_format2= ifelse(fieller_lower.y%in%c(NA,Inf,-Inf),paste0(spend_to_hale_intable_mean.y), spend_to_hale_ci2)
    ) %>% select(age,contains("format"))  %>%
  rename(
    "Age of calculation" = age,
    "Mean lifetime spending effect in 2016 US$" = spend_effect_format,
    "Mean HALE effect in years" = hale_effect_format,
    "Mean LE effect in years" = le_effect_format,
    "Mean lifetime spending per HALE gained in 2016 US$" = spend_to_hale_format1,
    "Mean lifetime spending per HALE gained net of drug use in 2016 US$" = spend_to_hale_format2
  )

#-----------------------------------------------------------------------------
# Write output
#-----------------------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Sheet1")
writeData(wb, "Sheet1",dat_manu, startRow = 1, startCol = 1)
setRowHeights(wb, "Sheet1", rows = 1:(nrow(dat_manu)+1), heights = 40)
wrapStyle <- createStyle(wrapText = TRUE)
addStyle(wb, "Sheet1", wrapStyle,
         rows = 2:(nrow(dat_manu)+1),
         cols = 1:ncol(dat_manu),
         gridExpand = TRUE)
saveWorkbook(wb, file.path(out_tables_dir, "Table2.xlsx"), overwrite = TRUE)
