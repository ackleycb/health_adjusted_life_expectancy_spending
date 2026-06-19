#=============================================================================
# 02_make_table1.R
# Produces Table 1: Summary of HALE and spending effects by condition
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
# All cause summary
#-----------------------------------------------------------------------------
d_all_cause <- dat_hale_spend %>%
  semi_join(.,dat_esh,by=c('dex_cause_name'="Cause/condition")) %>%
  filter(age==0,!(cause_id %in% c("375", "376", "501","405"))) %>%
  group_by(year_id,draw) %>%
  summarise(
    ac_lt_spending_effect = sum(lt_spending_effect, na.rm = TRUE),
    ac_hale_effect = sum(hale_effect, na.rm = TRUE),
    ac_le_effect = sum(le_effect, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    ac_spend_to_hale = ac_lt_spending_effect/ac_hale_effect
  ) %>% group_by(draw) %>%
  summarise(
    across(starts_with("ac_"), ~mean(.x,na.rm=TRUE))
  )

d_all_cause_sum <- d_all_cause %>%
  ungroup() %>%
  summarise(across(starts_with("ac_"),
                   list(mean = ~mean(.x,na.rm = T),
                        median = ~quantile(.x,.5,na.rm = T),
                        l025 = ~quantile(.x,.025,na.rm = T),
                        u975 = ~quantile(.x,.975,na.rm = T),
                        l25 = ~quantile(.x,.25,na.rm = T),
                        u75 = ~quantile(.x,.75,na.rm = T),
                        sd = ~sqrt(var(.x,na.rm = TRUE))
                   ))
  )%>% rename_with(~str_remove(.,'ac_'))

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

d_all_cause_CI <- get_fieller_ci(d_all_cause$ac_lt_spending_effect,d_all_cause$ac_hale_effect)
d_all_cause_sum <- d_all_cause_sum %>% bind_cols(.,d_all_cause_CI %>% select(contains('fieller')))

#-----------------------------------------------------------------------------
# By condition summary
#-----------------------------------------------------------------------------
d_conds_sum <- dat_hale_spend %>%
  semi_join(.,dat_esh,by=c('dex_cause_name'="Cause/condition")) %>%
  filter(age==0) %>%
  group_by(draw,cause_id, gbd_cause_name, dex_cause_id, dex_cause_name, sex_id) %>%
  summarise(
    across(any_of(c('lt_spending_effect','hale_effect','spend_to_hale','le_effect')), ~mean(.x,na.rm=TRUE))
  ) %>% ungroup()

fieller_data <- d_conds_sum %>%
  group_by(cause_id, gbd_cause_name, dex_cause_id, dex_cause_name, sex_id) %>%
  group_modify(~ {
    result <- tryCatch({
      get_fieller_ci(.x$lt_spending_effect,.x$hale_effect)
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

d_conds_sum <- d_conds_sum %>%
  group_by(cause_id, gbd_cause_name, dex_cause_id, dex_cause_name, sex_id) %>%
  summarise(across(any_of(c('lt_spending_effect','hale_effect','le_effect','spend_to_hale')),
                   list(mean = ~mean(.x,na.rm = T),
                        median = ~quantile(.x,.5,na.rm = T),
                        l025 = ~quantile(.x,.025,na.rm = T),
                        u975 = ~quantile(.x,.975,na.rm = T),
                        l25 = ~quantile(.x,.25,na.rm = T),
                        u75 = ~quantile(.x,.75,na.rm = T),
                        sd = ~sqrt(var(.x,na.rm = TRUE))
                   ))
  ) %>% ungroup()

#-----------------------------------------------------------------------------
# Combine condition-level and all-cause results
#-----------------------------------------------------------------------------
d_comb_out <- d_conds_sum %>%
  left_join(fieller_data %>% select(-any_of(c('ratio','near_zero_denom'))),
            by = c("cause_id", "gbd_cause_name", "dex_cause_id", "dex_cause_name", "sex_id")) %>%
  bind_rows(.,d_all_cause_sum%>% mutate(dex_cause_name='All cause',cause_id='1')) %>%
  mutate(
    ratio_intable = lt_spending_effect_mean/hale_effect_mean,
    across(starts_with('lt_spending_effect'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),
    across(starts_with('hale_effect'), ~formatC(.x, format = "f", digits = 3, big.mark = ",")),
    across(starts_with('le_effect'), ~formatC(.x, format = "f", digits = 3, big.mark = ",")),
    across(starts_with('spend_to_hale'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),
    across(contains('fieller'), ~formatC(.x, format = "f", digits = 0, big.mark = ",")),
    across(starts_with('ratio_in'), ~formatC(.x, format = "f", digits = 0, big.mark = ","))
  ) %>%
  arrange(as.numeric(cause_id))

#-----------------------------------------------------------------------------
# Format for manuscript table
#-----------------------------------------------------------------------------
dat_manu <- d_comb_out %>%
  left_join(dat_esh,by=c('dex_cause_name'="Cause/condition")) %>%
  mutate(
    Quadtrant = case_when(
      lt_spending_effect_mean >= 0 & hale_effect_mean >= 0 ~ "northeast",
      lt_spending_effect_mean >= 0 & hale_effect_mean < 0 ~ "northwest",
      lt_spending_effect_mean < 0 & hale_effect_mean >= 0 ~ "southeast",
      lt_spending_effect_mean < 0 & hale_effect_mean < 0 ~ "southwest"
    ),
    spend_effect_format = paste(paste0(lt_spending_effect_mean),
                                paste0("(",lt_spending_effect_l025,", ",lt_spending_effect_u975,")")
                                ,sep = "\n"),
    hale_effect_format = paste(paste0(hale_effect_mean),
                               paste0("(",hale_effect_l025,", ",hale_effect_u975,")")
                               ,sep = "\n"),
    le_effect_format = paste(paste0(le_effect_mean),
                             paste0("(",le_effect_l025,", ",le_effect_u975,")")
                             ,sep = "\n"),
    spend_to_hale_ci = paste(paste0(ratio_intable),
                             paste0("(",fieller_lower,", ",fieller_upper,")")
                             ,sep = "\n"),
    spend_to_hale_effect_format = ifelse(fieller_lower%in%c(NA,Inf,-Inf),paste0(ratio_intable),spend_to_hale_ci)
  ) %>% select(dex_cause_name,"Fatal/non-fatal",contains('_format'),Quadtrant,cause_id) %>%
  mutate(spend_to_hale_effect_format = ifelse(Quadtrant == "northeast",spend_to_hale_effect_format,"*")) %>%
  rename(
    "Cause/condition"=dex_cause_name,
    "Lifetime spending effect in 2016 US$" = spend_effect_format,
    "HALE effect in years" = hale_effect_format,
    "LE effect in years" = le_effect_format,
    "Ratio of Lifetime spending effect to HALE effect" = spend_to_hale_effect_format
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
saveWorkbook(wb, file.path(out_tables_dir, "Table1.xlsx"), overwrite = TRUE)
