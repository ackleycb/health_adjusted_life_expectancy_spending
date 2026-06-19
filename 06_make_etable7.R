#=============================================================================
# 06_make_etable7.R
# Produces eTable 7: Descriptive statistics (cases, deaths, YLDs, spending)
# by condition, in both absolute and per-capita terms.
#
# Output: eTable7_descriptive_statistics.xlsx
#=============================================================================

source("00_setup.R")

library(readxl)
library(openxlsx)

#-----------------------------------------------------------------------------
# Load raw data
#-----------------------------------------------------------------------------

dt_hale  <- fread(file.path(data_raw_dir, hale_raw_file))
dt_spend <- fread(file.path(data_raw_dir, spend_raw_file))

#-----------------------------------------------------------------------------
# Load cause formatting file and merge cause_id
#-----------------------------------------------------------------------------

marcia_format <- read.csv(
  file.path(auxiliary_dir, cause_format_file),
  stringsAsFactors = FALSE
)

dt_hale <- dt_hale %>%
  select(-any_of(contains("cause_id"))) %>%
  left_join(
    marcia_format %>% select(Cause.condition, cause_id),
    by = c("dex_cause_name" = "Cause.condition")
  )

dt_spend <- dt_spend %>%
  select(-any_of(contains("cause_id"))) %>%
  left_join(
    marcia_format %>% select(Cause.condition, cause_id),
    by = c("dex_cause_name" = "Cause.condition")
  )

#-----------------------------------------------------------------------------
# Merge HALE and spending data
#-----------------------------------------------------------------------------

dt_all <- dt_hale %>%
  left_join(
    dt_spend %>% select(draw, age_group_id, year_id, gbd_cause_name,
                         cause_id, sex_id, ac_spending, cs_spending),
    by = c("draw", "age_group_id", "year_id", "gbd_cause_name", "cause_id", "sex_id")
  ) %>%
  filter(!is.na(cause_id))

#=============================================================================
# SECTION 1: Absolute values
#=============================================================================

#-----------------------------------------------------------------------------
# Cause-specific summary (absolute)
#-----------------------------------------------------------------------------

dsum_cause <- dt_all %>%
  mutate(cs_spending = cs_spending * 1000000) %>%
  group_by(draw, gbd_cause_name, cause_id, sex_id, year_id, case_definition) %>%
  summarise(
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           ~sum(.x, na.rm = TRUE))
  ) %>%
  ungroup() %>%
  mutate(across(contains("spending"), ~.x / 1000000)) %>%
  group_by(gbd_cause_name, cause_id, year_id, case_definition) %>%
  summarise(
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           list(
             mean = ~formatC(mean(.x, na.rm = TRUE), format = "f", digits = 0, big.mark = ","),
             l025 = ~formatC(quantile(.x, .025, na.rm = TRUE), format = "f", digits = 0, big.mark = ","),
             u975 = ~formatC(quantile(.x, .975, na.rm = TRUE), format = "f", digits = 0, big.mark = ",")
           ))
  )

dsum_cause_format <- dsum_cause %>%
  mutate(
    cs_spending_format = paste(cs_spending_mean,
                               paste0("(", cs_spending_l025, ", ", cs_spending_u975, ")"),
                               sep = "\n"),
    cs_deaths_format = paste(cs_deaths_mean,
                             paste0("(", cs_deaths_l025, ", ", cs_deaths_u975, ")"),
                             sep = "\n"),
    cs_ylds_format = paste(cs_ylds_mean,
                           paste0("(", cs_ylds_l025, ", ", cs_ylds_u975, ")"),
                           sep = "\n"),
    cs_cases_format = paste(cases_mean,
                            paste0("(", cases_l025, ", ", cases_u975, ")"),
                            sep = "\n")
  ) %>%
  select(year_id, gbd_cause_name, cause_id, case_definition, ends_with("format")) %>%
  rename(
    Spending = cs_spending_format,
    Deaths   = cs_deaths_format,
    YLDs     = cs_ylds_format,
    Cases    = cs_cases_format
  )

#-----------------------------------------------------------------------------
# All-cause summary (absolute)
#-----------------------------------------------------------------------------

dsum_ac <- dt_all %>%
  mutate(ac_spending = ac_spending * 1000000) %>%
  group_by(draw, age_group_id, sex_id, year_id) %>%
  summarise(
    ac_cases = sum(cases, na.rm = TRUE),
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           ~sum(.x, na.rm = TRUE)),
    across(any_of(c("ac_spending", "ac_deaths", "ac_ylds")),
           ~first(.x))
  ) %>%
  group_by(draw, sex_id, year_id) %>%
  summarise(
    across(starts_with("ac_"), ~sum(.x, na.rm = TRUE))
  ) %>%
  ungroup() %>%
  mutate(across(contains("spending"), ~.x / 1000000)) %>%
  group_by(year_id) %>%
  summarise(
    across(starts_with("ac_"),
           list(
             mean = ~formatC(mean(.x, na.rm = TRUE), format = "f", digits = 0, big.mark = ","),
             l025 = ~formatC(quantile(.x, .025, na.rm = TRUE), format = "f", digits = 0, big.mark = ","),
             u975 = ~formatC(quantile(.x, .975, na.rm = TRUE), format = "f", digits = 0, big.mark = ",")
           ))
  )

dsum_ac_format <- dsum_ac %>%
  mutate(
    gbd_cause_name = "All cause",
    cause_id = NA,
    case_definition = "",
    ac_spending_format = paste(ac_spending_mean,
                                paste0("(", ac_spending_l025, ", ", ac_spending_u975, ")"),
                                sep = "\n"),
    ac_deaths_format = paste(ac_deaths_mean,
                              paste0("(", ac_deaths_l025, ", ", ac_deaths_u975, ")"),
                              sep = "\n"),
    ac_ylds_format = paste(ac_ylds_mean,
                            paste0("(", ac_ylds_l025, ", ", ac_ylds_u975, ")"),
                            sep = "\n"),
    ac_cases_format = paste(ac_cases_mean,
                             paste0("(", ac_cases_l025, ", ", ac_cases_u975, ")"),
                             sep = "\n")
  ) %>%
  select(year_id, gbd_cause_name, cause_id, case_definition, ends_with("format")) %>%
  rename(
    Spending = ac_spending_format,
    Deaths   = ac_deaths_format,
    YLDs     = ac_ylds_format,
    Cases    = ac_cases_format
  )

#-----------------------------------------------------------------------------
# Combine and pivot (absolute)
#-----------------------------------------------------------------------------

d_sum_hale <- bind_rows(dsum_ac_format, dsum_cause_format %>% arrange(cause_id)) %>%
  pivot_wider(
    id_cols    = c(gbd_cause_name, cause_id, case_definition),
    names_from = "year_id",
    values_from = c("Spending", "Deaths", "YLDs", "Cases"),
    names_prefix = ""
  )

#=============================================================================
# SECTION 2: Per-capita values (per 100,000 population)
#=============================================================================

pop_age_year <- dt_all %>% distinct(draw, age_group_id, year_id, population)
pop_year     <- pop_age_year %>%
  group_by(draw, year_id) %>%
  summarise(population = sum(population))

#-----------------------------------------------------------------------------
# Cause-specific summary (per capita)
#-----------------------------------------------------------------------------

dsum_cause_pc <- dt_all %>%
  mutate(cs_spending = cs_spending * 1000000) %>%
  group_by(draw, gbd_cause_name, cause_id, sex_id, year_id, case_definition) %>%
  summarise(
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           ~sum(.x, na.rm = TRUE))
  ) %>%
  ungroup() %>%
  left_join(pop_year, by = c("draw", "year_id")) %>%
  mutate(
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           ~(.x / population) * 100000)
  ) %>%
  group_by(gbd_cause_name, cause_id, year_id, case_definition) %>%
  summarise(
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           list(
             mean = ~formatC(round(mean(.x, na.rm = TRUE), 0), format = "f", digits = 0, big.mark = ","),
             l025 = ~formatC(round(quantile(.x, .025, na.rm = TRUE), 0), format = "f", digits = 0, big.mark = ","),
             u975 = ~formatC(round(quantile(.x, .975, na.rm = TRUE), 0), format = "f", digits = 0, big.mark = ",")
           ))
  )

dsum_cause_pc_format <- dsum_cause_pc %>%
  mutate(
    cs_spending_format = paste(cs_spending_mean,
                               paste0("(", cs_spending_l025, ", ", cs_spending_u975, ")"),
                               sep = "\n"),
    cs_deaths_format = paste(cs_deaths_mean,
                             paste0("(", cs_deaths_l025, ", ", cs_deaths_u975, ")"),
                             sep = "\n"),
    cs_ylds_format = paste(cs_ylds_mean,
                           paste0("(", cs_ylds_l025, ", ", cs_ylds_u975, ")"),
                           sep = "\n"),
    cs_cases_format = paste(cases_mean,
                            paste0("(", cases_l025, ", ", cases_u975, ")"),
                            sep = "\n")
  ) %>%
  select(year_id, gbd_cause_name, cause_id, case_definition, ends_with("format")) %>%
  rename(
    Spending = cs_spending_format,
    Deaths   = cs_deaths_format,
    YLDs     = cs_ylds_format,
    Cases    = cs_cases_format
  )

#-----------------------------------------------------------------------------
# All-cause summary (per capita)
#-----------------------------------------------------------------------------

dsum_ac_pc <- dt_all %>%
  mutate(ac_spending = ac_spending * 1000000) %>%
  group_by(draw, age_group_id, sex_id, year_id) %>%
  summarise(
    ac_cases = sum(cases, na.rm = TRUE),
    across(any_of(c("cs_spending", "cs_deaths", "cs_ylds", "cases")),
           ~sum(.x, na.rm = TRUE)),
    across(any_of(c("ac_spending", "ac_deaths", "ac_ylds")),
           ~first(.x))
  ) %>%
  group_by(draw, sex_id, year_id) %>%
  summarise(
    across(starts_with("ac_"), ~sum(.x, na.rm = TRUE))
  ) %>%
  ungroup() %>%
  left_join(pop_year, by = c("draw", "year_id")) %>%
  mutate(
    across(starts_with("ac_"), ~100000 * (.x / population))
  ) %>%
  group_by(year_id) %>%
  summarise(
    across(starts_with("ac_"),
           list(
             mean = ~formatC(round(mean(.x, na.rm = TRUE), 0), format = "f", digits = 0, big.mark = ","),
             l025 = ~formatC(round(quantile(.x, .025, na.rm = TRUE), 0), format = "f", digits = 0, big.mark = ","),
             u975 = ~formatC(round(quantile(.x, .975, na.rm = TRUE), 0), format = "f", digits = 0, big.mark = ",")
           ))
  )

dsum_ac_pc_format <- dsum_ac_pc %>%
  mutate(
    gbd_cause_name = "All cause",
    cause_id = NA,
    case_definition = "",
    ac_spending_format = paste(ac_spending_mean,
                               paste0("(", ac_spending_l025, ", ", ac_spending_u975, ")"),
                               sep = "\n"),
    ac_deaths_format = paste(ac_deaths_mean,
                             paste0("(", ac_deaths_l025, ", ", ac_deaths_u975, ")"),
                             sep = "\n"),
    ac_ylds_format = paste(ac_ylds_mean,
                           paste0("(", ac_ylds_l025, ", ", ac_ylds_u975, ")"),
                           sep = "\n"),
    ac_cases_format = paste(ac_cases_mean,
                            paste0("(", ac_cases_l025, ", ", ac_cases_u975, ")"),
                            sep = "\n")
  ) %>%
  select(year_id, gbd_cause_name, cause_id, case_definition, ends_with("format")) %>%
  rename(
    Spending = ac_spending_format,
    Deaths   = ac_deaths_format,
    YLDs     = ac_ylds_format,
    Cases    = ac_cases_format
  )

#-----------------------------------------------------------------------------
# Combine and pivot (per capita)
#-----------------------------------------------------------------------------

d_sum_hale_pc <- bind_rows(dsum_ac_pc_format, dsum_cause_pc_format %>% arrange(cause_id)) %>%
  pivot_wider(
    id_cols    = c(gbd_cause_name, cause_id, case_definition),
    names_from = "year_id",
    values_from = c("Spending", "Deaths", "YLDs", "Cases"),
    names_prefix = ""
  )

#=============================================================================
# SECTION 3: Write output workbook
#=============================================================================

wb <- createWorkbook()
addWorksheet(wb, "absolute values")
addWorksheet(wb, "per capita values")

writeData(wb, "absolute values", d_sum_hale, startRow = 1, startCol = 1)
writeData(wb, "per capita values", d_sum_hale_pc, startRow = 1, startCol = 1)

headerStyle <- createStyle(
  fontColour     = "#FFFFFF",
  fontSize       = 12,
  textDecoration = "bold",
  halign         = "center"
)
addStyle(wb, "absolute values", headerStyle, rows = 1, cols = 1:ncol(d_sum_hale))
addStyle(wb, "per capita values", headerStyle, rows = 1, cols = 1:ncol(d_sum_hale_pc))

setColWidths(wb, "absolute values", cols = 1:ncol(d_sum_hale), widths = "auto")
setColWidths(wb, "per capita values", cols = 1:ncol(d_sum_hale_pc), widths = "auto")

wrapStyle <- createStyle(wrapText = TRUE)
addStyle(wb, "absolute values", wrapStyle,
         rows = 2:(nrow(d_sum_hale) + 1),
         cols = 1:ncol(d_sum_hale),
         gridExpand = TRUE)
addStyle(wb, "per capita values", wrapStyle,
         rows = 2:(nrow(d_sum_hale_pc) + 1),
         cols = 1:ncol(d_sum_hale_pc),
         gridExpand = TRUE)

saveWorkbook(wb, file.path(out_tables_dir, "eTable7_descriptive_statistics.xlsx"), overwrite = TRUE)

message("Done: eTable 7 written to ", file.path(out_tables_dir, "eTable7_descriptive_statistics.xlsx"))
