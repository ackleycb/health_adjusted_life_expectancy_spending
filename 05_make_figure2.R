#=============================================================================
# 05_make_figure2.R
#
# PURPOSE: Produce Figure 2 -- Spending and HALE effects decomposed into
#          age 0-64 vs 65+ portions, shown as a stacked bar chart.
#
# INPUTS:
#   - processed_output_file  (from data_proc_dir)
#   - cause_format_file      (from auxiliary_dir)
#   - subset_file            (from auxiliary_dir)
#
# OUTPUTS:
#   - Figure2_spending_hale_age_shares.pdf
#   - Figure2_spending_hale_age_shares.csv  (underlying plot data)
#=============================================================================

source("00_setup.R")

library(ggplot2)
library(cowplot)
library(ggthemes)
library(ggrepel)

source(file.path(macros_dir, "plotting_helpers.R"))

#-----------------------------------------------------------------------------
# Load data
#-----------------------------------------------------------------------------
marcia_format <- read.csv(
  file.path(auxiliary_dir, cause_format_file),
  stringsAsFactors = FALSE
)

dat_hale_spend <- fread(
  file.path(data_proc_dir, processed_output_file),
  stringsAsFactors = FALSE
)

# Update cause_id from formatting file
dat_hale_spend <- dat_hale_spend %>%
  select(-any_of(contains('cause_id'))) %>%
  left_join(
    marcia_format %>% select(Cause.condition, cause_id),
    by = c('dex_cause_name' = 'Cause.condition')
  )

#-----------------------------------------------------------------------------
# Summarise effects by condition and age
#-----------------------------------------------------------------------------
cond_age_sum <- dat_hale_spend %>%
  group_by(year_id, dex_cause_name, gbd_cause_name, cause_id, age) %>%
  summarise(across(
    any_of(c('lt_spending_effect', 'hale_effect', 'spend_to_hale', 'hale_to_spend')),
    ~ mean(.x, na.rm = TRUE)
  )) %>%
  group_by(dex_cause_name, gbd_cause_name, cause_id, age) %>%
  summarise(across(
    any_of(c('lt_spending_effect', 'hale_effect', 'spend_to_hale', 'hale_to_spend')),
    ~ mean(.x, na.rm = TRUE)
  )) %>%
  mutate(
    gbd_cause_name_cut = str_replace(gbd_cause_name, "dex_agg ", ""),
    gbd_cause_name_cut = str_trunc(gbd_cause_name, 32, side = 'right')
  )

#-----------------------------------------------------------------------------
# Load subset file (conditions to include in Figure 2)
#-----------------------------------------------------------------------------
esha_subset <- read.csv(
  file.path(auxiliary_dir, subset_file),
  stringsAsFactors = FALSE
)

#=============================================================================
# Build spending effect data: age 0-64 portion vs age 65 portion
#=============================================================================
plot_data_065 <- cond_age_sum %>%
  semi_join(esha_subset, by = c('gbd_cause_name' = 'gbd_cause_name_lhs')) %>%
  filter(age %in% c(0, 65)) %>%
  ungroup() %>%
  select(gbd_cause_name, dex_cause_name, cause_id, age, lt_spending_effect) %>%
  group_by(gbd_cause_name) %>%
  mutate(age65_part = sum((age == 65) * lt_spending_effect)) %>%
  ungroup() %>%
  arrange(desc(cause_id), age) %>%
  mutate(lt_spending_effect_net = ifelse(
    age == 0,
    lt_spending_effect - age65_part,
    lt_spending_effect
  )) %>%
  mutate(age = paste0(age))

# Condition ordering for x-axis
xs <- plot_data_065 %>%
  filter(age == '0') %>%
  arrange(desc(cause_id)) %>%
  select(dex_cause_name) %>%
  pull()

#=============================================================================
# Build HALE effect data: age 0-64 portion vs age 65 portion
#=============================================================================
plot_data_065_hale <- cond_age_sum %>%
  semi_join(esha_subset, by = c('gbd_cause_name' = 'gbd_cause_name_lhs')) %>%
  filter(age %in% c(0, 65)) %>%
  ungroup() %>%
  select(gbd_cause_name, dex_cause_name, cause_id, age, hale_effect) %>%
  group_by(dex_cause_name) %>%
  mutate(age65_part = sum((age == 65) * hale_effect)) %>%
  ungroup() %>%
  arrange(desc(cause_id), age) %>%
  mutate(hale_effect_net = ifelse(
    age == 0,
    hale_effect - age65_part,
    hale_effect
  )) %>%
  mutate(age = paste0(age))

#=============================================================================
# Combine into single faceted dataset
#=============================================================================
pdat_comb <- bind_rows(
  plot_data_065 %>%
    mutate(fgroup     = 'Lifetime Spending Effect (2016 US$)',
           effect_net = 1000000 * lt_spending_effect_net),
  plot_data_065_hale %>%
    mutate(fgroup     = 'Hale Effect (Years)',
           effect_net = hale_effect_net)
)

#=============================================================================
# Figure 2: Combined faceted bar chart
#=============================================================================
p_comb <- pdat_comb %>%
  ggplot(aes(x = dex_cause_name, y = effect_net, fill = age)) +
  geom_bar(stat = 'identity', size = 0.25, width = 0.75, alpha = 0.75) +
  scale_fill_manual(
    breaks = c('0', '65'),
    labels = c('Age 0-64 Portion', 'Age-65 Portion'),
    values = c('lightpink', 'lightblue')
  ) +
  scale_x_discrete(limits = xs, labels = xs) +
  labs(x = '', y = '', title = '') +
  coord_flip() +
  theme_Publication() +
  theme(legend.title = element_blank()) +
  facet_wrap(~ fgroup, ncol = 2, scales = "free_x")

#-----------------------------------------------------------------------------
# Save figure and underlying data
#-----------------------------------------------------------------------------
ggsave(
  p_comb,
  filename = file.path(out_figures_dir, "Figure2_spending_hale_age_shares.pdf"),
  width  = 11,
  height = 7,
  dpi    = 100
)

write.csv(
  pdat_comb,
  file     = file.path(out_figures_dir, "Figure2_spending_hale_age_shares.csv"),
  row.names = FALSE
)

message("05_make_figure2.R complete.")
