#=============================================================================
# 04_make_figure1.R
#
# PURPOSE: Produce Figure 1 -- HALE and spending effects by age for selected
#          conditions. Also produces supplemental eFigures comparing LE vs
#          HALE effects for the same condition sets.
#
# INPUTS:
#   - processed_output_file  (from data_proc_dir)
#   - cause_format_file      (from auxiliary_dir)
#
# OUTPUTS:
#   - Figure1_hale_and_spending_effects.pdf
#   - eFigure_hale_le_8_conditions.pdf
#   - eFigure_hale_le_5_conditions.pdf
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
# Summarise effects by condition and age (average across years, then across
# the resulting year-level means)
#-----------------------------------------------------------------------------
cond_age_sum <- dat_hale_spend %>%
  group_by(year_id, dex_cause_name, gbd_cause_name, cause_id, age) %>%
  summarise(across(
    any_of(c('lt_spending_effect', 'hale_effect', 'le_effect',
             'spend_to_hale', 'hale_to_spend')),
    ~ mean(.x, na.rm = TRUE)
  )) %>%
  group_by(dex_cause_name, gbd_cause_name, cause_id, age) %>%
  summarise(across(
    any_of(c('lt_spending_effect', 'hale_effect', 'le_effect',
             'spend_to_hale', 'hale_to_spend')),
    ~ mean(.x, na.rm = TRUE)
  )) %>%
  mutate(
    gbd_cause_name_cut = str_replace(gbd_cause_name, "dex_agg ", ""),
    gbd_cause_name_cut = str_trunc(gbd_cause_name, 32, side = 'right')
  )

# Fix display name for low back and neck pain
cond_age_sum <- cond_age_sum %>%
  mutate(gbd_cause_name = ifelse(
    gbd_cause_name == "dex_agg low back and neck pain",
    "Low back and neck pain",
    gbd_cause_name
  ))

#-----------------------------------------------------------------------------
# Define condition groups
#-----------------------------------------------------------------------------
marcia_conds <- c(
  "Ischemic heart disease", "Diabetes mellitus",
  "HIV/AIDS", "Chronic kidney disease", "Drug use disorders",
  "Cardiomyopathy and myocarditis",
  "Breast cancer", "Alcohol use disorders"
)

reviewer_conds <- c(
  "Migraine", "Depressive disorders", "Anxiety disorders",
  "Rheumatoid arthritis", "Low back and neck pain"
)

#-----------------------------------------------------------------------------
# Prepare plot data
#-----------------------------------------------------------------------------
plot_data <- cond_age_sum %>%
  filter(gbd_cause_name %in% marcia_conds) %>%
  arrange(desc(age)) %>%
  mutate(lt_spending_effect = lt_spending_effect * 1000000)

plot_data2 <- cond_age_sum %>%
  filter(gbd_cause_name %in% reviewer_conds) %>%
  arrange(desc(age)) %>%
  mutate(lt_spending_effect = lt_spending_effect * 1000000)

#=============================================================================
# Figure 1: HALE effect panel
#=============================================================================
hale_plot <- plot_data %>%
  ggplot(.) +
  geom_point(aes(x = age, y = hale_effect,
                 shape = gbd_cause_name,
                 color = gbd_cause_name,
                 fill  = gbd_cause_name),
             size = 2.5) +
  geom_line(aes(x = age, y = hale_effect,
                shape = gbd_cause_name,
                color = gbd_cause_name)) +
  labs(x = 'Age Group', y = 'HALE effect in years', title = "HALE Effect") +
  scale_shape_manual(limits = marcia_conds,
                     values = c(15, 16, 17, 18, 19, 20, 3, 4, 8),
                     labels = marcia_conds) +
  scale_color_manual(limits = marcia_conds,
                     values = pub_pal_colors,
                     labels = marcia_conds) +
  scale_fill_manual(limits = marcia_conds,
                    values = pub_pal_colors,
                    labels = marcia_conds) +
  scale_x_continuous(limits = c(-20, 85),
                     breaks = c(0, 20, 40, 60, 80),
                     labels = c(0, 20, 40, 60, 80)) +
  theme_Publication() +
  theme(legend.title = element_blank(),
        legend.position = 'none',
        axis.ticks.x = element_blank()) +
  geom_text_repel(
    data = plot_data %>% filter(age == 0),
    aes(age, hale_effect, label = gbd_cause_name, color = gbd_cause_name),
    nudge_x   = -10,
    direction  = "y",
    hjust      = "right"
  )

#=============================================================================
# Figure 1: Spending effect panel
#=============================================================================
spend_plot <- plot_data %>%
  ggplot(.) +
  geom_point(aes(x = age, y = lt_spending_effect,
                 shape = gbd_cause_name,
                 color = gbd_cause_name,
                 fill  = gbd_cause_name),
             size = 2.5) +
  geom_line(aes(x = age, y = lt_spending_effect,
                shape = gbd_cause_name,
                color = gbd_cause_name)) +
  labs(x = 'Age Group', y = 'Spending effect in 2016 US$',
       title = "Spending Effect") +
  scale_shape_manual(limits = marcia_conds,
                     values = c(15, 16, 17, 18, 19, 20, 3, 4, 8),
                     labels = marcia_conds) +
  scale_color_manual(limits = marcia_conds,
                     values = pub_pal_colors,
                     labels = marcia_conds) +
  scale_fill_manual(limits = marcia_conds,
                    values = pub_pal_colors,
                    labels = marcia_conds) +
  scale_x_continuous(limits = c(-20, 85),
                     breaks = c(0, 20, 40, 60, 80),
                     labels = c(0, 20, 40, 60, 80)) +
  scale_y_continuous(labels = scales::comma_format(scale = 1)) +
  theme_Publication() +
  theme(legend.title = element_blank(),
        legend.position = 'none',
        axis.ticks.x = element_blank()) +
  geom_text_repel(
    data = plot_data %>% filter(age == 0),
    aes(age, lt_spending_effect, label = gbd_cause_name, color = gbd_cause_name),
    nudge_x   = -10,
    direction  = "y",
    hjust      = "right"
  )

#=============================================================================
# Combine and save Figure 1
#=============================================================================
comb_plot <- plot_grid(hale_plot, spend_plot, ncol = 1)

ggsave(
  comb_plot,
  filename = file.path(out_figures_dir, "Figure1_hale_and_spending_effects.pdf"),
  width  = 10,
  height = 10,
  dpi    = 300
)

#=============================================================================
# Supplemental eFigures: LE vs HALE by individual condition
#=============================================================================
le_plot <- plot_data %>%
  ggplot(.) +
  geom_point(aes(x = age, y = le_effect,
                 shape = gbd_cause_name,
                 color = gbd_cause_name,
                 fill  = gbd_cause_name),
             size = 2.5) +
  geom_line(aes(x = age, y = le_effect,
                shape = gbd_cause_name,
                color = gbd_cause_name)) +
  labs(x = 'Age Group', y = 'Life expectancy effect in years',
       title = "Life Expectancy Effect") +
  scale_shape_manual(limits = marcia_conds,
                     values = c(15, 16, 17, 18, 19, 20, 3, 4, 8),
                     labels = marcia_conds) +
  scale_color_manual(limits = marcia_conds,
                     values = pub_pal_colors,
                     labels = marcia_conds) +
  scale_fill_manual(limits = marcia_conds,
                    values = pub_pal_colors,
                    labels = marcia_conds) +
  scale_x_continuous(limits = c(-20, 85),
                     breaks = c(0, 20, 40, 60, 80),
                     labels = c(0, 20, 40, 60, 80)) +
  theme_Publication() +
  theme(legend.title = element_blank(),
        legend.position = 'none',
        axis.ticks.x = element_blank()) +
  geom_text_repel(
    data = plot_data %>% filter(age == 0),
    aes(age, le_effect, label = gbd_cause_name, color = gbd_cause_name),
    nudge_x   = -10,
    direction  = "y",
    hjust      = "right"
  )

# Function to plot LE vs HALE for a single condition
plot_condition_effects <- function(condition_name) {
  condition_data <- cond_age_sum %>%
    filter(gbd_cause_name == condition_name) %>%
    arrange(desc(age)) %>%
    select(age, hale_effect, le_effect, gbd_cause_name) %>%
    pivot_longer(cols = c(hale_effect, le_effect),
                 names_to  = "effect_type",
                 values_to = "effect_value") %>%
    mutate(effect_label = ifelse(effect_type == "hale_effect",
                                 "HALE Effect",
                                 "Life Expectancy Effect"))

  plt <- condition_data %>%
    ggplot(aes(x = age, y = effect_value,
               color = effect_label, shape = effect_label)) +
    geom_point(size = 2.5) +
    geom_line() +
    labs(x     = 'Age Group',
         y     = 'Effect in years',
         title = condition_name,
         color = "",
         shape = "") +
    scale_x_continuous(limits = c(0, 85),
                       breaks = c(0, 20, 40, 60, 80),
                       labels = c(0, 20, 40, 60, 80)) +
    scale_color_manual(values = c("HALE Effect"              = col5,
                                  "Life Expectancy Effect"   = col3)) +
    scale_shape_manual(values = c("HALE Effect"              = 16,
                                  "Life Expectancy Effect"   = 17)) +
    theme_Publication() +
    theme(legend.position = "bottom",
          axis.ticks.x    = element_blank())

  return(plt)
}

all_condition_plots  <- lapply(marcia_conds,   plot_condition_effects)
all_condition_plots2 <- lapply(reviewer_conds, plot_condition_effects)

combined_condition_grid  <- plot_grid(plotlist = all_condition_plots,  ncol = 2, nrow = 4)
combined_condition_grid2 <- plot_grid(plotlist = all_condition_plots2, ncol = 2, nrow = 3)

ggsave(
  file.path(out_figures_dir, "eFigure_hale_le_8_conditions.pdf"),
  combined_condition_grid,
  width = 10, height = 10, dpi = 300
)

ggsave(
  file.path(out_figures_dir, "eFigure_hale_le_5_conditions.pdf"),
  combined_condition_grid2,
  width = 10, height = 10, dpi = 300
)

message("04_make_figure1.R complete.")
