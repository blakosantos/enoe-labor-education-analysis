# ============================================================
# Project: ENOE Labor and Education Analysis
# Course: Education and Labor Markets - ITAM
# Assignment: 1
# Script: 05_labor_indicators_state.R
# Author: Marcos Santos
# Date: 2026-06-25
# GitHub: blakosantos
# ============================================================
#
# Purpose:
# Compute weighted state-level labor market indicators using the clean SDEM
# analysis sample.
#
# This script uses:
#   - 01_data/01_interim/sdem_clean_combined.rds
#
# Assignment alignment:
# The assignment asks for state-level labor indicators for both selected
# ENOE surveys:
#
#   - Labor force participation rate
#   - Unemployment rate
#   - Employment rate
#   - Labor informality rate
#   - Underemployment rate
#   - Average monthly labor income among employed people
#   - Average weekly hours worked
#   - Share of employed people in primary, secondary, and tertiary sectors
#
# It also asks for scatter plots using:
#
#   - X axis: average monthly labor income
#   - Y axis: labor informality rate
#   - Y axis: unemployment rate
#   - Y axis: average hours worked
#
# Finally, it asks whether there is evidence of structural transformation
# across sectors, using average monthly income and employment rates in
# primary, secondary, and tertiary sectors.
#
# Main outputs:
#
# Tables:
#   - 04_output/02_tables/02_labor/labor_indicators_state_long.csv
#       Main weighted labor indicators by year and state.
#
#   - 04_output/02_tables/02_labor/labor_indicators_state_wide.csv
#       Same indicators in wide format for 2006 vs 2023 comparison.
#
#   - 04_output/02_tables/02_labor/labor_sample_counts_state.csv
#       Unweighted sample counts by year and state.
#
# Figures:
#   - 04_output/01_figures/02_labor/scatter_income_informality_by_state_enoe_2006q3_2023q3.png
#   - 04_output/01_figures/02_labor/scatter_income_unemployment_by_state_enoe_2006q3_2023q3.png
#   - 04_output/01_figures/02_labor/scatter_income_hours_by_state_enoe_2006q3_2023q3.png
#   - 04_output/01_figures/02_labor/scatter_income_sector_primary_by_state_enoe_2006q3_2023q3.png
#   - 04_output/01_figures/02_labor/scatter_income_sector_secondary_by_state_enoe_2006q3_2023q3.png
#   - 04_output/01_figures/02_labor/scatter_income_sector_tertiary_by_state_enoe_2006q3_2023q3.png
#
# File-saving decision:
#   - Tables are saved by default because they are small and useful for
#     reproducibility.
#   - Figures are NOT saved by default to avoid accidental overwriting.
#     To save figures, change SAVE_FIGURES to TRUE.
#
# Notes:
# The indicators are weighted using the standardized variable `weight`.
# In the clean SDEM sample:
#   - 2006: weight = fac
#   - 2023: weight = fac_tri
#
# ============================================================


# ------------------------------------------------------------
# 0. Clean environment, load packages, and define switches
# ------------------------------------------------------------

rm(list = ls())

library(tidyverse)
library(data.table)
library(janitor)
library(here)


# ------------------------------------------------------------
# Saving switches
# ------------------------------------------------------------
#
# SAVE_TABLES:
#   TRUE  = save CSV tables to 04_output/02_tables/02_labor/
#   FALSE = do not save CSV tables
#
# SAVE_FIGURES:
#   TRUE  = save PNG figures to 04_output/01_figures/02_labor/
#   FALSE = show plots in RStudio but do not save them
SAVE_TABLES <- TRUE
SAVE_FIGURES <- FALSE


# ------------------------------------------------------------
# 1. Define paths
# ------------------------------------------------------------

input_data_path <- here("01_data/01_interim/sdem_clean_combined.rds")

output_tables_path <- here("04_output/02_tables/02_labor")
output_figures_path <- here("04_output/01_figures/02_labor")

dir.create(output_tables_path, recursive = TRUE, showWarnings = FALSE)
dir.create(output_figures_path, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------
# 2. Load clean SDEM analysis sample
# ------------------------------------------------------------

# This file was created by:
#   03_code/03_clean_sdem_analysis_sample.R
#
# It contains:
#   - official SDEM universe filters
#   - standardized weight variable
#   - labor force indicators
#   - employment indicators
#   - informality candidate based on EMP_PPAL
#   - underemployment candidate based on SUB_O
#   - broad sector candidates based on RAMA
#   - hours and income variables
sdem_clean_combined <- readRDS(input_data_path)

glimpse(sdem_clean_combined)


# ------------------------------------------------------------
# 3. Define state labels
# ------------------------------------------------------------

# ENOE uses the official state code `ent`.
# We create Spanish and English labels so the output tables and figures are
# readable without needing to constantly check the INEGI catalog.
state_labels <- tibble(
  ent = 1:32,
  state_name_es = c(
    "Aguascalientes",
    "Baja California",
    "Baja California Sur",
    "Campeche",
    "Coahuila",
    "Colima",
    "Chiapas",
    "Chihuahua",
    "Ciudad de México",
    "Durango",
    "Guanajuato",
    "Guerrero",
    "Hidalgo",
    "Jalisco",
    "México",
    "Michoacán",
    "Morelos",
    "Nayarit",
    "Nuevo León",
    "Oaxaca",
    "Puebla",
    "Querétaro",
    "Quintana Roo",
    "San Luis Potosí",
    "Sinaloa",
    "Sonora",
    "Tabasco",
    "Tamaulipas",
    "Tlaxcala",
    "Veracruz",
    "Yucatán",
    "Zacatecas"
  ),
  state_name_en = c(
    "Aguascalientes",
    "Baja California",
    "Baja California Sur",
    "Campeche",
    "Coahuila",
    "Colima",
    "Chiapas",
    "Chihuahua",
    "Mexico City",
    "Durango",
    "Guanajuato",
    "Guerrero",
    "Hidalgo",
    "Jalisco",
    "State of Mexico",
    "Michoacan",
    "Morelos",
    "Nayarit",
    "Nuevo Leon",
    "Oaxaca",
    "Puebla",
    "Queretaro",
    "Quintana Roo",
    "San Luis Potosi",
    "Sinaloa",
    "Sonora",
    "Tabasco",
    "Tamaulipas",
    "Tlaxcala",
    "Veracruz",
    "Yucatan",
    "Zacatecas"
  )
)


# ------------------------------------------------------------
# 4. Define helper functions for weighted indicators
# ------------------------------------------------------------

# Weighted mean helper.
#
# Used for rates and averages when the variable is already coded as:
#   1 = yes
#   0 = no
#
# Missing values in x or w are excluded.
weighted_mean_safe <- function(x, w) {
  
  valid <- !is.na(x) & !is.na(w) & w > 0
  
  if (sum(valid, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  weighted.mean(x[valid], w[valid])
}


# Weighted population helper.
#
# Sums the expansion factor for the selected group.
weighted_population_safe <- function(w) {
  
  valid <- !is.na(w) & w > 0
  
  if (sum(valid, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  sum(w[valid], na.rm = TRUE)
}


# Weighted count helper.
#
# Estimates the expanded number of people satisfying a condition.
#
# Important:
# Some condition variables may contain NA values.
# We treat NA conditions as FALSE because they do not satisfy the condition.
weighted_count_if <- function(w, condition) {
  
  condition_clean <- if_else(
    is.na(condition),
    FALSE,
    condition
  )
  
  valid <- !is.na(w) & w > 0 & condition_clean
  
  if (sum(valid, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  sum(w[valid], na.rm = TRUE)
}


# Weighted mean with condition.
#
# Example:
#   weighted_mean_if(hours_worked, weight, employed == 1 & positive_hours)
#
# Important:
# Some condition variables may contain NA values.
# We treat NA conditions as FALSE because they do not satisfy the condition.
weighted_mean_if <- function(x, w, condition) {
  
  condition_clean <- if_else(
    is.na(condition),
    FALSE,
    condition
  )
  
  valid <- !is.na(x) & !is.na(w) & w > 0 & condition_clean
  
  if (sum(valid, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  weighted.mean(x[valid], w[valid])
}


# ------------------------------------------------------------
# 5. Prepare labor analysis sample
# ------------------------------------------------------------

# The clean SDEM sample already applied:
#   - r_def == 0
#   - c_res in 1 or 3
#   - age 15 to 98
#
# For labor indicators, we additionally require:
#   - valid state code
#   - positive survey weight
#
# We keep all people in the working-age universe because participation and
# employment-to-population rates are defined over that population.
labor_sample <- sdem_clean_combined %>%
  filter(
    !is.na(ent),
    !is.na(weight),
    weight > 0
  ) %>%
  left_join(
    state_labels,
    by = "ent"
  ) %>%
  mutate(
    survey_year_label = as.character(survey_year)
  )

# Basic sample counts by year and state.
labor_sample_counts_state <- labor_sample %>%
  count(
    survey_year,
    ent,
    state_name_es,
    state_name_en,
    name = "n_unweighted"
  ) %>%
  arrange(survey_year, ent)

labor_sample_counts_state


# ------------------------------------------------------------
# 6. Compute weighted state-level labor indicators
# ------------------------------------------------------------

# Indicator definitions:
#
# working_age_population:
#   Sum of expansion factor among people aged 15 to 98 after official filters.
#
# labor_force_population:
#   Weighted number of people in the labor force.
#   Numerator: clase1 == 1.
#
# labor_force_participation_rate:
#   Labor force / working-age population.
#
# employed_population:
#   Weighted number of employed people.
#   Numerator: clase2 == 1.
#
# employment_to_population_rate:
#   Employed / working-age population.
#
# employment_rate_labor_force:
#   Employed / labor force.
#   This is included because the phrase "employment rate" can be ambiguous.
#
# unemployed_population:
#   Weighted number of unemployed people.
#   Numerator: clase2 == 2.
#
# unemployment_rate:
#   Unemployed / labor force.
#
# informality_rate_til1:
#   Informal employment / employed population.
#   Candidate based on informality_til1_candidate created in script 03.
#
# underemployment_rate:
#   Underemployed / employed population.
#   Candidate based on subemployment_candidate created in script 03.
#
# mean_monthly_labor_income_employed:
#   Weighted mean of ingocup among employed people with positive income.
#   This is nominal income in each survey year.
#
# mean_weekly_hours_employed:
#   Weighted mean of hrsocup among employed people with positive hours.
#
# sector shares:
#   Weighted share of employed people in primary, secondary, and tertiary sectors.
labor_indicators_state_long <- labor_sample %>%
  group_by(
    survey_year,
    survey_year_label,
    ent,
    state_name_es,
    state_name_en
  ) %>%
  summarise(
    n_unweighted = n(),
    
    working_age_population = weighted_population_safe(weight),
    
    labor_force_population = weighted_count_if(
      weight,
      labor_force == 1
    ),
    
    employed_population = weighted_count_if(
      weight,
      employed == 1
    ),
    
    unemployed_population = weighted_count_if(
      weight,
      unemployed == 1
    ),
    
    informal_employed_population = weighted_count_if(
      weight,
      informality_til1_candidate == 1
    ),
    
    underemployed_population = weighted_count_if(
      weight,
      employed == 1 & subemployment_candidate == 1
    ),
    
    primary_sector_population = weighted_count_if(
      weight,
      sector_primary_candidate == 1
    ),
    
    secondary_sector_population = weighted_count_if(
      weight,
      sector_secondary_candidate == 1
    ),
    
    tertiary_sector_population = weighted_count_if(
      weight,
      sector_tertiary_candidate == 1
    ),
    
    labor_force_participation_rate = weighted_mean_safe(
      labor_force,
      weight
    ),
    
    employment_to_population_rate = weighted_mean_safe(
      employed,
      weight
    ),
    
    employment_rate_labor_force = case_when(
      labor_force_population > 0 ~ employed_population / labor_force_population,
      TRUE ~ NA_real_
    ),
    
    unemployment_rate = case_when(
      labor_force_population > 0 ~ unemployed_population / labor_force_population,
      TRUE ~ NA_real_
    ),
    
    informality_rate_til1 = case_when(
      employed_population > 0 ~ informal_employed_population / employed_population,
      TRUE ~ NA_real_
    ),
    
    underemployment_rate = case_when(
      employed_population > 0 ~ underemployed_population / employed_population,
      TRUE ~ NA_real_
    ),
    
    mean_monthly_labor_income_employed = weighted_mean_if(
      labor_income,
      weight,
      employed == 1 & positive_labor_income
    ),
    
    mean_weekly_hours_employed = weighted_mean_if(
      hours_worked,
      weight,
      employed == 1 & positive_hours
    ),
    
    primary_sector_share = case_when(
      employed_population > 0 ~ primary_sector_population / employed_population,
      TRUE ~ NA_real_
    ),
    
    secondary_sector_share = case_when(
      employed_population > 0 ~ secondary_sector_population / employed_population,
      TRUE ~ NA_real_
    ),
    
    tertiary_sector_share = case_when(
      employed_population > 0 ~ tertiary_sector_population / employed_population,
      TRUE ~ NA_real_
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    labor_force_participation_rate_percent =
      100 * labor_force_participation_rate,
    
    employment_to_population_rate_percent =
      100 * employment_to_population_rate,
    
    employment_rate_labor_force_percent =
      100 * employment_rate_labor_force,
    
    unemployment_rate_percent =
      100 * unemployment_rate,
    
    informality_rate_til1_percent =
      100 * informality_rate_til1,
    
    underemployment_rate_percent =
      100 * underemployment_rate,
    
    primary_sector_share_percent =
      100 * primary_sector_share,
    
    secondary_sector_share_percent =
      100 * secondary_sector_share,
    
    tertiary_sector_share_percent =
      100 * tertiary_sector_share
  ) %>%
  arrange(survey_year, ent)


# ------------------------------------------------------------
# 7. Create wide table for 2006 vs 2023 comparison
# ------------------------------------------------------------

# This wide table helps compare changes across time by state.
labor_indicators_state_wide <- labor_indicators_state_long %>%
  select(
    ent,
    state_name_es,
    state_name_en,
    survey_year,
    
    working_age_population,
    labor_force_population,
    employed_population,
    unemployed_population,
    
    labor_force_participation_rate_percent,
    employment_to_population_rate_percent,
    employment_rate_labor_force_percent,
    unemployment_rate_percent,
    informality_rate_til1_percent,
    underemployment_rate_percent,
    
    mean_monthly_labor_income_employed,
    mean_weekly_hours_employed,
    
    primary_sector_share_percent,
    secondary_sector_share_percent,
    tertiary_sector_share_percent
  ) %>%
  pivot_wider(
    names_from = survey_year,
    values_from = c(
      working_age_population,
      labor_force_population,
      employed_population,
      unemployed_population,
      labor_force_participation_rate_percent,
      employment_to_population_rate_percent,
      employment_rate_labor_force_percent,
      unemployment_rate_percent,
      informality_rate_til1_percent,
      underemployment_rate_percent,
      mean_monthly_labor_income_employed,
      mean_weekly_hours_employed,
      primary_sector_share_percent,
      secondary_sector_share_percent,
      tertiary_sector_share_percent
    ),
    names_sep = "_"
  ) %>%
  mutate(
    change_lfpr_pp =
      labor_force_participation_rate_percent_2023 -
      labor_force_participation_rate_percent_2006,
    
    change_employment_to_population_pp =
      employment_to_population_rate_percent_2023 -
      employment_to_population_rate_percent_2006,
    
    change_employment_rate_labor_force_pp =
      employment_rate_labor_force_percent_2023 -
      employment_rate_labor_force_percent_2006,
    
    change_unemployment_rate_pp =
      unemployment_rate_percent_2023 -
      unemployment_rate_percent_2006,
    
    change_informality_rate_pp =
      informality_rate_til1_percent_2023 -
      informality_rate_til1_percent_2006,
    
    change_underemployment_rate_pp =
      underemployment_rate_percent_2023 -
      underemployment_rate_percent_2006,
    
    change_mean_weekly_hours =
      mean_weekly_hours_employed_2023 -
      mean_weekly_hours_employed_2006,
    
    change_primary_sector_share_pp =
      primary_sector_share_percent_2023 -
      primary_sector_share_percent_2006,
    
    change_secondary_sector_share_pp =
      secondary_sector_share_percent_2023 -
      secondary_sector_share_percent_2006,
    
    change_tertiary_sector_share_pp =
      tertiary_sector_share_percent_2023 -
      tertiary_sector_share_percent_2006
  ) %>%
  arrange(ent)


# ------------------------------------------------------------
# 8. Save labor tables
# ------------------------------------------------------------

# Tables are saved by default because they are small, reproducible, and useful
# for the report.
#
# These files overwrite previous versions with the same names.
if (SAVE_TABLES) {
  
  fwrite(
    labor_indicators_state_long,
    here("04_output/02_tables/02_labor/labor_indicators_state_long.csv")
  )
  
  fwrite(
    labor_indicators_state_wide,
    here("04_output/02_tables/02_labor/labor_indicators_state_wide.csv")
  )
  
  fwrite(
    labor_sample_counts_state,
    here("04_output/02_tables/02_labor/labor_sample_counts_state.csv")
  )
}


# ------------------------------------------------------------
# 9. Define visual style for labor figures
# ------------------------------------------------------------

# Use the same survey-year colors as the education figures for consistency.
labor_year_palette <- c(
  "2006" = "#7FA7A1",
  "2023" = "#9B7BB8"
)

labor_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 8),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )


# ------------------------------------------------------------
# 10. Create assignment scatter plots
# ------------------------------------------------------------

# Scatter 1:
# X = average monthly labor income among employed people
# Y = labor informality rate
scatter_income_informality <- labor_indicators_state_long %>%
  ggplot(
    aes(
      x = mean_monthly_labor_income_employed,
      y = informality_rate_til1_percent,
      color = survey_year_label
    )
  ) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_color_manual(values = labor_year_palette) +
  labs(
    title = "Average monthly labor income and labor informality by state",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted state-level estimates",
    x = "Average monthly labor income among employed people",
    y = "Labor informality rate (%)",
    color = "Survey year",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  labor_theme

scatter_income_informality


# Scatter 2:
# X = average monthly labor income among employed people
# Y = unemployment rate
scatter_income_unemployment <- labor_indicators_state_long %>%
  ggplot(
    aes(
      x = mean_monthly_labor_income_employed,
      y = unemployment_rate_percent,
      color = survey_year_label
    )
  ) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_color_manual(values = labor_year_palette) +
  labs(
    title = "Average monthly labor income and unemployment by state",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted state-level estimates",
    x = "Average monthly labor income among employed people",
    y = "Unemployment rate (%)",
    color = "Survey year",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  labor_theme

scatter_income_unemployment


# Scatter 3:
# X = average monthly labor income among employed people
# Y = average weekly hours worked
scatter_income_hours <- labor_indicators_state_long %>%
  ggplot(
    aes(
      x = mean_monthly_labor_income_employed,
      y = mean_weekly_hours_employed,
      color = survey_year_label
    )
  ) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_color_manual(values = labor_year_palette) +
  labs(
    title = "Average monthly labor income and weekly hours worked by state",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted state-level estimates",
    x = "Average monthly labor income among employed people",
    y = "Average weekly hours worked",
    color = "Survey year",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  labor_theme

scatter_income_hours


# ------------------------------------------------------------
# 11. Create structural transformation figures
# ------------------------------------------------------------

# These figures use average monthly labor income as a proxy for economic level
# and sector employment shares as indicators of economic structure.
#
# Interpretation idea:
#   Structural transformation would be consistent with lower employment shares
#   in the primary sector and higher shares in secondary or tertiary activities
#   as average income rises.
scatter_income_primary_sector <- labor_indicators_state_long %>%
  ggplot(
    aes(
      x = mean_monthly_labor_income_employed,
      y = primary_sector_share_percent,
      color = survey_year_label
    )
  ) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_color_manual(values = labor_year_palette) +
  labs(
    title = "Average monthly labor income and primary-sector employment by state",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted state-level estimates",
    x = "Average monthly labor income among employed people",
    y = "Primary-sector employment share (%)",
    color = "Survey year",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  labor_theme

scatter_income_primary_sector


scatter_income_secondary_sector <- labor_indicators_state_long %>%
  ggplot(
    aes(
      x = mean_monthly_labor_income_employed,
      y = secondary_sector_share_percent,
      color = survey_year_label
    )
  ) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_color_manual(values = labor_year_palette) +
  labs(
    title = "Average monthly labor income and secondary-sector employment by state",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted state-level estimates",
    x = "Average monthly labor income among employed people",
    y = "Secondary-sector employment share (%)",
    color = "Survey year",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  labor_theme

scatter_income_secondary_sector


scatter_income_tertiary_sector <- labor_indicators_state_long %>%
  ggplot(
    aes(
      x = mean_monthly_labor_income_employed,
      y = tertiary_sector_share_percent,
      color = survey_year_label
    )
  ) +
  geom_point(size = 2.5, alpha = 0.85) +
  scale_color_manual(values = labor_year_palette) +
  labs(
    title = "Average monthly labor income and tertiary-sector employment by state",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted state-level estimates",
    x = "Average monthly labor income among employed people",
    y = "Tertiary-sector employment share (%)",
    color = "Survey year",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  labor_theme

scatter_income_tertiary_sector


# ------------------------------------------------------------
# 12. Save figures only if requested
# ------------------------------------------------------------

# Figures are not saved by default.
# To save figures, set SAVE_FIGURES <- TRUE at the top of this script.
#
# These files overwrite previous versions with the same names.
if (SAVE_FIGURES) {
  
  ggsave(
    filename = here("04_output/01_figures/02_labor/scatter_income_informality_by_state_enoe_2006q3_2023q3.png"),
    plot = scatter_income_informality,
    width = 8,
    height = 6,
    dpi = 300
  )
  
  ggsave(
    filename = here("04_output/01_figures/02_labor/scatter_income_unemployment_by_state_enoe_2006q3_2023q3.png"),
    plot = scatter_income_unemployment,
    width = 8,
    height = 6,
    dpi = 300
  )
  
  ggsave(
    filename = here("04_output/01_figures/02_labor/scatter_income_hours_by_state_enoe_2006q3_2023q3.png"),
    plot = scatter_income_hours,
    width = 8,
    height = 6,
    dpi = 300
  )
  
  ggsave(
    filename = here("04_output/01_figures/02_labor/scatter_income_sector_primary_by_state_enoe_2006q3_2023q3.png"),
    plot = scatter_income_primary_sector,
    width = 8,
    height = 6,
    dpi = 300
  )
  
  ggsave(
    filename = here("04_output/01_figures/02_labor/scatter_income_sector_secondary_by_state_enoe_2006q3_2023q3.png"),
    plot = scatter_income_secondary_sector,
    width = 8,
    height = 6,
    dpi = 300
  )
  
  ggsave(
    filename = here("04_output/01_figures/02_labor/scatter_income_sector_tertiary_by_state_enoe_2006q3_2023q3.png"),
    plot = scatter_income_tertiary_sector,
    width = 8,
    height = 6,
    dpi = 300
  )
}


# ------------------------------------------------------------
# 13. Print final review outputs
# ------------------------------------------------------------

labor_indicators_state_long
labor_indicators_state_wide

# Print all rows and columns if needed.
# print(labor_indicators_state_long, n = Inf, width = Inf)
# print(labor_indicators_state_wide, n = Inf, width = Inf)
# print(labor_sample_counts_state, n = Inf, width = Inf)

# Open tables interactively if needed.
# View(labor_indicators_state_long)
# View(labor_indicators_state_wide)
# View(labor_sample_counts_state)