# ============================================================
# Project: ENOE Labor and Education Analysis
# Course: Education and Labor Markets - ITAM
# Assignment: 1
# Script: 04_education_indicators.R
# Author: Marcos Santos
# Date: 2026-06-25
# GitHub: blakosantos
# ============================================================
#
# Purpose:
# Compute weighted education indicators using the clean SDEM analysis sample.
#
# This script uses:
#   - 01_data/01_interim/sdem_clean_combined.rds
#
# Main indicators:
#   - Illiteracy rate / Tasa de analfabetismo
#   - Literacy rate / Tasa de alfabetismo
#   - Mean years of schooling / Promedio de años de escolaridad
#
# Main groups:
#   - survey year
#   - birth decade
#   - sex
#
# Assignment alignment:
#   The assignment asks for:
#     1. birth decade by survey,
#     2. illiteracy rate using the question "Can read and write a note?",
#     3. the same graph structure by sex,
#     4. mean years of schooling by birth decade and sex.
#
# Main outputs:
#
# Tables:
#   - 04_output/02_tables/01_education/education_by_birth_decade_sex_long.csv
#       Main weighted education indicators by year, birth decade, and sex.
#
#   - 04_output/02_tables/01_education/education_by_birth_decade_sex_wide.csv
#       Same indicators in wide format. Useful for quick inspection.
#
#   - 04_output/02_tables/01_education/education_sample_counts.csv
#       Unweighted sample counts by year and sex after education restrictions.
#
#   - 04_output/02_tables/01_education/education_birth_year_adjustment_check.csv
#       Audit table showing how often raw birth year was corrected using age.
#
# Figures:
#   - 04_output/01_figures/01_education/education_illiteracy_rate_by_birth_decade_sex_enoe_2006q3_2023q3.png
#       Weighted illiteracy rate by birth decade, survey year, and sex.
#
#   - 04_output/01_figures/01_education/education_mean_years_schooling_by_birth_decade_sex_enoe_2006q3_2023q3.png
#       Weighted mean years of schooling by birth decade, survey year, and sex.
#
# File-saving decision:
#   - Tables are saved by default because they are small and useful for
#     reproducibility.
#   - Figures are saved by default because these are the final figures used
#     in the report.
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

# SAVE_TABLES:
#   TRUE  = save CSV tables to 04_output/02_tables/01_education/
#   FALSE = do not save CSV tables
#
# SAVE_FIGURES:
#   TRUE  = save PNG figures to 04_output/01_figures/01_education/
#   FALSE = show plots in RStudio but do not save them
#
# These are TRUE because this script now produces the final Part 2 outputs.
SAVE_TABLES <- TRUE
SAVE_FIGURES <- TRUE


# ------------------------------------------------------------
# 1. Define paths
# ------------------------------------------------------------

input_data_path <- here("01_data/01_interim/sdem_clean_combined.rds")

output_tables_path <- here("04_output/02_tables/01_education")
output_figures_path <- here("04_output/01_figures/01_education")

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
#   - bilingual labels
#   - literacy and illiteracy indicators
#   - years of schooling
#   - labor market variables
sdem_clean_combined <- readRDS(input_data_path) %>%
  as_tibble()

glimpse(sdem_clean_combined)


# ------------------------------------------------------------
# 3. Define helper functions for weighted indicators
# ------------------------------------------------------------

# Weighted mean helper.
#
# Purpose:
# Compute weighted means while safely handling missing values and non-positive
# weights.
#
# This is used for:
#   - illiteracy rate
#   - literacy rate
#   - mean years of schooling
weighted_mean_safe <- function(x, w) {
  
  valid <- !is.na(x) & !is.na(w) & w > 0
  
  if (sum(valid, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  weighted.mean(x[valid], w[valid])
}


# Weighted population helper.
#
# Purpose:
# Estimate population totals by summing the expansion factor.
weighted_population_safe <- function(w) {
  
  valid <- !is.na(w) & w > 0
  
  if (sum(valid, na.rm = TRUE) == 0) {
    return(NA_real_)
  }
  
  sum(w[valid], na.rm = TRUE)
}


# ------------------------------------------------------------
# 4. Prepare education analysis sample
# ------------------------------------------------------------

# Important issue:
# The assignment asks for education indicators by birth decade.
#
# The raw SDEM variable nac_anio gives year of birth. However, in a small
# number of records, nac_anio can be inconsistent with the reported age eda.
#
# Decision:
#   1. Use raw birth_year if it is consistent with reported age.
#   2. If not consistent, approximate birth year as survey_year - eda.
#   3. Use the resulting birth_year_analysis to construct birth_decade_analysis.
#
# Why this is acceptable:
#   The task asks for broad birth decades, not exact date-of-birth measures.
#   The correction only affects a very small share of observations and avoids
#   implausible cohorts after applying the age 15-98 filter.
education_sample <- sdem_clean_combined %>%
  filter(
    !is.na(eda),
    !is.na(sex),
    !is.na(weight),
    weight > 0
  ) %>%
  mutate(
    # --------------------------------------------------------
    # Audit consistency between raw birth year and reported age
    # --------------------------------------------------------
    #
    # age_from_birth_year:
    #   Approximate age implied by survey year and raw birth year.
    #
    # birth_year_age_difference:
    #   Difference between implied age and reported age.
    #
    # birth_year_consistent:
    #   TRUE if raw birth year is consistent with reported age within one year.
    #   We allow one year because birthdays and survey timing may differ.
    age_from_birth_year = case_when(
      !is.na(birth_year) ~ survey_year - birth_year,
      TRUE ~ NA_real_
    ),
    
    birth_year_age_difference = case_when(
      !is.na(age_from_birth_year) ~ age_from_birth_year - eda,
      TRUE ~ NA_real_
    ),
    
    birth_year_consistent = case_when(
      !is.na(birth_year_age_difference) &
        abs(birth_year_age_difference) <= 1 ~ TRUE,
      TRUE ~ FALSE
    ),
    
    # --------------------------------------------------------
    # Birth year used for analysis
    # --------------------------------------------------------
    #
    # Use raw birth year when consistent.
    # Otherwise, use survey_year - eda.
    birth_year_analysis = case_when(
      birth_year_consistent ~ birth_year,
      !is.na(eda) ~ survey_year - eda,
      TRUE ~ NA_real_
    ),
    
    # --------------------------------------------------------
    # Birth decade used for analysis
    # --------------------------------------------------------
    #
    # Example:
    #   1987 -> 1980
    #   1994 -> 1990
    birth_decade_analysis = case_when(
      !is.na(birth_year_analysis) ~ floor(birth_year_analysis / 10) * 10,
      TRUE ~ NA_real_
    ),
    
    birth_decade_label = paste0(birth_decade_analysis, "s"),
    
    # Labels used in tables and plots.
    sex_label_report = sex_label_en,
    survey_year_label = as.character(survey_year)
  ) %>%
  filter(
    !is.na(birth_decade_analysis)
  )


# ------------------------------------------------------------
# 5. Audit birth year adjustment
# ------------------------------------------------------------

# This audit table documents how often we used the raw birth year and how
# often we corrected it using survey_year - eda.
education_birth_year_adjustment_check <- education_sample %>%
  mutate(
    birth_year_source = case_when(
      birth_year_consistent ~ "raw_birth_year_used",
      !birth_year_consistent ~ "age_based_birth_year_used",
      TRUE ~ "unknown"
    )
  ) %>%
  count(
    survey_year,
    birth_year_source,
    name = "n_unweighted"
  ) %>%
  group_by(survey_year) %>%
  mutate(
    share_unweighted = n_unweighted / sum(n_unweighted)
  ) %>%
  ungroup() %>%
  arrange(survey_year, birth_year_source)

education_birth_year_adjustment_check


# Sample audit by year and sex.
education_sample_counts <- education_sample %>%
  count(
    survey_year,
    sex_label_es,
    sex_label_en,
    name = "n_unweighted"
  ) %>%
  arrange(survey_year, sex_label_en)

education_sample_counts


# ------------------------------------------------------------
# 6. Compute weighted education indicators
# ------------------------------------------------------------

# Variables from the clean SDEM sample:
#
# literate:
#   1 = literate / alfabeta
#   0 = illiterate / analfabeta
#   NA = unknown, "does not know", missing, or not applicable
#
# illiterate:
#   1 = illiterate / analfabeta
#   0 = literate / alfabeta
#   NA = unknown, "does not know", missing, or not applicable
#
# years_schooling:
#   valid years of schooling
#   99 was treated as missing in the cleaning script
#
# weight:
#   standardized quarterly expansion factor
#   2006: fac
#   2023: fac_tri
education_by_birth_decade_sex_long <- education_sample %>%
  group_by(
    survey_year,
    survey_year_label,
    birth_decade = birth_decade_analysis,
    birth_decade_label,
    sex,
    sex_label_es,
    sex_label_en
  ) %>%
  summarise(
    n_unweighted = n(),
    
    weighted_population = weighted_population_safe(weight),
    
    n_literacy_valid = sum(!is.na(literate)),
    n_schooling_valid = sum(!is.na(years_schooling)),
    
    literacy_rate = weighted_mean_safe(literate, weight),
    illiteracy_rate = weighted_mean_safe(illiterate, weight),
    mean_years_schooling = weighted_mean_safe(years_schooling, weight),
    
    .groups = "drop"
  ) %>%
  mutate(
    literacy_rate_percent = 100 * literacy_rate,
    illiteracy_rate_percent = 100 * illiteracy_rate
  ) %>%
  arrange(survey_year, birth_decade, sex)

education_by_birth_decade_sex_long


# ------------------------------------------------------------
# 7. Create wide table for easier report inspection
# ------------------------------------------------------------

# This table puts men and women side by side for each year and birth decade.
# It is useful for:
#   - quick review
#   - report writing
#   - checking gender gaps
education_by_birth_decade_sex_wide <- education_by_birth_decade_sex_long %>%
  select(
    survey_year,
    birth_decade,
    birth_decade_label,
    sex_label_en,
    weighted_population,
    literacy_rate_percent,
    illiteracy_rate_percent,
    mean_years_schooling
  ) %>%
  pivot_wider(
    names_from = sex_label_en,
    values_from = c(
      weighted_population,
      literacy_rate_percent,
      illiteracy_rate_percent,
      mean_years_schooling
    )
  ) %>%
  mutate(
    schooling_gap_female_minus_male =
      mean_years_schooling_Female - mean_years_schooling_Male,
    
    literacy_gap_female_minus_male =
      literacy_rate_percent_Female - literacy_rate_percent_Male,
    
    illiteracy_gap_female_minus_male =
      illiteracy_rate_percent_Female - illiteracy_rate_percent_Male
  ) %>%
  arrange(survey_year, birth_decade)

education_by_birth_decade_sex_wide


# ------------------------------------------------------------
# 8. Save education tables
# ------------------------------------------------------------

# Tables are saved by default because they are small, reproducible, and useful
# for the report.
#
# These files overwrite previous versions with the same names.
# This is intentional: the latest version should reflect the current
# methodological decision about birth-decade construction and figure format.
if (SAVE_TABLES) {
  
  fwrite(
    education_by_birth_decade_sex_long,
    here("04_output/02_tables/01_education/education_by_birth_decade_sex_long.csv")
  )
  
  fwrite(
    education_by_birth_decade_sex_wide,
    here("04_output/02_tables/01_education/education_by_birth_decade_sex_wide.csv")
  )
  
  fwrite(
    education_sample_counts,
    here("04_output/02_tables/01_education/education_sample_counts.csv")
  )
  
  fwrite(
    education_birth_year_adjustment_check,
    here("04_output/02_tables/01_education/education_birth_year_adjustment_check.csv")
  )
}


# ------------------------------------------------------------
# 9. Define visual style for education figures
# ------------------------------------------------------------

# Figure style decision:
#
# The assignment's example figure uses:
#   - color for survey year
#   - line type for sex
#
# We follow that structure:
#   color    = survey year
#   linetype = sex
#
# Palette:
#   Pastel teal for 2006
#   Soft purple for 2023
education_year_palette <- c(
  "2006" = "#7FA7A1",
  "2023" = "#9B7BB8"
)

education_linetypes <- c(
  "Male" = "solid",
  "Female" = "dashed"
)

education_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 8),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )


# ------------------------------------------------------------
# 10. Create education figures
# ------------------------------------------------------------

# Figure 1:
# Weighted illiteracy rate by birth decade.
#
# Assignment alignment:
#   The assignment explicitly asks for the illiteracy rate using the question
#   "Can read and write a note?", with birth decade on the X axis and sex.
illiteracy_rate_plot <- education_by_birth_decade_sex_long %>%
  filter(!is.na(illiteracy_rate_percent)) %>%
  ggplot(
    aes(
      x = birth_decade,
      y = illiteracy_rate_percent,
      color = survey_year_label,
      linetype = sex_label_en,
      group = interaction(survey_year_label, sex_label_en)
    )
  ) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = education_year_palette) +
  scale_linetype_manual(values = education_linetypes) +
  scale_x_continuous(
    breaks = sort(unique(education_by_birth_decade_sex_long$birth_decade))
  ) +
  scale_y_continuous(
    limits = c(0, 100)
  ) +
  labs(
    title = "Illiteracy rate by birth decade, survey year, and sex",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted estimates",
    x = "Birth decade",
    y = "Illiteracy rate (%)",
    color = "Survey year",
    linetype = "Sex",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  education_theme

illiteracy_rate_plot


# Figure 2:
# Weighted mean years of schooling by birth decade.
#
# Assignment alignment:
#   Same structure as the illiteracy figure, but the Y axis shows average
#   years of schooling.
mean_schooling_plot <- education_by_birth_decade_sex_long %>%
  filter(!is.na(mean_years_schooling)) %>%
  ggplot(
    aes(
      x = birth_decade,
      y = mean_years_schooling,
      color = survey_year_label,
      linetype = sex_label_en,
      group = interaction(survey_year_label, sex_label_en)
    )
  ) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_color_manual(values = education_year_palette) +
  scale_linetype_manual(values = education_linetypes) +
  scale_x_continuous(
    breaks = sort(unique(education_by_birth_decade_sex_long$birth_decade))
  ) +
  labs(
    title = "Mean years of schooling by birth decade, survey year, and sex",
    subtitle = "ENOE 2006 Q3 and 2023 Q3, weighted estimates",
    x = "Birth decade",
    y = "Mean years of schooling",
    color = "Survey year",
    linetype = "Sex",
    caption = "Source: Own estimates using ENOE SDEM microdata and quarterly expansion factors."
  ) +
  education_theme

mean_schooling_plot


# ------------------------------------------------------------
# 11. Save figures only if requested
# ------------------------------------------------------------

# These files overwrite previous versions with the same names.
# If you manually deleted old files in the education figures folder, this
# section will recreate only the two final figures needed for Part 2.
if (SAVE_FIGURES) {
  
  ggsave(
    filename = here("04_output/01_figures/01_education/education_illiteracy_rate_by_birth_decade_sex_enoe_2006q3_2023q3.png"),
    plot = illiteracy_rate_plot,
    width = 9,
    height = 6,
    dpi = 300
  )
  
  ggsave(
    filename = here("04_output/01_figures/01_education/education_mean_years_schooling_by_birth_decade_sex_enoe_2006q3_2023q3.png"),
    plot = mean_schooling_plot,
    width = 9,
    height = 6,
    dpi = 300
  )
}


# ------------------------------------------------------------
# 12. Print final review outputs
# ------------------------------------------------------------

education_by_birth_decade_sex_long
education_by_birth_decade_sex_wide
education_birth_year_adjustment_check

# Print all rows and columns if needed.
# print(education_by_birth_decade_sex_long, n = Inf, width = Inf)
# print(education_by_birth_decade_sex_wide, n = Inf, width = Inf)
# print(education_sample_counts, n = Inf, width = Inf)
# print(education_birth_year_adjustment_check, n = Inf, width = Inf)

# Open tables interactively if needed.
# View(education_by_birth_decade_sex_long)
# View(education_by_birth_decade_sex_wide)
# View(education_sample_counts)
# View(education_birth_year_adjustment_check)