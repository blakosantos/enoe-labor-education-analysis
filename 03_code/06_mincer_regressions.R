# ============================================================
# Project: ENOE Labor and Education Analysis
# Course: Education and Labor Markets - ITAM
# Assignment: 1
# Script: 06_mincer_regressions.R
# Author: Marcos Santos
# Date: 2026-06-25
# GitHub: blakosantos
# ============================================================
#
# Purpose:
# Estimate Mincerian wage regressions using the clean SDEM analysis sample.
#
# This script uses:
#   - 01_data/01_interim/sdem_clean_combined.rds
#
# Assignment alignment:
# The assignment asks to:
#   1. Identify individuals who are no longer studying.
#   2. Keep individuals working full time in paid employment.
#   3. Construct a proxy for labor market experience using age and schooling.
#   4. Assume that individuals entered primary school at age 6.
#   5. Estimate Mincer regressions for:
#        - total population
#        - men
#        - women
#      separately for:
#        - pre-2010 survey
#        - post-2021 survey
#
# Main regression:
#
#   log(monthly labor income) =
#       beta_0
#       + beta_1 * years of schooling
#       + beta_2 * potential experience
#       + beta_3 * potential experience squared
#       + error
#
# Main outputs:
#
# Tables:
#   - 04_output/02_tables/03_mincer/mincer_sample_counts.csv
#   - 04_output/02_tables/03_mincer/mincer_sample_counts_by_group.csv
#   - 04_output/02_tables/03_mincer/mincer_regression_results_long.csv
#   - 04_output/02_tables/03_mincer/mincer_regression_results_wide.csv
#   - 04_output/02_tables/03_mincer/mincer_model_summary.csv
#
# Model objects:
#   - 04_output/02_tables/03_mincer/mincer_models.rds
#
# Notes:
#   - The dependent variable is log monthly labor income.
#   - The regressions use the ENOE expansion factor through weighted least squares.
#   - Income is nominal within each survey year.
#   - The schooling coefficient can be interpreted approximately as the percent
#     change in labor income associated with one additional year of schooling,
#     holding potential experience constant.
#
# ============================================================


# ------------------------------------------------------------
# 0. Clean environment and load packages
# ------------------------------------------------------------

rm(list = ls())

library(tidyverse)
library(data.table)
library(janitor)
library(here)


# ------------------------------------------------------------
# 1. Define paths
# ------------------------------------------------------------

input_data_path <- here("01_data/01_interim/sdem_clean_combined.rds")

output_tables_path <- here("04_output/02_tables/03_mincer")

dir.create(output_tables_path, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------
# 2. Load clean SDEM analysis sample
# ------------------------------------------------------------

sdem_clean_combined <- readRDS(input_data_path) %>%
  as_tibble()

glimpse(sdem_clean_combined)


# ------------------------------------------------------------
# 3. Prepare Mincerian regression sample
# ------------------------------------------------------------

# Full-time threshold:
# We define full-time work as at least 35 weekly hours.
#
# Paid work:
# We define paid work as positive monthly labor income.
#
# No longer studying:
# We use currently_studying == 0, created from cs_p17 in script 03.
#
# Potential experience:
#   potential_experience = age - years_schooling - 6
#
# This follows the standard Mincer-style proxy:
#   age
#   minus years of schooling
#   minus school entry age.
#
# Negative experience values are treated as invalid and excluded from the
# regression sample.
mincer_sample <- sdem_clean_combined %>%
  mutate(
    full_time_worker = case_when(
      employed == 1 & hours_worked >= 35 ~ 1,
      employed == 1 & hours_worked < 35 ~ 0,
      TRUE ~ NA_real_
    ),
    
    paid_worker = case_when(
      employed == 1 & labor_income > 0 ~ 1,
      employed == 1 & labor_income <= 0 ~ 0,
      TRUE ~ NA_real_
    ),
    
    potential_experience_raw = eda - years_schooling - 6,
    
    potential_experience = case_when(
      !is.na(potential_experience_raw) &
        potential_experience_raw >= 0 ~ potential_experience_raw,
      TRUE ~ NA_real_
    ),
    
    potential_experience_squared = potential_experience^2,
    
    survey_period = case_when(
      survey_year < 2010 ~ "Pre-2010",
      survey_year > 2021 ~ "Post-2021",
      TRUE ~ NA_character_
    ),
    
    model_year_label = as.character(survey_year)
  ) %>%
  filter(
    currently_studying == 0,
    employed == 1,
    full_time_worker == 1,
    paid_worker == 1,
    !is.na(log_labor_income),
    !is.na(years_schooling),
    !is.na(potential_experience),
    !is.na(potential_experience_squared),
    !is.na(weight),
    weight > 0,
    !is.na(sex)
  )


# ------------------------------------------------------------
# 4. Create sample construction audit tables
# ------------------------------------------------------------

# This table documents the sample restrictions by survey year.
mincer_sample_counts <- sdem_clean_combined %>%
  mutate(
    full_time_worker = case_when(
      employed == 1 & hours_worked >= 35 ~ 1,
      employed == 1 & hours_worked < 35 ~ 0,
      TRUE ~ NA_real_
    ),
    
    paid_worker = case_when(
      employed == 1 & labor_income > 0 ~ 1,
      employed == 1 & labor_income <= 0 ~ 0,
      TRUE ~ NA_real_
    ),
    
    potential_experience_raw = eda - years_schooling - 6,
    
    valid_potential_experience = case_when(
      !is.na(potential_experience_raw) &
        potential_experience_raw >= 0 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  group_by(survey_year) %>%
  summarise(
    raw_clean_sample = n(),
    
    not_currently_studying =
      sum(currently_studying == 0, na.rm = TRUE),
    
    employed_people =
      sum(employed == 1, na.rm = TRUE),
    
    employed_not_currently_studying =
      sum(employed == 1 & currently_studying == 0, na.rm = TRUE),
    
    full_time_employed_not_studying =
      sum(
        employed == 1 &
          currently_studying == 0 &
          full_time_worker == 1,
        na.rm = TRUE
      ),
    
    paid_full_time_employed_not_studying =
      sum(
        employed == 1 &
          currently_studying == 0 &
          full_time_worker == 1 &
          paid_worker == 1,
        na.rm = TRUE
      ),
    
    final_mincer_sample =
      sum(
        currently_studying == 0 &
          employed == 1 &
          full_time_worker == 1 &
          paid_worker == 1 &
          !is.na(log_labor_income) &
          !is.na(years_schooling) &
          valid_potential_experience == 1 &
          !is.na(weight) &
          weight > 0,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

mincer_sample_counts


# Counts by year and sex for the final regression sample.
mincer_sample_counts_by_group <- mincer_sample %>%
  count(
    survey_year,
    survey_period,
    sex,
    sex_label_es,
    sex_label_en,
    name = "n_unweighted"
  ) %>%
  group_by(survey_year) %>%
  mutate(
    share_unweighted = n_unweighted / sum(n_unweighted)
  ) %>%
  ungroup() %>%
  arrange(survey_year, sex)

mincer_sample_counts_by_group


# ------------------------------------------------------------
# 5. Define helper function to estimate and tidy models
# ------------------------------------------------------------

# This function estimates one Mincer regression and returns:
#   - coefficient table
#   - model summary statistics
#   - model object
run_mincer_model <- function(data, model_id, model_label, survey_year, group_label) {
  
  if (nrow(data) < 30) {
    stop(paste0("Model ", model_id, " has fewer than 30 observations."))
  }
  
  model <- lm(
    log_labor_income ~
      years_schooling +
      potential_experience +
      potential_experience_squared,
    data = data,
    weights = weight
  )
  
  model_summary <- summary(model)
  coefficient_matrix <- model_summary$coefficients
  
  coefficient_table <- as_tibble(
    coefficient_matrix,
    rownames = "term"
  ) %>%
    rename(
      estimate = Estimate,
      std_error = `Std. Error`,
      statistic = `t value`,
      p_value = `Pr(>|t|)`
    ) %>%
    mutate(
      model_id = model_id,
      model_label = model_label,
      survey_year = survey_year,
      group_label = group_label,
      n_obs = nobs(model),
      r_squared = model_summary$r.squared,
      adjusted_r_squared = model_summary$adj.r.squared,
      .before = term
    )
  
  summary_table <- tibble(
    model_id = model_id,
    model_label = model_label,
    survey_year = survey_year,
    group_label = group_label,
    n_obs = nobs(model),
    r_squared = model_summary$r.squared,
    adjusted_r_squared = model_summary$adj.r.squared,
    residual_std_error = model_summary$sigma
  )
  
  list(
    coefficients = coefficient_table,
    summary = summary_table,
    model = model
  )
}


# ------------------------------------------------------------
# 6. Estimate Mincer regressions
# ------------------------------------------------------------

# We estimate six models:
#   1. 2006 total
#   2. 2006 men
#   3. 2006 women
#   4. 2023 total
#   5. 2023 men
#   6. 2023 women
model_inputs <- list(
  list(
    model_id = "m1_2006_total",
    model_label = "2006 - Total",
    survey_year = 2006,
    group_label = "Total",
    data = mincer_sample %>% filter(survey_year == 2006)
  ),
  list(
    model_id = "m2_2006_male",
    model_label = "2006 - Men",
    survey_year = 2006,
    group_label = "Men",
    data = mincer_sample %>% filter(survey_year == 2006, sex == 1)
  ),
  list(
    model_id = "m3_2006_female",
    model_label = "2006 - Women",
    survey_year = 2006,
    group_label = "Women",
    data = mincer_sample %>% filter(survey_year == 2006, sex == 2)
  ),
  list(
    model_id = "m4_2023_total",
    model_label = "2023 - Total",
    survey_year = 2023,
    group_label = "Total",
    data = mincer_sample %>% filter(survey_year == 2023)
  ),
  list(
    model_id = "m5_2023_male",
    model_label = "2023 - Men",
    survey_year = 2023,
    group_label = "Men",
    data = mincer_sample %>% filter(survey_year == 2023, sex == 1)
  ),
  list(
    model_id = "m6_2023_female",
    model_label = "2023 - Women",
    survey_year = 2023,
    group_label = "Women",
    data = mincer_sample %>% filter(survey_year == 2023, sex == 2)
  )
)

mincer_results <- map(
  model_inputs,
  ~ run_mincer_model(
    data = .x$data,
    model_id = .x$model_id,
    model_label = .x$model_label,
    survey_year = .x$survey_year,
    group_label = .x$group_label
  )
)

names(mincer_results) <- map_chr(model_inputs, "model_id")


# ------------------------------------------------------------
# 7. Build regression output tables
# ------------------------------------------------------------

mincer_regression_results_long <- map_dfr(
  mincer_results,
  "coefficients"
) %>%
  mutate(
    term_label = case_when(
      term == "(Intercept)" ~ "Intercept",
      term == "years_schooling" ~ "Years of schooling",
      term == "potential_experience" ~ "Potential experience",
      term == "potential_experience_squared" ~ "Potential experience squared",
      TRUE ~ term
    ),
    
    significance = case_when(
      p_value < 0.01 ~ "***",
      p_value < 0.05 ~ "**",
      p_value < 0.10 ~ "*",
      TRUE ~ ""
    ),
    
    estimate_with_stars = paste0(
      round(estimate, 4),
      significance
    ),
    
    std_error_parentheses = paste0(
      "(",
      round(std_error, 4),
      ")"
    )
  ) %>%
  select(
    model_id,
    model_label,
    survey_year,
    group_label,
    term,
    term_label,
    estimate,
    std_error,
    statistic,
    p_value,
    significance,
    estimate_with_stars,
    std_error_parentheses,
    n_obs,
    r_squared,
    adjusted_r_squared
  ) %>%
  arrange(survey_year, group_label, term)

mincer_regression_results_long


# Wide version for easy report table construction.
mincer_regression_results_wide <- mincer_regression_results_long %>%
  select(
    term_label,
    model_label,
    estimate_with_stars,
    std_error_parentheses
  ) %>%
  pivot_longer(
    cols = c(estimate_with_stars, std_error_parentheses),
    names_to = "stat_type",
    values_to = "value"
  ) %>%
  mutate(
    row_label = case_when(
      stat_type == "estimate_with_stars" ~ term_label,
      stat_type == "std_error_parentheses" ~ paste0("SE: ", term_label),
      TRUE ~ term_label
    )
  ) %>%
  select(
    row_label,
    model_label,
    value
  ) %>%
  pivot_wider(
    names_from = model_label,
    values_from = value
  )

mincer_regression_results_wide


# Model-level summary table.
mincer_model_summary <- map_dfr(
  mincer_results,
  "summary"
) %>%
  arrange(survey_year, group_label)

mincer_model_summary


# ------------------------------------------------------------
# 8. Save outputs
# ------------------------------------------------------------

fwrite(
  mincer_sample_counts,
  here("04_output/02_tables/03_mincer/mincer_sample_counts.csv")
)

fwrite(
  mincer_sample_counts_by_group,
  here("04_output/02_tables/03_mincer/mincer_sample_counts_by_group.csv")
)

fwrite(
  mincer_regression_results_long,
  here("04_output/02_tables/03_mincer/mincer_regression_results_long.csv")
)

fwrite(
  mincer_regression_results_wide,
  here("04_output/02_tables/03_mincer/mincer_regression_results_wide.csv")
)

fwrite(
  mincer_model_summary,
  here("04_output/02_tables/03_mincer/mincer_model_summary.csv")
)

# Save model objects in case we need them later.
saveRDS(
  mincer_results,
  here("04_output/02_tables/03_mincer/mincer_models.rds")
)


# ------------------------------------------------------------
# 9. Print final review outputs
# ------------------------------------------------------------

mincer_sample_counts

mincer_sample_counts_by_group

mincer_regression_results_long

mincer_model_summary

# Print full tables if needed.
# print(mincer_sample_counts, n = Inf, width = Inf)
# print(mincer_sample_counts_by_group, n = Inf, width = Inf)
# print(mincer_regression_results_long, n = Inf, width = Inf)
# print(mincer_regression_results_wide, n = Inf, width = Inf)
# print(mincer_model_summary, n = Inf, width = Inf)