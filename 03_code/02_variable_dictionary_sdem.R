# ============================================================
# Project: ENOE Labor and Education Analysis
# Course: Education and Labor Markets - ITAM
# Assignment: 1
# Script: 02_variable_dictionary_sdem.R
# Author: Marcos Santos
# Date: 2026-06-25
# GitHub: blakosantos
# ============================================================
#
# Purpose:
# Build an initial variable dictionary for the SDEM table in the two
# selected ENOE survey quarters:
#
#   - 2006 Q3: pre-2010 survey
#   - 2023 Q3: post-2021 survey
#
# This script does not clean the data yet.
# Its purpose is to identify candidate variables, check whether they exist
# in both periods, and inspect their observed values.
#
# This step is important because variables can have the same or similar names
# across years, but their coding may differ. Before using any variable in the
# analysis, we need to verify its meaning and coding with the official
# descriptors.
#
# Main outputs:
#   - 04_output/02_tables/sdem_variable_dictionary.csv
#   - 04_output/02_tables/sdem_variable_value_summary.csv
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

raw_2006_path <- here("01_data/00_raw/01_pre_2010")
raw_2023_path <- here("01_data/00_raw/02_post_2021")

output_path <- here("04_output/02_tables")

dir.create(output_path, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------
# 2. Locate SDEM files
# ------------------------------------------------------------

# Find the SDEM file for 2006.
sdem_2006_file <- list.files(
  raw_2006_path,
  pattern = "SDEM.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# Find the SDEM file for 2023.
sdem_2023_file <- list.files(
  raw_2023_path,
  pattern = "SDEM.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# Stop if no SDEM file is found or if more than one SDEM file is found.
# This protects us from accidentally reading the wrong file.
if (length(sdem_2006_file) != 1) {
  stop("Expected exactly one SDEM file for 2006. Check the 01_pre_2010 folder.")
}

if (length(sdem_2023_file) != 1) {
  stop("Expected exactly one SDEM file for 2023. Check the 02_post_2021 folder.")
}

sdem_2006_file
sdem_2023_file


# ------------------------------------------------------------
# 3. Read SDEM data
# ------------------------------------------------------------

# At this point, we read the full SDEM files because we want to inspect
# actual observed values, not only column names.
sdem_2006 <- fread(sdem_2006_file)
sdem_2023 <- fread(sdem_2023_file)

# Standardize column names to lowercase.
# The files already appear to use lowercase names, but this makes the script
# more robust and easier to maintain.
names(sdem_2006) <- tolower(names(sdem_2006))
names(sdem_2023) <- tolower(names(sdem_2023))


# ------------------------------------------------------------
# 4. Define candidate variables
# ------------------------------------------------------------

# This object is a manual working dictionary.
#
# It is NOT the final cleaned dataset.
# It is a structured list of variables that may be useful for the assignment.
#
# Each row represents a CONCEPT we may need in the analysis.
# For each concept, we write the variable name used in 2006 and the variable
# name used in 2023.
#
# Sometimes the same concept has the same variable name in both years.
#
# Example:
#   concept       = "Sex"
#   variable_2006 = "sex"
#   variable_2023 = "sex"
#
# Sometimes the same concept has a different variable name across years.
#
# Example:
#   concept       = "Quarterly expansion factor"
#   variable_2006 = "fac"
#   variable_2023 = "fac_tri"
#
# Sometimes a variable exists only in the newer files and has no equivalent
# in 2006. In those cases, we use NA to mean:
#
#   "There is no equivalent variable for this concept in this year."
#
# Example:
#   concept       = "Monthly expansion factor, new files"
#   variable_2006 = NA
#   variable_2023 = "fac_men"
#
# The NA values are not variable names. They are placeholders that help us
# document non-comparable or year-specific variables.
#
# The goal is to avoid using a variable just because it exists. We first check:
#   1. Does it exist in each year?
#   2. Is it conceptually comparable?
#   3. Do observed values look consistent?
#   4. Do the official descriptors confirm the coding?
candidate_variables <- tibble(
  concept = c(
    "Survey result",
    "Residence condition",
    "State",
    "Sex",
    "Age",
    "Year of birth",
    "Literacy",
    "Highest level attended",
    "Highest grade approved",
    "Education level, pre-coded",
    "Years of schooling, pre-coded",
    "Quarterly expansion factor",
    "Monthly expansion factor, new files",
    "Labor force status",
    "Employment status",
    "Detailed labor status",
    "Position in occupation",
    "Access to health institutions",
    "Economic sector",
    "Income category",
    "Hours worked",
    "Labor income",
    "Hourly income",
    "Underemployment",
    "Informality / work type candidate",
    "Main job employment candidate",
    "Main job establishment candidate",
    "Sample type, new files",
    "Calendar month, new files"
  ),
  variable_2006 = c(
    "r_def",
    "c_res",
    "ent",
    "sex",
    "eda",
    "nac_anio",
    "cs_p12",
    "cs_p13_1",
    "cs_p13_2",
    "niv_ins",
    "anios_esc",
    "fac",
    NA,
    "clase1",
    "clase2",
    "clase3",
    "pos_ocu",
    "seg_soc",
    "rama",
    "ing7c",
    "hrsocup",
    "ingocup",
    "ing_x_hrs",
    "sub_o",
    "t_tra",
    "emp_ppal",
    "tue_ppal",
    NA,
    NA
  ),
  variable_2023 = c(
    "r_def",
    "c_res",
    "ent",
    "sex",
    "eda",
    "nac_anio",
    "cs_p12",
    "cs_p13_1",
    "cs_p13_2",
    "niv_ins",
    "anios_esc",
    "fac_tri",
    "fac_men",
    "clase1",
    "clase2",
    "clase3",
    "pos_ocu",
    "seg_soc",
    "rama",
    "ing7c",
    "hrsocup",
    "ingocup",
    "ing_x_hrs",
    "sub_o",
    "t_tra",
    "emp_ppal",
    "tue_ppal",
    "tipo",
    "mes_cal"
  ),
  expected_use = c(
    "Sample restriction",
    "Sample restriction",
    "State-level indicators",
    "Education indicators by sex",
    "Sample restriction and birth cohort",
    "Birth cohort construction",
    "Literacy indicator",
    "Schooling construction / validation",
    "Schooling construction / validation",
    "Schooling validation",
    "Schooling indicator",
    "Quarterly weight for main analysis",
    "Not used in main quarterly analysis",
    "Labor market indicators",
    "Labor market indicators",
    "Labor market indicators",
    "Labor market indicators",
    "Labor market indicators",
    "Labor market indicators",
    "Income validation",
    "Mincerian regression / labor indicators",
    "Mincerian regression",
    "Mincerian regression validation",
    "Labor market indicators",
    "Only if descriptor confirms meaning",
    "Only if descriptor confirms meaning",
    "Only if descriptor confirms meaning",
    "Documentation only",
    "Documentation only"
  ),
  comparability_note = c(
    "Check valid survey result code before filtering.",
    "Use usual ENOE resident criteria after checking descriptor.",
    "Comparable broad state identifier.",
    "Check coding of male/female in both years.",
    "Comparable age variable.",
    "Comparable year of birth variable.",
    "Must verify whether codes are identical in both years.",
    "Must verify whether codes are identical in both years.",
    "Must verify whether codes are identical in both years.",
    "Pre-coded variable; verify descriptor before use.",
    "Pre-coded variable; verify descriptor before use.",
    "Same concept, different variable name across periods.",
    "Monthly factor; not needed for quarterly comparison.",
    "Pre-coded variable; verify codes.",
    "Pre-coded variable; verify codes.",
    "Pre-coded variable; verify codes.",
    "Catalog-based variable; use carefully.",
    "Pre-coded variable; verify codes.",
    "Broad sector variable; use carefully.",
    "Income category; useful for validation.",
    "Check zeros and missing values.",
    "Check zeros and missing values.",
    "Derived variable; useful for validation.",
    "Pre-coded variable; verify codes.",
    "Potentially sensitive to definition/coding.",
    "Potentially sensitive to definition/coding.",
    "Potentially sensitive to definition/coding.",
    "New file structure variable; not comparable with 2006.",
    "New file structure variable; not comparable with 2006."
  )
)


# ------------------------------------------------------------
# 5. Check variable presence
# ------------------------------------------------------------

# This step checks whether each candidate variable actually exists in each
# selected SDEM file.
#
# If variable_2006 or variable_2023 is NA, we mark the variable as not existing
# in that year. This is intentional because NA means "no equivalent variable
# listed for that year."
#
# comparable_candidate is TRUE when the concept has an existing variable in
# both years. This includes cases where the variable name is different but the
# concept is the same, such as:
#
#   2006: fac
#   2023: fac_tri
#
# This does not mean that the variable is automatically safe to use.
# It only means it is a candidate for comparison and still needs descriptor
# confirmation.
sdem_variable_dictionary <- candidate_variables %>%
  mutate(
    exists_2006 = if_else(
      is.na(variable_2006),
      FALSE,
      variable_2006 %in% names(sdem_2006)
    ),
    exists_2023 = if_else(
      is.na(variable_2023),
      FALSE,
      variable_2023 %in% names(sdem_2023)
    ),
    comparable_candidate = case_when(
      exists_2006 & exists_2023 ~ TRUE,
      TRUE ~ FALSE
    )
  )

# Print dictionary.
sdem_variable_dictionary

# Uncomment the following line if you want to print all rows in the console.
# print(sdem_variable_dictionary, n = Inf)


# ------------------------------------------------------------
# 6. Helper function: summarize observed values
# ------------------------------------------------------------

# This function summarizes the observed values of one variable.
#
# It helps us detect whether the same variable is coded similarly across years.
#
# Example:
#   If sex is coded 1/2 in both years, that is reassuring.
#
# But matching observed values are not enough. We still need to check the
# official descriptors because code meanings can change across time.
summarize_variable_values <- function(data, variable, survey_year) {
  
  # If the variable is NA or does not exist in the data, return an empty summary.
  if (is.na(variable) || !(variable %in% names(data))) {
    return(
      tibble(
        survey_year = survey_year,
        variable = variable,
        n_obs = NA_integer_,
        n_missing = NA_integer_,
        n_unique = NA_integer_,
        min_value = NA_real_,
        max_value = NA_real_,
        observed_values = NA_character_
      )
    )
  }
  
  values <- data[[variable]]
  
  # Count how many times each observed value appears.
  value_table <- data %>%
    count(.data[[variable]], name = "n") %>%
    arrange(.data[[variable]])
  
  # Collapse the value counts into one readable string.
  #
  # Example output:
  #   "1 (n=100); 2 (n=120); 9 (n=5)"
  observed_values <- value_table %>%
    mutate(value_n = paste0(.data[[variable]], " (n=", n, ")")) %>%
    pull(value_n) %>%
    paste(collapse = "; ")
  
  tibble(
    survey_year = survey_year,
    variable = variable,
    n_obs = length(values),
    n_missing = sum(is.na(values)),
    n_unique = n_distinct(values, na.rm = TRUE),
    min_value = suppressWarnings(min(values, na.rm = TRUE)),
    max_value = suppressWarnings(max(values, na.rm = TRUE)),
    observed_values = observed_values
  )
}


# ------------------------------------------------------------
# 7. Summarize observed values for candidate variables
# ------------------------------------------------------------

# Summaries for 2006 candidate variables.
summary_2006 <- sdem_variable_dictionary %>%
  distinct(variable = variable_2006) %>%
  filter(!is.na(variable)) %>%
  pull(variable) %>%
  map_dfr(
    ~ summarize_variable_values(
      data = sdem_2006,
      variable = .x,
      survey_year = 2006
    )
  )

# Summaries for 2023 candidate variables.
summary_2023 <- sdem_variable_dictionary %>%
  distinct(variable = variable_2023) %>%
  filter(!is.na(variable)) %>%
  pull(variable) %>%
  map_dfr(
    ~ summarize_variable_values(
      data = sdem_2023,
      variable = .x,
      survey_year = 2023
    )
  )

# Combine summaries.
sdem_variable_value_summary <- bind_rows(summary_2006, summary_2023) %>%
  arrange(variable, survey_year)

# Print value summary.
sdem_variable_value_summary

# Uncomment the following line if you want to print all rows in the console.
# print(sdem_variable_value_summary, n = Inf)


# ------------------------------------------------------------
# 8. Create compact comparison view
# ------------------------------------------------------------

# This compact table helps compare selected variables across both years.
# It is especially useful for variables where coding must be checked.
sdem_value_comparison_compact <- sdem_variable_value_summary %>%
  select(
    survey_year,
    variable,
    n_obs,
    n_missing,
    n_unique,
    min_value,
    max_value,
    observed_values
  ) %>%
  arrange(variable, survey_year)

sdem_value_comparison_compact

# Uncomment the following line if you want to print all rows in the console.
# print(sdem_value_comparison_compact, n = Inf)


# ------------------------------------------------------------
# 9. Save outputs
# ------------------------------------------------------------

# Save the variable dictionary.
# This output documents candidate variables, expected use, and comparability notes.
fwrite(
  sdem_variable_dictionary,
  here("04_output/02_tables/sdem_variable_dictionary.csv")
)

# Save the observed value summary.
# This output helps check whether values look similar across years.
fwrite(
  sdem_variable_value_summary,
  here("04_output/02_tables/sdem_variable_value_summary.csv")
)


# ------------------------------------------------------------
# 10. Print key variables for manual review
# ------------------------------------------------------------

# These are the most important variables to review before cleaning.
#
# This output is intentionally smaller than the full dictionary. It focuses on
# variables needed for:
#   - sample restrictions
#   - education indicators
#   - labor market indicators
#   - weights
#   - Mincerian regressions
#
# Review this output manually before defining cleaning rules.
key_variable_review <- sdem_variable_value_summary %>%
  filter(variable %in% c(
    "r_def",
    "c_res",
    "sex",
    "eda",
    "nac_anio",
    "cs_p12",
    "cs_p13_1",
    "cs_p13_2",
    "niv_ins",
    "anios_esc",
    "fac",
    "fac_tri",
    "clase1",
    "clase2",
    "hrsocup",
    "ingocup"
  )) %>%
  arrange(variable, survey_year)

key_variable_review

# Uncomment the following line if you want to print all rows in the console.
# print(key_variable_review, n = Inf)