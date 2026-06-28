# ============================================================
# Project: ENOE Labor and Education Analysis
# Course: Education and Labor Markets - ITAM
# Assignment: 1
# Script: 03_clean_sdem_analysis_sample.R
# Author: Marcos Santos
# Date: 2026-06-25
# GitHub: blakosantos
# ============================================================
#
# Purpose:
# Build a clean and comparable SDEM analysis sample for the two selected
# ENOE survey quarters:
#
#   - 2006 Q3
#   - 2023 Q3
#
# This script applies the official SDEM universe for INEGI pre-coded
# variables and creates standardized variables with readable Spanish and
# English labels.
#
# Important:
# This script does not estimate final indicators yet.
# It only prepares the analysis sample used by later scripts.
#
# Main outputs:
#
# Cleaned data files:
#   - 01_data/01_interim/sdem_clean_2006_q3.rds
#   - 01_data/01_interim/sdem_clean_2023_q3.rds
#   - 01_data/01_interim/sdem_clean_combined.rds
#
# Audit tables:
#   - 04_output/02_tables/sdem_cleaning_counts.csv
#   - 04_output/02_tables/sdem_cleaning_value_checks.csv
#   - 04_output/02_tables/labor_variable_value_checks.csv
#
# File format decision:
#   - RDS files are used for cleaned datasets because they preserve R data types.
#   - CSV files are used for small audit tables because they are easy to inspect.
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

interim_data_path <- here("01_data/01_interim")
output_tables_path <- here("04_output/02_tables")

dir.create(interim_data_path, recursive = TRUE, showWarnings = FALSE)
dir.create(output_tables_path, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------
# 2. Locate SDEM files
# ------------------------------------------------------------

sdem_2006_file <- list.files(
  raw_2006_path,
  pattern = "SDEM.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

sdem_2023_file <- list.files(
  raw_2023_path,
  pattern = "SDEM.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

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

sdem_2006_raw <- fread(sdem_2006_file)
sdem_2023_raw <- fread(sdem_2023_file)

names(sdem_2006_raw) <- tolower(names(sdem_2006_raw))
names(sdem_2023_raw) <- tolower(names(sdem_2023_raw))


# ------------------------------------------------------------
# 4. Define helper function for cleaning SDEM
# ------------------------------------------------------------

clean_sdem <- function(data, survey_year, quarter, weight_variable) {
  
  # ----------------------------------------------------------
  # 4.1 Check that required variables exist
  # ----------------------------------------------------------
  
  required_variables <- c(
    # Sample restrictions and identifiers
    "r_def",
    "c_res",
    "ent",
    "sex",
    "eda",
    "nac_anio",
    
    # Education variables
    "cs_p12",
    "cs_p13_1",
    "cs_p13_2",
    "cs_p17",
    "niv_ins",
    "anios_esc",
    
    # Weight variable
    weight_variable,
    
    # Basic labor variables
    "clase1",
    "clase2",
    "hrsocup",
    "ingocup",
    
    # Labor variables needed for Part 3
    "sub_o",
    "emp_ppal",
    "rama",
    "rama_est1",
    "rama_est2",
    "tue2",
    "tue_ppal",
    "t_tra"
  )
  
  missing_variables <- setdiff(required_variables, names(data))
  
  if (length(missing_variables) > 0) {
    stop(
      paste0(
        "Missing required variables in ", survey_year, " SDEM: ",
        paste(missing_variables, collapse = ", ")
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # 4.2 Keep only variables needed for the analysis sample
  # ----------------------------------------------------------
  
  data_selected <- data %>%
    select(
      r_def,
      c_res,
      ent,
      sex,
      eda,
      nac_anio,
      cs_p12,
      cs_p13_1,
      cs_p13_2,
      cs_p17,
      niv_ins,
      anios_esc,
      all_of(weight_variable),
      clase1,
      clase2,
      sub_o,
      emp_ppal,
      rama,
      rama_est1,
      rama_est2,
      tue2,
      tue_ppal,
      t_tra,
      hrsocup,
      ingocup
    ) %>%
    mutate(
      survey_year = survey_year,
      quarter = quarter,
      
      # Standardized survey weight.
      #
      # 2006: weight = fac
      # 2023: weight = fac_tri
      weight = .data[[weight_variable]],
      weight_source = weight_variable
    )
  
  
  # ----------------------------------------------------------
  # 4.3 Create cleaning flags before filtering
  # ----------------------------------------------------------
  
  data_flagged <- data_selected %>%
    mutate(
      flag_valid_r_def = r_def == 0,
      flag_current_resident = c_res %in% c(1, 3),
      flag_working_age = eda >= 15 & eda <= 98,
      flag_positive_weight = weight > 0
    )
  
  
  # ----------------------------------------------------------
  # 4.4 Apply official SDEM universe filter
  # ----------------------------------------------------------
  
  data_clean <- data_flagged %>%
    filter(
      flag_valid_r_def,
      flag_current_resident,
      flag_working_age
    )
  
  
  # ----------------------------------------------------------
  # 4.5 Create readable labels and standardized variables
  # ----------------------------------------------------------
  
  data_clean <- data_clean %>%
    mutate(
      # ------------------------------------------------------
      # Residence condition labels
      # ------------------------------------------------------
      residence_label_es = case_when(
        c_res == 1 ~ "Residente habitual",
        c_res == 2 ~ "Ausente definitivo",
        c_res == 3 ~ "Nuevo residente",
        TRUE ~ NA_character_
      ),
      residence_label_en = case_when(
        c_res == 1 ~ "Usual resident",
        c_res == 2 ~ "Permanent absentee",
        c_res == 3 ~ "New resident",
        TRUE ~ NA_character_
      ),
      
      
      # ------------------------------------------------------
      # Sex labels
      # ------------------------------------------------------
      sex_label_es = case_when(
        sex == 1 ~ "Hombre",
        sex == 2 ~ "Mujer",
        TRUE ~ NA_character_
      ),
      sex_label_en = case_when(
        sex == 1 ~ "Male",
        sex == 2 ~ "Female",
        TRUE ~ NA_character_
      ),
      
      
      # ------------------------------------------------------
      # Birth year and birth decade
      # ------------------------------------------------------
      birth_year = case_when(
        nac_anio >= 1900 & nac_anio <= survey_year ~ as.numeric(nac_anio),
        TRUE ~ NA_real_
      ),
      birth_decade = case_when(
        !is.na(birth_year) ~ floor(birth_year / 10) * 10,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Literacy indicators
      # ------------------------------------------------------
      #
      # cs_p12 = Can read and write a note?
      #
      # Codes:
      #   1 = Yes
      #   2 = No
      #   9 = Does not know
      literate = case_when(
        cs_p12 == 1 ~ 1,
        cs_p12 == 2 ~ 0,
        TRUE ~ NA_real_
      ),
      illiterate = case_when(
        cs_p12 == 1 ~ 0,
        cs_p12 == 2 ~ 1,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Years of schooling
      # ------------------------------------------------------
      #
      # anios_esc = Years of schooling.
      # 99 is treated as a special/missing code.
      years_schooling = case_when(
        anios_esc < 99 ~ as.numeric(anios_esc),
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Current school attendance
      # ------------------------------------------------------
      #
      # cs_p17 = Does the person currently attend school?
      #
      # Codes:
      #   1 = Yes
      #   2 = No
      #   9 = Does not know
      #
      # Coding decision:
      #   We use this variable for the Mincerian regression sample.
      #   The task asks to identify individuals who are no longer studying.
      currently_studying = case_when(
        cs_p17 == 1 ~ 1,
        cs_p17 == 2 ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Labor force status
      # ------------------------------------------------------
      labor_force_status_es = case_when(
        clase1 == 1 ~ "Población económicamente activa",
        clase1 == 2 ~ "Población no económicamente activa",
        clase1 == 0 ~ "Fuera de universo o no aplica",
        TRUE ~ NA_character_
      ),
      labor_force_status_en = case_when(
        clase1 == 1 ~ "Labor force",
        clase1 == 2 ~ "Not in labor force",
        clase1 == 0 ~ "Outside universe or not applicable",
        TRUE ~ NA_character_
      ),
      labor_force = case_when(
        clase1 == 1 ~ 1,
        clase1 == 2 ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Employment status
      # ------------------------------------------------------
      labor_status_es = case_when(
        clase2 == 1 ~ "Población ocupada",
        clase2 == 2 ~ "Población desocupada",
        clase2 == 3 ~ "Disponible",
        clase2 == 4 ~ "No disponible",
        clase2 == 0 ~ "Fuera de universo o no aplica",
        TRUE ~ NA_character_
      ),
      labor_status_en = case_when(
        clase2 == 1 ~ "Employed",
        clase2 == 2 ~ "Unemployed",
        clase2 == 3 ~ "Available",
        clase2 == 4 ~ "Not available",
        clase2 == 0 ~ "Outside universe or not applicable",
        TRUE ~ NA_character_
      ),
      employed = case_when(
        clase2 == 1 ~ 1,
        clase2 %in% c(2, 3, 4) ~ 0,
        TRUE ~ NA_real_
      ),
      unemployed = case_when(
        clase2 == 2 ~ 1,
        clase2 == 1 ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Underemployment / subocupación
      # ------------------------------------------------------
      subemployment_candidate = case_when(
        sub_o == 1 ~ 1,
        sub_o == 0 ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Labor informality candidate: TIL1
      # ------------------------------------------------------
      informality_til1_candidate = case_when(
        employed == 1 & emp_ppal == 1 ~ 1,
        employed == 1 & emp_ppal == 2 ~ 0,
        employed == 1 & emp_ppal == 0 ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Sector informal candidate / TOSI support variable
      # ------------------------------------------------------
      sector_informal_candidate = case_when(
        employed == 1 & tue2 == 5 ~ 1,
        employed == 1 & !is.na(tue2) & tue2 != 5 ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Broad economic sectors
      # ------------------------------------------------------
      #
      # Main sector shares are constructed using rama_est1.
      #
      # rama_est1:
      #   1 = Primary
      #   2 = Secondary
      #   3 = Tertiary
      #   4 = Not specified
      sector_broad_es = case_when(
        rama_est1 == 1 ~ "Primario",
        rama_est1 == 2 ~ "Secundario",
        rama_est1 == 3 ~ "Terciario",
        rama_est1 == 4 ~ "No especificado",
        rama_est1 == 0 ~ "Fuera de universo o no aplica",
        TRUE ~ NA_character_
      ),
      sector_broad_en = case_when(
        rama_est1 == 1 ~ "Primary",
        rama_est1 == 2 ~ "Secondary",
        rama_est1 == 3 ~ "Tertiary",
        rama_est1 == 4 ~ "Not specified",
        rama_est1 == 0 ~ "Outside universe or not applicable",
        TRUE ~ NA_character_
      ),
      sector_primary_candidate = case_when(
        employed == 1 & rama_est1 == 1 ~ 1,
        employed == 1 & rama_est1 %in% c(2, 3, 4) ~ 0,
        TRUE ~ NA_real_
      ),
      sector_secondary_candidate = case_when(
        employed == 1 & rama_est1 == 2 ~ 1,
        employed == 1 & rama_est1 %in% c(1, 3, 4) ~ 0,
        TRUE ~ NA_real_
      ),
      sector_tertiary_candidate = case_when(
        employed == 1 & rama_est1 == 3 ~ 1,
        employed == 1 & rama_est1 %in% c(1, 2, 4) ~ 0,
        TRUE ~ NA_real_
      ),
      
      
      # ------------------------------------------------------
      # Auxiliary work type variable
      # ------------------------------------------------------
      work_type_candidate_raw = t_tra,
      
      
      # ------------------------------------------------------
      # Hours and income variables
      # ------------------------------------------------------
      hours_worked = as.numeric(hrsocup),
      labor_income = as.numeric(ingocup),
      
      positive_hours = hours_worked > 0,
      positive_labor_income = labor_income > 0,
      
      log_labor_income = case_when(
        labor_income > 0 ~ log(labor_income),
        TRUE ~ NA_real_
      )
    )
  
  
  # ----------------------------------------------------------
  # 4.6 Keep final analysis columns
  # ----------------------------------------------------------
  
  data_clean <- data_clean %>%
    select(
      survey_year,
      quarter,
      
      # Original identifiers and restrictions
      r_def,
      c_res,
      residence_label_es,
      residence_label_en,
      ent,
      sex,
      sex_label_es,
      sex_label_en,
      eda,
      nac_anio,
      birth_year,
      birth_decade,
      
      # Education variables
      cs_p12,
      literate,
      illiterate,
      cs_p13_1,
      cs_p13_2,
      cs_p17,
      currently_studying,
      niv_ins,
      anios_esc,
      years_schooling,
      
      # Basic labor market variables
      clase1,
      labor_force_status_es,
      labor_force_status_en,
      labor_force,
      clase2,
      labor_status_es,
      labor_status_en,
      employed,
      unemployed,
      
      # Additional labor variables required for Part 3
      sub_o,
      subemployment_candidate,
      
      emp_ppal,
      informality_til1_candidate,
      
      tue2,
      sector_informal_candidate,
      
      rama,
      rama_est1,
      rama_est2,
      sector_broad_es,
      sector_broad_en,
      sector_primary_candidate,
      sector_secondary_candidate,
      sector_tertiary_candidate,
      
      tue_ppal,
      t_tra,
      work_type_candidate_raw,
      
      # Hours and income
      hrsocup,
      hours_worked,
      ingocup,
      labor_income,
      log_labor_income,
      positive_hours,
      positive_labor_income,
      
      # Weights
      weight_source,
      weight,
      flag_positive_weight
    )
  
  return(data_clean)
}


# ------------------------------------------------------------
# 5. Create cleaning count summary
# ------------------------------------------------------------

create_cleaning_counts <- function(data, survey_year, weight_variable) {
  
  tibble(
    survey_year = survey_year,
    step = c(
      "raw_sdem",
      "after_r_def_00",
      "after_c_res_1_or_3",
      "after_age_15_to_98",
      "positive_weight_after_main_filters"
    ),
    description = c(
      "Raw SDEM records before filters",
      "Keep R_DEF = 00, read by R as numeric 0",
      "Keep C_RES = 1 or 3: usual residents and new residents",
      "Keep ages 15 to 98",
      "Count positive weights after main filters"
    ),
    n = c(
      nrow(data),
      data %>%
        filter(r_def == 0) %>%
        nrow(),
      data %>%
        filter(r_def == 0, c_res %in% c(1, 3)) %>%
        nrow(),
      data %>%
        filter(r_def == 0, c_res %in% c(1, 3), eda >= 15, eda <= 98) %>%
        nrow(),
      data %>%
        filter(
          r_def == 0,
          c_res %in% c(1, 3),
          eda >= 15,
          eda <= 98,
          .data[[weight_variable]] > 0
        ) %>%
        nrow()
    )
  )
}

cleaning_counts <- bind_rows(
  create_cleaning_counts(
    data = sdem_2006_raw,
    survey_year = 2006,
    weight_variable = "fac"
  ),
  create_cleaning_counts(
    data = sdem_2023_raw,
    survey_year = 2023,
    weight_variable = "fac_tri"
  )
)

cleaning_counts


# ------------------------------------------------------------
# 6. Clean SDEM files
# ------------------------------------------------------------

sdem_clean_2006 <- clean_sdem(
  data = sdem_2006_raw,
  survey_year = 2006,
  quarter = 3,
  weight_variable = "fac"
)

sdem_clean_2023 <- clean_sdem(
  data = sdem_2023_raw,
  survey_year = 2023,
  quarter = 3,
  weight_variable = "fac_tri"
)

sdem_clean_combined <- bind_rows(
  sdem_clean_2006,
  sdem_clean_2023
)

sdem_clean_combined


# ------------------------------------------------------------
# 7. Create value checks after cleaning
# ------------------------------------------------------------

sdem_cleaning_value_checks <- sdem_clean_combined %>%
  group_by(survey_year) %>%
  summarise(
    n = n(),
    
    min_age = min(eda, na.rm = TRUE),
    max_age = max(eda, na.rm = TRUE),
    
    n_r_def_not_0 = sum(r_def != 0, na.rm = TRUE),
    n_c_res_not_1_or_3 = sum(!(c_res %in% c(1, 3)), na.rm = TRUE),
    n_age_outside_15_98 = sum(eda < 15 | eda > 98, na.rm = TRUE),
    
    n_missing_sex = sum(is.na(sex)),
    n_missing_birth_year = sum(is.na(birth_year)),
    n_missing_literacy = sum(is.na(literate)),
    n_missing_years_schooling = sum(is.na(years_schooling)),
    n_missing_currently_studying = sum(is.na(currently_studying)),
    
    n_zero_or_negative_weight = sum(weight <= 0, na.rm = TRUE),
    
    n_positive_income = sum(positive_labor_income, na.rm = TRUE),
    n_positive_hours = sum(positive_hours, na.rm = TRUE),
    
    n_missing_sub_o = sum(is.na(sub_o)),
    n_missing_emp_ppal = sum(is.na(emp_ppal)),
    n_missing_rama = sum(is.na(rama)),
    n_missing_rama_est1 = sum(is.na(rama_est1)),
    n_missing_rama_est2 = sum(is.na(rama_est2)),
    n_missing_tue2 = sum(is.na(tue2)),
    n_missing_tue_ppal = sum(is.na(tue_ppal)),
    n_missing_t_tra = sum(is.na(t_tra)),
    
    n_employed = sum(employed == 1, na.rm = TRUE),
    n_not_currently_studying = sum(currently_studying == 0, na.rm = TRUE),
    n_employed_not_currently_studying =
      sum(employed == 1 & currently_studying == 0, na.rm = TRUE),
    
    n_subemployment_candidate_1 = sum(subemployment_candidate == 1, na.rm = TRUE),
    n_informality_til1_candidate_1 = sum(informality_til1_candidate == 1, na.rm = TRUE),
    n_sector_informal_candidate_1 = sum(sector_informal_candidate == 1, na.rm = TRUE),
    
    n_sector_primary_candidate_1 = sum(sector_primary_candidate == 1, na.rm = TRUE),
    n_sector_secondary_candidate_1 = sum(sector_secondary_candidate == 1, na.rm = TRUE),
    n_sector_tertiary_candidate_1 = sum(sector_tertiary_candidate == 1, na.rm = TRUE),
    
    .groups = "drop"
  )

sdem_cleaning_value_checks


# ------------------------------------------------------------
# 8. Create value distribution checks for Part 3 variables
# ------------------------------------------------------------

labor_variable_value_checks <- sdem_clean_combined %>%
  select(
    survey_year,
    sub_o,
    emp_ppal,
    rama,
    rama_est1,
    rama_est2,
    tue2,
    tue_ppal,
    t_tra
  ) %>%
  pivot_longer(
    cols = c(
      sub_o,
      emp_ppal,
      rama,
      rama_est1,
      rama_est2,
      tue2,
      tue_ppal,
      t_tra
    ),
    names_to = "variable",
    values_to = "value"
  ) %>%
  count(
    survey_year,
    variable,
    value,
    name = "n_unweighted"
  ) %>%
  group_by(survey_year, variable) %>%
  mutate(
    share_unweighted = n_unweighted / sum(n_unweighted)
  ) %>%
  ungroup() %>%
  arrange(survey_year, variable, value)

labor_variable_value_checks


# ------------------------------------------------------------
# 9. Save cleaned data and audit tables
# ------------------------------------------------------------

# These files overwrite previous versions with the same names.
# This is intentional.
saveRDS(
  sdem_clean_2006,
  here("01_data/01_interim/sdem_clean_2006_q3.rds")
)

saveRDS(
  sdem_clean_2023,
  here("01_data/01_interim/sdem_clean_2023_q3.rds")
)

saveRDS(
  sdem_clean_combined,
  here("01_data/01_interim/sdem_clean_combined.rds")
)

fwrite(
  cleaning_counts,
  here("04_output/02_tables/sdem_cleaning_counts.csv")
)

fwrite(
  sdem_cleaning_value_checks,
  here("04_output/02_tables/sdem_cleaning_value_checks.csv")
)

fwrite(
  labor_variable_value_checks,
  here("04_output/02_tables/labor_variable_value_checks.csv")
)


# ------------------------------------------------------------
# 10. Print final review outputs
# ------------------------------------------------------------

cleaning_counts

sdem_cleaning_value_checks

labor_variable_value_checks

# Print full outputs if needed.
# print(cleaning_counts, n = Inf, width = Inf)
# print(sdem_cleaning_value_checks, n = Inf, width = Inf)
# print(labor_variable_value_checks, n = Inf, width = Inf)