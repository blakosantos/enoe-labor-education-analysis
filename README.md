# ENOE Labor and Education Analysis

This repository contains the code and report for Assignment 1 of the Labor and Education Economics course.

The project compares ENOE 2006 Q3 and ENOE 2023 Q3. It builds a clean SDEM analysis sample, computes weighted education and labor indicators, and estimates Mincer regressions.

## Main outputs

- Education indicators by birth decade and sex.
- Labor market indicators by state.
- Scatter plots relating income to informality, unemployment, hours worked, and sectoral employment.
- Mincer regressions for the total population and by sex.

## Data

The raw ENOE microdata are public and can be downloaded from INEGI. Raw data files are not included in this repository because of size.

## Reproducibility

Scripts are numbered in the order they should be run:

1. `00_check_files.R`
2. `01_inventory_raw_files.R`
3. `02_variable_dictionary_sdem.R`
4. `03_clean_sdem_analysis_sample.R`
5. `04_education_indicators.R`
6. `05_labor_indicators_state.R`
7. `06_mincer_regressions.R`

## Report

The final report is available in `05_report/`.

## Note

AI tools were used to improve workflow efficiency and code organization. All decisions, results, and any remaining errors are my responsibility.
