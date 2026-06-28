# Methodological decisions

This file documents the main methodological decisions made during the project.

The goal is to keep a clear record of why specific periods, variables, weights, and cleaning rules were selected.

## 1. Comparison periods

This project compares two ENOE survey quarters:

* 2006 Q3
* 2023 Q3

Both periods correspond to the third quarter of the year. Using the same quarter helps reduce seasonality concerns when comparing education and labor market outcomes across time.

## 2. Comparability decision

The comparison between 2006 Q3 and 2023 Q3 is feasible because the main variables needed for the assignment are available in both periods, especially in the SDEM table.

The most important comparable variables include:

* state
* sex
* age
* year of birth
* literacy
* schooling
* labor force status
* employment status
* hours worked
* labor income
* expansion factors

Some variables appear only in the more recent ENOE files, such as `tipo`, `mes_cal`, `fac_tri`, and `fac_men`. These variables reflect changes in the structure of newer ENOE files and do not prevent the comparison as long as the analysis uses comparable variables across both years.

## 3. Main analysis table

The SDEM table will be used as the main person-level table.

This table is appropriate as the base table because it contains demographic, educational, labor, income, and weighting variables needed for the assignment.

The first raw file inventory confirmed that SDEM exists for both selected periods:

* `SDEMT306.csv`
* `ENOE_SDEMT323.csv`

## 4. Expansion factors

For 2006, the main expansion factor will be:

* `fac`

For 2023, the main expansion factor will be:

* `fac_tri`

The monthly factor `fac_men` will not be used in the main analysis because the assignment compares complete quarters, not individual months.

## 5. Variables to avoid or treat carefully

The analysis will avoid comparing highly detailed occupational, industry, or catalog-based variables unless their coding is verified in the official descriptors.

This is important because some catalogs and codes may change across time, even when the broad concept remains similar.

## 6. Working rule for variable selection

The analysis will use variables that satisfy at least one of the following conditions:

1. the variable is present in both 2006 and 2023;
2. the variable is conceptually equivalent across both years after checking the official descriptors;
3. the variable is a standardized or pre-coded ENOE variable that can be interpreted consistently across periods.

Variables that exist only in 2023 will not be used for direct comparison unless they are only used for filtering, weighting, or documentation.

## 7. Current output files

The first script generated the following output:

* `04_output/02_tables/inventory_raw_files.csv`

This file summarizes the raw ENOE files found in the project folders and identifies which key variables appear in each table.

## 8. Next step

The next step is to build an initial SDEM variable dictionary.

The dictionary should identify the variables needed for:

* sample restrictions;
* demographic indicators;
* literacy;
* schooling;
* labor market status;
* income;
* hours worked;
* expansion factors.

The next script will be:

* `03_code/02_variable_dictionary_sdem.R`
