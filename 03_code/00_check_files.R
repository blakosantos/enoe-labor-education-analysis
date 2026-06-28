# ============================================================
# 00_check_files.R
# Check initial ENOE project structure
# ============================================================

rm(list = ls())

# Install only if needed:
# install.packages(c("tidyverse", "data.table", "janitor", "here"))

library(tidyverse)
library(data.table)
library(janitor)
library(here)

# Check project root
here::here()

# List downloaded raw data files
list.files(here("01_data/00_raw"), recursive = TRUE)

# List downloaded documentation files
list.files(here("02_docs"), recursive = TRUE)

# Define raw data paths
path_2006 <- here("01_data/00_raw/01_pre_2010")
path_2023 <- here("01_data/00_raw/02_post_2021")

# List all files for each survey period
files_2006 <- list.files(path_2006, recursive = TRUE, full.names = TRUE)
files_2023 <- list.files(path_2023, recursive = TRUE, full.names = TRUE)

# Identify CSV files
csv_2006 <- files_2006[str_detect(files_2006, "\\.csv$")]
csv_2023 <- files_2023[str_detect(files_2023, "\\.csv$")]

csv_2006
csv_2023

# Read a small sample from the first CSV file in each period
test_2006 <- fread(csv_2006[1], nrows = 5)
test_2023 <- fread(csv_2023[1], nrows = 5)

# Inspect variable names
names(test_2006)
names(test_2023)

# Inspect the structure of the sample data
glimpse(test_2006)
glimpse(test_2023)
