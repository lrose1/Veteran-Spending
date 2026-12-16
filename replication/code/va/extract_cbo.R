# Extract VA Budget Data from CBO Excel File - Figure 2
# https://www.cbo.gov/publication/59475
# Input: data/raw/va/cbo_59475_data.xlsx
# Output: year, all_spending, benefit_spending, other_spending, source

# Load packages
library(tidyverse)
library(readxl)

# Find the Excel file
# Read the data
raw_data <- read_excel("data/raw/va/cbo_59475_data.xlsx", 
                       sheet = "Figure 2")

# Clean and structure
cbo_data <- raw_data %>%
  rename(year = 1) %>%
  mutate(year = as.numeric(year)) %>%
  filter(!is.na(year), year >= 1900, year <= 2100) %>%
  select(
    year,
    health_spending = 2,
    benefit_spending = 3,
    other_spending = 4,
    all_spending = 5
  ) %>%
  mutate(
    all_spending = as.numeric(all_spending),
    benefit_spending = as.numeric(benefit_spending),
    other_spending = as.numeric(other_spending),
    health_spending = as.numeric(health_spending),
    source = "CBO_59475_Data"
  ) %>%
  filter(!is.na(all_spending) | !is.na(benefit_spending) | !is.na(other_spending)) %>%
  arrange(year)

cbo_data

# Save
write_csv(cbo_data, "data/intermediate/va/cbo_va_budget_figure2.csv")

