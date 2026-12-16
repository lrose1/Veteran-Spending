library(tidyverse)
library(readxl)

# --- Census ---
raw_census <- read_csv(
  "data/pop/raw/census_vet_pop.csv",
  col_names = c("type", "year_label", "na", "nonvet", "veteran", "unknown", "total"),
  skip = 44,
  n_max = 31
)

census <- raw_census |>
  filter(type == "Weighted N", !str_detect(year_label, "TOTAL")) |>
  mutate(
    year = as.integer(str_extract(year_label, "^\\d{4}")),
    vet_pop_census = as.numeric(veteran)
  ) |>
  select(year, vet_pop_census)

census_interp <- tibble(year = min(census$year):max(census$year)) |>
  left_join(census, by = "year") |>
  mutate(vet_pop_census = round(approx(
    x    = year[!is.na(vet_pop_census)],
    y    = vet_pop_census[!is.na(vet_pop_census)],
    xout = year,
    method = "linear"
  )$y))

# --- BLS ---
bls_raw <- read_xlsx("data/pop/raw/bls_vet_pop.xlsx", skip = 11)

bls <- bls_raw |>
  filter(!is.na(Year)) |>
  mutate(year = as.integer(Year)) |>
  rowwise() |>
  mutate(vet_pop_bls = round(mean(c_across(Jan:Dec), na.rm = TRUE) * 1000)) |>
  ungroup() |>
  select(year, vet_pop_bls)

# --- VA Enrollees ---
va <- read_csv("data/pop/raw/va_enrollees_1987_2026.csv") |>
  select(year = fiscal_year, va_enroll_count = va_enrolled_veterans)

# --- VA VetPop2023 (2000-2025) ---
# National living-Veteran counts from the VA National Center for Veterans
# Analysis and Statistics VetPop2023 model: estimates for 2000-2023
# (data.va.gov resource 6xz6-j7yi) and model projections for 2024-2025
# (resource wubk-nag4). See data/pop/raw/vetpop2023_national.csv for the raw pull.
vetpop <- read_csv("data/pop/raw/vetpop2023_national.csv", show_col_types = FALSE) |>
  transmute(year = as.integer(year), vet_pop_vetpop = as.numeric(vet_pop_vetpop))

# --- Combine ---
combined <- full_join(census_interp, bls, by = "year") |>
  full_join(va, by = "year") |>
  full_join(vetpop, by = "year") |>
  arrange(year)

write_csv(combined, "data/pop/intermediate/vet_pop_combined.csv")
