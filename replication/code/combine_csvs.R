library(dplyr)
library(readr)
library(purrr)
library(tidyr)
library(stringr)
library(readxl)

# Run from the repository root (see run_all.R).
data_dir1 <- "data/intermediate/va"
data_dir2 <- "data/intermediate/dod"

csv_files <- list.files(
  path = c(data_dir1, data_dir2),
  pattern = "\\.csv$",
  full.names = TRUE
)
csv_files <- csv_files[!grepl("combined\\.csv$", csv_files)]

clean_names <- function(x) {
  x |>
    str_replace_all("\\s+", "_") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9_]", "_") |>
    str_replace_all("_+", "_") |>
    str_remove_all("^_|_$")
}

normalize_year <- function(df) {
  names(df) <- clean_names(names(df))
  year_col <- grep("^(fiscal_)?year$", names(df), value = TRUE)[1]
  if (!is.na(year_col) && year_col != "year") {
    df <- rename(df, year = all_of(year_col))
  }
  df$year <- suppressWarnings(as.integer(df$year))
  df <- filter(df, !is.na(year))
  df
}

spending_cols <- c("all_spending", "health_spending", "benefit_spending", "other_spending")

to_billions <- function(df, divisor) {
  cols <- intersect(spending_cols, names(df))
  df |> mutate(across(all_of(cols), ~ . / divisor))
}

read_file <- function(f) {
  df <- read_csv(f, show_col_types = FALSE) |> normalize_year()
  if (!"source" %in% names(df)) {
    df$source <- tools::file_path_sans_ext(basename(f))
  }
  src <- df$source[1]
  if (grepl("GDX", src, ignore.case = TRUE)) {
    df <- to_billions(df, 1e6)   # thousands -> billions
  } else if (grepl("USA.Spending", src, ignore.case = TRUE)) {
    df <- to_billions(df, 1e9)   # dollars -> billions
  }
  df
}

# VA files: pivot wide so each source becomes its own set of columns
va_files <- csv_files[grepl("intermediate/va", csv_files)]
va_wide <- map(va_files, read_file) |>
  bind_rows() |>
  pivot_wider(
    id_cols    = year,
    names_from = source,
    values_from = c(all_spending, health_spending, benefit_spending, other_spending)
  ) |>
  rename_with(~paste0("va_", .), -year)

# VA budget 
together <- readxl::read_excel(
    "data/raw/va/va_budget_submissions.xlsx", sheet = "Sheet5"
  ) |>
  select(year = Year, variable = Variable, value = Value) |>
  filter(!is.na(variable)) |>
  mutate(year = as.integer(year)) |>
  pivot_wider(names_from = variable, values_from = value) |>
  mutate(
    vha_va_only = total_vha - cc,                 # VHA direct care, excl. community care
    va_other    = total_va - total_vha - vba_cp   # residual outside VHA + VBA comp/pension
  ) |>
  arrange(year)
va_wide <- va_wide |> 
  left_join(together, by = "year")
  

# DoD files: unique columns per file, one row per year
dod_files <- csv_files[grepl("intermediate/dod", csv_files)]
dod_data <- map(dod_files, read_file) |>
  bind_rows()|>
  select(-source)|>
  group_by(year) |>
  summarise(across(everything(), ~na.omit(.)[1]), .groups = "drop") |>
  rename_with(~"retiree_health_spending", any_of("dod_retiree_health_total_b")) |>
  rename_with(~paste0("dod_", .), -year)

# Property tax exemptions
prop_tax <- read_csv("data/raw/state/property_tax_exemption_national_estimates.csv", show_col_types = FALSE) |>
  select(
    year                           = Year,
    prop_tax_exempt_conservative_b = `Conservative ($B)`,
    prop_tax_exempt_central_b      = `Central ($B)`,
    prop_tax_exempt_aggressive_b   = `Aggressive ($B)`
  ) |>
  filter(!is.na(year))

# State veterans agency spending (state budgets incl. state veterans homes).
# Built by code/state/clean_state_budgets.R from data/raw/state/:
#   FY2024 50-state compilation from state budget documents, IVMF FY2018
#   dashboard (https://public.tableau.com/shared/PCJP9CB7J), and VA state-home
#   per diem by state (USAspending). Anchor years only (2018 back-cast, 2024
#   observed); analysis.R interpolates between them.
# state_budget = NET of VA state-home per diem (per diem is already in VA
# outlays); gross and per diem are kept for reference.
source("code/state/clean_state_budgets.R", local = new.env())
state_budget <- read_csv("data/intermediate/state/state_budget_national.csv",
                         show_col_types = FALSE) |>
  select(year,
         state_budget       = state_budget_net_b,
         state_budget_gross = state_budget_gross_b,
         state_va_perdiem   = va_perdiem_b)

# Veteran population
vet_pop <- read_csv("data/intermediate/pop/vet_pop_combined.csv", show_col_types = FALSE)

combined_data <- full_join(va_wide, dod_data, by = "year") |>
  left_join(vet_pop, by = "year") |>
  left_join(prop_tax, by = "year") |>
  left_join(state_budget, by = "year") |>
  arrange(year)

write_csv(combined_data, "data/combined.csv")
