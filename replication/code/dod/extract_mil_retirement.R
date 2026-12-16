library(readxl)
library(tidyverse)

# OMB Historical Table 11.3, from https://www.govinfo.gov/app/details/BUDGET-2026-TAB
# (same workbook as data/raw/omb/BUDGET-2026-HIST.xlsx)
raw <- read_excel(
  "data/raw/omb/BUDGET-2026-HIST.xlsx",
  sheet = "hist11z3",
  col_names = FALSE,
  col_types = "text"
)

years_raw <- as.character(raw[3, ])
mil_ret_raw <- as.character(raw[11, ])
stopifnot(grepl("Military retirement", mil_ret_raw[1], ignore.case = TRUE))

year_cols <- seq(2, length(years_raw), by = 3)

df <- tibble(
  fiscal_year = years_raw[year_cols],
  outlays_billions = as.numeric(mil_ret_raw[year_cols])/1000
) |>
  filter(!is.na(fiscal_year), fiscal_year != "Program") |>
  mutate(
    is_transition_quarter = fiscal_year == "TQ",
    fiscal_year_numeric = as.integer(ifelse(fiscal_year == "TQ", NA, fiscal_year))
  )

# add 2025, from https://www.govinfo.gov/app/details/BUDGET-2027-TAB/context
df <- df |> 
  bind_rows(data.frame(fiscal_year = "2025", outlays_billions = as.numeric(80.465)))

write_csv(df, "data/intermediate/dod/dod_military_retirement_outlays.csv")
