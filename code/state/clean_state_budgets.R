# =============================================================================
# clean_state_budgets.R
#
# Builds the state veterans-agency spending series used by combine_csvs.R.
#
# Reads the raw, hand-compiled inputs in data/state/raw/ and writes cleaned
# outputs to data/state/intermediate/:
#
#   state_budget_by_state.csv  one row per state x year (2018 IVMF, 2024 observed)
#   state_budget_national.csv  one row per year, $ billions, ready to left_join()
#                              into combine_csvs.R on `year`
#
# Raw inputs (data/state/raw/):
#   state_veterans_spending_fy2024_raw.csv
#       50 states, FY2024 state veterans agency spending ($M, nominal) compiled
#       from state budget books / fiscal office documents (source URL per row).
#       Scope: veterans agency + state veterans homes, all funds; excludes
#       military/National Guard, self-financing home-loan programs, and
#       property-tax exemption reimbursements.
#   ivmf_fy2018_state_veterans_agency_funding.csv
#       IVMF/NASDVA dashboard values (dollars), data through 2/20/2019.
#       https://public.tableau.com/shared/PCJP9CB7J
#   usaspending_va_state_home_perdiem_fy2018_fy2024.csv
#       VA state-home per diem by recipient state (dollars), CFDA 64.014,
#       64.015, 64.026, federal fiscal years 2018 and 2024 (USAspending API).
#
# Definitions (FY2024):
#   gross      = total collected from state budgets
#                + off-budget state home boards (ME, TN)
#                + imputed homes where homes run outside the collected budget
#                + placeholder agency amount (ME)
#   per diem   = VA state-home per diem (already counted in VA/VHA outlays)
#   net        = gross - per diem  (state + Medicaid + resident-paid costs of
#                running the homes and agencies; removes only the VA money)
#   imputed homes = median(observed home spending / per diem) x state per diem
#
# 2018 values:
#   gross 2018 = IVMF 50-state sum, used as reported (scope varies by state;
#                see raw notes)
#   net 2018   = IVMF sum x FY2024 net-to-gross share (USAspending per diem
#                for FFY2018 is incomplete, so it is not subtracted directly)
#   backcast   = 2024 gross / matched-scope growth factor (states where the
#                IVMF 2018 and FY2024 scopes are comparable); kept only as a
#                robustness check, not used in the series
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
})

# Paths: run from the project root (same convention as combine_csvs.R's
# relative "data/..." paths).
raw_dir <- "data/state/raw"
out_dir <- "data/state/intermediate"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- 1. Read raw inputs ------------------------------------------------------
fy24 <- read_csv(file.path(raw_dir, "state_veterans_spending_fy2024_raw.csv"),
                 show_col_types = FALSE,
                 col_types = cols(.default = col_character())) |>
  mutate(
    across(c(total_collected_m, capital_m, federal_reported_m, general_fund_m,
             offbudget_homes_m, homes_observed_m, agency_placeholder_m),
           ~ parse_number(.x, na = c("", "NA"))),
    across(c(homes_outside_budget, scope_comparable_ivmf2018),
           ~ toupper(.x) == "TRUE")
  )

ivmf <- read_csv(file.path(raw_dir, "ivmf_fy2018_state_veterans_agency_funding.csv"),
                 show_col_types = FALSE) |>
  transmute(state, ivmf_type, ivmf_2018_m = ivmf_total_funding / 1e6)

perdiem <- read_csv(file.path(raw_dir, "usaspending_va_state_home_perdiem_fy2018_fy2024.csv"),
                    show_col_types = FALSE) |>
  transmute(st,
            perdiem_2018_m = perdiem_fy2018 / 1e6,
            perdiem_2024_m = perdiem_fy2024 / 1e6)

# ---- 2. Checks on raw inputs ---------------------------------------------------
stopifnot(
  nrow(fy24) == 50,
  !anyDuplicated(fy24$st),
  all(fy24$state %in% ivmf$state),
  all(fy24$total_collected_m >= 0, na.rm = TRUE)
)
missing_total <- fy24$st[is.na(fy24$total_collected_m)]
if (length(missing_total)) {
  message("States without a collected FY2024 total (imputed): ",
          paste(missing_total, collapse = ", "))
}

# ---- 3. Join and impute --------------------------------------------------------
st <- fy24 |>
  left_join(ivmf, by = "state") |>
  left_join(perdiem, by = "st") |>
  mutate(perdiem_2024_m = coalesce(perdiem_2024_m, 0),
         perdiem_2018_m = coalesce(perdiem_2018_m, 0))

# Home spending relative to VA per diem, among states where FY2024 home
# spending is separately documented
home_ratio <- st |>
  filter(!is.na(homes_observed_m), perdiem_2024_m > 0) |>
  mutate(ratio = homes_observed_m / perdiem_2024_m)
ratio_median <- median(home_ratio$ratio)
message(sprintf("Home spending / VA per diem: median %.2f across %d states; per diem covers %.0f%% of their home costs in aggregate",
                ratio_median, nrow(home_ratio),
                100 * sum(home_ratio$perdiem_2024_m) / sum(home_ratio$homes_observed_m)))

st <- st |>
  mutate(
    homes_imputed_m  = if_else(homes_outside_budget, ratio_median * perdiem_2024_m, 0),
    gross_2024_m     = coalesce(total_collected_m, 0) +
                       coalesce(offbudget_homes_m, 0) +
                       homes_imputed_m +
                       coalesce(agency_placeholder_m, 0),
    net_2024_m       = pmax(0, gross_2024_m - perdiem_2024_m),
    imputed_share    = (homes_imputed_m + coalesce(agency_placeholder_m, 0)) / gross_2024_m
  )

# Matched-scope growth 2018 -> 2024 (collected totals, comparable-scope states)
matched <- st |> filter(scope_comparable_ivmf2018, !is.na(total_collected_m), ivmf_2018_m > 0)
growth_matched <- sum(matched$total_collected_m) / sum(matched$ivmf_2018_m)
message(sprintf("Matched-scope growth 2018-2024: %.3fx across %d states (CAGR %.1f%%)",
                growth_matched, nrow(matched), 100 * (growth_matched^(1/6) - 1)))

# ---- 4. State x year panel -----------------------------------------------------
by_state <- bind_rows(
  st |> transmute(state, st, year = 2018L,
                  gross_m = ivmf_2018_m, net_m = NA_real_, perdiem_m = perdiem_2018_m,
                  source_type = "IVMF dashboard (FY2018)",
                  scope_comparable_ivmf2018, confidence = NA_character_),
  st |> transmute(state, st, year = 2024L,
                  gross_m = gross_2024_m, net_m = net_2024_m, perdiem_m = perdiem_2024_m,
                  source_type = basis,
                  scope_comparable_ivmf2018, confidence)
) |>
  arrange(state, year)

# ---- 5. National series ($ billions) for combine_csvs.R ----------------------------
gross_2024 <- sum(st$gross_2024_m) / 1e3
net_2024   <- sum(st$net_2024_m)   / 1e3
pd_2024    <- sum(st$perdiem_2024_m) / 1e3
ivmf_2018  <- sum(st$ivmf_2018_m) / 1e3
backcast_2018 <- gross_2024 / growth_matched

# 2018: the IVMF 50-state sum, used as reported. It is gross (it includes VA
# per diem wherever homes run through the agency). USAspending's FFY2018 per
# diem ($0.78B) is incomplete -- VA's own budget put state-home per diem above
# $1.5B by FY2020 -- so instead of subtracting it, apply the FY2024
# net-to-gross share (i.e., assume per diem was the same share of state
# veterans spending in 2018 as in 2024).
net_share_2024 <- net_2024 / gross_2024
net_2018       <- ivmf_2018 * net_share_2024

national <- tibble(
  year                     = c(2018L, 2024L),
  state_budget_gross_b     = c(ivmf_2018, gross_2024),      # incl. VA per diem
  state_budget_net_b       = c(net_2018, net_2024),         # net of VA per diem
  va_perdiem_b             = c(ivmf_2018 - net_2018, pd_2024),
  va_perdiem_usaspending_b = c(sum(st$perdiem_2018_m) / 1e3, pd_2024),
  backcast_gross_b         = c(backcast_2018, NA_real_),    # robustness check only
  basis                    = c("IVMF FY2018 50-state sum as reported; net = gross x FY2024 net share",
                               "observed FY2024 (50 states) + off-budget homes + imputed homes + ME agency placeholder")
)

# ---- 6. Write --------------------------------------------------------------------
write_csv(by_state, file.path(out_dir, "state_budget_by_state.csv"))
write_csv(national, file.path(out_dir, "state_budget_national.csv"))

message(sprintf("FY2024 gross $%.3fB | net $%.3fB | per diem $%.3fB | 2018 IVMF gross $%.3fB, net $%.3fB | 2018-2024 net CAGR %.1f%% | (backcast check: 2018 gross $%.3fB)",
                gross_2024, net_2024, pd_2024, ivmf_2018, net_2018,
                100 * ((net_2024 / net_2018)^(1/6) - 1), backcast_2018))
