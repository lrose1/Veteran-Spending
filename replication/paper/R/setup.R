# =============================================================================
# setup.R -- builds every object used by paper.qmd.
#
# Sources R/analysis.R, then computes the inline numbers. All long-run growth
# statistics use FEDERAL spending (fed_real, per_vet_fed_real), because state
# spending is only observed from 2015/2018. The 2025 level, Figure 3 shares,
# non-VA share, and lifetime cost use the all-payer total including states.
#
# Sourced once, from the first inline expression in the YAML abstract (so the
# abstract can use computed numbers; knitr evaluates YAML inline code before
# any chunk runs). The setup chunk re-sources it only if that did not happen.
# =============================================================================
# Source the analysis script. This builds: fig1_nom, fig1_real, fig2_nom,
# fig2_real, fig3, fig4, fig5, fig6 and all the intermediate data frames
# (df, va_split, df_growth, breakdown_row, baseline_tbl, growth_tbl, fig6_grid).
if (!exists("DATA_PATH")) DATA_PATH <- "../data/combined.csv"
source("R/analysis.R", local = knitr::knit_global())

# Helpers for inline numbers
fmt_b <- function(x, d = 1) paste0("\\$", formatC(x, format = "f", digits = d, big.mark = ","), "B")
fmt_dol <- function(x)        paste0("\\$", formatC(x, format = "d",              big.mark = ","))
fmt_pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "\\%")

# HEADLINE_YEAR is used throughout the abstract and prose. It is the most
# recent year with all four spending streams reported (or interpolated, in
# the case of the state-side component). The figures (built in R/analysis.R)
# all run through this year as well, so the prose and figures are anchored
# to the same endpoint. Update this when a new "closed" fiscal year of data
# is added to combined.csv. If a future row contains only a budget-request
# value for the headline metrics, set HEADLINE_YEAR to the prior year so the
# prose doesn't promote a forecast to "actual"; breakdown_row (used by Fig 3)
# still picks the latest year with all components observed.
HEADLINE_YEAR <- 2025L

ref_year        <- HEADLINE_YEAR
ref_row_h       <- df %>% dplyr::filter(year == HEADLINE_YEAR)
ref_total_nom   <- ref_row_h %>% dplyr::pull(total_nom)
ref_total_real  <- ref_row_h %>% dplyr::pull(total_real)
ref_pervet_nom  <- ref_row_h %>% dplyr::pull(per_vet_nom)
ref_pervet_real <- ref_row_h %>% dplyr::pull(per_vet_real)
ref_vet_pop     <- ref_row_h %>% dplyr::pull(vet_pop)
ref_va_all      <- ref_row_h %>% dplyr::pull(va_all_b)
ref_vha         <- ref_row_h %>% dplyr::pull(total_vha)
ref_vba_cp      <- ref_row_h %>% dplyr::pull(vba_cp)
ref_dod_out     <- ref_row_h %>% dplyr::pull(dod_outlays_b)
ref_dod_hlth    <- ref_row_h %>% dplyr::pull(dod_health_b)
ref_state       <- ref_row_h %>% dplyr::pull(state_spending_b)
# Federal-only (VA + DoD) counterparts, used for long-run comparisons
ref_fed_nom         <- ref_row_h %>% dplyr::pull(fed_nom)
ref_fed_real        <- ref_row_h %>% dplyr::pull(fed_real)
ref_pervet_fed_real <- ref_row_h %>% dplyr::pull(per_vet_fed_real)
share_state         <- ref_state / ref_total_nom

# Real growth rates over selected windows -- FEDERAL spending (RR2)
real_g <- function(y0, y1) {
  v0 <- df %>% dplyr::filter(year == y0) %>% dplyr::pull(fed_real)
  v1 <- df %>% dplyr::filter(year == y1) %>% dplyr::pull(fed_real)
  (v1 / v0)^(1 / (y1 - y0)) - 1
}
g_1980 <- real_g(1980, HEADLINE_YEAR)
g_2000 <- real_g(2000, HEADLINE_YEAR)
g_2017 <- real_g(2017, HEADLINE_YEAR)

# Non-overlapping 20-year windows for the abstract's "X times" comparison.
# real_g_total gives cumulative real growth over a window; real_g (above)
# gives the annualized rate. We report both in the body so the abstract's
# claim is backed by printed numbers.
real_g_total <- function(y0, y1) {
  v0 <- df %>% dplyr::filter(year == y0) %>% dplyr::pull(fed_real)
  v1 <- df %>% dplyr::filter(year == y1) %>% dplyr::pull(fed_real)
  v1 / v0 - 1
}
g_8000_tot <- real_g_total(1980, 2000)   # cumulative real growth, 1980-2000
g_0020_tot <- real_g_total(2000, 2020)   # cumulative real growth, 2000-2020
g_8000_ann <- real_g(1980, 2000)         # annualized real growth, 1980-2000
g_0020_ann <- real_g(2000, 2020)         # annualized real growth, 2000-2020
ratio_2020 <- g_0020_tot / g_8000_tot    # cumulative growth ratio, 2000-2020 vs 1980-2000

# 25-year windows used in the abstract and Section 3.1 (RR2)
g_7500_tot <- real_g_total(1975, 2000)            # cumulative real growth, 1975-2000
g_0025_tot <- real_g_total(2000, HEADLINE_YEAR)   # cumulative real growth, 2000-HEADLINE_YEAR
g_7500_ann <- real_g(1975, 2000)                  # annualized real growth, 1975-2000
g_0025_ann <- real_g(2000, HEADLINE_YEAR)         # annualized real growth, 2000-HEADLINE_YEAR

# CBO 2018 high-scenario overshoot: actual real VA in HEADLINE_YEAR vs the
# level CBO's 2018 "high" path (3.8% real annual, anchored at actual 2017)
# would have implied. Self-updating with HEADLINE_YEAR.
va_real_2017 <- df %>%
  dplyr::filter(year == 2017L) %>%
  dplyr::mutate(v = va_all_b * cpi_factor) %>%
  dplyr::pull(v)
va_real_h <- df %>%
  dplyr::filter(year == HEADLINE_YEAR) %>%
  dplyr::mutate(v = va_all_b * cpi_factor) %>%
  dplyr::pull(v)
cbo_high_proj_h  <- va_real_2017 * (1 + 0.038)^(HEADLINE_YEAR - 2017L)
cbo_overshoot_h  <- va_real_h / cbo_high_proj_h - 1
va_growth_2017_h <- (va_real_h / va_real_2017)^(1 / (HEADLINE_YEAR - 2017L)) - 1

# Per-veteran real growth, 1980 to HEADLINE_YEAR, for the "Nx increase" claim
# (federal spending per veteran, RR2)
pv_1980 <- df %>% dplyr::filter(year == 1980L) %>% dplyr::pull(per_vet_fed_real)
# RR2: per-veteran comparison uses 1975, the start of the first 25-year window
pv_1975      <- df %>% dplyr::filter(year == 1975L) %>% dplyr::pull(per_vet_fed_real)
vet_pop_1975 <- df %>% dplyr::filter(year == 1975L) %>% dplyr::pull(vet_pop)
pv_ratio <- ref_pervet_fed_real / pv_1975
pv_word  <- dplyr::case_when(
  pv_ratio < 3.5 ~ "threefold",
  pv_ratio < 4.5 ~ "fourfold",
  pv_ratio < 5.5 ~ "fivefold",
  pv_ratio < 6.5 ~ "sixfold",
  pv_ratio < 7.5 ~ "sevenfold",
  TRUE           ~ paste0(round(pv_ratio), "-fold")
)

# Lifetime cost central estimate (fig 6 central scenario at r = 3%)
lifecost_central <- fig6_wide %>%
  dplyr::filter(abs(r - 0.03) < 1e-9) %>% dplyr::pull(Central) / 1000  # $M
lifecost_low <- fig6_wide %>%
  dplyr::filter(abs(r - 0.03) < 1e-9) %>% dplyr::pull(Low) / 1000
lifecost_high <- fig6_wide %>%
  dplyr::filter(abs(r - 0.03) < 1e-9) %>% dplyr::pull(High) / 1000

# ---- Numbers used in the abstract and highlights ------------------------------
num_word <- function(n) {
  w <- c("one","two","three","four","five","six","seven","eight","nine","ten",
         "eleven","twelve")
  ifelse(n >= 1 & n <= 12, w[pmax(1, pmin(12, n))], as.character(n))
}
# Cumulative real growth 2000-2020 relative to 1980-2000 (ratio_2020, above).
# Note: the ratio of annualized rates (g_0020_ann / g_8000_ann) is smaller.
abs_total_b     <- paste0("\\$", formatC(round(ref_total_nom), format = "d", big.mark = ","), " billion")
hl_total_b      <- paste0("\\$", formatC(round(ref_total_nom), format = "d", big.mark = ","), "B")
abs_pervet      <- fmt_dol(round(ref_pervet_nom, -2))
abs_growth_ratio <- num_word(round(ratio_2020))
abs_lifecost    <- paste0("\\$", formatC(lifecost_central, format = "f", digits = 1), " million")
hl_lifecost     <- paste0("\\$", formatC(lifecost_central, format = "f", digits = 1), "M")

# Share of DoD retiree health + state spending in the headline year
share_dodh_state <- (ref_dod_hlth + ref_state) / ref_total_nom

# State veterans agency anchor (latest observed compilation), $B nominal:
# gross all-funds, VA per diem subtracted, and net (used in the series)
st_anchor_row   <- readr::read_csv(DATA_PATH, show_col_types = FALSE) %>%
  dplyr::filter(!is.na(state_budget_gross)) %>%
  dplyr::slice_max(year, n = 1)
st_anchor_year  <- st_anchor_row$year
st_gross_2024   <- st_anchor_row$state_budget_gross
st_perdiem_2024 <- st_anchor_row$state_va_perdiem
st_net_2024     <- st_anchor_row$state_budget

# ---- Lifetime cost split and comparisons with veteran-only estimates ---------
# Active-duty vs. post-separation parts of the central estimate (r = 3%), $M
lifecost_active_c <- lifecost_split_tbl %>%
  dplyr::filter(scenario == "Central") %>% dplyr::pull(active_PV) / 1000
lifecost_vet_c    <- lifecost_split_tbl %>%
  dplyr::filter(scenario == "Central") %>% dplyr::pull(vet_PV) / 1000

# Share of the headline-year total outside VA (DoD retirement, DoD retiree
# health, state spending)
share_nonva <- 1 - ref_va_all / ref_total_nom

# Bilmes (2021): $2.2-2.5 trillion (FY2020 dollars), post-9/11 veterans,
# 2001-2050. Denominators: 4.59 million discharged 2001-2021 (p. 7) and
# 4.8 million projected through 2048 (p. 13, fn. 59). Converted to base-year
# dollars with the calendar-year 2020 CPI-U as a proxy for FY2020.
BILMES_TOTAL   <- c(2.2e12, 2.5e12)
BILMES_N_DISCH <- 4.59e6
BILMES_N_PROJ  <- 4.80e6
cpi_2020_factor <- cpi_u$cpi_factor[cpi_u$year == 2020]
bilmes_disch_fy20 <- BILMES_TOTAL / BILMES_N_DISCH / 1000   # $k, FY2020
bilmes_proj_fy20  <- BILMES_TOTAL / BILMES_N_PROJ  / 1000   # $k, FY2020
bilmes_base <- range(c(bilmes_disch_fy20, bilmes_proj_fy20)) * cpi_2020_factor

# Woodward (2026): $87.6 billion discounted VA cost for the 2026 entry
# cohort (p. 20); cohort of about 150,000 (p. 7) or 145,000 (p. 8)
WOODWARD_COHORT_PV <- 87.6e9
woodward_per_entrant <- WOODWARD_COHORT_PV / c(150000, 145000) / 1000  # $k

# Formatting: $k rounded to the nearest `to` thousand
fmt_k <- function(x, to = 5) paste0("\\$", formatC(round(x / to) * to, format = "d", big.mark = ","), "k")
fmt_k_range <- function(x, to = 5) paste0(fmt_k(min(x), to), "--", sub("^\\\\\\$", "", fmt_k(max(x), to)))

SETUP_EL_RR2_DONE <- TRUE
