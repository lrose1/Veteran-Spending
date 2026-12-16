# =============================================================================
# analysis_RR2.R -- second-round revision (EL68757, editor round 2).
# Copy of analysis.R with these changes (analysis.R itself is untouched):
#   * Section 5 adds a FEDERAL-only total (VA + DoD retirement + DoD retiree
#     health), fed_nom / fed_real, and federal per-veteran spending.
#   * make_dual_axis_plot() takes a `total_label` argument.
#   * Section 15 (end of file) builds the RR2 exhibits:
#       fig1_fed_2p  : Fig 1, federal spending only, 1962-2025
#       fig2_fed     : Fig 2, federal components only, 1962-2025
#       figA_state   : appendix figure, federal vs. federal + state, 2015-2025
#       tblA_state   : appendix table, growth with and without state spending
#   The headline 2025 level, Fig 3 and the lifetime-cost calculation still
#   use the all-payer total (total_nom), which includes state spending.
#   * Section 4: the pre-2008 VA health/benefits/other split now uses the OMB
#     function 700 shares in every year, applied to the CRS total. The earlier
#     "closest three-way sum" rule compared CBO's constant-2024-dollar totals
#     with nominal CRS totals and switched between OMB and GDX in 2002-2007.
# =============================================================================
# veteran_spending_figures.R
#
# Figures (each saved as its own plot object — no faceting):
#   fig1_nom  : dual-axis — total spending (left) + spending per veteran (right), NOMINAL
#   fig1_real : same, INFLATION-ADJUSTED (CPI-U, 2025 dollars)
#   fig1_real_2p : two-panel Fig 1 — fig1_real (top) + veteran population (bottom)
#   fig1_nom_2p  : nominal counterpart of fig1_real_2p
#   fig2_nom  : stacked area — VA health / VA benefits / VA other / DoD retirement /
#               DoD retiree health / state spending, NOMINAL
#   fig2_real : same, INFLATION-ADJUSTED (CPI-U, 2025 dollars)
#   fig3      : bar chart — spending breakdown for most recent complete year
#               (UNCHANGED — nominal, four top-level components)
#
# UNIT CONVENTIONS (this version of combined.csv):
#   All spending columns are already in billions of USD — no rescaling needed.
#
# SOURCE RULES:
#   - VA "all" spending (priority rule, used in Figs 1, 3, 4, 6):
#       "together" (VA budget-request data, total_va, 2008-2025) when
#       available, else CRS Report RS22897 (1940-2012). The "together"
#       series reflects actual VA spending from budget requests.
#   - VA health / benefits / other breakdown (Figs 2, 3, 5):
#       * 2008-2025: from "together" directly —
#           health   = total_vha
#           benefits = vba_cp
#           other    = total_va - total_vha - vba_cp
#         Bands sum to total_va, matching the priority-rule total.
#       * 1962-2007: OMB Historical Table 3.2 (function 700) shares in
#         every year -- health 703, benefits 701+702, other 704+705 --
#         applied to the priority-rule total (CRS) so the bands sum exactly
#         to it. (RR2; replaces a closest-source rule.)
#       * pre-1962: no breakdown source available — VA bands are NA.
#   - State spending (Fig 2, 3): combines state veterans agency budgets +
#       state property tax exemptions (both are state-side, non-federal money).
#       * State agency budgets, NET of VA state-home per diem (already in VA
#         outlays): anchors from combined.csv (built by
#         Code/state/clean_state_budgets.R) -- 2024 observed 50-state
#         compilation ($3.21B net) and 2018 IVMF sum ($2.40B net). Years
#         between: log-linear interpolation; 2025: extrapolated at the last
#         segment's rate. NA before 2018 (no comparable compilation).
#       * Property tax exemption: central estimate, 2015+.
#       * Treated as merged "State spending" component throughout.
#   - Veteran population        : VetPop2023 for 2000-2025, else Census (1962-1999).
# =============================================================================

# ── Switches ──────────────────────────────────────────────────────────────────
# Universal year range for all figures. Set to NA to use the full data range.
# Figure 3 picks the most recent complete year within this window.
YEAR_MIN <- 1962  # e.g. 1980
YEAR_MAX <- NA_integer_   # e.g. 2024

CPI_BASE_YEAR <- 2025   # inflation-adjusted dollars expressed in this year's prices

# ── Packages ──────────────────────────────────────────────────────────────────
needed <- c("ggplot2", "dplyr", "tidyr", "readr", "scales", "patchwork")
to_install <- needed[!sapply(needed, requireNamespace, quietly = TRUE)]
if (length(to_install) > 0) {
  install.packages(to_install, repos = "https://cloud.r-project.org")
}
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(scales)
library(patchwork)

# ── 0. Configuration ──────────────────────────────────────────────────────────
if (!exists("DATA_PATH")) {
  DATA_PATH <- "../data/combined.csv"   # default: run from paper/
}

# ── 1. CPI-U annual average index, 1940-2025 (1982-84 = 100) ─────────────────
# Source: U.S. Bureau of Labor Statistics, CPI-U, U.S. city average, all items,
# not seasonally adjusted. Values 1940-2024 are published annual averages.
# 2025 is the average of available monthly values; October 2025 was not
# published (2025 lapse in appropriations) and is imputed as the mean of the
# September and November 2025 indexes. Swap this table to use another index.
cpi_u <- tibble::tribble(
  ~year, ~cpi,
  1940,  14.0,  1941,  14.7,  1942,  16.3,  1943,  17.3,  1944,  17.6,
  1945,  18.0,  1946,  19.5,  1947,  22.3,  1948,  24.1,  1949,  23.8,
  1950,  24.1,  1951,  26.0,  1952,  26.5,  1953,  26.7,  1954,  26.9,
  1955,  26.8,  1956,  27.2,  1957,  28.1,  1958,  28.9,  1959,  29.1,
  1960,  29.6,  1961,  29.9,  1962,  30.2,  1963,  30.6,  1964,  31.0,
  1965,  31.5,  1966,  32.4,  1967,  33.4,  1968,  34.8,  1969,  36.7,
  1970,  38.8,  1971,  40.5,  1972,  41.8,  1973,  44.4,  1974,  49.3,
  1975,  53.8,  1976,  56.9,  1977,  60.6,  1978,  65.2,  1979,  72.6,
  1980,  82.4,  1981,  90.9,  1982,  96.5,  1983,  99.6,  1984, 103.9,
  1985, 107.6,  1986, 109.6,  1987, 113.6,  1988, 118.3,  1989, 124.0,
  1990, 130.7,  1991, 136.2,  1992, 140.3,  1993, 144.5,  1994, 148.2,
  1995, 152.4,  1996, 156.9,  1997, 160.5,  1998, 163.0,  1999, 166.6,
  2000, 172.2,  2001, 177.1,  2002, 179.9,  2003, 184.0,  2004, 188.9,
  2005, 195.3,  2006, 201.6,  2007, 207.342, 2008, 215.303, 2009, 214.537,
  2010, 218.056, 2011, 224.939, 2012, 229.594, 2013, 232.957, 2014, 236.736,
  2015, 237.017, 2016, 240.007, 2017, 245.120, 2018, 251.107, 2019, 255.657,
  2020, 258.811, 2021, 270.970, 2022, 292.655, 2023, 304.702, 2024, 313.689,
  2025, 322.153
)

cpi_base <- cpi_u$cpi[cpi_u$year == CPI_BASE_YEAR]
cpi_u <- cpi_u %>% mutate(cpi_factor = cpi_base / cpi)  # nominal * factor -> base-year $

# ── 2. Load & clean ───────────────────────────────────────────────────────────
df_raw <- read_csv(DATA_PATH, show_col_types = FALSE)
df_raw <- df_raw %>% filter(!is.na(year))

# The canonical build (Data/combined.csv from combine_csvs.R) carries a
# va_other column; this script recomputes va_other in the VA split (Section 4),
# so drop any incoming va_other to avoid a join name collision. any_of() makes
# this a no-op when the column is absent.
df_raw <- df_raw %>% dplyr::select(-dplyr::any_of("va_other"))

# ── 3. VA "all" spending: priority rule (Fig 1 & Fig 3) ──────────────────────
# Priority order: "together" (VA budget-request data) -> CRS Report RS22897.
# Rationale: the "together" series (total_va) reflects actual VA spending from
# budget requests and is the authoritative source for 2008-2025. CRS Report
# RS22897 provides historical coverage back to 1940 for the va_all aggregate.
# (CBO / GDX / OMB *component* series are still used by §4 for the pre-2008
# Figure 2 breakdown, but no other source contributes to the VA-total
# priority rule.)
df <- df_raw %>%
  mutate(
    va_all_TOG = total_va,                                # "together" budget data
    va_all_CRS = va_all_spending_CRS_Report_RS22897,
    dod_outlays_b = dod_outlays_billions,
    dod_health_b  = dod_retiree_health_spending,
    prop_tax_b    = prop_tax_exempt_central_b,
    # Veteran population: VA VetPop2023 for 2000-2025 (national estimates through
    # 2023, model projections for 2024-2025), U.S. Census for 1962-1999. VetPop's
    # 2000 level (26.7M) sits ~0.15M below Census 1999, so the source switch is
    # essentially seamless and requires no scaling. vet_pop_bls / vet_pop_census
    # are retained in the data for reference and robustness checks.
    vet_pop       = dplyr::coalesce(vet_pop_vetpop, vet_pop_census)
  ) %>%
  rowwise() %>%
  mutate(
    va_all_b = {
      if (!is.na(va_all_TOG)) {
        va_all_TOG
      } else if (!is.na(va_all_CRS)) {
        va_all_CRS
      } else {
        NA_real_
      }
    },
    va_all_source = {
      if (!is.na(va_all_TOG)) "Together (budget request)"
      else if (!is.na(va_all_CRS)) "CRS Report RS22897"
      else NA_character_
    }
  ) %>%
  ungroup()

# ── 4. VA health / benefits / other split (Fig 2) ────────────────────────────
# The VA total in Fig 2 must match the priority-rule total used in Fig 1
# (va_all_b: 'together' -> CRS). The breakdown comes from per-year source
# selection followed by proportional scaling:
#
#   * 2008-2025: "together" budget data has all three pieces directly —
#       va_health  = total_vha
#       va_benefit = vba_cp
#       va_other   = total_va - total_vha - vba_cp
#     These already sum to total_va, which equals the priority-rule total,
#     so no scaling is needed.
#
#   * pre-2008 (RR2): OMB function 700 shares in every year, scaled so the
#     bands sum exactly to the priority-rule total (CRS). Using one source
#     avoids composition changes from switching sources. CBO 59475 and GDX
#     are kept in the data for comparison (Supplement Figure S1); note that
#     CBO 59475 is reported in constant 2024 dollars (GDP price index).
#
#   * 1940-1961: no breakdown source is available (CBO begins 1980, OMB
#     1962, GDX 2002), so va_health / va_benefit / va_other are NA for
#     those years and the VA portion of Fig 2 is empty.
va_split <- df_raw %>%
  transmute(
    year,
    # "together" components
    TOG_total  = total_va,
    TOG_health = total_vha,
    TOG_benef  = vba_cp,
    # Priority-rule VA total (same definition as va_all_b in §3)
    va_all_priority = dplyr::coalesce(total_va, va_all_spending_CRS_Report_RS22897),
    # Alternative breakdown sources
    CBO_h = va_health_spending_CBO_59475_Data,
    CBO_b = va_benefit_spending_CBO_59475_Data,
    CBO_o = va_other_spending_CBO_59475_Data,
    GDX_h = va_health_spending_GDX,
    GDX_b = va_benefit_spending_GDX,
    GDX_o = va_other_spending_GDX,
    OMB_h = va_health_spending_OMB,
    OMB_b = va_benefit_spending_OMB,
    OMB_o = va_other_spending_OMB
  ) %>%
  rowwise() %>%
  mutate(
    # "together"-based split requires all three pieces present
    TOG_complete = all(!is.na(c(TOG_total, TOG_health, TOG_benef))),

    # Per-source 3-way totals (NA unless all three components present)
    CBO_t = if (all(!is.na(c(CBO_h, CBO_b, CBO_o)))) CBO_h + CBO_b + CBO_o else NA_real_,
    GDX_t = if (all(!is.na(c(GDX_h, GDX_b, GDX_o)))) GDX_h + GDX_b + GDX_o else NA_real_,
    OMB_t = if (all(!is.na(c(OMB_h, OMB_b, OMB_o)))) OMB_h + OMB_b + OMB_o else NA_real_,

    # RR2: VA budget data from 2008; OMB function 700 shares in every
    # earlier year (single source, scaled to the CRS total below)
    chosen_source = if (TOG_complete) {
      "TOG"
    } else if (is.na(va_all_priority) || is.na(OMB_t)) {
      NA_character_
    } else {
      "OMB"
    },

    # Raw chosen-source components
    src_h = dplyr::case_when(
      chosen_source == "TOG" ~ TOG_health,
      chosen_source == "CBO" ~ CBO_h,
      chosen_source == "GDX" ~ GDX_h,
      chosen_source == "OMB" ~ OMB_h,
      TRUE                   ~ NA_real_
    ),
    src_b = dplyr::case_when(
      chosen_source == "TOG" ~ TOG_benef,
      chosen_source == "CBO" ~ CBO_b,
      chosen_source == "GDX" ~ GDX_b,
      chosen_source == "OMB" ~ OMB_b,
      TRUE                   ~ NA_real_
    ),
    src_o = dplyr::case_when(
      chosen_source == "TOG" ~ TOG_total - TOG_health - TOG_benef,
      chosen_source == "CBO" ~ CBO_o,
      chosen_source == "GDX" ~ GDX_o,
      chosen_source == "OMB" ~ OMB_o,
      TRUE                   ~ NA_real_
    ),
    src_total = src_h + src_b + src_o,

    # Scale chosen-source components so they sum exactly to va_all_priority.
    # For 2008+ (chosen = TOG) src_total == TOG_total == va_all_priority, so
    # scale == 1 (no change). For pre-2008 the scale factor mixes the alternate
    # source's proportions with the priority-rule total.
    scale = if (!is.na(src_total) && src_total > 0 && !is.na(va_all_priority)) {
      va_all_priority / src_total
    } else {
      NA_real_
    },
    va_health  = src_h * scale,
    va_benefit = src_b * scale,
    va_other   = src_o * scale
  ) %>%
  ungroup() %>%
  select(year, va_health, va_benefit, va_other, va_split_source = chosen_source)

# ── 4.5. State spending: agency series (net of VA per diem) + property tax ──
# State veterans agency spending across all 50 states, NET of VA state-home per
# diem. Per diem is paid from VA's medical-care appropriation and is already in
# VA/VHA outlays, so gross state budgets would double count it. Anchors come
# from the state_budget column of combined.csv, built by
# Code/state/clean_state_budgets.R and Code/combine_csvs.R:
#   - 2024: observed FY2024 50-state compilation from state budget documents
#     (veterans agency + state veterans homes, all funds; excludes military
#     affairs, self-financing home-loan programs and property-tax
#     reimbursements) = $4.98B gross, less $1.77B VA per diem = $3.21B net.
#   - 2018: IVMF FY2018 dashboard 50-state sum as reported ($3.73B gross;
#     scope varies by state). Net = gross x the FY2024 net share (0.645) =
#     $2.40B. USAspending per diem for FFY2018 ($0.78B) is incomplete (VA
#     budget documents put per diem above $1.5B by FY2020), so it is not
#     subtracted directly. Implied 2018-2024 growth: 5.0%/yr.
# Years between anchors: log-linear (constant CAGR) interpolation. Years after
# the last anchor through STATE_LAST_YEAR: extrapolated at the last segment's
# rate. Years before the first anchor: NA (no comparable compilation).
#
# The merged "state spending" series = state agency (net) + property tax
# exemption (central estimate, 2015+, Data/national_estimate_by_year_v2.csv via
# combined.csv). Both are state-side, non-federal money and are folded into
# one component for the figures.
STATE_LAST_YEAR <- 2025

state_anchors <- df %>%
  dplyr::ungroup() %>%
  dplyr::filter(!is.na(state_budget)) %>%
  dplyr::distinct(year, state_budget) %>%
  dplyr::arrange(year)
stopifnot(nrow(state_anchors) >= 2)

interp_state <- function(yr) {
  a <- state_anchors
  out <- rep(NA_real_, length(yr))
  for (i in seq_along(yr)) {
    y <- yr[i]
    if (is.na(y) || y < min(a$year) || y > STATE_LAST_YEAR) next
    k <- max(which(a$year <= y))
    if (k == nrow(a)) k <- nrow(a) - 1           # extrapolate on last segment
    g <- (a$state_budget[k + 1] / a$state_budget[k])^(1 / (a$year[k + 1] - a$year[k]))
    out[i] <- a$state_budget[k] * g^(y - a$year[k])
  }
  out
}

df <- df %>%
  mutate(
    # Fill between/after anchor years (anchor years keep their values)
    state_budget = interp_state(year),
    # Merged state spending = state agency + property tax exemption.
    # Missing components contribute 0; if BOTH are NA the merged value is NA.
    state_spending_b = dplyr::case_when(
      is.na(state_budget) & is.na(prop_tax_b) ~ NA_real_,
      TRUE ~ if_else(is.na(state_budget), 0, state_budget) +
             if_else(is.na(prop_tax_b),   0, prop_tax_b)
    )
  )

# ── 5. Assemble nominal series, then add inflation-adjusted versions ─────────
df <- df %>%
  left_join(va_split, by = "year") %>%
  left_join(cpi_u,by = "year") %>%
  mutate(
    # Total spending = VA all + DoD retirement + DoD retiree health + state spending.
    # State spending bundles state veterans agency budgets and property tax
    # exemption (both state-side, non-federal). Components missing in a given
    # year contribute 0.
    total_nom = va_all_b +
                if_else(is.na(dod_outlays_b),    0, dod_outlays_b) +
                if_else(is.na(dod_health_b),     0, dod_health_b)  +
                if_else(is.na(state_spending_b), 0, state_spending_b),
    per_vet_nom = if_else(!is.na(vet_pop) & vet_pop > 0,
                          total_nom * 1e9 / vet_pop, NA_real_),

    # RR2: federal-only total (VA + DoD retirement + DoD retiree health).
    # This is the series used for all long-run (1962-2025) figures and growth
    # statistics; state spending is analysed separately for 2015-2025.
    fed_nom = va_all_b +
              if_else(is.na(dod_outlays_b), 0, dod_outlays_b) +
              if_else(is.na(dod_health_b),  0, dod_health_b),
    per_vet_fed_nom = if_else(!is.na(vet_pop) & vet_pop > 0,
                              fed_nom * 1e9 / vet_pop, NA_real_),

    # Inflation-adjusted (CPI-U, base-year dollars)
    total_real      = total_nom   * cpi_factor,
    per_vet_real    = per_vet_nom * cpi_factor,
    fed_real         = fed_nom         * cpi_factor,
    per_vet_fed_real = per_vet_fed_nom * cpi_factor,
    va_health_real  = va_health   * cpi_factor,
    va_benefit_real = va_benefit  * cpi_factor,
    va_other_real   = va_other    * cpi_factor,
    dod_outlays_real = dod_outlays_b * cpi_factor,
    dod_health_real  = dod_health_b  * cpi_factor,
    prop_tax_real    = prop_tax_b    * cpi_factor,
    state_budget_real    = state_budget    * cpi_factor,
    state_spending_real  = state_spending_b * cpi_factor
  )

# Apply universal year range, if set
if (!is.na(YEAR_MIN)) df <- df %>% filter(year >= YEAR_MIN)
if (!is.na(YEAR_MAX)) df <- df %>% filter(year <= YEAR_MAX)

# ── 6. Shared styling ─────────────────────────────────────────────────────────
col_total   <- "#185FA5"   # blue  — total spending
col_pervet  <- "#D85A30"   # coral — spending per veteran
col_pop     <- "#3F6F6A"   # muted teal — veteran population

comp_colors <- c(
  "VA health"          = "#003366",
  "VA benefits"        = "#1D6FB8",
  "VA other"           = "#7FB3DD",
  "DoD retirement"     = "#993C1D",
  "DoD retiree health" = "#D85A30",
  "State spending"     = "#5B7553"   # muted green — distinct from federal stack
)
comp_levels <- c("State spending", "DoD retiree health", "DoD retirement",
                 "VA other", "VA benefits", "VA health")  # stack bottom -> top

base_theme <- theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title         = element_text(face = "bold"),
    plot.caption       = element_text(color = "grey50", size = 9),
    legend.position    = "bottom",
    legend.key.size    = unit(0.5, "cm")
  )

# ── 7. Figures 1a / 1b — dual-axis: total spending + spending per veteran ────
# ggplot secondary axis: per-veteran is rescaled by `k` onto the total ($B)
# scale so both lines share one panel; the right axis undoes the transform.
make_dual_axis_plot <- function(data, total_col, pervet_col, title, subtitle,
                                total_label = "Total spending") {
  d <- data %>%
    select(year,
           total  = all_of(total_col),
           pervet = all_of(pervet_col)) %>%
    filter(!is.na(total))

  k <- max(d$total, na.rm = TRUE) /
       max(d$pervet, na.rm = TRUE)   # scale factor: pervet * k lands on total's range

  # Endpoint annotations for the most recent year
  endpoint <- d %>%
    slice_max(year, n = 1) %>%
    mutate(
      total_lab  = paste0("$", formatC(total, format = "d", big.mark = ","), "B"),
      pervet_lab = paste0("$", formatC(pervet / 1000, format = "f", digits = 1), "k")
    )

  ggplot(d, aes(x = year)) +
    geom_line(aes(y = total, color = total_label), linewidth = 1) +
    geom_line(aes(y = pervet * k, color = "Spending per veteran"),
              linewidth = 1, linetype = "dashed") +
    # Endpoint markers + labels (most recent year).
    # The two lines converge at the right endpoint because k is defined as
    # max(total)/max(pervet) and both series peak in the same year, so we
    # nudge labels vertically apart: total above the dot, per-vet below.
    geom_point(data = endpoint, aes(y = total),
               color = col_total, size = 2) +
    geom_point(data = endpoint, aes(y = pervet * k),
               color = col_pervet, size = 2) +
    geom_text(data = endpoint, aes(y = total, label = total_lab),
              color = col_total, hjust = 0, nudge_x = 0.6, vjust = -0.8,
              size = 3.3, fontface = "bold") +
    geom_text(data = endpoint, aes(y = pervet * k, label = pervet_lab),
              color = col_pervet, hjust = 0, nudge_x = 0.6, vjust = 1.8,
              size = 3.3, fontface = "bold") +
    scale_color_manual(
      values = setNames(c(col_total, col_pervet),
                        c(total_label, "Spending per veteran")),
      breaks = c(total_label, "Spending per veteran")
    ) +
    scale_y_continuous(
      name     = paste0(total_label, " ($B)"),
      labels   = label_dollar(suffix = "B", scale = 1),
      expand   = expansion(mult = c(0, 0.05)),
      sec.axis = sec_axis(~ . / k,
                          name   = "Spending per veteran ($)",
                          labels = label_dollar(scale = 1, big.mark = ","))
    ) +
    scale_x_continuous(breaks = seq(1940, 2030, 10),
                       expand = expansion(mult = c(0.02, 0.07))) +
    labs(title = title, subtitle = subtitle, x = NULL, color = NULL
         ) +
    base_theme +
    theme(
      axis.title.y.left  = element_text(color = col_total),
      axis.text.y.left   = element_text(color = col_total),
      axis.title.y.right = element_text(color = col_pervet),
      axis.text.y.right  = element_text(color = col_pervet)
    )
}

fig1_nom <- make_dual_axis_plot(
  df, "total_nom", "per_vet_nom",
  title    = "Spending on Veterans: Total and Per Veteran",
  subtitle = "Nominal dollars"
)
fig1_real <- make_dual_axis_plot(
  df, "total_real", "per_vet_real",
  title    = "Spending on Veterans: Total and Per Veteran",
  subtitle = paste0("Inflation-adjusted (CPI-U, ", CPI_BASE_YEAR, " dollars)")
)


# ── 7b. Figure 1 lower panel — veteran population by year ─────────────────────
# Reviewers asked that Figure 1 show the veteran population over time. We add a
# lower panel (bar chart) that shares the year axis with the spending panel, so
# the divergence between rising spending and a shrinking veteran population is
# visible within a single figure. Population is VetPop2023 (2000-2025), else Census
# (the same series used for the per-veteran calculation above).
make_pop_panel <- function(data) {
  dpop <- data %>%
    select(year, vet_pop) %>%
    filter(!is.na(vet_pop)) %>%
    mutate(pop_m = vet_pop / 1e6)

  pop_end <- dpop %>% slice_max(year, n = 1)

  ggplot(dpop, aes(year, pop_m)) +
    geom_col(fill = col_pop, width = 0.8) +
    geom_text(data = pop_end,
              aes(year, pop_m,
                  label = paste0(formatC(pop_m, format = "f", digits = 1), "M")),
              color = col_pop, vjust = -0.6, hjust = 0.7,
              size = 3.1, fontface = "bold") +
    scale_y_continuous(name   = "Veterans (millions)",
                       expand = expansion(mult = c(0, 0.12))) +
    scale_x_continuous(breaks = seq(1940, 2030, 10),
                       expand = expansion(mult = c(0.02, 0.13))) +
    labs(x = NULL) +
    base_theme +
    theme(axis.title.y = element_text(color = col_pop),
          axis.text.y  = element_text(color = col_pop))
}

fig1_pop <- make_pop_panel(df)

# Two-panel composites: spending (top) over population (bottom), shared x axis.
# The top panel drops its own x labels; the bottom panel carries the year axis.
# fig1_real / fig1_nom are left unchanged for the other paper variants; the
# revised paper (paper_EL_RR.qmd) prints fig1_real_2p.
.top_x  <- scale_x_continuous(breaks = seq(1940, 2030, 10),
                             expand = expansion(mult = c(0.02, 0.13)))
.strip_x <- theme(axis.text.x  = element_blank(),
                  axis.ticks.x = element_blank(),
                  plot.margin  = margin(5.5, 5.5, 2, 5.5))
.pop_bottom <- fig1_pop + theme(plot.margin = margin(2, 5.5, 5.5, 5.5))

fig1_real_2p <- (fig1_real + labs(x = NULL) + .top_x + .strip_x) / .pop_bottom +
  plot_layout(heights = c(2, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

fig1_nom_2p <- (fig1_nom + labs(x = NULL) + .top_x + .strip_x) / .pop_bottom +
  plot_layout(heights = c(2, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

print(fig1_nom)
print(fig1_real)

# ── 8. Figures 2a / 2b — stacked area with VA broken into health/benefits/other
make_area_plot <- function(data, cols, labels, title, subtitle) {
  d <- data %>%
    select(year, all_of(cols)) %>%
    rename_with(~ labels, all_of(cols)) %>%
    pivot_longer(-year, names_to = "component", values_to = "spending_b") %>%
    filter(!is.na(spending_b)) %>%
    mutate(component = factor(component, levels = comp_levels))

  # Endpoint labels at the midpoint of each band in the most recent year.
  # ggplot's geom_area(position = "stack") places factor level 1 at the TOP
  # of the stack, not the bottom — so we cumsum in DESCENDING factor order
  # (i.e., last level first) so the cumulative sum builds upward from the
  # actual visual bottom of the chart.
  endpoint <- d %>%
    filter(year == max(year)) %>%
    arrange(desc(component)) %>%
    mutate(
      cum_top    = cumsum(spending_b),
      cum_bottom = dplyr::lag(cum_top, default = 0),
      y_mid      = (cum_top + cum_bottom) / 2,
      label      = paste0("$", formatC(spending_b, format = "f", digits = 1), "B")
    )

  ggplot(d, aes(x = year, y = spending_b, fill = component)) +
    geom_area(alpha = 0.9, position = "stack") +
    geom_text(data = endpoint,
              aes(x = year, y = y_mid, label = label, color = component),
              hjust = 0, nudge_x = 0.5, size = 2.7, fontface = "bold",
              show.legend = FALSE, inherit.aes = FALSE) +
    scale_fill_manual(values = comp_colors,
                      breaks = rev(comp_levels),
                      guide  = guide_legend(reverse = TRUE)) +
    scale_color_manual(values = comp_colors, guide = "none") +
    scale_y_continuous(labels = label_dollar(suffix = "B", scale = 1),
                       expand = expansion(mult = c(0, 0.03))) +
    scale_x_continuous(breaks = seq(1940, 2030, 10),
                       expand = expansion(mult = c(0.01, 0.07))) +
    labs(title = title, subtitle = subtitle, x = NULL, y = "Billions of USD",
         fill = NULL,
         # caption = paste0(
         #   "VA components: 'together' (VA budget-request data) for 2008-2025. ",
         #   "Pre-2008: CBO/GDX/OMB source closest to the\n",
         #   "CRS total, scaled so bands sum to the priority-rule total. ",
         #   "DoD retiree health pre-2001 is CHAMPUS. State spending: state\n",
         #   "veterans agency budgets (interpolated 2018-2025) plus property tax exemption (2015+)."
         # )
         ) +
    base_theme
}

area_cols <- c("va_health", "va_benefit", "va_other",
               "dod_outlays_b", "dod_health_b", "state_spending_b")
area_cols_real <- c("va_health_real", "va_benefit_real", "va_other_real",
                    "dod_outlays_real", "dod_health_real", "state_spending_real")
area_labels <- c("VA health", "VA benefits", "VA other",
                 "DoD retirement", "DoD retiree health", "State spending")

fig2_nom <- make_area_plot(
  df, area_cols, area_labels,
  title    = "Spending on Veterans by Component",
  subtitle = "Nominal dollars"
)
fig2_real <- make_area_plot(
  df, area_cols_real, area_labels,
  title    = "Spending on Veterans by Component",
  subtitle = paste0("Inflation-adjusted (CPI-U, ", CPI_BASE_YEAR, " dollars)")
)

print(fig2_nom)
print(fig2_real)

# ── 9. Figure 3 — bar chart of breakdown, most recent complete year ──────────
# VA is broken into health / benefits / other from va_split (i.e. the same
# Figure 2 source rules: 'together' budget-request data for 2008-2025, else
# CBO/GDX/OMB). The "most recent complete year" is the latest year in df where
# all six components are non-NA — under the new rules this is 2025 (all VA
# pieces come from 'together' and all DoD/prop-tax inputs are populated).
breakdown_row <- df %>%
  filter(!is.na(va_health), !is.na(va_benefit), !is.na(va_other),
         !is.na(dod_outlays_b), !is.na(dod_health_b), !is.na(state_spending_b)) %>%
  slice_max(year, n = 1)

breakdown_year <- breakdown_row$year

df_breakdown <- tibble(
  component  = c("VA health", "VA benefits", "VA other",
                 "DoD retirement", "DoD retiree health", "State spending"),
  spending_b = c(breakdown_row$va_health, breakdown_row$va_benefit,
                 breakdown_row$va_other,
                 breakdown_row$dod_outlays_b, breakdown_row$dod_health_b,
                 breakdown_row$state_spending_b)
) %>%
  mutate(
    share     = spending_b / sum(spending_b),
    component = factor(component, levels = component[order(spending_b)]),
    label     = paste0("$", formatC(spending_b, format = "f", digits = 1),
                       "B  (", round(100 * share), "%)")
  )

breakdown_total <- sum(df_breakdown$spending_b)

fig3 <- ggplot(df_breakdown,
               aes(x = component, y = spending_b, fill = component)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_text(aes(label = label), hjust = -0.05, size = 3.6) +
  scale_fill_manual(values = comp_colors, guide = "none") +
  scale_y_continuous(labels = label_dollar(suffix = "B", scale = 1),
                     expand = expansion(mult = c(0, 0.20))) +
  coord_flip() +
  labs(
    title    = paste0("Veteran Spending Breakdown: ", breakdown_year),
    subtitle = paste0("Total: $", formatC(breakdown_total, format = "f", digits = 1), "B"),
    x = NULL, y = "Billions of USD",
    # caption = paste0(
    #   "VA components: 'together' (VA budget-request data) when available, ",
    #   "else CBO/GDX/OMB closest to CRS, scaled to match.\n",
    #   "State spending: state veterans agency budgets (interpolated) + property tax exemption."
    # )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    plot.title         = element_text(face = "bold"),
    plot.caption       = element_text(color = "grey50", size = 9)
  )

print(fig3)

# ── 10. Figure 4 — actual real VA vs. CBO projection vintages ────────────────
# Compares the paper's actual real VA series to two vintages of CBO projection:
#
#   - CBO (2007) baseline projection — approximated using CBO's own stated
#     baseline rules in the January 2007 Budget and Economic Outlook (Pub
#     2941). CBO 2007 stated that VHA discretionary appropriations were
#     assumed to grow ~3% per year; mandatory spending (disability and
#     pensions) typically grew faster (~5% nominal under baseline rules).
#     Combined weighted growth ≈ 4% nominal annually for 2007–2017.
#     The line is anchored at our ACTUAL 2007 VA value under the paper's
#     priority rule (CRS Report RS22897 for 2007, since 'together' budget
#     data starts in 2008) — not at the contemporaneous Function 700
#     estimate — so that the projection and actual lines start from the
#     same point and the comparison is about growth rules, not definitional
#     level.
#
#   - CBO (2018), Pub 54881, three scenarios anchored at our actual 2017
#     value under the priority rule ('together' total_va = $183.3B nominal):
#     baseline 1.6%, middle 2.6%, high 3.8% real annual.
#
# Bilmes (2008, 2021) lifetime cost projections are NOT plotted because
# they are cumulative multi-decade totals (not annual paths) and do not
# correspond to the y-axis scale. They are described in the caption.

proj_anchor_year <- 2017
proj_end_year    <- 2028
proj_rates <- c(`CBO 2018 baseline (1.6%)` = 0.016,
                `CBO 2018 middle (2.6%)`   = 0.026,
                `CBO 2018 high (3.8%)`     = 0.038)

# Actual real VA series (priority rule)
va_actual <- df %>%
  filter(!is.na(va_all_b), year >= 2005) %>%
  mutate(va_all_real = va_all_b * cpi_factor) %>%
  select(year, va_all_nom = va_all_b, va_all_real)

# CBO 2018 scenarios — anchored at actual 2017 value (real)
anchor_2017 <- va_actual %>% filter(year == proj_anchor_year) %>% pull(va_all_real)
cbo2018_df <- tidyr::expand_grid(
  scenario = names(proj_rates),
  year     = proj_anchor_year:proj_end_year
) %>%
  mutate(rate = proj_rates[scenario],
         va_all_real = anchor_2017 * (1 + rate) ^ (year - proj_anchor_year))

# CBO 2007 baseline — anchored at actual 2007 nominal value, grown at 4%
# nominal annually through 2017, then converted to real 2025 dollars using
# actual CPI in each year.
cbo2007_anchor_year <- 2007
cbo2007_end_year    <- 2017
cbo2007_g_nom       <- 0.04
cbo2007_anchor_nom  <- va_actual %>%
  filter(year == cbo2007_anchor_year) %>% pull(va_all_nom)

cbo2007_df <- tibble(
  scenario = "CBO 2007 baseline (approx.)",
  year     = cbo2007_anchor_year:cbo2007_end_year,
  va_all_nom = cbo2007_anchor_nom * (1 + cbo2007_g_nom) ^ (year - cbo2007_anchor_year)
) %>%
  left_join(cpi_u %>% select(year, cpi_factor), by = "year") %>%
  mutate(va_all_real = va_all_nom * cpi_factor) %>%
  select(scenario, year, va_all_real)

projections_df <- bind_rows(cbo2007_df, cbo2018_df) %>%
  mutate(scenario = factor(scenario, levels = c(
    "CBO 2007 baseline (approx.)",
    "CBO 2018 baseline (1.6%)",
    "CBO 2018 middle (2.6%)",
    "CBO 2018 high (3.8%)"
  )))

# Annualized actual real growth from 2017 to most recent VA observation
last_va_year <- max(va_actual$year)
last_va_real <- va_actual %>% filter(year == last_va_year) %>% pull(va_all_real)
n_yrs        <- last_va_year - proj_anchor_year
actual_g     <- (last_va_real / anchor_2017) ^ (1 / n_yrs) - 1

proj_colors <- c(
  "CBO 2007 baseline (approx.)" = "#5B7553",   # muted green
  "CBO 2018 baseline (1.6%)"    = "#993C1D",
  "CBO 2018 middle (2.6%)"      = "#D85A30",
  "CBO 2018 high (3.8%)"        = "#E0A98F"
)

fig4 <- ggplot() +
  geom_line(data = projections_df,
            aes(x = year, y = va_all_real, color = scenario),
            linewidth = 0.7, linetype = "dashed") +
  geom_line(data = va_actual,
            aes(x = year, y = va_all_real),
            color = "#185FA5", linewidth = 1.1) +
  geom_point(data = va_actual %>%
               filter(year %in% c(cbo2007_anchor_year, proj_anchor_year)),
             aes(x = year, y = va_all_real),
             color = "#185FA5", size = 2.2) +
  annotate("text",
           x = last_va_year, y = last_va_real,
           label = paste0(" Actual: ", round(actual_g * 100, 1),
                          "% real annual, ", proj_anchor_year, "-",
                          last_va_year),
           hjust = 1, vjust = -0.8, size = 3.2,
           color = "#185FA5", fontface = "bold") +
  scale_color_manual(values = proj_colors) +
  scale_y_continuous(labels = label_dollar(suffix = "B"),
                     expand = expansion(mult = c(0.02, 0.06))) +
  scale_x_continuous(breaks = seq(2005, 2030, 5)) +
  labs(
    title    = "Actual VA Spending vs. CBO Projection Vintages",
    subtitle = paste0("Real ", CPI_BASE_YEAR,
                      " dollars; projection lines anchored at actual values"),
    x = NULL, y = "Real VA spending (billions)",
    color = NULL,
    # caption = paste0(
    #   "Solid blue: actual real VA spending (priority rule \u2014 'together' budget-request data 2008-2025, CRS for pre-2008).\n",
    #   "CBO 2007 baseline: approximated from the Jan 2007 outlook's stated rules (~4% nominal annual,\n",
    #   "anchored at actual 2007). CBO 2018 scenarios from Publication 54881. Bilmes lifetime cost\n",
    #   "projections (Stiglitz-Bilmes 2008: ~$1.7T cumulative through ~2046; Bilmes 2021: $2.2-2.5T\n",
    #   "post-9/11 through 2050) are cumulative multi-decade totals and are not plotted."
    # )
  ) +
  base_theme +
  theme(legend.position = "right")

print(fig4)

# ── 11. Figure 5 — Stacked bar: contributions to real growth, 1980-present ───
# Year-over-year real growth in spending, decomposed into FIVE components:
#   VA health, VA benefits, VA other, DoD retirement, DoD retiree health.
# State spending (the merged state-agency + property-tax component used in
# Figs 1-3) is excluded here because it has limited time coverage (property
# tax from 2015, state agency interpolated only 2018-2025), which would
# either restrict the chart to recent years or create a spurious one-time
# contribution at the series start. Federal contributions are the focus.
#
# VA components follow the va_split rule (see §4): 'together' for 2008-2025,
# CBO/GDX/OMB-closest-to-CRS-scaled-to-match for 1962-2007. In every year the
# three VA bands sum to the priority-rule VA total, so growth contributions
# add up to growth in the priority-rule headline.
#
# The series shown is the sum of these five components — slightly less than
# the headline total (Figure 1) in years where state spending exists (the
# difference is small, ~1-2% of total in recent years).
growth_components <- c(
  va_health_real   = "VA health",
  va_benefit_real  = "VA benefits",
  va_other_real    = "VA other",
  dod_outlays_real = "DoD retirement",
  dod_health_real  = "DoD retiree health"
)

GROWTH_YEAR_MIN <- 1980   # configurable start year for Figure 5

df_growth <- df %>%
  select(year, all_of(names(growth_components))) %>%
  filter(year >= GROWTH_YEAR_MIN) %>%
  arrange(year) %>%
  # require all five components present in current and prior year
  mutate(
    all_present      = if_all(all_of(names(growth_components)), ~ !is.na(.)),
    prev_all_present = lag(all_present)
  ) %>%
  filter(all_present, prev_all_present) %>%
  mutate(
    prev_total = lag(va_health_real) + lag(va_benefit_real) + lag(va_other_real) +
                 lag(dod_outlays_real) + lag(dod_health_real),
    contrib_va_health   = (va_health_real   - lag(va_health_real))   / prev_total,
    contrib_va_benefit  = (va_benefit_real  - lag(va_benefit_real))  / prev_total,
    contrib_va_other    = (va_other_real    - lag(va_other_real))    / prev_total,
    contrib_dod_outlays = (dod_outlays_real - lag(dod_outlays_real)) / prev_total,
    contrib_dod_health  = (dod_health_real  - lag(dod_health_real))  / prev_total
  ) %>%
  filter(!is.na(prev_total)) %>%
  select(year, starts_with("contrib_"))

# Component palette and order, excluding state spending for this figure
growth_levels <- c("DoD retiree health", "DoD retirement",
                   "VA other", "VA benefits", "VA health")   # stack bottom -> top

df_growth_long <- df_growth %>%
  pivot_longer(-year, names_to = "component", values_to = "contribution") %>%
  mutate(
    component = recode(component,
      contrib_va_health   = "VA health",
      contrib_va_benefit  = "VA benefits",
      contrib_va_other    = "VA other",
      contrib_dod_outlays = "DoD retirement",
      contrib_dod_health  = "DoD retiree health"),
    component = factor(component, levels = growth_levels)
  )

# Total growth (sum of contributions), for annotation
df_total_growth <- df_growth_long %>%
  group_by(year) %>% summarise(g = sum(contribution), .groups = "drop")

# Periods for Figure 5 panels (R1.8): breaks at major legislative/policy changes
fig5_periods <- tibble::tribble(
  ~start, ~end, ~label,
  1981,   2000, "1981-2000",
  2001,   2009, "2001-09\nAgent Orange diabetes,\nTRICARE for Life",
  2010,   2017, "2010-17\nEnd of Operation\nIraqi Freedom,\nPost-9/11 GI Bill,\nChoice Act",
  2018,   2021, "2018-21\nMISSION Act,\nCOVID-19\npandemic",
  2022,   2025, "2022-25\nPACT Act"
)
fig5_period_of <- function(y) {
  factor(fig5_periods$label[findInterval(y, fig5_periods$start)],
         levels = fig5_periods$label)
}

df_growth_fig5 <- df_growth_long %>%
  filter(year >= min(fig5_periods$start)) %>%
  mutate(period = fig5_period_of(year))
df_total_fig5 <- df_total_growth %>%
  filter(year >= min(fig5_periods$start)) %>%
  mutate(period = fig5_period_of(year))

fig5 <- ggplot(df_growth_fig5,
               aes(x = year, y = contribution, fill = component)) +
  geom_col(width = 0.85) +
  geom_hline(yintercept = 0, linewidth = 0.3, color = "grey40") +
  geom_point(data = df_total_fig5, aes(x = year, y = g),
             inherit.aes = FALSE, color = "black", size = 1.1) +
  facet_grid(. ~ period, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = comp_colors, breaks = rev(growth_levels),
                    guide = guide_legend(reverse = TRUE)) +
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  scale_x_continuous(breaks = function(l) seq(ceiling(l[1] / 5) * 5, l[2], 5)) +
  labs(
    title    = "Contributions to Real Growth in Spending on Veterans",
    subtitle = paste0("Year-over-year real growth (", CPI_BASE_YEAR,
                      " dollars), decomposed by component"),
    x = NULL, y = "Contribution to real growth rate",
    fill = NULL,
    # caption = paste0(
    #   "Black dots: total real growth rate of the five-component series. ",
    #   "Bars: component contributions (sum to the total).\n",
    #   "VA components scaled so bands sum to the priority-rule total ",
    #   "('together' for 2008-2025, CBO/GDX/OMB-closest-to-CRS scaled for pre-2008).\n",
    #   "State spending excluded (federal-only chart; state series has ",
    #   "limited time coverage). Its contribution is small (under 2% of total)."
    # )
  ) +
  base_theme +
  theme(legend.position = "bottom",
        strip.text = element_text(size = 7.5, lineheight = 0.9, vjust = 0),
        panel.spacing.x = unit(0.5, "lines"))

print(fig5)

# ── 12. Key growth numbers — printed for the manuscript ──────────────────────
# CBO-on-CBO apples-to-apples (uses CBO's own series, which the CBO 2018 baseline
# was projecting forward from a CBO vintage). Latest CBO observation is 2023.
cbo_series <- df_raw %>%
  transmute(year, cbo = va_all_spending_CBO_59475_Data) %>%
  filter(!is.na(cbo)) %>%
  left_join(cpi_u %>% select(year, cpi_factor), by = "year") %>%
  mutate(cbo_real = cbo * cpi_factor)

cbo_2017 <- cbo_series %>% filter(year == 2017) %>% pull(cbo_real)
cbo_last <- cbo_series %>% filter(year == max(year)) %>% pull(cbo_real)
cbo_last_year <- max(cbo_series$year)
cbo_g_2017_last <- (cbo_last / cbo_2017) ^ (1 / (cbo_last_year - 2017)) - 1

# ──────────────────────────────────────────────────────────────────────────────
# 13. Lifetime taxpayer cost per new military recruit
#
# Computes the present value, at recruitment, of taxpayer costs incurred over
# a recruit's military career and subsequent life as a veteran. Two stylized
# career pathways are weighted to produce an expected lifetime cost:
#
#   - "Non-retirement" pathway (82% of recruits): 5 years active, then veteran
#     for ~55 years (enlisted at ~18, separates at ~23, life expectancy ~78).
#   - "Retirement" pathway (18%): 20 years active, then veteran for ~36 years
#     (commissioned at ~22, retires at ~42, life expectancy ~78).
#
# The 82/18 split is the enlisted/officer composition of the U.S. Armed
# Forces (CRS, "Defense Primer: Military Enlisted Personnel," IF10684) and
# is used here as a proxy for the non-retirement/retirement split, on the
# stylized assumption that enlisted leave before 20 years and officers stay
# to retirement. A more accurate calculation would use the actual 20-year
# retention share, which is closer to 15-17%.
#
# Per-veteran annual cost is computed from the data using a reference year
# (2025 by default; under the priority rule, all four spending components
# are available for every year 2008-2025, so this can be set to any year
# in that window).
#
# Active-duty annual costs: CBO (2024 update), Atlas of Military Compensation
# (Publication 60886). Total compensation from the Atlas is $115k enlisted /
# $184k officer; the deferred-compensation portion (accrued retirement and
# retiree health: $23.4k enlisted, $36.7k officer) is subtracted to avoid
# double-counting against the veteran stream, which already contains DoD
# retirement outlays and retiree health spending.
#   Enlisted active-duty cost (excl. deferred): $115.0k - $23.4k = $91.6k
#   Officer active-duty cost  (excl. deferred): $184.0k - $36.7k = $147.3k
#
# What is NOT included: training/recruitment one-time costs (assumed implicit
# in other servicemembers' costs); cohort-specific disability rates; future
# growth in real active-duty compensation (assumed flat).
# ──────────────────────────────────────────────────────────────────────────────

RECRUIT_REF_YEAR <- 2025L     # year used to anchor per-vet annual cost

# Pathway parameters; C_a excludes deferred compensation
PATHWAY_NONRET <- list(label = "Non-retirement (82%)",
                       share = 0.82, T_a = 5,  T_v = 55, C_a = 91.6)
PATHWAY_RETIRE <- list(label = "Retirement (18%)",
                       share = 0.18, T_a = 20, T_v = 36, C_a = 147.3)

# Per-veteran annual cost in 2025$, computed from the assembled series
ref_row <- df %>%
  filter(year == RECRUIT_REF_YEAR) %>%
  mutate(total_nom = va_all_b +
                    if_else(is.na(dod_outlays_b),    0, dod_outlays_b) +
                    if_else(is.na(dod_health_b),     0, dod_health_b)  +
                    if_else(is.na(state_spending_b), 0, state_spending_b),
         total_real = total_nom * cpi_factor)
per_vet_k <- (ref_row$total_real * 1e9) / ref_row$vet_pop / 1000   # $k per vet

# Present-value function. Active stream runs years 1..T_a. Veteran stream runs
# years T_a+1..T_a+T_v with real per-vet cost growing at rate g per year.
pv_lifetime <- function(C_a, T_a, C_v, T_v, r, g = 0) {
  pv_active <- if (r == 0) C_a * T_a else C_a * (1 - (1 + r)^(-T_a)) / r
  pv_vet <- if (abs(r - g) < 1e-9) {
    C_v * T_v / (1 + r)^T_a
  } else {
    C_v * (1 + r)^(-T_a) * (1 + g) *
      (1 - ((1 + g) / (1 + r))^T_v) / (r - g)
  }
  pv_active + pv_vet
}

expected_pv <- function(r, g = 0) {
  pe <- pv_lifetime(PATHWAY_NONRET$C_a, PATHWAY_NONRET$T_a,
                    per_vet_k, PATHWAY_NONRET$T_v, r, g)
  po <- pv_lifetime(PATHWAY_RETIRE$C_a, PATHWAY_RETIRE$T_a,
                    per_vet_k, PATHWAY_RETIRE$T_v, r, g)
  list(enlisted = pe, officer = po,
       expected = PATHWAY_NONRET$share * pe + PATHWAY_RETIRE$share * po)
}

# Baseline table: vary discount rate, g=0
baseline_tbl <- tibble(r = c(0.02, 0.03, 0.05, 0.07)) %>%
  rowwise() %>%
  mutate(pv = list(expected_pv(r, 0))) %>%
  mutate(enlisted_PV = pv$enlisted, officer_PV = pv$officer,
         expected_PV = pv$expected) %>%
  ungroup() %>% select(-pv)

# Growth sensitivity at r=3%
growth_tbl <- tibble(g = c(0, 0.005, 0.01, 0.015, 0.02, 0.025, 0.035)) %>%
  rowwise() %>%
  mutate(pv = list(expected_pv(0.03, g))) %>%
  mutate(enlisted_PV = pv$enlisted, officer_PV = pv$officer,
         expected_PV = pv$expected) %>%
  ungroup() %>% select(-pv)

# ── 14. Figure 6 — Lifetime cost: central case with low / high bounds ───────
# Three real per-vet growth scenarios:
#   - Low      : 0%   (flat real per-vet cost, conservative)
#   - Central  : 1.5% (moderate continuation of post-2010 trend, partial mean-reversion)
#   - High     : 3.5% (observed post-2010 trend continued unchanged)
GROW_LOW     <- 0.000
GROW_CENTRAL <- 0.015
GROW_HIGH    <- 0.035

fig6_grid <- tidyr::expand_grid(
  r = seq(0.02, 0.07, by = 0.0025),
  scenario = c("Low", "Central", "High")
) %>%
  mutate(g = dplyr::case_when(
    scenario == "Low"     ~ GROW_LOW,
    scenario == "Central" ~ GROW_CENTRAL,
    scenario == "High"    ~ GROW_HIGH
  )) %>%
  rowwise() %>%
  mutate(pv = list(expected_pv(r, g)),
         expected_PV = pv$expected) %>%
  ungroup() %>% select(-pv)

fig6_wide <- fig6_grid %>%
  select(r, scenario, expected_PV) %>%
  tidyr::pivot_wider(names_from = scenario, values_from = expected_PV)

# Central reference point (r = 3%, central growth) for annotation
ref_central <- fig6_wide %>% filter(abs(r - 0.03) < 1e-9) %>% pull(Central)

# ── 14b. Split of lifetime cost: active duty vs. after separation ───────────
# Same pathways and PV formula as pv_lifetime(), separated into the active-duty
# stream (years 1..T_a) and the veteran stream (years T_a+1..T_a+T_v). The
# active part is pv_lifetime() with C_v = 0, so the two parts sum exactly to
# expected_pv(). The veteran part is the figure comparable to veteran-only
# estimates (Bilmes 2021; Woodward 2026); see also Reviewer 2, comment 4.
pv_split <- function(C_a, T_a, C_v, T_v, r, g = 0) {
  total  <- pv_lifetime(C_a, T_a, C_v, T_v, r, g)
  active <- pv_lifetime(C_a, T_a, 0,   T_v, r, g)
  c(active = active, vet = total - active)
}

expected_pv_split <- function(r, g = 0) {
  pe <- pv_split(PATHWAY_NONRET$C_a, PATHWAY_NONRET$T_a,
                 per_vet_k, PATHWAY_NONRET$T_v, r, g)
  po <- pv_split(PATHWAY_RETIRE$C_a, PATHWAY_RETIRE$T_a,
                 per_vet_k, PATHWAY_RETIRE$T_v, r, g)
  PATHWAY_NONRET$share * pe + PATHWAY_RETIRE$share * po
}

# Split at r = 3% for each growth scenario ($k, 2025 dollars)
lifecost_split_tbl <- tibble(
  scenario = c("Low", "Central", "High"),
  g        = c(GROW_LOW, GROW_CENTRAL, GROW_HIGH)
) %>%
  rowwise() %>%
  mutate(s         = list(expected_pv_split(0.03, g)),
         active_PV = s[["active"]],
         vet_PV    = s[["vet"]],
         total_PV  = active_PV + vet_PV) %>%
  ungroup() %>%
  select(-s)

# Check: the parts add back to the Figure 6 central value
stopifnot(isTRUE(all.equal(
  lifecost_split_tbl$total_PV[lifecost_split_tbl$scenario == "Central"],
  ref_central)))

fig6 <- ggplot(fig6_wide, aes(x = r)) +
  geom_ribbon(aes(ymin = Low / 1000, ymax = High / 1000),
              fill = "#185FA5", alpha = 0.18) +
  geom_line(aes(y = Low / 1000),
            color = "#185FA5", linetype = "dashed", linewidth = 0.6) +
  geom_line(aes(y = High / 1000),
            color = "#185FA5", linetype = "dashed", linewidth = 0.6) +
  geom_line(aes(y = Central / 1000),
            color = "#185FA5", linewidth = 1.4) +
  geom_point(data = tibble(r = 0.03, y = ref_central / 1000),
             aes(x = r, y = y), inherit.aes = FALSE,
             color = "#185FA5", size = 2.6) +
  annotate("text", x = 0.03, y = ref_central / 1000,
           label = paste0("  Central: $", formatC(ref_central / 1000, format = "f", digits = 2), "M"),
           hjust = 0, vjust = -0.6, size = 3.3,
           color = "#185FA5", fontface = "bold") +
  # Light text labels for each scenario at the right edge
  annotate("text", x = 0.07, y = fig6_wide %>% filter(abs(r - 0.07) < 1e-9) %>% pull(High) / 1000,
           label = " High (g=3.5%)", hjust = 0, size = 3, color = "#185FA5") +
  annotate("text", x = 0.07, y = fig6_wide %>% filter(abs(r - 0.07) < 1e-9) %>% pull(Central) / 1000,
           label = " Central (g=1.5%)", hjust = 0, size = 3, color = "#185FA5", fontface = "bold") +
  annotate("text", x = 0.07, y = fig6_wide %>% filter(abs(r - 0.07) < 1e-9) %>% pull(Low) / 1000,
           label = " Low (g=0%)", hjust = 0, size = 3, color = "#185FA5") +
  scale_x_continuous(labels = label_percent(accuracy = 1),
                     breaks = c(0.02, 0.03, 0.05, 0.07),
                     expand = expansion(mult = c(0.02, 0.15))) +
  scale_y_continuous(labels = function(x) paste0("$", formatC(x, format = "f", digits = 2), "M"),
                     expand = expansion(mult = c(0.02, 0.06))) +
  labs(
    title    = "Lifetime Taxpayer Cost per New Service Member",
    subtitle = "Central estimate with low / high bounds across real per-veteran cost growth",
    x        = "Real discount rate",
    y        = "Expected PV per service member (2025$, millions)",
    # caption  = paste0(
    #   "Weighted expectation across 82% non-retirement (5 yr active) and 18% retirement (20 yr active) ",
    #   "pathways.\nPer-vet annual cost: $", formatC(per_vet_k, format = "f", digits = 1),
    #   "k in 2025$ (anchored at ", RECRUIT_REF_YEAR,
    #   "). Active-duty costs net of deferred compensation:\n$91.6k enlisted, $147.3k officer ",
    #   "(CBO 2024 Atlas of Military Compensation). Training and recruitment excluded."
    # )
  ) +
  base_theme +
  theme(legend.position = "none")

print(fig6)

# ── Done ──────────────────────────────────────────────────────────────────────
# Figures built: fig1_nom, fig1_real, fig1_real_2p, fig1_nom_2p, fig1_pop,
#                fig2_nom, fig2_real, fig3, fig4, fig5, fig6
# To save, e.g.:
#   ggsave('fig1_nominal.png',          fig1_nom,  width = 10, height = 6, dpi = 300)
#   ggsave('fig1_real.png',             fig1_real, width = 10, height = 6, dpi = 300)
#   ggsave('fig2_nominal.png',          fig2_nom,  width = 10, height = 6, dpi = 300)
#   ggsave('fig2_real.png',             fig2_real, width = 10, height = 6, dpi = 300)
#   ggsave('fig3_breakdown.png',        fig3,      width = 10, height = 6, dpi = 300)
#   ggsave('fig4_cbo_projection.png',   fig4,      width = 10, height = 6, dpi = 300)
#   ggsave('fig5_growth_contribs.png',  fig5,      width = 10, height = 6, dpi = 300)
#   ggsave('fig6_lifetime_cost.png',    fig6,      width = 10, height = 6, dpi = 300)

# ──────────────────────────────────────────────────────────────────────────────
# 15. RR2 exhibits: federal-only long-run series; state spending separately
#
# The editor (round 2) asked that the long-run analysis rest on federal
# spending alone, because state veterans agency spending is only observed
# from 2018 (and interpolated/extrapolated between anchors) and property tax
# exemptions are only estimated from 2015. Figures 1 and 2 and every growth
# statistic in the text therefore use fed_real. State spending enters the
# 2025 breakdown (Fig 3) and is compared with the federal series in the
# appendix (Fig A1, Table A1).
# ──────────────────────────────────────────────────────────────────────────────

# Fig 1, federal only
fig1_fed_real <- make_dual_axis_plot(
  df, "fed_real", "per_vet_fed_real",
  title       = "Federal Spending on Veterans: Total and Per Veteran",
  subtitle    = paste0("Inflation-adjusted (CPI-U, ", CPI_BASE_YEAR, " dollars)"),
  total_label = "Federal spending"
)
fig1_fed_2p <- (fig1_fed_real + labs(x = NULL) + .top_x + .strip_x) / .pop_bottom +
  plot_layout(heights = c(2, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

# Fig 2, federal components only
fig2_fed <- make_area_plot(
  df, area_cols_real[1:5], area_labels[1:5],
  title    = "Federal Spending on Veterans by Component",
  subtitle = paste0("Inflation-adjusted (CPI-U, ", CPI_BASE_YEAR, " dollars)")
)

# ── Appendix: federal vs. federal + state, 2015-2025 ─────────────────────────
STATE_FIRST_YEAR  <- 2015L   # first year of the property tax estimate
AGENCY_FIRST_YEAR <- 2018L   # first observed state veterans agency compilation

df_state <- df %>%
  filter(year >= STATE_FIRST_YEAR, year <= STATE_LAST_YEAR) %>%
  transmute(
    year,
    fed_real,
    agency_real  = if_else(is.na(state_budget), 0, state_budget) * cpi_factor,
    proptax_real = if_else(is.na(prop_tax_b),   0, prop_tax_b)   * cpi_factor,
    state_real   = agency_real + proptax_real,
    all_real     = fed_real + state_real,
    state_share  = state_real / all_real,
    vet_pop,
    pv_fed_real  = fed_real * 1e9 / vet_pop,
    pv_all_real  = all_real * 1e9 / vet_pop
  ) %>%
  arrange(year) %>%
  mutate(
    g_fed = fed_real / lag(fed_real) - 1,
    g_all = all_real / lag(all_real) - 1
  )

# Panel (a): levels, stacked federal / state agency / property tax
figA_levels_d <- df_state %>%
  select(year,
         `Federal (VA + DoD)`      = fed_real,
         `State veterans agencies` = agency_real,
         `Property tax exemptions` = proptax_real) %>%
  pivot_longer(-year, names_to = "component", values_to = "b") %>%
  mutate(component = factor(component,
                            levels = c("Property tax exemptions",
                                       "State veterans agencies",
                                       "Federal (VA + DoD)")))
stateA_cols <- c("Federal (VA + DoD)"      = "#185FA5",
                 "State veterans agencies" = "#5B7553",
                 "Property tax exemptions" = "#A9C29A")

figA_levels <- ggplot(figA_levels_d, aes(year, b, fill = component)) +
  geom_col(width = 0.8) +
  # State share of the federal + state total, printed above each bar
  geom_text(data = df_state,
            aes(x = year, y = all_real,
                label = paste0(formatC(100 * state_share, format = "f", digits = 1), "%")),
            inherit.aes = FALSE, vjust = -0.5, size = 2.6, color = "#5B7553") +
  scale_fill_manual(values = stateA_cols,
                    breaks = rev(levels(figA_levels_d$component))) +
  scale_y_continuous(labels = label_dollar(suffix = "B", scale = 1),
                     expand = expansion(mult = c(0, 0.09))) +
  scale_x_continuous(breaks = seq(STATE_FIRST_YEAR, STATE_LAST_YEAR, 2)) +
  labs(title = "Spending by payer",
       subtitle = paste0("Billions of ", CPI_BASE_YEAR, " dollars; label = state share"),
       x = NULL, y = NULL, fill = NULL) +
  base_theme

# Panel (b): year-over-year real growth with and without state spending.
# The 2018 observation is flagged: it is the first year state agency
# spending enters, so the federal + state growth rate in 2018 reflects the
# change in coverage, not a change in spending.
figA_growth_d <- df_state %>%
  filter(!is.na(g_fed)) %>%
  select(year, `Federal only` = g_fed, `Federal + state` = g_all) %>%
  pivot_longer(-year, names_to = "series", values_to = "g") %>%
  mutate(series = factor(series, levels = c("Federal only", "Federal + state")),
         coverage_break = year == AGENCY_FIRST_YEAR & series == "Federal + state")

figA_growth <- ggplot(figA_growth_d, aes(year, g, color = series)) +
  geom_hline(yintercept = 0, linewidth = 0.3, color = "grey40") +
  geom_line(linewidth = 0.9) +
  geom_point(aes(shape = coverage_break), size = 2.2, show.legend = FALSE) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1)) +
  scale_color_manual(values = c("Federal only" = "#185FA5",
                                "Federal + state" = "#5B7553")) +
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  scale_x_continuous(breaks = seq(STATE_FIRST_YEAR + 1, STATE_LAST_YEAR, 2)) +
  labs(title = "Year-over-year real growth",
       subtitle = "Open circle: first year with state agencies",
       x = NULL, y = NULL, color = NULL) +
  base_theme

figA_state <- figA_levels + figA_growth +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

# Table A1: annualized real growth, with and without state spending, over
# windows where the state components are consistently defined.
ann_g <- function(col, y0, y1) {
  v0 <- df_state[[col]][df_state$year == y0]
  v1 <- df_state[[col]][df_state$year == y1]
  (v1 / v0)^(1 / (y1 - y0)) - 1
}
tblA_windows <- tibble::tribble(
  ~y0,  ~y1,
  2018, STATE_LAST_YEAR,
  2018, 2021,
  2021, STATE_LAST_YEAR
)
tblA_state <- tblA_windows %>%
  rowwise() %>%
  mutate(
    window     = paste0(y0, "--", y1),
    fed        = ann_g("fed_real",    y0, y1),
    all        = ann_g("all_real",    y0, y1),
    pv_fed     = ann_g("pv_fed_real", y0, y1),
    pv_all     = ann_g("pv_all_real", y0, y1)
  ) %>%
  ungroup()

# Summary numbers for the text
state_share_min  <- min(df_state$state_share[df_state$year >= AGENCY_FIRST_YEAR])
state_share_max  <- max(df_state$state_share[df_state$year >= AGENCY_FIRST_YEAR])
state_share_last <- df_state$state_share[df_state$year == STATE_LAST_YEAR]
g_cor_state      <- with(df_state %>% filter(year > AGENCY_FIRST_YEAR),
                         cor(g_fed, g_all))
g_maxdiff_state  <- with(df_state %>% filter(year > AGENCY_FIRST_YEAR),
                         max(abs(g_all - g_fed)))

# Caption for the appendix figure (kept here to avoid YAML quoting issues)
figA_cap <- paste0("Federal and state spending on veterans, 2015--", STATE_LAST_YEAR, " (", CPI_BASE_YEAR, " dollars, CPI-U). Panel (a): real spending by payer; labels give state spending as a share of federal plus state spending. Panel (b): year-over-year real growth in federal spending alone and in federal plus state spending. State veterans agency spending is first observed in ", AGENCY_FIRST_YEAR, ", so the ", AGENCY_FIRST_YEAR, " growth rate of the federal plus state series (open circle) reflects the change in coverage. Property tax exemptions are included from 2015.")
