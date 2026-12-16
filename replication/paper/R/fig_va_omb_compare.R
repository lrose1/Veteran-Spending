# =============================================================================
# fig_va_omb_compare.R -- Supplement Figure S1
#
# Compares the VA series used in the analysis with other sources.
#   Panel (a): real VA spending, analysis sample vs. OMB function 700 outlays.
#   Panel (b): VA health spending as a share of VA spending, analysis sample
#              vs. OMB, CBO, and VA GDX.
# The dashed line marks 2008, when the analysis switches from the CRS total
# (with OMB shares) to the VA budget submissions.
#
# Uses df from analysis.R, which is sourced first if it has not been run
# (checked with cpi_u, since "df" is also the name of a base R function).
# Builds: fig_va_omb
# =============================================================================

if (!exists("cpi_u")) source(ANALYSIS_PATH)

# ---- Panel (a): real VA spending, billions of 2025 dollars -------------------
panel_a_data <- df %>%
  filter(year >= 1962) %>%
  transmute(year,
            `Analysis sample`       = va_all_b * cpi_factor,
            `OMB Historical Tables` = va_all_spending_OMB * cpi_factor) %>%
  pivot_longer(-year, names_to = "series", values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(series = factor(series, levels = c("Analysis sample",
                                            "OMB Historical Tables")))

# ---- Panel (b): VA health spending as a share of VA spending -----------------
panel_b_data <- df %>%
  filter(year >= 1962) %>%
  transmute(year,
            `Analysis sample` = va_health / va_all_b,
            `OMB Historical Tables` = va_health_spending_OMB /
              (va_health_spending_OMB + va_benefit_spending_OMB +
                 va_other_spending_OMB),
            `CBO Publication 59475` = va_health_spending_CBO_59475_Data /
              (va_health_spending_CBO_59475_Data + va_benefit_spending_CBO_59475_Data +
                 va_other_spending_CBO_59475_Data),
            `VA GDX` = va_health_spending_GDX /
              (va_health_spending_GDX + va_benefit_spending_GDX +
                 va_other_spending_GDX)) %>%
  pivot_longer(-year, names_to = "series", values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(series = factor(series, levels = c("Analysis sample",
                                            "OMB Historical Tables",
                                            "CBO Publication 59475",
                                            "VA GDX")))

# ---- Shared styling ----------------------------------------------------------
# OMB is dashed so it stays visible where it overlaps the analysis sample
# (before 2008 the analysis uses the OMB health shares).
line_colors <- c("Analysis sample"       = "#2a78d6",
                 "OMB Historical Tables" = "#eb6834",
                 "CBO Publication 59475" = "#1baf7a",
                 "VA GDX"                = "#eda100")
line_types  <- c("Analysis sample"       = "solid",
                 "OMB Historical Tables" = "22",
                 "CBO Publication 59475" = "solid",
                 "VA GDX"                = "solid")

fig_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title         = element_text(face = "bold", size = 12),
        legend.position    = "bottom",
        legend.direction   = "vertical")

# ---- Figures -----------------------------------------------------------------
fig_a <- ggplot(panel_a_data, aes(year, value, colour = series, linetype = series)) +
  geom_vline(xintercept = 2007.5, linetype = "dashed", colour = "grey60", linewidth = 0.4) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_y_continuous(labels = label_dollar(suffix = "B"), limits = c(0, NA)) +
  labs(title = "(a) Real VA spending (2025 dollars)",
       x = NULL, y = NULL, colour = NULL, linetype = NULL) +
  fig_theme

fig_b <- ggplot(panel_b_data, aes(year, value, colour = series, linetype = series)) +
  geom_vline(xintercept = 2007.5, linetype = "dashed", colour = "grey60", linewidth = 0.4) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = line_colors) +
  scale_linetype_manual(values = line_types) +
  scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0.15, 0.5)) +
  labs(title = "(b) VA health share of VA spending",
       x = NULL, y = NULL, colour = NULL, linetype = NULL) +
  fig_theme

# Side by side; each panel keeps its own legend
fig_va_omb <- fig_a | fig_b
fig_va_omb

# save to put in response letter
# ggsave("fig_va_omb.pdf", fig_va_omb, width = 8)
