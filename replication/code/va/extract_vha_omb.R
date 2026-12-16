# Extract VHA spending data from OMB Historical Tables

library(readxl)
library(dplyr)

input_file <- "data/raw/omb/BUDGET-2026-HIST.xlsx"
output_file <- "data/intermediate/va/vha_omb_spending.csv"

# ============================================================================
# EXTRACT DATA
# ============================================================================

# Read Table 3.2 (Outlays by Function and Subfunction)
# Sheet name is "hist03z2"
df <- read_excel(input_file, sheet = "hist03z2", col_names = FALSE)

# Extract years from row 3 (skipping non-numeric like "TQ")
years_raw <- df[3, 2:ncol(df)]

valid_cols <- c()
years <- c()

for (i in 1:length(years_raw)) {
  val <- years_raw[[i]]
  if (!is.na(val)) {
    year <- suppressWarnings(as.numeric(val))
    if (!is.na(year) && year >= 1940 && year <= 2030) {
      valid_cols <- c(valid_cols, i + 1)
      years <- c(years, year)
    }
  }
}

# Extract data from key rows:
# Row 94: Subfunction 701 - Income security for veterans
# Row 95: Subfunction 702 - Veterans education, training, and rehabilitation
# Row 96: Subfunction 703 - Hospital and medical care for veterans
# Row 99: Total, Veterans Benefits and Services

income_security <- as.numeric(df[94, valid_cols])
education <- as.numeric(df[95, valid_cols])
health <- as.numeric(df[96, valid_cols])
total_va <- as.numeric(df[99, valid_cols])

# Build results (convert from millions to billions)
results <- data.frame(
  year = years,
  all_spending = round(total_va / 1000, 2),
  health_spending = round(health / 1000, 2),
  benefit_spending = round((income_security + education) / 1000, 2),
  stringsAsFactors = FALSE,
  source = "OMB"
)

# Calculate other spending
results$other_spending <- round(
  results$all_spending - results$health_spending - results$benefit_spending, 
  2
)

# Save to CSV
write.csv(results, output_file, row.names = FALSE)


