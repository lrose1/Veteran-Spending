# VA total budget authority from CRS Report RS22897, "Veterans Affairs:
# Historical Budget Authority, FY1940-FY2012" (June 13, 2012 edition), Table 1,
# "Current Dollars" column. Values are transcribed from the report (printed
# there in millions; stored here in billions of current dollars). This script
# hardcodes the table -- it does not parse the PDF.
# Source: https://sgp.fas.org/crs/misc/RS22897.pdf
# Output: year, all_spending, source

# Install/load packages
if (!require("tidyverse", quietly = TRUE)) {
  install.packages("tidyverse", repos = "http://cran.us.r-project.org")
  library(tidyverse)
}


# ============================================================================
# Create dataset from CRS Table 1
# ============================================================================


# CRS Report RS22897, Table 1, "Current Dollars" column (millions -> billions)
# Budget Authority in billions of current dollars
crs_data <- tibble(
  year = 1940:2012,
  all_spending = c(
    # 1940s
    0.5611, 0.5820, 0.6110, 0.6086, 0.9478, 1.5172, 4.7806, 8.3544, 6.9727, 5.9618,
    # 1950s
    6.6111, 5.8316, 4.4093, 4.1572, 4.1997, 4.2324, 4.7069, 4.7921, 4.9850, 5.0707,
    # 1960s
    5.1534, 5.4242, 4.9465, 5.3331, 5.4252, 5.6411, 6.0026, 6.4380, 6.7071, 7.4086,
    # 1970s
    8.4733, 9.9094, 10.9358, 12.3913, 13.5408, 16.3040, 19.3000, 18.5729, 18.5150, 18.3557,
    # 1980s
    20.5518, 22.4552, 24.2054, 24.6070, 25.6344, 26.3870, 26.2304, 26.6054, 28.2420, 29.3449,
    # 1990s
    29.7781, 32.5250, 33.1576, 35.1547, 36.7801, 37.4661, 38.6349, 40.0544, 41.6866, 43.1378,
    # 2000s
    44.8189, 48.6652, 53.4950, 59.6731, 63.8248, 69.4364, 73.7368, 82.0138, 90.5255, 99.4473,
    # 2010-2012
    112.6946, 124.3835, 125.3043
  ),
  source = "CRS_Report_RS22897"
)

# ============================================================================
# Save data
# ============================================================================


output_file <- "data/va/intermediate/crs_va_budget_1940_2012.csv"
write_csv(crs_data, output_file)


