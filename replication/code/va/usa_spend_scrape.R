# Scrape VA obligations from the USAspending.gov API (requires internet).
# Not used in the paper's estimates; the cached output in
# data/intermediate/va/usa_spending.csv is kept for comparison only.

library(httr)
library(jsonlite)
library(dplyr)
library(purrr)

# 1. Handle SSL errors globally
set_config(config(ssl_verifypeer = FALSE))

agency_code <- "036" # VA
years <- 2000:2025
base_url <- "https://api.usaspending.gov/api/v2/agency/"

get_agency_data <- function(year) {
  message(paste("Fetching data for:", year))
  
  # API Endpoints
  res_url <- paste0(base_url, agency_code, "/budgetary_resources/?fiscal_year=", year)
  func_url <- paste0(base_url, agency_code, "/budget_function/?fiscal_year=", year)
  
  # API Requests
  res_resp <- GET(res_url)
  func_resp <- GET(func_url)
  
  # Default values
  total_val <- 0
  health_val <- 0
  
  # Parsing Total Spending
  if (status_code(res_resp) == 200) {
    res_content <- fromJSON(content(res_resp, "text", encoding = "UTF-8"))
    # The correct field for agency-wide totals is 'agency_data_by_year'
    if (!is.null(res_content$agency_data_by_year)) {
      total_val <- res_content$agency_data_by_year %>%
        filter(fiscal_year == year) %>%
        pull(agency_total_obligated) %>%
        sum(na.rm = TRUE)
    }
  }
  
  # Parsing Health Spending (Sub-function 703)
  if (status_code(func_resp) == 200) {
    func_content <- fromJSON(content(func_resp, "text", encoding = "UTF-8"))
    if (!is.null(func_content$results) && length(func_content$results) > 0) {
      # Target the specific sub-function name for VA Medical Care
      health_val <- func_content$results$children[[1]] %>%
        filter(grepl("Hospital and medical care for veterans", name, ignore.case = TRUE)) %>%
        summarise(total = sum(obligated_amount, na.rm = TRUE)) %>%
        pull(total)
    }
  }
  
  return(data.frame(
    year = year,
    all_spending = total_val,
    health_spending = health_val,
    other_spending = total_val - health_val
  ))
}

# Run the collection
va_data <- map_df(years, get_agency_data)

# Remove years where no data was reported (pre-2017)
va_final <- va_data %>% filter(all_spending > 0) %>% 
  mutate(source = "USA Spending")

print(va_final)

write_csv(va_final, "data/intermediate/va/usa_spending.csv")
