# Combine VA GDX (Geographic Distribution of VA Expenditures) files
# Extract national totals for spending categories

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
})

# Directory containing GDX files
gdx_dir <- "data/va/raw/gdx"

# List all Excel files
files <- list.files(gdx_dir, pattern = "\\.(xls|xlsx)$", full.names = TRUE)

# Function to extract fiscal year from filename
extract_fy <- function(filename) {
  # Try different patterns
  basename <- basename(filename)

  # Pattern: FY2002, FY2003, etc.
  if (grepl("FY20[0-9]{2}", basename)) {
    return(as.numeric(str_extract(basename, "20[0-9]{2}")))
  }
  # Pattern: FY04, FY05, etc.
  if (grepl("FY[0-9]{2}", basename)) {
    yr <- as.numeric(str_extract(basename, "(?<=FY)[0-9]{2}"))
    return(2000 + yr)
  }
  return(NA)
}

# Function to find the totals sheet
find_totals_sheet <- function(filepath) {
  sheets <- excel_sheets(filepath)

  # Priority order for sheet names
  patterns <- c(
    "^State Direct Exp$",           # FY2024 format
    "^State Level Expenditures$",   # FY2006+
    "^State Leve Expenditures$",    # FY2010 typo
    "^STATE TOTALS$",               # FY2002-2003
    "^State Totals$"                # FY2004-2005
  )

  for (p in patterns) {
    match <- sheets[grepl(p, sheets, ignore.case = TRUE)]
    if (length(match) > 0) return(match[1])
  }

  return(sheets[1])  # Fallback to first sheet
}

# Special handler for FY2024 format (split into direct/indirect sheets)
extract_fy2024 <- function(filepath, year) {
  # Read direct expenditures
  direct_df <- suppressMessages(read_excel(filepath, sheet = "State Direct Exp", col_names = FALSE))

  # Find header row (row 3 based on inspection)
  header_row <- 3
  col_names <- unlist(direct_df[header_row, ])
  col_names <- ifelse(is.na(col_names), paste0("col", seq_along(col_names)), col_names)
  names(direct_df) <- col_names

  # Find totals row (row 5)
  totals_row <- 5
  totals <- direct_df[totals_row, ]

  get_value <- function(patterns, df_row, cnames) {
    for (p in patterns) {
      matches <- grepl(p, cnames, ignore.case = TRUE)
      if (any(matches)) {
        val <- as.numeric(df_row[[which(matches)[1]]])
        if (!is.na(val)) return(val)
      }
    }
    return(0)
  }

  # Direct values
  direct_total <- get_value(c("Total Direct"), totals, col_names)
  comp_pension <- get_value(c("Compensation.*Pension"), totals, col_names)
  insurance_direct <- get_value(c("^Insurance$"), totals, col_names)

  # Read indirect expenditures
  indirect_df <- suppressMessages(read_excel(filepath, sheet = "State_Indirect_Exp", col_names = FALSE))
  header_row_ind <- 3
  col_names_ind <- unlist(indirect_df[header_row_ind, ])
  col_names_ind <- ifelse(is.na(col_names_ind), paste0("col", seq_along(col_names_ind)), col_names_ind)
  names(indirect_df) <- col_names_ind

  totals_ind <- indirect_df[5, ]

  # Indirect values
  indirect_total <- get_value(c("Total Indirect"), totals_ind, col_names_ind)
  education <- get_value(c("Educ"), totals_ind, col_names_ind)
  medical <- get_value(c("^Medical"), totals_ind, col_names_ind)
  construction <- get_value(c("^Cons"), totals_ind, col_names_ind)
  loan <- get_value(c("Loan"), totals_ind, col_names_ind)

  all_spending <- direct_total + indirect_total
  benefit_spending <- comp_pension + education
  health_spending <- medical
  other_spending <- all_spending - benefit_spending - health_spending

  data.frame(
    year = year,
    all_spending = all_spending,
    health_spending = health_spending,
    benefit_spending = benefit_spending,
    other_spending = other_spending,
    comp_pension = comp_pension,
    education = education,
    medical = medical,
    stringsAsFactors = FALSE
  )
}

# Function to find the totals row and extract data
extract_national_totals <- function(filepath, year) {
  sheet <- find_totals_sheet(filepath)

  # Check if this is FY2024 format
  if (sheet == "State Direct Exp") {
    return(extract_fy2024(filepath, year))
  }

  # Read raw data
  df <- suppressMessages(read_excel(filepath, sheet = sheet, col_names = FALSE))

  # Find the header row (contains "Total" and spending categories)
  header_row <- NULL
  for (i in 1:min(10, nrow(df))) {
    row_text <- paste(unlist(df[i, ]), collapse = " ")
    if (grepl("Comp", row_text, ignore.case = TRUE) &&
        grepl("Educ|Voc", row_text, ignore.case = TRUE)) {
      header_row <- i
      break
    }
  }

  if (is.null(header_row)) {
    warning(paste("Could not find header row in", basename(filepath)))
    return(NULL)
  }

  # Get column names from header row
  col_names <- unlist(df[header_row, ])
  col_names <- ifelse(is.na(col_names), paste0("col", seq_along(col_names)), col_names)
  names(df) <- col_names

  # Find totals row
  totals_row <- NULL
  for (i in (header_row + 1):min(header_row + 10, nrow(df))) {
    first_col <- as.character(df[[1]][i])
    if (!is.na(first_col) && grepl("^(Totals|TOTALS|National Totals)$", first_col, ignore.case = TRUE)) {
      totals_row <- i
      break
    }
  }

  if (is.null(totals_row)) {
    warning(paste("Could not find totals row in", basename(filepath)))
    return(NULL)
  }

  # Extract the totals row
  totals <- df[totals_row, ]

  # Helper function to find column value by pattern matching
  get_value <- function(patterns) {
    for (p in patterns) {
      matches <- grepl(p, col_names, ignore.case = TRUE)
      if (any(matches)) {
        val <- as.numeric(totals[[which(matches)[1]]])
        if (!is.na(val)) return(val)
      }
    }
    return(NA_real_)
  }

  # Extract spending categories
  all_spending <- get_value(c("^Total.*Exp", "^Total$"))
  comp_pension <- get_value(c("Comp.*Pen", "Compensation"))
  education <- get_value(c("Educ.*Voc", "Education"))
  medical <- get_value(c("^Medical", "Med.*Care", "Patient.*Care", "Med.*GOE"))
  insurance <- get_value(c("Insur.*Indem", "Insurance"))
  construction <- get_value(c("^Cons", "CNSTR"))
  goe <- get_value(c("^GOE$", "General.*Oper", "^Gen.*Exp"))
  loan <- get_value(c("Loan"))

  # Calculate derived values
  # Benefits = Compensation & Pension + Education & Voc Rehab
  benefit_spending <- sum(comp_pension, education, na.rm = TRUE)

  # Health spending = Medical care
  health_spending <- medical

  # Other = Total - Benefits - Health
  # (includes: insurance, construction, GOE, loan guaranty, etc.)
  other_spending <- all_spending - benefit_spending - health_spending
  if (is.na(other_spending) || other_spending < 0) {
    # Fallback: sum the other categories we found
    other_spending <- sum(insurance, construction, goe, loan, na.rm = TRUE)
  }

  data.frame(
    year = year,
    all_spending = all_spending,
    health_spending = health_spending,
    benefit_spending = benefit_spending,
    other_spending = other_spending,
    # Keep component columns for verification
    comp_pension = comp_pension,
    education = education,
    medical = medical,
    stringsAsFactors = FALSE
  )
}

# Process all files
results <- list()

for (f in files) {
  year <- extract_fy(f)
  if (is.na(year)) {
    warning(paste("Could not extract year from:", basename(f)))
    next
  }

  cat("Processing:", basename(f), "-> FY", year, "\n")

  tryCatch({
    result <- extract_national_totals(f, year)
    if (!is.null(result)) {
      results[[length(results) + 1]] <- result
    }
  }, error = function(e) {
    warning(paste("Error processing", basename(f), ":", e$message))
  })
}

# Combine all results
combined <- bind_rows(results) %>%
  arrange(year) %>% 
  select(year, all_spending, health_spending, benefit_spending, other_spending) %>% 
  mutate(source = "GDX")

# Values are in $000s, keep as is or convert to millions
# The raw data is in thousands of dollars



# Save to CSV
output_path <- "data/va/intermediate/gdx_national_totals.csv"
write.csv(combined, output_path, row.names = FALSE)
cat("\nSaved to:", output_path, "\n")
