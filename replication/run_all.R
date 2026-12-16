# =============================================================================
# run_all.R -- rebuilds the analysis dataset (data/combined.csv) from the raw
# inputs in data/raw/.
#
# Run from the repository root, e.g. open vet_spending_replication.Rproj in
# RStudio and source this file, or from a terminal:
#     Rscript run_all.R
#
# The paper and supplement are then rendered from paper/ with Quarto:
#     cd paper
#     quarto render paper.qmd
#     quarto render supplementary.qmd
#
# Every intermediate file is already included in data/intermediate/, so the
# paper can be rendered without running this script first.
# =============================================================================

required <- c("dplyr", "tidyr", "readr", "readxl", "purrr", "stringr",
              "tidyverse", "ggplot2", "scales", "patchwork", "knitr")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("Install these R packages first: ", paste(missing, collapse = ", "))
}

run <- function(path) {
  message("\n==> ", path)
  source(path, local = new.env())
}

# 1. VA spending
run("code/va/extract_crs.R")        # CRS RS22897 historical totals (transcribed)
run("code/va/extract_vha_omb.R")    # OMB Historical Table 3.2, function 700
run("code/va/extract_cbo.R")        # CBO publication 59475, Figure 2
run("code/va/combine_gdx.R")        # VA GDX reports, FY2002-FY2024
# code/va/usa_spend_scrape.R queries the USAspending API; it is not needed for
# the paper and is skipped here. Its cached output is in data/intermediate/va/.

# 2. DoD spending
run("code/dod/extract_mil_retirement.R")  # OMB Historical Table 11.3
run("code/dod/extract_retiree_health.R")  # DoD retiree health (see supplement)

# 3. Veteran population
run("code/pop/clean_vet_pop.R")

# 4. State spending (also sourced inside combine_csvs.R)
run("code/state/clean_state_budgets.R")

# 5. Analysis dataset
run("code/combine_csvs.R")          # writes data/combined.csv

message("\nDone. data/combined.csv rebuilt.")
