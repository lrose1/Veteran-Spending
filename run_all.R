# =============================================================================
# run_all.R -- rebuild the dataset from raw inputs, then render the paper.
#
# Run from the project root (open vet_spending_replication.Rproj, or setwd()
# to this folder). Each script reads from data/*/raw and writes to
# data/*/intermediate; code/combine_csvs.R merges everything into
# data/combined.csv, which is the only input to the paper.
# =============================================================================

steps <- c(
  "code/va/extract_crs_pdf_2.R",        # CRS RS22897 VA budget, 1940-2012 (table transcribed in script)
  "code/va/extract_cbo_excel_2.R",      # CBO VA spending by category (pub. 59475)
  "code/va/combine_gdx.R",              # VA Geographic Distribution of Expenditures, FY2002-2024
  "code/va/extract_vha_omb.R",          # OMB Historical Tables, VA outlays
  # "code/va/usa_spend_scrape.R",       # USAspending API; needs internet. Output is already in
  #                                     # data/va/intermediate/usa_spending.csv
  "code/dod/extract_mil_retirement_1.R",# OMB Historical Table 11.3, military retirement
  "code/dod/extract_retiree_health.R",  # DoD retiree health spending
  "code/pop/clean_vet_pop.R",           # veteran population (Census, BLS, VetPop2023)
  "code/combine_csvs.R"                 # merges all series; also runs code/state/clean_state_budgets.R
)

for (s in steps) {
  message("Running ", s)
  source(s, local = new.env())
}

# Render the manuscript and supplement (requires Quarto, https://quarto.org)
if (requireNamespace("quarto", quietly = TRUE)) {
  quarto::quarto_render("paper/paper_EL_RR.qmd")
  quarto::quarto_render("paper/supplementary.qmd")
} else {
  message("Install Quarto and the 'quarto' R package, or run:\n",
          "  quarto render paper/paper_EL_RR.qmd\n",
          "  quarto render paper/supplementary.qmd")
}
