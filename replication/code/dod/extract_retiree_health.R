# DoD retiree health spending: national annual totals assembled from DaVINCI,
# the Defense Health Program appropriation, and MERHCF outlays. See the
# "Methodology & Sources" sheet of the input workbook and the Online Supplement.
library(readxl)
library(dplyr)
library(readr)

dod_retiree_health_spending_3 <- read_excel("data/raw/dod/dod_retiree_health_spending.xlsx")

df <- dod_retiree_health_spending_3 %>% 
  select(`Fiscal
Year`, `DoD Retiree Health
Total
($B)`)

write_csv(df, "data/intermediate/dod/dod_retiree_health.csv")
