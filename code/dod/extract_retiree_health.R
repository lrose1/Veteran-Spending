# from davinci and other
library(readxl)
library(dplyr)
library(readr)

dod_retiree_health_spending_3 <- read_excel("data/dod/raw/dod_retiree_health_spending_3_2.xlsx")

df <- dod_retiree_health_spending_3 %>% 
  select(`Fiscal
Year`, `DoD Retiree Health
Total
($B)`)

write_csv(df, "data/dod/intermediate/dod_retiree_health.csv")
