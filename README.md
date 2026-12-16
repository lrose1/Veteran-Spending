# How Much Is Spent on Veterans in the United States? — Replication files

Code and data for Rose, "How Much Is Spent on Veterans in the United States?"
(*Economics Letters*, forthcoming). The files rebuild the annual 1962–2025 series of
U.S. spending on veterans (VA, DoD military retirement and retiree health care, and
state spending) and render the paper and Online Supplement.

## Quick start

1. Open `vet_spending_replication.Rproj` in RStudio (or set the working directory to
   this folder).
2. Run `source("run_all.R")`. This rebuilds every intermediate file and
   `data/combined.csv`, then renders `paper/paper_EL_RR.qmd` and
   `paper/supplementary.qmd` if Quarto is installed.

To reproduce only the paper from the assembled data, render
`paper/paper_EL_RR.qmd` directly; it reads `data/combined.csv`.

## Requirements

- R (4.3 or later) with `tidyverse`, `readxl`, `scales`, `patchwork`, `knitr`,
  `httr` and `jsonlite`
- [Quarto](https://quarto.org) with a LaTeX distribution, to render the PDFs. The
  Elsevier template is included in `paper/_extensions/`.

## Folder structure

```
code/            scripts that turn raw inputs into data/*/intermediate/
  va/            VA outlays (CRS, CBO, GDX, OMB, USAspending)
  dod/           military retirement and retiree health care
  pop/           veteran population
  state/         state veterans-agency budgets
  combine_csvs.R merges every series into data/combined.csv
data/
  omb/           OMB Historical Tables, FY2026 Budget (used for VA and DoD series)
  va/            raw/ and intermediate/ VA files
  dod/           raw/ and intermediate/ DoD files
  pop/           raw/ and intermediate/ population files
  state/         raw/ and intermediate/ state files, plus the documented
                 FY2024 state compilation workbook
  property_tax/  disabled-veteran property tax exemption estimates
  combined.csv   final annual dataset used by the paper
paper/
  paper_EL_RR.qmd    manuscript
  supplementary.qmd  Online Supplement
  R/analysis.R       builds all figures from data/combined.csv
  R/setup_EL_RR.R    computes every number cited in the text
run_all.R        runs the full pipeline in order
```

## Data sources

| File | Source |
|---|---|
| `code/va/extract_crs_pdf_2.R` | CRS Report RS22897, *Veterans Affairs: Historical Budget Authority, FY1940–FY2012* (table transcribed in the script) |
| `data/va/raw/59475-Data(2).xlsx` | Congressional Budget Office, publication 59475 (data file) |
| `data/va/raw/gdx/` | VA, Geographic Distribution of VA Expenditures (GDX), FY2002–FY2024, https://www.va.gov/vetdata/expenditures.asp |
| `data/va/raw/Budget Verification.xlsx` | VA annual budget submissions, FY2008–FY2025, compiled by the author (sheet `Sheet5` is used) |
| `data/omb/BUDGET-2026-HIST.xlsx` | OMB Historical Tables, Budget of the U.S. Government FY2026, https://www.govinfo.gov/app/details/BUDGET-2026-TAB |
| `data/va/intermediate/usa_spending.csv` | USAspending.gov API, built by `code/va/usa_spend_scrape.R` |
| `data/dod/raw/dod_retiree_health_spending_3_2.xlsx` | Annual totals from the VA–DoD DaVINCI system (2005–2021), the Defense Health Program, and Medicare-Eligible Retiree Health Care Fund outlays. Record-level DaVINCI data are not public; only annual totals are included. |
| `data/pop/raw/` | U.S. Census Bureau, Bureau of Labor Statistics, VA enrollment counts, and VA VetPop2023 (data.va.gov) |
| `data/state/raw/` | FY2024 state budget documents (all 50 states), IVMF FY2018 state veterans-agency funding dashboard, and VA state home per diem by state from USAspending.gov |
| `data/property_tax/national_estimate_by_year_v2.csv` | Author's estimates of disabled-veteran property tax exemptions, 2015–2025; see the Online Supplement |

Full construction details are in the Online Supplement.

## Notes

- `code/va/usa_spend_scrape.R` queries the USAspending API and is skipped by
  `run_all.R`; its output is included in `data/va/intermediate/`.
- All dollar series in the paper are deflated to 2025 dollars with the CPI-U
  (values are in `paper/R/analysis.R`).
