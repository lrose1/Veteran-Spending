# How Much Is Spent on Veterans in the United States? Data and code

Replication package for:

> Rose, Liam. "How Much Is Spent on Veterans in the United States?" *Economics Letters* (forthcoming).

This repository builds an annual series of U.S. government spending on veterans. It covers federal spending through the Department of Veterans Affairs (VA) and the Department of Defense (DoD) for 1962–2025, plus estimates of state spending for 2015–2025. The data and code reproduce every figure and number in the paper and its Online Supplement.

## Quick start

Requirements: R (≥ 4.2), [Quarto](https://quarto.org) (≥ 1.4), and a LaTeX distribution (e.g., TinyTeX: `quarto install tinytex`).

R packages: `dplyr`, `tidyr`, `readr`, `readxl`, `purrr`, `stringr`, `tidyverse`, `ggplot2`, `scales`, `patchwork`, `knitr`. Install them once with:

```r
install.packages(c("tidyverse", "readxl", "patchwork", "scales", "knitr"))
```

1. **Rebuild the analysis dataset (optional).** From the repository root, run:
   ```bash
   Rscript run_all.R
   ```
   This regenerates every file in `data/intermediate/` and then `data/combined.csv` from the raw inputs. All intermediate files are already included, so you can skip this step.

2. **Render the paper and supplement.**
   ```bash
   cd paper
   quarto render paper.qmd
   quarto render supplementary.qmd
   ```
   All numbers in the text are computed from `data/combined.csv` when the paper renders.

## Repository layout

```
.
├── run_all.R                 Rebuilds data/intermediate/ and data/combined.csv
├── code/                     Data cleaning (run from the repository root)
│   ├── va/                   VA spending: CRS, OMB, CBO, GDX (+ optional USAspending scrape)
│   ├── dod/                  DoD military retirement and retiree health
│   ├── pop/                  Veteran population
│   ├── state/                State veterans agency spending
│   └── combine_csvs.R        Merges everything into data/combined.csv
├── data/
│   ├── raw/                  Source files, as downloaded or hand-compiled
│   ├── intermediate/         Cleaned series written by code/
│   └── combined.csv          Annual analysis dataset (one row per year)
└── paper/
    ├── paper.qmd             Manuscript (Quarto; Elsevier template)
    ├── supplementary.qmd     Online Supplement
    ├── R/analysis.R          Builds the analysis series and all figures
    ├── R/setup.R             Computes the inline numbers in paper.qmd
    ├── R/fig_va_omb_compare.R  Supplement Figure S1
    ├── references.bib
    └── _extensions/          Quarto Elsevier journal format
```

## Data sources

| Series | File(s) in `data/raw/` | Source |
|---|---|---|
| VA total, 1940–2012 | (transcribed in `code/va/extract_crs.R`) | CRS Report RS22897, *Veterans Affairs: Historical Budget Authority, FY1940–FY2012*, Table 1. https://sgp.fas.org/crs/misc/RS22897.pdf |
| VA total and components, 2008–2025 | `va/va_budget_submissions.xlsx` (sheet `Sheet5`) | VA annual Budget Submissions, actual-outlay columns; document, page, and table recorded per value. https://department.va.gov/administrations-and-offices/management/budget/ |
| VA components (function 700); DoD military retirement | `omb/BUDGET-2026-HIST.xlsx` (sheets `hist03z2`, `hist11z3`) | OMB Historical Tables, FY2026 Budget, Tables 3.2 and 11.3. https://www.govinfo.gov/app/details/BUDGET-2026-TAB. The FY2025 military retirement value is from the FY2027 Historical Tables (hard-coded in `code/dod/extract_mil_retirement.R`). |
| VA components, 1980– | `va/cbo_59475_data.xlsx` | CBO, publication 59475, Figure 2 data. https://www.cbo.gov/publication/59475 |
| VA components, FY2002–FY2024 | `va/gdx/` | VA, Geographic Distribution of VA Expenditures (GDX). https://www.va.gov/vetdata/expenditures.asp |
| DoD retiree health | `dod/dod_retiree_health_spending.xlsx` | Compiled from VA–DoD DaVINCI (FY2005–2021), Defense Health Program outlays (OMB Table 15.1), and MERHCF outlays (CBO). Method and sources are on the workbook's "Methodology & Sources" sheet and in the Online Supplement. |
| Veteran population, 1962–1999 | `pop/census_vet_pop.csv` | U.S. Census microdata via IPUMS USA (veteran status, person-weighted). |
| Veteran population, 2000–2025 | `pop/vetpop2023_national.csv` | VA National Center for Veterans Analysis and Statistics, VetPop2023 (data.va.gov resources 6xz6-j7yi and wubk-nag4). |
| Veteran population (comparison only) | `pop/bls_vet_pop.xlsx`, `pop/va_enrollees_1987_2026.csv` | BLS CPS series LNU00049526; VA enrollment (sources listed per row in the file). |
| State veterans agency spending, FY2024 | `state/state_veterans_spending_fy2024_raw.csv` | Hand-compiled from FY2024 state budget documents; the source URL for each state is in the `source` column. |
| State veterans agency spending, FY2018 | `state/ivmf_fy2018_state_veterans_agency_funding.csv` | Institute for Veterans and Military Families, *State Veterans Affairs Agency Funding Snapshot, FY 2018*. https://public.tableau.com/shared/PCJP9CB7J |
| VA state home per diem | `state/usaspending_va_state_home_perdiem_fy2018_fy2024.csv` | USAspending.gov, CFDA 64.014, 64.015, 64.026. |
| Disabled veteran property tax exemptions | `state/property_tax_exemption_national_estimates.csv` | Authors' national estimates (conservative, central, aggressive), 2015–2025. The construction is described in the Online Supplement. |

`data/intermediate/va/usa_spending.csv` holds VA obligations from the USAspending.gov API (`code/va/usa_spend_scrape.R`). It is kept for comparison and is not used in the paper's estimates.

## Notes

- All dollar values in `data/combined.csv` are nominal billions. `paper/R/analysis.R` converts them to 2025 dollars with the CPI-U annual averages listed in that file.
- `paper/R/analysis.R` chooses the VA series by period: VA Budget Submissions for 2008 onward, and the CRS total split with OMB shares for 1962–2007. The CBO and GDX series are used only in the supplement's comparison figure.
- Individual-level DaVINCI data are not public. This repository includes only the national annual totals used in the paper.

## License

Code: MIT (see `LICENSE`). Data compiled for this project: CC BY 4.0 (see `LICENSE-DATA.md`). Copies of U.S. government publications in `data/raw/` are in the public domain.

## Contact

Liam Rose, liamrose@stanford.edu
