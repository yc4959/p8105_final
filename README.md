# Same Diagnosis, Different Bills?

## Project Overview

This project looks at how much New York hospitals differ in what they charge for the same condition. Using about 282,000 inpatient stays from 2023 statewide discharge data (NY SPARCS), we compare hospital charges and estimated costs for five common conditions: heart failure, major respiratory infections, stroke, sepsis, and kidney and urinary tract infections.

**Course:** P8105 Data Science I | Fall 2026

## Team Members

- Yimeng Cao (yc4959)
- Zeheng Wei (zw3268)
- Yichuan Ma (ym3197)
- Jiaxuan Su (js7161)
- Yulin Zhu (yz5458)

## Project Website

**Website URL:** https://yc4959.github.io/p8105_final/

**GitHub Repository:** https://github.com/yc4959/p8105_final

**Screencast:** https://www.youtube.com/watch?v=g3fy8zTOQbE

## Research Questions

Our analysis answers three questions:

1. **How far apart are hospitals?** How much median charges and estimated costs vary across hospitals within each condition.
2. **Is it the patients or the hospital?** How much of the gap is left after accounting for severity, age group and length of stay.
3. **Expensive for everything?** Whether hospitals that are expensive for one condition are also expensive for the others.

We also built a hospital map and a charge estimator that shows what the same typical patient would be charged at different hospitals. Both are on the [dashboard](https://yc4959.github.io/p8105_final/dashboard.html).

## Key Findings

1. **Hospitals are far apart.** For the same condition, the hospital at the 90th percentile charges about 4.7 to 5.8 times what the hospital at the 10th percentile charges. Estimated costs vary less.
2. **Patients explain only a small part.** Adjusting for severity, age group and length of stay makes the gap only 7% to 27% smaller.
3. **Expensive for everything.** Hospital rankings are almost the same across conditions (Spearman correlations above 0.94 for charges).

The full write-up is in the [report](https://yc4959.github.io/p8105_final/report.html).

## Repository Structure

```
p8105_final/
├── README.md
├── Proposal.Rmd            # Project proposal
├── data_check.Rmd          # Picking the five conditions, checking the download
├── data_pipeline.Rmd       # Download and cleaning
├── analysis_rules.Rmd      # Rules every analysis uses
├── eda.Rmd                 # Exploratory analysis
├── q1_gaps.Rmd             # Q1: differences across hospitals
├── q2_adjusted.Rmd         # Q2: differences after accounting for patients
├── q3_consistency.Rmd      # Q3: consistency across conditions
├── estimator.Rmd           # Charge estimator
├── report.Rmd              # Full report
├── run_all.R               # Re-runs everything
├── website/                # Website source files (see website/README.md)
├── docs/                   # Built website, published with GitHub Pages
└── data/
    ├── sparcs_clean.csv           # Cleaned stays (made by data_pipeline.Rmd)
    ├── hospital_medians.csv       # Q1 output
    ├── hospital_adjusted.csv      # Q2 output
    ├── q2_coefficients.csv        # Q2 output (patient variables)
    ├── q2_cv_summary.csv          # Q2 output (cross-validation)
    ├── hospital_consistency.csv   # Q3 output
    ├── q3_pairs.csv               # Q3 output (pairwise correlations)
    └── estimator_grid.csv         # Estimator output
```

## Data Sources

- **Hospital discharges:** [Hospital Inpatient Discharges (SPARCS De-Identified): 2023](https://health.data.ny.gov/d/46xm-urtu) via Health Data NY
- **Hospital information:** [Health Facility General Information](https://health.data.ny.gov/d/vn5v-hh5r) via Health Data NY (ownership and location)

## Analysis Rules

1. Drop 20 stays with estimated costs under $500.
2. For rankings, regression and comparing conditions, keep hospitals with at least 30 stays for that condition.
3. Keep stays where charges are lower than costs (mostly BronxCare Hospital Center).

Details are in `analysis_rules.md`.

## Reproducing the Analysis

1. Clone the repository and open `p8105_final.Rproj` in RStudio.
2. Install the packages:

   ```r
   install.packages(c("tidyverse", "rmarkdown", "knitr", "httr", "modelr", "broom",
                      "plotly", "patchwork", "ggridges", "viridis", "janitor", "scales",
                      "leaflet", "flexdashboard", "jsonlite", "yaml"))
   ```

3. Run everything (analyses, report and website) in the R console. This takes about 15-20 minutes:

   ```r
   source("run_all.R")
   ```

The cleaned data are already in `data/`. To download them again, uncomment the first lines of `run_all.R`.

If you'd rather go one file at a time, knit them in this order:
`eda.Rmd` → `q1_gaps.Rmd` → `q2_adjusted.Rmd` → `q3_consistency.Rmd` → `estimator.Rmd` → `report.Rmd`,
then run `source("build.R")` inside `website/`.

## Notes

- Charges are hospital list prices, not what patients or insurers actually paid. Costs are estimates made by the state.
- Data are for 2023 only.

## Contact

For questions, please contact any team member listed above.