# Website

Source files for the project website. The built site is written to `../docs`, which GitHub Pages publishes.

## Build

1. Knit the analysis files in the main folder first (see the main README); they write the results to `../data`.
2. Set the working directory to this folder and run:

```r
source("build.R")
```

This knits every page into `../docs`, renders the dashboard separately, and adds a version stamp to the stylesheet and script addresses. Packages used: tidyverse, rmarkdown, flexdashboard, plotly, leaflet, jsonlite, scales.

## Layout

| Path | What it is |
|---|---|
| `index.Rmd` | Home page: full-screen sections, three with scroll-driven charts |
| `q1_gaps.Rmd`, `q2_adjusted.Rmd`, `q3_consistency.Rmd` | One page per research question |
| `heart_failure.Rmd`, `respiratory.Rmd`, `stroke.Rmd`, `sepsis.Rmd`, `kidney_uti.Rmd` | One page per condition; all five use `_condition.Rmd` |
| `dashboard.Rmd` | flexdashboard: overview, rankings, funnel plot, map, cost estimator |
| `data.Rmd`, `eda.Rmd`, `report.Rmd`, `team.Rmd` | Data and methods, exploratory analysis, report, team |
| `_site.yml`, `footer.html` | Navigation and footer |
| `styles.css`, `dashboard.css` | All visual styling; colours are variables at the top of `styles.css` |
| `js/site.js` | Scroll behaviour (no libraries). Chart data is written into the page by R |
| `R/site_helpers.R` | Colours, `theme_site()`, functions that read the analysis results |
| `fonts/`, `images/` | Open-source fonts and photographs, with their sources |

## Data the site reads

The pages only read the analysis results; they never change them. `R/site_helpers.R` reads each file and renames a few columns so every page uses the same names:

| File | Made by | Used for |
|---|---|---|
| `../data/hospital_medians.csv` | `q1_gaps.Rmd` | Q1 page, home page, dashboard, map |
| `../data/hospital_adjusted.csv` | `q2_adjusted.Rmd` | Q2 page, home page |
| `../data/estimator_grid.csv` | `estimator.Rmd` | Cost estimator |

Conditions appear everywhere in this order: Heart failure, Respiratory infection, Stroke, Sepsis, Kidney/UTI (set once in `R/site_helpers.R`).

"The typical hospital" on the site means the median of the hospital medians for a condition, not the median of all stays.

Sections still waiting for results are marked "Draft".
