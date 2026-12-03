# Re-run the whole project, in order. Run this from the main folder.
# It takes about 10 minutes.

# optional: download and clean the data again (needs internet)
# rmarkdown::render("data_pipeline.Rmd")
# rmarkdown::render("data_check.Rmd")

# analyses: each one saves files to data/ that the next ones use
files = c(
  "analysis_rules.Rmd", "eda.Rmd",
  "q1_gaps.Rmd", "q2_adjusted.Rmd", "q3_consistency.Rmd",
  "estimator.Rmd", "report.Rmd"
)

for (f in files) {
  rmarkdown::render(f)
}

# website: build it into docs/
setwd("website")
source("build.R")
setwd("..")