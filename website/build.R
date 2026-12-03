# Build the website into ../docs (published with GitHub Pages).
# Run from this folder:  source("build.R")
#
# The pages read the analysis results in ../data, so knit the analysis files
# in the main folder first (see the main README).

# 1. Knit every page (files starting with "_" are skipped) into ../docs.
rmarkdown::render_site()

# 2. The dashboard is rendered again on its own, because render_site() gives it
#    the site's html_document format instead of flexdashboard.
rmarkdown::render(
  "dashboard.Rmd",
  output_format = "flexdashboard::flex_dashboard",
  output_dir = "../docs"
)

# 3. Browsers keep styles.css and js/site.js for a while, so a visitor could see
#    new pages with an old stylesheet. Add the files' last-change time to their
#    addresses (styles.css?v=...), so every change is picked up on a normal reload.
stamp = function(file) format(file.mtime(file), "%Y%m%d%H%M%S")

for (page in setdiff(list.files("../docs", pattern = "\\.html$", full.names = TRUE), c("../docs/dashboard.html", "../docs/footer.html"))) {
  html = readLines(page, warn = FALSE)
  html = gsub('href="styles\\.css(\\?v=[0-9a-z]+)?"', paste0('href="styles.css?v=', stamp("styles.css"), '"'), html)
  html = gsub('src="js/site\\.js(\\?v=[0-9a-z]+)?"', paste0('src="js/site.js?v=', stamp("js/site.js"), '"'), html)
  writeLines(html, page)
}

# 4. The full report and the Q1-Q3 analyses from the main folder, as pages of the site.
for (f in c("report", "q1_gaps", "q2_adjusted", "q3_consistency")) {  # [not in class]
  rmarkdown::render(paste0("../", f, ".Rmd"),
                    output_format = "html_document",
                    output_dir = "../docs")
}
