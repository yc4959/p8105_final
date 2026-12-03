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

# 4. The full report, the exploratory analysis and the Q1-Q3 analyses from the main folder, as pages of the site.
#    They keep their own content; only the look is shared with the rest of the site:
#    the same navigation bar, stylesheet and footer, a floating table of contents,
#    and code hidden behind "Code" buttons.
# rmarkdown deletes its own temporary navbar file after one render, so keep a copy.
navbar_file = tempfile(fileext = ".html")
file.copy(rmarkdown:::navbar_html(yaml::read_yaml("_site.yml")$navbar), navbar_file)  # [not in class]
style_file = tempfile(fileext = ".html")
writeLines(c(
  paste0('<link rel="stylesheet" href="styles.css?v=', stamp("styles.css"), '">'),
  # Same as the site pages: leave room for the fixed navigation bar at the top.
  '<script>',
  '$(document).ready(function () {',
  '  var navHeight = $(".navbar").first().height() + 15;',
  '  var pt = "padding-top: " + navHeight + "px; ", mt = "margin-top: -" + navHeight + "px; ", css = "";',
  '  for (var i = 1; i <= 6; i++) css += ".section h" + i + "{ " + pt + mt + "}\\n";',
  '  var style = document.createElement("style");',
  '  style.innerHTML = "body {" + pt + "padding-bottom: 40px; }\\n" + css;',
  '  document.head.appendChild(style);',
  '});',
  '</script>'
), style_file)
footer_file = tempfile(fileext = ".html")
writeLines(gsub('src="js/site\\.js(\\?v=[0-9a-z]+)?"', paste0('src="js/site.js?v=', stamp("js/site.js"), '"'), readLines("footer.html")), footer_file)

for (f in c("report", "eda", "q1_gaps", "q2_adjusted", "q3_consistency")) {  # [not in class]
  rmarkdown::render(
    paste0("../", f, ".Rmd"),
    output_format = rmarkdown::html_document(
      theme = "cosmo",
      toc = TRUE,
      toc_float = TRUE,
      code_folding = "hide",
      includes = rmarkdown::includes(in_header = style_file, before_body = navbar_file, after_body = footer_file)
    ),
    output_dir = "../docs"
  )
}
