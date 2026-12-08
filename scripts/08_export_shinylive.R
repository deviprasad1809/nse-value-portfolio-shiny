# =============================================================================
# 08_export_shinylive.R - turns the Shiny app into a static website (Shinylive /
# webR) that runs R in the browser, so it can be hosted free on GitHub Pages.
# Devi Prasad Samantaray | Roll No. MM2527104
# Run from the project root after scripts 01-04:  Rscript scripts/08_export_shinylive.R
# Output: docs/ (GitHub Pages serves this folder from the main branch)
# =============================================================================
if (!requireNamespace("shinylive", quietly = TRUE)) install.packages("shinylive")
src <- file.path(tempdir(), "dashboard_app"); unlink(src, recursive = TRUE); dir.create(src)
file.copy(c("app/app.R", "app/fa_functions.R", "data/rds/dashboard_data.rds"), src)   # app reads dashboard_data.rds beside app.R
unlink("docs", recursive = TRUE)
shinylive::export(src, "docs", subdir = "", template_params = list(title = "Value Portfolio Dashboard - MM2527104"))
file.create("docs/.nojekyll")   # stops GitHub Pages from ignoring files that start with an underscore
message("Static site written to docs/. Preview: httpuv::runStaticServer('docs')")
