# =============================================================================
# 09_deploy_shinyapps.R - publishes the dashboard to shinyapps.io (server version)
# Devi Prasad Samantaray | Roll No. MM2527104
# One-time setup (your own credentials, from shinyapps.io > Account > Tokens > Show):
#   rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")
# Then, from the project root:  Rscript scripts/09_deploy_shinyapps.R
# =============================================================================
if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")
acc <- rsconnect::accounts(server = "shinyapps.io")
if (!nrow(acc)) stop("No shinyapps.io account saved. Run rsconnect::setAccountInfo(...) first.")
src <- file.path(tempdir(), "value-portfolio-dashboard"); unlink(src, recursive = TRUE); dir.create(src)
file.copy(c("app/app.R", "app/fa_functions.R", "data/rds/dashboard_data.rds"), src)   # app reads dashboard_data.rds beside app.R
rsconnect::deployApp(appDir = src, appName = "value-portfolio-dashboard", account = acc$name[1], server = "shinyapps.io",
                     appTitle = "Value Portfolio Dashboard - MM2527104", forceUpdate = TRUE, launch.browser = FALSE)
