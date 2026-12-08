# =============================================================================
# 07_dashboard_screenshots.R - captures every dashboard panel as a PNG
# Devi Prasad Samantaray | Roll No. MM2527104
# Step 1 (separate R session):  shiny::runApp("app", port = 4567)
# Step 2:                       Rscript scripts/07_dashboard_screenshots.R
# Uses headless Chrome through the chromote package.
# =============================================================================
library(chromote)
url <- "http://127.0.0.1:4567"
out <- file.path(getwd(), "output", "dashboard_screenshots"); dir.create(out, showWarnings = FALSE, recursive = TRUE)
b <- ChromoteSession$new(width = 1500, height = 1000)
b$Page$navigate(url); Sys.sleep(8)
tabs <- c("Executive Overview", "Holdings & Rationale", "Performance", "Risk & Diversification", "Risk-Adjusted Metrics",
          "Tail Risk", "Attribution", "Optimization", "Interactive Filters", "Investor Commentary")
for (i in seq_along(tabs)) {
  js <- sprintf("Array.from(document.querySelectorAll('.nav-link')).find(a => a.textContent.trim() === %s).click()",
                jsonlite::toJSON(tabs[i], auto_unbox = TRUE))
  b$Runtime$evaluate(js); Sys.sleep(6)
  h <- b$Runtime$evaluate("Math.max(document.body.scrollHeight, 1000)")$result$value
  b$Emulation$setDeviceMetricsOverride(width = 1500, height = h, deviceScaleFactor = 1, mobile = FALSE); Sys.sleep(2)
  errs <- b$Runtime$evaluate("Array.from(document.querySelectorAll('.shiny-output-error')).map(e=>e.textContent).join(' | ')")$result$value
  if (nzchar(errs)) message("ERROR on panel ", tabs[i], ": ", errs)
  f <- file.path(out, sprintf("%02d_%s.png", i, gsub("[^A-Za-z]+", "_", tabs[i])))
  b$screenshot(f, selector = "html", wait_ = TRUE); message("saved ", basename(f))
  b$Emulation$setDeviceMetricsOverride(width = 1500, height = 1000, deviceScaleFactor = 1, mobile = FALSE)
}
b$close()
