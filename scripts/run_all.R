# =============================================================================
# run_all.R - rebuilds every output from the saved data, in order
# Devi Prasad Samantaray | Roll No. MM2527104
# Run from the project root:  source("scripts/run_all.R")
# Set REFRESH_FUNDAMENTALS / REFRESH_PRICES to TRUE in scripts/00_config.R to
# download the inputs again instead of using the saved copies in data/raw.
# =============================================================================
pkgs <- c("quantmod", "xts", "zoo", "TTR", "PerformanceAnalytics", "quadprog", "dplyr", "tidyr", "readr", "ggplot2",
          "rvest", "openxlsx", "zip", "shiny", "bslib", "plotly", "DT", "chromote", "jsonlite")
miss <- setdiff(pkgs, rownames(installed.packages())); if (length(miss)) install.packages(miss)
for (s in c("01_data_acquisition_cleaning.R", "02_technical_timing_signals.R", "03_portfolio_optimization.R",
            "04_performance_risk_attribution.R", "05_build_workbook_and_charts.R")) {
  message("==== ", s); source(file.path("scripts", s), local = new.env())
}
message("Done. Reports: python scripts/06_build_reports.py --pdf ; dashboard: shiny::runApp('app')")
