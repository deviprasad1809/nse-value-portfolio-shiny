# =============================================================================
# 00_config.R  -- single source of truth for every assumption used downstream
# Financial Analytics Practical Assignment 2026-27 | Sri Balaji University, Pune
# Student: Devi Prasad Samantaray | Roll No. MM2527104 | MBA (DSBA) 2025-2027, BIMM, SBUP
# =============================================================================
suppressPackageStartupMessages({
  library(quantmod); library(xts); library(zoo); library(dplyr); library(tidyr)
  library(readr); library(TTR); library(PerformanceAnalytics)
})

# Project root: works from RStudio (open the .Rproj / set wd) or Rscript run from project root
PROJ <- if (exists("PROJ")) PROJ else getwd()
p <- function(...) file.path(PROJ, ...)

CFG <- list(
  student          = "Devi Prasad Samantaray",
  roll_no          = "MM2527104",
  course           = "MBA (Data Science and Business Analytics) 2025-2027, BIMM, Sri Balaji University, Pune",
  title            = "Equity Portfolio Construction, Performance Attribution and Interactive Dashboard Development using R Shiny",
  capital_inr      = 2000000,                 # INR 20 lakh simulated portfolio
  # ---- dates --------------------------------------------------------------
  formation_date   = as.Date("2026-07-31"),   # Fri: last session before window; ALL decisions use data <= this date
  window_start     = as.Date("2026-08-01"),   # Sat; first NSE session = Mon 03-Aug-2026
  window_end       = as.Date("2026-10-31"),   # Sat; last NSE session on/before = Fri 30-Oct-2026
  est_start        = as.Date("2023-08-01"),   # 3-year estimation window for covariance / optimisation / VaR
  hist_start       = as.Date("2021-01-01"),   # price history start (valuation history, 200-DMA warm-up)
  max_wait_days    = 20,                      # technical rule: max sessions to wait for an entry trigger
  # ---- benchmark & risk-free ------------------------------------------------
  benchmark_symbol = "^NSEI",                 # NIFTY 50 price index (Yahoo Finance)
  benchmark_name   = "NIFTY 50",
  rf_annual        = 0.0526,                  # 91-day T-bill cut-off yield, RBI auction Aug-2026 (5.2603% YTM)
  rf_source        = "RBI press release: 91-day T-bill auction cut-off, 19-Aug-2026 (implicit yield 5.2603%)",
  mar_annual       = 0.0526,                  # Sortino minimum acceptable return = Rf
  trading_days     = 252,
  # ---- portfolio constraints ------------------------------------------------
  min_weight       = 0.05, max_weight = 0.25, # long-only position limits
  max_sector       = 0.30,                    # sector cap
  txn_cost_bps     = 15,                      # one-way: brokerage + STT + stamp + exchange (approx, disclosed)
  var_conf         = 0.95
)

# Brinson sector proxies: NSE sector -> NSE sectoral index on Yahoo Finance
SECTOR_INDEX <- c(
  "Financial Services"              = "NIFTY_FIN_SERVICE.NS",
  "Information Technology"          = "^CNXIT",
  "Fast Moving Consumer Goods"      = "^CNXFMCG",
  "Healthcare"                      = "^CNXPHARMA",
  "Automobile and Auto Components"  = "^CNXAUTO",
  "Oil Gas & Consumable Fuels"      = "^CNXENERGY",
  "Power"                           = "^CNXENERGY",
  "Metals & Mining"                 = "^CNXMETAL"
)

# Yahoo price helper: returns xts with Close (split-adjusted) and Adjusted (dividend-adjusted)
get_px <- function(sym, from, to) {
  yh <- if (grepl("^\\^|\\.NS$", sym)) sym else paste0(sym, ".NS")
  for (k in 1:3) {                              # retry: Yahoo occasionally throttles
    x <- try(suppressWarnings(getSymbols(yh, src = "yahoo", from = from, to = to + 1,
                                         auto.assign = FALSE, warnings = FALSE)), silent = TRUE)
    if (!inherits(x, "try-error") && !is.null(x) && NROW(x) > 0) break
    Sys.sleep(3 * k)
  }
  if (inherits(x, "try-error") || is.null(x) || NROW(x) == 0) return(NULL)
  colnames(x) <- sub(".*\\.", "", colnames(x))
  x[, c("Open", "High", "Low", "Close", "Volume", "Adjusted")]
}

REFRESH_FUNDAMENTALS <- if (exists("REFRESH_FUNDAMENTALS")) REFRESH_FUNDAMENTALS else FALSE
REFRESH_PRICES       <- if (exists("REFRESH_PRICES")) REFRESH_PRICES else FALSE
