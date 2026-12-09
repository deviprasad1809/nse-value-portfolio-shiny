# Equity Portfolio Construction, Performance Attribution and Interactive Dashboard Development using R Shiny

**Practical Assignment - Financial Analytics (2026-27)**

| | |
|---|---|
| Student | Devi Prasad Samantaray |
| Roll number | MM2527104 |
| Program / batch | MBA (Data Science and Business Analytics), 2025-2027 |
| Institute | Balaji Institute of Modern Management (BIMM), Sri Balaji University, Pune (SBUP) |

This is a historical simulation, prepared in December 2026 after the performance window. Every selection, valuation, timing and weighting rule uses only information available on or before the formation date, Friday 31 July 2026. It is an educational exercise and not investment advice.

**Dashboard web links:**
- shinyapps.io (server, opens in a few seconds): https://deviprasad1809.shinyapps.io/value-portfolio-dashboard/
- GitHub Pages (Shinylive, runs in the browser; first load about 30 seconds): https://deviprasad1809.github.io/nse-value-portfolio-shiny/
- Source code: https://github.com/deviprasad1809/nse-value-portfolio-shiny

## Summary

The universe is the NIFTY 500. A sector filter keeps 7 sectors (273 companies). A sector-aware 1-5 scorecard and six gates leave 25 companies, and a fixed rule selects 8 of them.

The implemented portfolio uses constrained minimum-variance weights:

| Stock | Weight |
|---|---|
| ITC | 25.0% |
| TCS | 22.0% |
| ABBOTINDIA | 19.6% |
| LUPIN | 10.4% |
| INFY | 7.5% |
| CEATLTD | 5.5% |
| BPCL | 5.0% |
| PFC | 5.0% |

- **Benchmark:** NIFTY 50 price index.
- **Risk-free rate:** 5.26% (91-day T-bill, RBI, August 2026).
- **Window:** from the 31-Jul-2026 close to 30-Oct-2026 (31 October 2026 was a Saturday). 62 daily returns.
- **Result:**
  - Portfolio -2.97% against NIFTY 50 -5.46%, an active return of +2.49%.
  - Beta 0.71; maximum drawdown -9.21%.
  - Brinson-Fachler: allocation +3.67%, selection -4.59%, interaction +3.41%.

## Folder contents

```
MM2527104_Devi_Prasad_Samantaray_Financial_Analytics/
  README.md
  data/
    stock_prices_returns.csv              daily OHLC, split-adjusted and dividend-adjusted closes, simple and total returns, sector, period flag
    benchmark_prices_returns.csv          NIFTY 50 and the NSE sectoral indices used as Brinson proxies
    portfolio_weights_sector_mapping.csv  ticker-sector map; equal, min-variance, max-Sharpe and implemented weights; amounts; entry details
    performance_risk_metrics_output.csv   every reported metric in long format (version, metric, value, definition, window, Rf, benchmark)
    performance_evaluation_master.csv     master report: 22 metrics x 5 portfolio versions (one column per version)
    risk_return_contribution_all_portfolios.csv  per stock and version: return contribution, P&L, ex-ante and realised risk contribution
    return_attribution_all_portfolios.csv        Brinson-Fachler by sector for every version
    rds/dashboard_data.rds                one R list holding every dashboard input (plus one .rds per table)
    raw/                                  NSE constituent list, NIFTY 50 factsheet (31-Jul-2026) and sector weights, fundamentals extract
    supporting/                           intermediate outputs read by the dashboard and the report builder (scorecard, valuation,
                                          signals, daily values, VaR, attribution, frontier, correlations, theses, source log, config)
  scripts/
    01_data_acquisition_cleaning.R        fundamentals and prices (cached), screening, scorecard, intrinsic value, selection, CSV export
    02_technical_timing_signals.R         SMA/RSI/MACD entry rule, time stop, stop-loss, technical charts
    03_portfolio_optimization.R           equal-weight baseline, minimum variance, maximum Sharpe, diversification, look-back sensitivity
    04_performance_risk_attribution.R     portfolio valuation, return/risk/risk-adjusted metrics, VaR/ES, contribution, Brinson-Fachler
    00_config.R, fa_functions.R           settings (dates, Rf, constraints, costs) and the shared function library
    05_build_workbook_and_charts.R        helper: Excel workbook and grayscale charts
    06_build_reports.py                   helper: research report, executive summary and PDFs (python-docx and MS Word)
    07_dashboard_screenshots.R            helper: screenshots of every dashboard panel (headless Chrome)
    08_export_shinylive.R                 helper: exports the dashboard as a static website (docs/) for GitHub Pages
    09_deploy_shinyapps.R                 helper: publishes the dashboard to shinyapps.io
    run_all.R                             runs scripts 01-05 in order
  app/
    app.R                                 R Shiny dashboard (10 panels); reads data/rds/dashboard_data.rds and computes everything at run time
    fa_functions.R                        copy of the function library used by the app
  docs/                                   static Shinylive build of the dashboard (served by GitHub Pages)
  output/
    dashboard_screenshots/                01_Executive_Overview ... 10_Investor_Commentary (PNG)
    charts_and_tables/                    growth, drawdown, correlation heatmap, stock contribution, monthly returns,
                                          frontier, Brinson effects, technical entry chart per stock, key tables (CSV)
  reports/
    MM2527104_Devi_Prasad_Samantaray_Screening_Scorecard.xlsx
    MM2527104_Devi_Prasad_Samantaray_Research_Report.docx / .pdf
    MM2527104_Devi_Prasad_Samantaray_Executive_Summary.docx / .pdf
```

The workbook has five tabs:

1. `Cover_&_Methodology`
2. `Universe_Screening`
3. `Weighted_Scorecard`
4. `Valuation_&_MoS`
5. `Final_Portfolio_&_Weights`

## Dependencies

**R 4.3 or later** (tested on 4.6.1). Packages:

- Data: quantmod, xts, zoo, TTR, rvest
- Analysis: PerformanceAnalytics, quadprog
- Wrangling and plots: dplyr, tidyr, readr, ggplot2
- Output: openxlsx, zip
- Dashboard: shiny, bslib, plotly, DT
- Screenshots: chromote, jsonlite

`scripts/run_all.R` installs any package that is missing. The optimiser solves the quadratic programmes directly with quadprog, which is the same solver PortfolioAnalytics uses for these objectives. PerformanceAnalytics is used to cross-check the metrics (see `data/supporting/pa_crosscheck.csv`).

**Python 3.10 or later**, with python-docx and pandas, is needed only to rebuild the Word reports. PDF export needs Microsoft Word on Windows.

## How to reproduce

Open R with the project folder as the working directory, then:

```r
source("scripts/run_all.R")     # rebuilds data/*.csv, supporting outputs, charts and the workbook from saved inputs
shiny::runApp("app")            # opens the dashboard in the browser
```

Then rebuild the Word reports and PDFs from a shell:

```
python scripts/06_build_reports.py --pdf
```

- **Data refresh.** By default the scripts use the saved inputs in `data/raw` and `data/supporting`, so results are identical on every run. To download the inputs again, set these flags in `scripts/00_config.R`:
  - `REFRESH_FUNDAMENTALS <- TRUE` crawls Screener.in politely, which takes about 35 minutes.
  - `REFRESH_PRICES <- TRUE` downloads prices from Yahoo Finance.
- **Screenshots.**
  1. Start the app with `shiny::runApp("app", port = 4567)`.
  2. In a second session, run `Rscript scripts/07_dashboard_screenshots.R`.
- **Web version.** Run `Rscript scripts/08_export_shinylive.R` to rebuild `docs/`, which GitHub Pages publishes from the main branch. The site runs R in the browser (webR), so the first load takes about 30 seconds.
- **shinyapps.io.** Save your account once with `rsconnect::setAccountInfo(...)` (from shinyapps.io > Account > Tokens), then run `Rscript scripts/09_deploy_shinyapps.R`. The script bundles `app.R`, `fa_functions.R` and `dashboard_data.rds` and redeploys the app under the same link.

## Conventions

- **Returns:** simple daily returns. Buy-and-hold with drifting weights and no rebalancing.
- **Costs:** 15 bps one-way. Cash awaiting entry earns the T-bill rate.
- **Prices:** split/bonus-adjusted closes, giving a price return that matches the price-index benchmark. The dividend-inclusive version is reported separately (-2.81%).
- **Technical entry:**
  - The signal is computed at the close of day t and the stock is bought at the close of day t+1.
  - If no signal appears within 20 sessions, the stock is bought at session 21.
  - Stop-loss at 20% below entry.
- **Portfolio versions:** (i) equal weight, (ii) minimum variance (implemented), (iii) maximum Sharpe, (iv-a) minimum variance bought on 31-Jul without timing, (iv-b) minimum variance with dividends. In the contribution and attribution files, each stock's contribution is measured from its allocated capital, so the entry cost paid on 31-Jul counts against the no-timing version. Its total there is -0.08% active, against +0.06% in the performance file, which starts after that cost.
- **Tail risk:** estimated mainly on the 3-year pre-formation window (738 observations). The figures from the 62-observation performance window are shown but flagged as weak.

## Sources

Full log with URLs and access dates: `data/supporting/sources.csv`, also section 10 of the report.

- NSE NIFTY 500 constituent list.
- NSE Indices NIFTY 50 factsheet (31-Jul-2026).
- Screener.in compilation of company filings.
- Yahoo Finance via quantmod.
- RBI: 91-day T-bill auction and monetary policy statements.
- Business Today: 10-year G-Sec yield.
- Course notes.

Each source is classed as a reported fact, an author's calculation or an assumption. AI tools assisted with coding and drafting.

## Limitations

- **Survivorship bias:** the universe is the NIFTY 500 list as published in December 2026, not the July list.
- **Fundamentals:** taken from a secondary source; pledge and auditor data were not available systematically.
- **Enterprise value:** excludes cash.
- **Attribution:** uses proxy sector indices.
- **Window length:** a three-month window is too short for statistical inference.
