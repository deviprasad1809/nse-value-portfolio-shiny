# =============================================================================
# app.R - Investor dashboard for the value equity portfolio (R Shiny)
# Practical Assignment - Financial Analytics (2026-27), SBUP / BIMM
# Devi Prasad Samantaray | Roll No. MM2527104 | MBA (DSBA) 2025-2027
#
# Launch from the project root:   shiny::runApp("app")
# Every figure on screen is computed at run time from data/rds/dashboard_data.rds,
# a list of the tables written by scripts 01-04 (also available as CSV in data/).
# No result is typed into this file. For a stand-alone deployment the same RDS
# file is copied next to app.R and picked up automatically.
# =============================================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(dplyr); library(tidyr)
  library(plotly); library(DT)
})
source("fa_functions.R", local = TRUE)   # metric, drawdown and VaR helpers (copy of scripts/fa_functions.R)

# ---- data -------------------------------------------------------------------------
RDS <- c("../data/rds/dashboard_data.rds", "dashboard_data.rds")
D <- readRDS(RDS[file.exists(RDS)][1])
C <- setNames(as.list(D$config$value), D$config$key)
CAP <- as.numeric(C$capital_inr); RF <- as.numeric(C$rf_annual); FORM <- as.Date(C$formation_date)

map <- D$map; pxw <- D$prices_window; daily <- D$daily; W <- D$weights
sel <- D$selected; sig <- D$signals; ind <- D$indicators
cpath <- D$contribution_path; front <- D$frontier; sens <- D$weight_sensitivity; divtab <- D$diversification
corr_est <- D$corr_est; corr_win <- D$corr_win; Rest <- D$returns_est; astats <- D$asset_stats; thesis <- D$thesis
ctr_all <- D$contribution_all; att_all <- D$attribution_all   # all portfolio versions

SCHEMES <- c("Implemented (minimum variance, timed)" = "implemented", "Baseline equal weight (timed)" = "equal_weight",
             "Alternative maximum Sharpe (timed)" = "max_sharpe", "Implemented, no timing (bought 31-Jul)" = "implemented_no_timing",
             "Implemented, including dividends" = "implemented_total_ret")
win_dates <- sort(unique(daily$date))

# ---- formatting and palette (grayscale; colour only where it carries meaning) -----
pct <- function(x, d = 2) ifelse(is.na(x), "n/a", sprintf(paste0("%.", d, "f%%"), 100 * x))
inr <- function(x) paste0("₹", formatC(round(x), format = "d", big.mark = ","))
f2  <- function(x, d = 2) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = d))
PAL <- c(port = "#1a1a1a", bench = "#9a9a9a", pos = "#2f6b3a", neg = "#9e2f2f", mid = "#5a5a5a", light = "#c8c8c8")
GREYS <- c("#000000", "#3a3a3a", "#5f5f5f", "#858585", "#a8a8a8", "#2b2b2b", "#707070", "#b5b5b5")
lay <- function(p, ...) layout(p, font = list(family = "Calibri, Arial, sans-serif", size = 12, color = "#222"),
                               paper_bgcolor = "white", plot_bgcolor = "white", legend = list(orientation = "h", y = 1.12), ...)

kpi  <- function(title, value, sub = NULL) div(class = "kpi", div(class = "kpi-t", title), div(class = "kpi-v", value), if (!is.null(sub)) div(class = "kpi-s", sub))
note <- function(...) div(class = "src", ...)

theme <- bs_theme(version = 5, bg = "#ffffff", fg = "#1a1a1a", primary = "#333333", secondary = "#777777",
                  base_font = font_collection("Calibri", "Carlito", "Arial", "sans-serif"), "font-size-base" = "0.92rem",
                  "border-radius" = "0", "card-border-color" = "#bdbdbd", "navbar-bg" = "#f2f2f2")

ui <- page_navbar(
  title = "Value Portfolio Dashboard", theme = theme, fillable = FALSE, navbar_options = navbar_options(bg = "#f2f2f2"),
  header = tags$head(tags$style(HTML("
    .kpi{border:1px solid #9e9e9e;padding:10px 12px;height:100%;background:#fff}
    .kpi-t{font-size:.74rem;color:#555;text-transform:uppercase;letter-spacing:.03em}
    .kpi-v{font-size:1.35rem;font-weight:700;margin-top:2px;color:#111}.kpi-s{font-size:.75rem;color:#666}
    .src{font-size:.74rem;color:#555;margin-top:6px}.card-header{font-weight:700;background:#f2f2f2}
    .card{box-shadow:none}.disclosure{border:1px solid #9e9e9e;padding:7px 11px;font-size:.82rem;margin-bottom:10px;background:#fafafa}
    table.dataTable thead th{background:#e6e6e6;border-bottom:1px solid #000}.navbar{border-bottom:1px solid #999}
    .navbar .nav-link{font-size:.84rem;padding:.45rem .5rem!important}.navbar-brand{font-size:1rem}
    .footer-id{font-size:.72rem;color:#555;border-top:1px solid #ccc;padding-top:6px;margin-top:8px}"))),
  sidebar = sidebar(width = 290, title = "Filters",
    selectInput("scheme", "Portfolio version", SCHEMES),
    sliderInput("range", "Date range", min = min(win_dates), max = max(win_dates),
                value = c(min(win_dates), max(win_dates)), timeFormat = "%d-%b-%Y"),
    checkboxGroupInput("sectors", "Sectors", choices = sort(unique(map$sector)), selected = unique(map$sector)),
    selectizeInput("stocks", "Stocks", choices = map$ticker, selected = map$ticker, multiple = TRUE),
    sliderInput("conf", "VaR / ES confidence", min = 0.90, max = 0.99, value = 0.95, step = 0.01),
    note(HTML(paste0("Historical simulation prepared after the window. Formation ", format(FORM, "%d-%b-%Y"),
                     "; benchmark ", C$benchmark_name, " (price index); risk-free rate ", pct(RF), " p.a. (91-day T-bill).<br>",
                     "Educational exercise, not investment advice."))),
    div(class = "footer-id", paste0(C$student, " | ", C$roll_no), br(), "MBA (DSBA) 2025-2027, BIMM, SBUP")
  ),

  nav_panel("Executive Overview",
    div(class = "disclosure", "Backtest disclosure: stock selection, weights and entry rules use only data available on or before 31-Jul-2026. Results for August to October 2026 are a historical simulation."),
    uiOutput("kpis"),
    layout_columns(col_widths = c(8, 4),
      card(card_header("Growth of INR 20 lakh: portfolio vs benchmark"), plotlyOutput("growth", height = 340),
           note("Daily closes. Cash awaiting entry earns the T-bill rate; transaction cost 15 bps one-way.")),
      card(card_header("Mandate"), uiOutput("mandate"))),
    card(card_header("Portfolio versions compared (selected date range)"), DTOutput("scheme_tbl"))
  ),
  nav_panel("Holdings & Rationale",
    card(card_header("Holdings, valuation and entry (select a row to read the thesis)"), DTOutput("holdings")),
    layout_columns(col_widths = c(4, 8),
      card(card_header("Allocation by sector"), plotlyOutput("alloc", height = 320)),
      card(card_header("Investment thesis"), uiOutput("thesis_box"))),
    layout_columns(col_widths = c(3, 9),
      card(card_header("Technical entry rule"), uiOutput("rule_txt"), selectInput("tech_stock", "Stock", choices = map$ticker)),
      card(card_header("Price, moving averages, RSI and MACD"), plotlyOutput("tech_chart", height = 480)))
  ),
  nav_panel("Performance",
    layout_columns(col_widths = c(6, 6),
      card(card_header("Monthly returns"), plotlyOutput("monthly", height = 320)),
      card(card_header("Cumulative active return (portfolio minus benchmark)"), plotlyOutput("active", height = 320))),
    card(card_header("Stock prices over the selected range (rebased to 100)"), plotlyOutput("stock_lines", height = 340))
  ),
  nav_panel("Risk & Diversification",
    uiOutput("risk_kpis"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Drawdown from running peak"), plotlyOutput("dd", height = 300)),
      card(card_header(textOutput("corr_title", inline = TRUE)),
           radioButtons("corr_win", NULL, c("Estimation window (3 years)" = "est", "Performance window" = "win"), inline = TRUE),
           plotlyOutput("corr", height = 300))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Concentration and diversification"), DTOutput("div_tbl")),
      card(card_header("Risk contribution vs capital weight (implemented)"), plotlyOutput("rc", height = 300)))
  ),
  nav_panel("Risk-Adjusted Metrics",
    card(card_header("Risk-adjusted performance for the selected range"), DTOutput("ra_tbl"),
         note("Daily simple returns; Rf = 91-day T-bill; Sortino MAR = Rf; beta and Jensen's alpha from OLS of daily excess returns on benchmark excess returns. About three months of data are annualised here, so the ratios are descriptive rather than predictive."))
  ),
  nav_panel("Tail Risk",
    layout_columns(col_widths = c(5, 7),
      card(card_header("Value at Risk and Expected Shortfall (1 day)"), DTOutput("var_tbl"),
           note("Historical = empirical quantile; parametric = normal distribution; Monte Carlo = 20,000 multivariate-normal draws fitted to the 3-year estimation window. Rupee amounts on the INR 20 lakh portfolio.")),
      card(card_header("Distribution of daily portfolio returns (estimation window, implemented weights)"), plotlyOutput("hist", height = 340)))
  ),
  nav_panel("Attribution",
    layout_columns(col_widths = c(6, 6),
      card(card_header("Contribution of each stock to return (selected portfolio version)"), plotlyOutput("contrib", height = 340)),
      card(card_header("Cumulative contribution path (implemented portfolio)"), plotlyOutput("cpath", height = 340))),
    card(card_header("Brinson-Fachler attribution vs NIFTY 50 for the selected portfolio version (single period, buy-and-hold)"), DTOutput("bf_tbl"),
         note("Benchmark sector weights from the NSE Indices NIFTY 50 factsheet, 31-Jul-2026. Benchmark sector returns proxied by NSE sectoral indices; sectors not held are grouped as 'Other sectors' with the return backed out so the benchmark total reconciles to the NIFTY 50. Allocation = (wp - wb)(Rb,s - Rb); Selection = wb(Rp,s - Rb,s); Interaction = (wp - wb)(Rp,s - Rb,s)."))
  ),
  nav_panel("Optimization",
    layout_columns(col_widths = c(7, 5),
      card(card_header("Constrained efficient frontier (estimation window)"), plotlyOutput("frontier", height = 360)),
      card(card_header("Baseline vs optimised weights"), plotlyOutput("wbar", height = 360))),
    card(card_header("Weight sensitivity to the look-back window"),
         radioButtons("sens_obj", NULL, c("Minimum variance" = "w_minvar", "Maximum Sharpe" = "w_maxsharpe"), inline = TRUE),
         plotlyOutput("sens", height = 300),
         note("Long-only, 5% to 25% per stock, at most 30% per sector, fully invested. Mean returns are noisy, so maximum-Sharpe weights move with the look-back; minimum variance needs only the covariance matrix."))
  ),
  nav_panel("Interactive Filters",
    card(card_header("Current selection"), uiOutput("filter_summary")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Selected stocks as a sub-portfolio vs benchmark (implemented weights, rescaled)"), plotlyOutput("sub_growth", height = 320)),
      card(card_header("Return of each selected stock over the range"), plotlyOutput("sub_bars", height = 320))),
    card(card_header("Daily prices and returns for the selection"), DTOutput("filter_tbl"), downloadButton("dl", "Download selection (CSV)"))
  ),
  nav_panel("Investor Commentary",
    card(card_header("Investor commentary"), uiOutput("commentary"))
  )
)

server <- function(input, output, session) {
  dsel <- reactive({
    d <- daily |> filter(scheme == input$scheme, date >= input$range[1], date <= input$range[2]) |> arrange(date)
    validate(need(nrow(d) >= 5, "Select a range of at least 5 sessions."))
    d |> mutate(port_ret = value / lag(value) - 1, bench_ret = bench_close / lag(bench_close) - 1)
  })
  met <- reactive({ d <- dsel(); perf_metrics(d$port_ret[-1], d$bench_ret[-1], RF, RF, input$conf) })
  keep <- reactive({ k <- map$ticker[map$ticker %in% input$stocks & map$sector %in% input$sectors]
                     validate(need(length(k) > 0, "Select at least one stock and sector.")); k })

  # ---- executive overview ----
  output$kpis <- renderUI({
    m <- met(); d <- dsel()
    layout_columns(col_widths = c(2, 2, 2, 2, 2, 2),
      kpi("Portfolio value", inr(last(d$value)), paste("from", inr(first(d$value)))),
      kpi("Cumulative return", pct(m$cum_return), paste(format(first(d$date), "%d-%b"), "to", format(last(d$date), "%d-%b-%Y"))),
      kpi(paste(C$benchmark_name, "return"), pct(m$bench_cum_return), "price index"),
      kpi("Active return", pct(m$active_return), "portfolio minus benchmark"),
      kpi("Volatility (ann.)", pct(m$vol), paste("benchmark", pct(m$bench_vol))),
      kpi("Beta", f2(m$beta), paste("max drawdown", pct(m$max_drawdown))))
  })
  output$growth <- renderPlotly({
    d <- dsel(); d$bench_v <- first(d$value) * d$bench_close / first(d$bench_close)
    plot_ly(d, x = ~date) |>
      add_lines(y = ~value, name = "Portfolio", line = list(color = PAL[["port"]], width = 2.4)) |>
      add_lines(y = ~bench_v, name = C$benchmark_name, line = list(color = PAL[["bench"]], width = 2, dash = "dash")) |>
      lay(yaxis = list(title = "Value (INR)", tickformat = ",.0f"), xaxis = list(title = ""), hovermode = "x unified")
  })
  output$mandate <- renderUI(tags$div(
    tags$p(tags$b("Objective: "), "long-term capital growth (horizon above 3 years) from quality Indian value stocks bought below estimated intrinsic value."),
    tags$p(tags$b("Capital: "), inr(CAP), tags$br(), tags$b("Formation: "), format(FORM, "%d-%b-%Y (%a)"), tags$br(),
           tags$b("Window: "), format(min(win_dates), "%d-%b-%Y"), " to ", format(max(win_dates), "%d-%b-%Y"), " (31-Oct is a Saturday)", tags$br(),
           tags$b("Benchmark: "), C$benchmark_name, tags$br(), tags$b("Holdings: "), nrow(map), " stocks in ", length(unique(map$sector)), " sectors"),
    tags$p(tags$b("Process: "), "sector filter, then sector-aware scorecard and intrinsic value, then technical entry, then constrained minimum-variance weights; buy-and-hold with a 20% stop-loss.")))
  output$scheme_tbl <- renderDT({
    t <- bind_rows(lapply(SCHEMES, function(s) {
      d <- daily |> filter(scheme == s, date >= input$range[1], date <= input$range[2]) |> arrange(date)
      m <- perf_metrics(d$value[-1] / head(d$value, -1) - 1, d$bench_close[-1] / head(d$bench_close, -1) - 1, RF, RF, input$conf)
      data.frame(Version = names(SCHEMES)[SCHEMES == s], Return = m$cum_return, Active = m$active_return, Volatility = m$vol,
                 Beta = round(m$beta, 2), Sharpe = round(m$sharpe, 2), `Max drawdown` = m$max_drawdown, check.names = FALSE)
    }))
    datatable(t, rownames = FALSE, options = list(dom = "t")) |> formatPercentage(c("Return", "Active", "Volatility", "Max drawdown"), 2)
  })

  # ---- holdings & rationale ----
  hold_tbl <- reactive({
    map |> filter(ticker %in% keep()) |>
      left_join(sel |> select(ticker = symbol, score, pe, pb, roe, margin_of_safety, iv_mid, price), by = "ticker") |>
      transmute(Ticker = ticker, Company = company, Sector = sector, Weight = weight_implemented, `Equal wt` = weight_baseline_equal,
                `Amount (INR)` = round(amount_inr), `Score (1-5)` = round(score, 2), `P/E` = round(pe, 1), `P/B` = round(pb, 2), ROE = roe,
                `Price 31-Jul` = round(price, 1), `Intrinsic value` = round(iv_mid, 1), `Margin of safety` = margin_of_safety,
                `Entry date` = entry_date, `Entry price` = round(entry_price, 1), `Entry basis` = entry_type)
  })
  output$holdings <- renderDT(datatable(hold_tbl(), selection = list(mode = "single", selected = 1), rownames = FALSE,
                                        options = list(dom = "t", pageLength = 20, scrollX = TRUE)) |>
                                formatPercentage(c("Weight", "Equal wt", "ROE", "Margin of safety"), 1) |> formatCurrency("Amount (INR)", "₹", digits = 0))
  output$alloc <- renderPlotly({
    a <- map |> filter(ticker %in% keep()) |> group_by(sector) |> summarise(w = sum(weight_implemented)) |> arrange(w)
    plot_ly(a, x = ~w, y = ~factor(sector, levels = sector), type = "bar", orientation = "h", marker = list(color = PAL[["mid"]]),
            text = ~pct(w, 1), textposition = "outside") |> lay(xaxis = list(tickformat = ".0%", title = "Weight"), yaxis = list(title = ""), showlegend = FALSE)
  })
  output$thesis_box <- renderUI({
    h <- hold_tbl(); i <- input$holdings_rows_selected; if (!length(i)) i <- 1
    t <- thesis |> filter(symbol == h$Ticker[i])
    if (!nrow(t)) return(tags$p("No thesis recorded."))
    tags$div(tags$h5(paste(t$symbol, "-", t$company)), tags$p(tags$b("Business: "), t$business), tags$p(tags$b("Thesis: "), t$thesis),
             tags$p(tags$b("Catalysts: "), t$catalysts), tags$p(tags$b("Key risks: "), t$risks), tags$p(tags$b("Thesis invalidated if: "), t$invalidation))
  })
  output$rule_txt <- renderUI(tags$div(
    tags$p(tags$b("Buy signal at close t when all hold:")),
    tags$ol(tags$li("Close above SMA200, or SMA50 rising over 10 sessions"), tags$li("RSI(14) below 70"), tags$li("MACD(12,26) above its 9-day signal")),
    tags$p("Entry at the close of session t+1. With no signal within 20 sessions of 31-Jul, entry at session 21 (time stop). Exit if the close falls 20% below entry.")))
  output$tech_chart <- renderPlotly({
    d <- ind |> filter(symbol == input$tech_stock, date >= FORM - 200); e <- sig |> filter(symbol == input$tech_stock)
    p1 <- plot_ly(d, x = ~date) |> add_lines(y = ~close, name = "Close", line = list(color = "#000")) |>
      add_lines(y = ~sma50, name = "SMA50", line = list(color = "#6e6e6e")) |>
      add_lines(y = ~sma200, name = "SMA200", line = list(color = "#a8a8a8", dash = "dash")) |>
      add_markers(x = e$entry_date, y = e$entry_price, name = "Entry", marker = list(color = "#000", size = 11, symbol = "triangle-up"))
    p2 <- plot_ly(d, x = ~date) |> add_lines(y = ~rsi14, name = "RSI14", line = list(color = "#333")) |>
      add_lines(y = rep(70, nrow(d)), name = "RSI 70", line = list(color = "#999", dash = "dot"))
    p3 <- plot_ly(d, x = ~date) |> add_lines(y = ~macd, name = "MACD", line = list(color = "#000")) |>
      add_lines(y = ~macd_signal, name = "Signal", line = list(color = "#999", dash = "dash"))
    subplot(p1, p2, p3, nrows = 3, shareX = TRUE, heights = c(.55, .2, .25)) |>
      lay(shapes = list(list(type = "line", x0 = FORM, x1 = FORM, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "#555"))), hovermode = "x unified")
  })

  # ---- performance ----
  output$monthly <- renderPlotly({
    d0 <- dsel()
    d <- d0 |> mutate(m = format(date, "%b-%Y"), mo = format(date, "%Y-%m")) |> group_by(mo, m) |>
      summarise(v0 = first(value) / (1 + first(port_ret)), v1 = last(value), b0 = first(bench_close) / (1 + first(bench_ret)), b1 = last(bench_close), .groups = "drop")
    d$v0[1] <- first(d0$value); d$b0[1] <- first(d0$bench_close)
    d <- d |> mutate(Portfolio = v1 / v0 - 1, Benchmark = b1 / b0 - 1)
    plot_ly(d, x = ~factor(m, levels = m)) |>
      add_bars(y = ~Portfolio, name = "Portfolio", marker = list(color = PAL[["port"]])) |>
      add_bars(y = ~Benchmark, name = C$benchmark_name, marker = list(color = PAL[["bench"]])) |>
      lay(yaxis = list(tickformat = ".1%", title = "Return"), xaxis = list(title = ""), barmode = "group")
  })
  output$active <- renderPlotly({
    d <- dsel() |> mutate(a = value / first(value) - bench_close / first(bench_close))
    plot_ly(d, x = ~date, y = ~a, type = "scatter", mode = "lines", fill = "tozeroy", fillcolor = "rgba(0,0,0,0.12)",
            line = list(color = PAL[["port"]]), name = "Active") |> lay(yaxis = list(tickformat = ".1%", title = "Active return"), xaxis = list(title = ""))
  })
  output$stock_lines <- renderPlotly({
    d <- pxw |> filter(symbol %in% keep(), date >= input$range[1], date <= input$range[2]) |>
      group_by(symbol) |> arrange(date) |> mutate(idx = 100 * close / first(close)) |> ungroup()
    plot_ly(d, x = ~date, y = ~idx, color = ~symbol, colors = GREYS, linetype = ~symbol, type = "scatter", mode = "lines") |>
      lay(yaxis = list(title = "Rebased (start = 100)"), xaxis = list(title = ""), hovermode = "x unified")
  })

  # ---- risk & diversification ----
  output$risk_kpis <- renderUI({
    m <- met()
    layout_columns(col_widths = c(2, 2, 2, 2, 2, 2),
      kpi("Volatility (ann.)", pct(m$vol)), kpi("Benchmark volatility", pct(m$bench_vol)), kpi("Beta", f2(m$beta), paste("R-squared", f2(m$r_squared))),
      kpi("Max drawdown", pct(m$max_drawdown), paste(m$dd_duration, "sessions below peak")),
      kpi("Downside deviation", pct(m$downside_dev), "MAR = Rf, annualised"), kpi("Tracking error", pct(m$tracking_error), "annualised"))
  })
  output$dd <- renderPlotly({
    d <- dsel(); d$dd_p <- drawdown_series(c(0, d$port_ret[-1])); d$dd_b <- drawdown_series(c(0, d$bench_ret[-1]))
    plot_ly(d, x = ~date) |> add_lines(y = ~dd_p, name = "Portfolio", fill = "tozeroy", fillcolor = "rgba(0,0,0,0.12)", line = list(color = PAL[["port"]])) |>
      add_lines(y = ~dd_b, name = C$benchmark_name, line = list(color = PAL[["bench"]], dash = "dash")) |>
      lay(yaxis = list(tickformat = ".1%", title = "Drawdown"), xaxis = list(title = ""))
  })
  output$corr_title <- renderText(if (input$corr_win == "est") "Correlation matrix, 01-Aug-2023 to 31-Jul-2026" else "Correlation matrix, performance window")
  output$corr <- renderPlotly({
    cm <- if (input$corr_win == "est") corr_est else corr_win
    k <- intersect(keep(), cm$symbol); m <- as.matrix(cm[match(k, cm$symbol), k])
    plot_ly(x = k, y = k, z = m, type = "heatmap", colorscale = list(c(0, "#ffffff"), c(1, "#262626")), zmin = -0.2, zmax = 1,
            text = round(m, 2), texttemplate = "%{text}") |> lay(xaxis = list(title = ""), yaxis = list(title = "", autorange = "reversed"))
  })
  output$div_tbl <- renderDT({
    t <- divtab |> transmute(Scheme = recode(scheme, w_equal = "Equal weight", w_minvar = "Minimum variance (implemented)", w_maxsharpe = "Maximum Sharpe"),
                             `Effective N (stocks)` = round(effective_n, 2), `Effective N (sectors)` = round(sector_effective_n, 2),
                             `Largest stock` = max_stock_w, `Largest sector` = max_sector_w, `Diversification ratio` = round(diversification_ratio, 2),
                             `Expected vol` = exp_vol, `Avg pairwise corr` = round(avg_pairwise_corr, 2))
    datatable(t, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |> formatPercentage(c("Largest stock", "Largest sector", "Expected vol"), 1)
  })
  output$rc <- renderPlotly({
    d <- W |> filter(symbol %in% keep())
    plot_ly(d, x = ~symbol) |> add_bars(y = ~implemented, name = "Capital weight", marker = list(color = PAL[["light"]], line = list(color = "#000", width = 1))) |>
      add_bars(y = ~rc_minvar, name = "Risk contribution", marker = list(color = PAL[["port"]])) |>
      lay(yaxis = list(tickformat = ".0%", title = ""), xaxis = list(title = ""), barmode = "group")
  })

  # ---- risk-adjusted ----
  output$ra_tbl <- renderDT({
    m <- met()
    t <- data.frame(
      Measure = c("Sharpe ratio", "Sortino ratio", "Treynor ratio", "Information ratio", "M-squared (Modigliani)", "M-squared minus benchmark return",
                  "Jensen's alpha (annualised)", "Jensen's alpha t-stat (p-value)", "Beta", "Annualised volatility", "Annualised return (portfolio)", "Annualised return (benchmark)"),
      Portfolio = c(f2(m$sharpe), f2(m$sortino), pct(m$treynor), f2(m$info_ratio), pct(m$m2), pct(m$m2_excess), pct(m$jensen_alpha_ann),
                    paste0(f2(m$jensen_alpha_t), " (", f2(m$jensen_alpha_p, 3), ")"), f2(m$beta), pct(m$vol), pct(m$ann_return), pct(m$bench_ann_return)),
      Benchmark = c(f2(m$bench_sharpe), "", "", "", pct(m$bench_ann_return), "", "", "", "1.00", pct(m$bench_vol), "", ""),
      Definition = c("(Rp - Rf) / sigma p: excess return per unit of total risk", "(Rp - MAR) / downside deviation, MAR = Rf",
                     "(Rp - Rf) / beta: excess return per unit of systematic risk", "(Rp - Rb) / tracking error",
                     "Rf + Sharpe x sigma b: return scaled to benchmark volatility", "M-squared - Rb; positive means ahead on a risk-matched basis",
                     "Intercept of (Rp - Rf) = alpha + beta (Rb - Rf) + e, daily, compounded to annual", "|t| below 2 means alpha is not distinguishable from zero",
                     "Sensitivity to the benchmark", "Daily sigma x sqrt(252)", "(1 + R)^(252/n) - 1", "Same convention"))
    datatable(t, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })

  # ---- tail risk ----
  output$var_tbl <- renderDT({
    cf <- input$conf; Rm <- as.matrix(Rest[, W$symbol]); rp_est <- drop(Rm %*% W$implemented); rw <- dsel()$port_ret[-1]
    hv <- function(r) { q <- quantile(r, 1 - cf); c(-q, -mean(r[r <= q])) }
    pv <- function(r) { z <- qnorm(1 - cf); c(-(mean(r) + z * sd(r)), -(mean(r) - sd(r) * dnorm(z) / (1 - cf))) }
    mc <- mc_var_es(Rm, W$implemented, cf)
    t <- data.frame(Window = c(rep("Estimation (3 years)", 3), rep("Performance (selected range)", 2)),
                    Method = c("Historical", "Parametric (normal)", "Monte Carlo", "Historical", "Parametric (normal)"),
                    VaR = c(hv(rp_est)[1], pv(rp_est)[1], mc[1], hv(rw)[1], pv(rw)[1]), ES = c(hv(rp_est)[2], pv(rp_est)[2], mc[2], hv(rw)[2], pv(rw)[2]))
    t$`VaR (INR)` <- round(t$VaR * CAP); t$`ES (INR)` <- round(t$ES * CAP)
    datatable(t, rownames = FALSE, caption = paste0("Confidence ", cf * 100, "%, horizon 1 trading day"), options = list(dom = "t")) |>
      formatPercentage(c("VaR", "ES"), 2) |> formatCurrency(c("VaR (INR)", "ES (INR)"), "₹", digits = 0)
  })
  output$hist <- renderPlotly({
    r <- drop(as.matrix(Rest[, W$symbol]) %*% W$implemented); q <- quantile(r, 1 - input$conf)
    plot_ly(x = r, type = "histogram", nbinsx = 70, marker = list(color = PAL[["light"]], line = list(color = "#555", width = .5)), name = "Daily return") |>
      lay(xaxis = list(tickformat = ".1%", title = "Daily return"), yaxis = list(title = "Days"),
          shapes = list(list(type = "line", x0 = q, x1 = q, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#000", dash = "dash"))),
          annotations = list(list(x = q, y = 1, yref = "paper", text = paste0("VaR ", input$conf * 100, "%"), showarrow = FALSE, xanchor = "right")))
  })

  # ---- attribution (follows the portfolio-version filter) ----
  ctr <- reactive(ctr_all |> filter(portfolio_key == input$scheme) |> rename(contribution = return_contribution, sleeve_return = stock_return))
  bfr <- reactive(att_all |> filter(portfolio_key == input$scheme) |> select(-portfolio_key, -portfolio))
  output$contrib <- renderPlotly({
    d <- ctr() |> filter(symbol %in% keep()) |> arrange(contribution)
    plot_ly(d, y = ~factor(symbol, levels = symbol), x = ~contribution, type = "bar", orientation = "h",
            marker = list(color = ifelse(d$contribution >= 0, PAL[["pos"]], PAL[["neg"]])),
            text = ~paste0(sprintf("%.2f%%", 100 * contribution), " | ", inr(pnl_inr)), hoverinfo = "text") |>
      lay(xaxis = list(tickformat = ".1%", title = "Contribution to return"), yaxis = list(title = ""), showlegend = FALSE)
  })
  output$cpath <- renderPlotly({
    d <- cpath |> filter(symbol %in% keep(), date >= input$range[1], date <= input$range[2])
    plot_ly(d, x = ~date, y = ~cum_contribution, color = ~symbol, colors = GREYS, linetype = ~symbol, type = "scatter", mode = "lines") |>
      lay(yaxis = list(tickformat = ".1%", title = "Cumulative contribution"), xaxis = list(title = ""))
  })
  output$bf_tbl <- renderDT({
    datatable(bfr() |> rename(Sector = sector, `Benchmark proxy` = proxy, `Port. wt` = wp, `Bench. wt` = wb, `Port. sector ret` = rp,
                           `Bench. sector ret` = rb, Allocation = allocation, Selection = selection, Interaction = interaction, `Total effect` = total),
              rownames = FALSE, options = list(dom = "t", scrollX = TRUE, pageLength = 20)) |>
      formatPercentage(c("Port. wt", "Bench. wt", "Port. sector ret", "Bench. sector ret", "Allocation", "Selection", "Interaction", "Total effect"), 2)
  })

  # ---- optimization ----
  output$frontier <- renderPlotly({
    S <- cov(as.matrix(Rest[, W$symbol])) * 252; mu <- colMeans(as.matrix(Rest[, W$symbol])) * 252
    lab <- c(w_equal = "Equal weight", w_minvar = "Minimum variance", w_maxsharpe = "Maximum Sharpe")
    pp <- bind_rows(lapply(names(lab), function(k) data.frame(name = lab[[k]], vol = sqrt(drop(t(W[[k]]) %*% S %*% W[[k]])), ret = sum(W[[k]] * mu))))
    plot_ly() |> add_lines(data = front, x = ~vol, y = ~ret, name = "Constrained frontier", line = list(color = "#000")) |>
      add_markers(data = astats, x = ~ann_vol, y = ~ann_mean, text = ~symbol, name = "Stocks", marker = list(color = "#b0b0b0", size = 8)) |>
      add_markers(data = pp, x = ~vol, y = ~ret, text = ~name, name = "Portfolios",
                  marker = list(size = 12, color = "#000", symbol = c("circle-open", "triangle-up", "square"))) |>
      lay(xaxis = list(tickformat = ".0%", title = "Annualised volatility"), yaxis = list(tickformat = ".0%", title = "Annualised mean return (historical)"))
  })
  output$wbar <- renderPlotly({
    d <- W |> select(symbol, `Equal weight` = w_equal, `Minimum variance` = w_minvar, `Maximum Sharpe` = w_maxsharpe) |> pivot_longer(-symbol)
    plot_ly(d, x = ~symbol, y = ~value, color = ~name, type = "bar", colors = c("#d0d0d0", "#7a7a7a", "#1a1a1a")) |>
      lay(yaxis = list(tickformat = ".0%", title = "Weight"), xaxis = list(title = ""), barmode = "group")
  })
  output$sens <- renderPlotly({
    d <- sens |> mutate(w = .data[[input$sens_obj]])
    plot_ly(d, x = ~symbol, y = ~w, color = ~lookback, colors = c("#d9d9d9", "#a6a6a6", "#595959", "#1a1a1a"), type = "bar") |>
      lay(yaxis = list(tickformat = ".0%", title = "Weight"), xaxis = list(title = ""), barmode = "group")
  })

  # ---- interactive filters ----
  fsel <- reactive(pxw |> filter(symbol %in% keep(), date >= input$range[1], date <= input$range[2]) |> arrange(symbol, date))
  output$filter_summary <- renderUI({
    k <- keep(); w <- map |> filter(ticker %in% k)
    tags$p(sprintf("%d of %d stocks (%s) across %d sector(s), covering %s of implemented capital. Date range %s to %s (%d sessions). Portfolio version: %s.",
                   length(k), nrow(map), paste(k, collapse = ", "), length(unique(w$sector)), pct(sum(w$weight_implemented), 1),
                   format(input$range[1], "%d-%b-%Y"), format(input$range[2], "%d-%b-%Y"), sum(win_dates >= input$range[1] & win_dates <= input$range[2]),
                   names(SCHEMES)[SCHEMES == input$scheme]))
  })
  output$sub_growth <- renderPlotly({
    w <- map |> filter(ticker %in% keep()) |> transmute(symbol = ticker, w = weight_implemented / sum(weight_implemented))
    d <- fsel() |> group_by(symbol) |> mutate(g = close / first(close)) |> ungroup() |> inner_join(w, by = "symbol") |>
      group_by(date) |> summarise(Selection = sum(w * g), .groups = "drop")
    b <- daily |> filter(scheme == "implemented", date >= input$range[1], date <= input$range[2]) |> arrange(date) |>
      transmute(date, Benchmark = bench_close / first(bench_close))
    d <- inner_join(d, b, by = "date")
    plot_ly(d, x = ~date) |> add_lines(y = ~Selection - 1, name = "Selected stocks (buy-and-hold from range start)", line = list(color = PAL[["port"]], width = 2.2)) |>
      add_lines(y = ~Benchmark - 1, name = C$benchmark_name, line = list(color = PAL[["bench"]], dash = "dash")) |>
      lay(yaxis = list(tickformat = ".1%", title = "Cumulative return"), xaxis = list(title = ""), hovermode = "x unified")
  })
  output$sub_bars <- renderPlotly({
    d <- fsel() |> group_by(symbol) |> summarise(r = last(close) / first(close) - 1) |> arrange(r)
    plot_ly(d, x = ~r, y = ~factor(symbol, levels = symbol), type = "bar", orientation = "h",
            marker = list(color = ifelse(d$r >= 0, PAL[["pos"]], PAL[["neg"]])), text = ~pct(r), textposition = "auto", insidetextfont = list(color = "white")) |>
      lay(xaxis = list(tickformat = ".0%", title = "Price return over range"), yaxis = list(title = ""), showlegend = FALSE)
  })
  output$filter_tbl <- renderDT(datatable(fsel() |> transmute(Date = date, Ticker = symbol, Company = company, Sector = sector, Close = round(close, 2), `Daily return` = simple_return),
                                          rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE)) |> formatPercentage("Daily return", 2))
  output$dl <- downloadHandler(filename = function() paste0("selection_", format(input$range[1]), "_", format(input$range[2]), ".csv"),
                               content = function(f) utils::write.csv(fsel(), f, row.names = FALSE))

  # ---- investor commentary (text assembled from the data) ----
  output$commentary <- renderUI({
    m <- met(); c2 <- ctr() |> arrange(desc(contribution)); b2 <- bfr() |> filter(sector == "TOTAL")
    best <- c2[1, ]; worst <- c2[nrow(c2), ]; mv <- divtab |> filter(scheme == "w_minvar")
    tags$div(
      tags$h5("Result for the period"),
      tags$p(sprintf("Between %s and %s the %s returned %s, against %s for the %s, an active return of %s. Annualised volatility was %s (benchmark %s), beta %s and the deepest fall from peak %s.",
                     format(input$range[1], "%d-%b-%Y"), format(input$range[2], "%d-%b-%Y"), tolower(names(SCHEMES)[SCHEMES == input$scheme]),
                     pct(m$cum_return), pct(m$bench_cum_return), C$benchmark_name, pct(m$active_return), pct(m$vol), pct(m$bench_vol), f2(m$beta), pct(m$max_drawdown))),
      tags$h5("What drove it"),
      tags$p(sprintf("Over the full window %s added the most (%s of portfolio return; the holding itself moved %s) and %s cost the most (%s; holding return %s). Brinson-Fachler splits the full-window active return into allocation %s, selection %s and interaction %s.",
                     best$symbol, pct(best$contribution), pct(best$sleeve_return), worst$symbol, pct(worst$contribution), pct(worst$sleeve_return),
                     pct(b2$allocation), pct(b2$selection), pct(b2$interaction))),
      tags$h5("Risks to keep in view"),
      tags$p(sprintf("The book holds %d stocks with an effective count of %s, so a single large position (the largest is %s) can move the result noticeably. Oil prices, a turn in the rate cycle and trade-policy news remain the main outside risks. The weights rest on a three-year covariance estimate, and historical VaR assumes the past distribution of returns carries forward.",
                     nrow(map), f2(mv$effective_n), pct(mv$max_stock_w, 1))),
      tags$h5("Limitations"),
      tags$p("Three months (about 62 sessions) is too short to judge a strategy built for three years or more; the annualised ratios and alpha are not statistically significant. Returns are compared with the NIFTY 50 price index, with dividends shown separately; taxes are ignored and costs are approximated at 15 bps one-way. Benchmark sector returns in the attribution are proxied by NSE sectoral indices. This is a historical simulation prepared in December 2026 with every rule fixed on information available at 31-Jul-2026."))
  })
}

shinyApp(ui, server)
