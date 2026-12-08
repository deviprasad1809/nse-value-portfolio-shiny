# =============================================================================
# 04_performance_risk_attribution.R
# Practical Assignment - Financial Analytics (2026-27)
# Equity Portfolio Construction, Performance Attribution and Interactive
# Dashboard Development using R Shiny
# Student : Devi Prasad Samantaray | Roll No. MM2527104
# Program : MBA (Data Science and Business Analytics), 2025-2027
# Institute: Balaji Institute of Modern Management (BIMM), Sri Balaji University, Pune
# -----------------------------------------------------------------------------
# Stage 2 Parts C-E: returns, risk, risk-adjusted measures, VaR/ES, contribution and
# Brinson-Fachler attribution; exports data/performance_risk_metrics_output.csv.
# Run from the project root:  source("scripts/04_performance_risk_attribution.R")
# =============================================================================
source("scripts/00_config.R"); source("scripts/fa_functions.R")

# ---- Parts C & D: performance and risk -----------------------------------------
local({
W   <- read_csv(p("data/supporting/weights.csv"), show_col_types = FALSE)
sig <- read_csv(p("data/supporting/entry_signals.csv"), show_col_types = FALSE)
pxf <- read_csv(p("data/supporting/prices_full.csv"), show_col_types = FALSE)
Rest <- read_csv(p("data/supporting/returns_estimation_window.csv"), show_col_types = FALSE)

bench <- pxf |> filter(symbol == CFG$benchmark_symbol, date >= CFG$formation_date, date <= CFG$window_end) |>
  arrange(date) |> transmute(date, bench_close = close)
schemes <- c(implemented = "implemented", equal = "w_equal", minvar = "w_minvar", maxsharpe = "w_maxsharpe")

run_scheme <- function(col, timing = TRUE, price_col = "close") {
  w <- setNames(W[[col]], W$symbol)
  pr <- pxf |> filter(symbol %in% W$symbol) |> transmute(date, symbol, close = .data[[price_col]])
  simulate_portfolio(pr, w, sig, CFG$formation_date, CFG$window_end, CFG$capital_inr,
                     CFG$rf_annual, CFG$txn_cost_bps, use_timing = timing)
}
sims <- list(
  implemented            = run_scheme("implemented"),
  equal_weight           = run_scheme("w_equal"),
  max_sharpe             = run_scheme("w_maxsharpe"),
  implemented_no_timing  = run_scheme("implemented", timing = FALSE),
  implemented_total_ret  = run_scheme("implemented", price_col = "adjusted")
)
daily <- lapply(names(sims), function(k) {
  s <- sims[[k]] |> left_join(bench, by = "date")
  s |> transmute(date, scheme = k, value, port_ret = value / lag(value) - 1,
                 bench_close, bench_ret = bench_close / lag(bench_close) - 1,
                 bench_value = CFG$capital_inr * bench_close / first(bench_close))
}) |> bind_rows()
v0 <- daily$value[daily$date == CFG$formation_date]   # day-0 value = capital less any same-day entry cost
stopifnot(all(v0 <= CFG$capital_inr + 1e-6 & v0 >= CFG$capital_inr * (1 - CFG$txn_cost_bps / 1e4) - 1e-6))

summ <- daily |> filter(date > CFG$formation_date) |> group_by(scheme) |>
  group_modify(~ as.data.frame(perf_metrics(.x$port_ret, .x$bench_ret, CFG$rf_annual, CFG$mar_annual, CFG$var_conf))) |>
  ungroup() |> mutate(first_obs = min(daily$date[daily$date > CFG$formation_date]),
                      last_obs = max(daily$date), base_date = CFG$formation_date)

# ---- periodic (monthly) returns ----
monthly <- daily |> filter(scheme == "implemented") |> mutate(month = format(date, "%Y-%m")) |>
  group_by(month) |> summarise(end_value = last(value), end_bench = last(bench_close), .groups = "drop") |>
  mutate(prev_v = lag(end_value, default = CFG$capital_inr),
         prev_b = lag(end_bench, default = bench$bench_close[1]),
         port_return = end_value / prev_v - 1, bench_return = end_bench / prev_b - 1,
         active_return = port_return - bench_return) |> filter(month >= "2026-08")

# ---- tail risk on the longer estimation window (constant implemented weights) ----
Rm <- as.matrix(Rest[, W$symbol]); w_imp <- W$implemented
rp_est <- drop(Rm %*% w_imp)
bench_est <- read_csv(p("data/supporting/prices_preformation.csv"), show_col_types = FALSE) |>
  filter(symbol == CFG$benchmark_symbol) |> arrange(date) |> mutate(rb = close / lag(close) - 1) |>
  filter(date %in% Rest$date)
m_est <- perf_metrics(rp_est, bench_est$rb[match(Rest$date, bench_est$date)], CFG$rf_annual, CFG$mar_annual, CFG$var_conf)
mc <- mc_var_es(Rm, w_imp, CFG$var_conf)
tail_tbl <- data.frame(
  window = c("Estimation 01-Aug-2023..31-Jul-2026 (3y)", "Performance 03-Aug..30-Oct-2026 (3m)"),
  n_obs = c(m_est$n_obs, summ$n_obs[summ$scheme == "implemented"]),
  var_hist_1d = c(m_est$var_hist, summ$var_hist[summ$scheme == "implemented"]),
  es_hist_1d  = c(m_est$es_hist,  summ$es_hist[summ$scheme == "implemented"]),
  var_param_1d = c(m_est$var_param, summ$var_param[summ$scheme == "implemented"]),
  es_param_1d  = c(m_est$es_param,  summ$es_param[summ$scheme == "implemented"]),
  var_mc_1d = c(mc["var_mc"], NA), es_mc_1d = c(mc["es_mc"], NA),
  max_drawdown = c(m_est$max_drawdown, summ$max_drawdown[summ$scheme == "implemented"]),
  vol = c(m_est$vol, summ$vol[summ$scheme == "implemented"]),
  beta = c(m_est$beta, summ$beta[summ$scheme == "implemented"])) |>
  mutate(var_hist_1d_inr = var_hist_1d * CFG$capital_inr, es_hist_1d_inr = es_hist_1d * CFG$capital_inr,
         var_hist_10d_sqrt = var_hist_1d * sqrt(10))
# VaR sensitivity to confidence level & look-back
var_sens <- expand.grid(conf = c(0.90, 0.95, 0.99), lookback_years = c(1, 2, 3)) |>
  rowwise() |> mutate(
    var_hist = { r <- tail(rp_est, round(252 * lookback_years)); -quantile(r, 1 - conf) },
    es_hist  = { r <- tail(rp_est, round(252 * lookback_years)); q <- quantile(r, 1 - conf); -mean(r[r <= q]) }) |>
  ungroup()

# ---- stock-level window stats & correlation in window ----
stock_ret <- pxf |> filter(symbol %in% W$symbol, date >= CFG$formation_date, date <= CFG$window_end) |>
  group_by(symbol) |> arrange(date) |> mutate(r = close / lag(close) - 1) |> ungroup()
corr_win <- stock_ret |> select(date, symbol, r) |> pivot_wider(names_from = symbol, values_from = r) |>
  drop_na() |> select(-date) |> cor()

# ---- PerformanceAnalytics cross-check (implemented scheme) ----
imp <- daily |> filter(scheme == "implemented", date > CFG$formation_date)
xr <- xts(imp$port_ret, imp$date); xb <- xts(imp$bench_ret, imp$date)
rfd <- rf_daily(CFG$rf_annual)
pa_check <- data.frame(
  metric = c("Annualised SD", "Beta (CAPM)", "Max drawdown", "Historical VaR 95% 1d", "Historical ES 95% 1d",
             "Information ratio"),
  PerformanceAnalytics = c(StdDev.annualized(xr), CAPM.beta(xr, xb, rfd), maxDrawdown(xr),
                           -VaR(xr, 0.95, method = "historical"), -ES(xr, 0.95, method = "historical"),
                           InformationRatio(xr, xb)),
  this_project = with(summ[summ$scheme == "implemented", ], c(vol, beta, -max_drawdown, var_hist, es_hist, info_ratio)))

write_csv(daily, p("data/supporting/daily_portfolio_values.csv"))
write_csv(summ, p("data/supporting/perf_summary.csv"))
write_csv(monthly, p("data/supporting/monthly_returns.csv"))
write_csv(tail_tbl, p("data/supporting/tail_risk.csv"))
write_csv(var_sens, p("data/supporting/var_sensitivity.csv"))
write_csv(as.data.frame(corr_win) |> mutate(symbol = rownames(corr_win), .before = 1), p("data/supporting/correlation_window.csv"))
write_csv(pa_check, p("data/supporting/pa_crosscheck.csv"))
print(summ |> select(scheme, cum_return, bench_cum_return, active_return, vol, beta, sharpe, sortino,
                     treynor, info_ratio, m2, jensen_alpha_ann, max_drawdown, var_hist, es_hist), width = 250)
print(monthly); print(tail_tbl, digits = 3); print(pa_check, digits = 4)

})

# ---- Part E: contribution and attribution -------------------------------------
local({
W     <- read_csv(p("data/supporting/weights.csv"), show_col_types = FALSE)
daily <- read_csv(p("data/supporting/daily_portfolio_values.csv"), show_col_types = FALSE)
pxf   <- read_csv(p("data/supporting/prices_full.csv"), show_col_types = FALSE)
bw    <- read_csv(p("data/raw/nifty50_sector_weights_20260731.csv"), show_col_types = FALSE)

imp <- daily |> filter(scheme == "implemented")
sims_end <- read_csv(p("data/supporting/daily_portfolio_values.csv"), show_col_types = FALSE)
# sleeve values: re-run the implemented simulation to get per-stock sleeves
sig <- read_csv(p("data/supporting/entry_signals.csv"), show_col_types = FALSE)
sl <- simulate_portfolio(pxf |> filter(symbol %in% W$symbol) |> select(date, symbol, close),
                         setNames(W$implemented, W$symbol), sig, CFG$formation_date, CFG$window_end,
                         CFG$capital_inr, CFG$rf_annual, CFG$txn_cost_bps)
V0 <- CFG$capital_inr
contrib <- data.frame(symbol = W$symbol, sector = W$sector, weight = W$implemented,
                      start_value = as.numeric(sl[1, W$symbol]), end_value = as.numeric(sl[nrow(sl), W$symbol])) |>
  mutate(sleeve_return = end_value / start_value - 1, contribution = (end_value - start_value) / V0,
         pnl_inr = end_value - start_value) |> arrange(desc(contribution))
rp_total <- sl$value[nrow(sl)] / V0 - 1
stopifnot(abs(sum(contrib$contribution) - rp_total) < 1e-9)

# cumulative contribution path (for the dashboard)
contrib_path <- sl |> mutate(across(all_of(W$symbol), ~ (.x - first(.x)) / V0)) |>
  select(date, all_of(W$symbol)) |> pivot_longer(-date, names_to = "symbol", values_to = "cum_contribution")

# ---- benchmark sector returns ----
idx_ret <- function(sym) {
  d <- pxf |> filter(symbol == sym, date >= CFG$formation_date, date <= CFG$window_end) |> arrange(date)
  last(d$close) / first(d$close) - 1
}
b <- pxf |> filter(symbol == CFG$benchmark_symbol, date >= CFG$formation_date, date <= CFG$window_end) |> arrange(date)
rb_total <- last(b$close) / first(b$close) - 1

held <- unique(W$sector)
bw <- bw |> mutate(sector_grp = ifelse(sector %in% held, sector, "Other sectors")) |>
  group_by(sector_grp) |> summarise(wb = sum(weight) / 100, .groups = "drop") |> rename(sector = sector_grp)
bw$wb <- bw$wb / sum(bw$wb)
bw$rb <- sapply(bw$sector, function(s) if (s %in% names(SECTOR_INDEX)) idx_ret(SECTOR_INDEX[[s]]) else NA)
bw$proxy <- ifelse(bw$sector %in% names(SECTOR_INDEX), SECTOR_INDEX[bw$sector], "Backed out (residual)")
o <- bw$sector == "Other sectors"
bw$rb[o] <- (rb_total - sum(bw$wb[!o] * bw$rb[!o])) / bw$wb[o]

ps <- contrib |> group_by(sector) |> summarise(wp = sum(weight), start = sum(start_value), end = sum(end_value),
                                                .groups = "drop") |> mutate(rp = end / start - 1)
bf <- bw |> left_join(ps |> select(sector, wp, rp), by = "sector") |> mutate(wp = coalesce(wp, 0)) |>
  select(sector, proxy, wp, wb, rp, rb)
bf <- brinson_fachler(bf, rb_total)
tot <- data.frame(sector = "TOTAL", proxy = "", wp = sum(bf$wp), wb = sum(bf$wb),
                  rp = rp_total, rb = rb_total, allocation = sum(bf$allocation), selection = sum(bf$selection),
                  interaction = sum(bf$interaction), total = sum(bf$total))
bf <- bind_rows(bf, tot)
recon <- data.frame(portfolio_return = rp_total, benchmark_return = rb_total, active_return = rp_total - rb_total,
                    brinson_total = tot$total, residual = rp_total - rb_total - tot$total)

write_csv(contrib, p("data/supporting/contribution.csv"))
write_csv(contrib_path, p("data/supporting/contribution_path.csv"))
write_csv(bf, p("data/supporting/brinson_fachler.csv"))
write_csv(recon, p("data/supporting/attribution_reconciliation.csv"))
print(contrib, digits = 3); print(bf, digits = 3); print(recon, digits = 4)

})

# ---- Consolidated metric export for submission ------------------------------------
local({
  s <- read_csv(p("data/supporting/perf_summary.csv"), show_col_types = FALSE)
  lab <- c(implemented = "Implemented (min-variance, timed)", equal_weight = "Baseline equal weight (timed)",
           max_sharpe = "Max-Sharpe alternative (timed)", implemented_no_timing = "Implemented, bought 31-Jul (no timing)",
           implemented_total_ret = "Implemented, dividends included")
  defs <- c(cum_return = "Cumulative simple return, 31-Jul-2026 close to 30-Oct-2026 close",
            bench_cum_return = "NIFTY 50 price-index return, same dates", active_return = "Portfolio minus benchmark cumulative return",
            ann_return = "(1+R)^(252/n)-1, indicative only (n = 62)", vol = "Daily SD x sqrt(252)", beta = "OLS slope of daily excess returns on benchmark excess returns",
            r_squared = "OLS R-squared", downside_dev = "Downside deviation below MAR = Rf, annualised", tracking_error = "SD of daily active return x sqrt(252)",
            sharpe = "(Rp - Rf) / SD", sortino = "(Rp - MAR) / downside deviation", treynor = "(Rp - Rf) / beta", info_ratio = "(Rp - Rb) / tracking error",
            m2 = "Rf + Sharpe x benchmark SD", m2_excess = "M-squared minus benchmark return", jensen_alpha_ann = "CAPM regression intercept, annualised",
            jensen_alpha_t = "t-statistic of alpha", jensen_alpha_p = "p-value of alpha", max_drawdown = "Largest peak-to-trough decline",
            dd_duration = "Longest spell below prior peak (sessions)", var_hist = "Historical VaR 95%, 1-day", es_hist = "Historical ES 95%, 1-day",
            var_param = "Parametric (normal) VaR 95%, 1-day", es_param = "Parametric (normal) ES 95%, 1-day")
  perf_long <- s |> select(scheme, all_of(names(defs))) |> pivot_longer(-scheme, names_to = "metric", values_to = "value") |>
    mutate(table = "Performance & risk (window 03-Aug to 30-Oct-2026)", portfolio_version = lab[scheme], definition = defs[metric],
           window = "Performance window, 62 daily returns") |> select(table, portfolio_version, metric, value, definition, window)
  tl <- read_csv(p("data/supporting/tail_risk.csv"), show_col_types = FALSE) |>
    select(window, var_hist_1d, es_hist_1d, var_param_1d, es_param_1d, var_mc_1d, es_mc_1d, max_drawdown, vol, beta) |>
    pivot_longer(-window, names_to = "metric", values_to = "value") |>
    mutate(table = "Tail risk (implemented weights, 95%, 1-day)", portfolio_version = lab["implemented"], definition = "Historical / parametric / Monte Carlo (20,000 MVN draws)")
  bfx <- read_csv(p("data/supporting/brinson_fachler.csv"), show_col_types = FALSE) |>
    select(sector, wp, wb, rp, rb, allocation, selection, interaction, total) |> pivot_longer(-sector, names_to = "metric", values_to = "value") |>
    transmute(table = "Brinson-Fachler attribution vs NIFTY 50", portfolio_version = lab["implemented"], metric = paste(sector, metric, sep = " | "), value,
              definition = "Allocation=(wp-wb)(Rb,s-Rb); Selection=wb(Rp,s-Rb,s); Interaction=(wp-wb)(Rp,s-Rb,s)", window = "31-Jul to 30-Oct-2026")
  ctr <- read_csv(p("data/supporting/contribution.csv"), show_col_types = FALSE) |>
    select(symbol, weight, sleeve_return, contribution, pnl_inr) |> pivot_longer(-symbol, names_to = "metric", values_to = "value") |>
    transmute(table = "Stock contribution", portfolio_version = lab["implemented"], metric = paste(symbol, metric, sep = " | "), value,
              definition = "Contribution = sleeve P&L / initial capital (sums to portfolio return)", window = "31-Jul to 30-Oct-2026")
  mon <- read_csv(p("data/supporting/monthly_returns.csv"), show_col_types = FALSE) |> select(month, port_return, bench_return, active_return) |>
    pivot_longer(-month, names_to = "metric", values_to = "value") |>
    transmute(table = "Monthly returns", portfolio_version = lab["implemented"], metric = paste(month, metric, sep = " | "), value, definition = "Calendar-month simple return", window = month)
  out <- bind_rows(perf_long, tl, bfx, ctr, mon) |> mutate(rf_annual = CFG$rf_annual, benchmark = CFG$benchmark_name)
  write_csv(out, p("data/performance_risk_metrics_output.csv"))
  message("Exported data/performance_risk_metrics_output.csv (", nrow(out), " rows)")
})

# ---- run settings read by the dashboard (app/app.R) --------------------------------
write_csv(tibble::tibble(key = c("capital_inr", "rf_annual", "formation_date", "benchmark_name", "rf_source", "student", "roll_no"),
                         value = c(CFG$capital_inr, CFG$rf_annual, as.character(CFG$formation_date), CFG$benchmark_name, CFG$rf_source, CFG$student, CFG$roll_no)),
          p("data/supporting/config.csv"))

# ---- Part F: submission CSVs for every portfolio version ----------------------------
# (i) equal weight, (ii) minimum variance (implemented), (iii) maximum Sharpe,
# (iv) other portfolios built from the same stocks: minimum variance bought on 31-Jul
#      without the timing rule, and minimum variance with dividends reinvested.
# The original implemented-portfolio results above are unchanged; this section applies
# the same contribution and Brinson-Fachler method to the other versions.
local({
  W   <- read_csv(p("data/supporting/weights.csv"), show_col_types = FALSE)
  sig <- read_csv(p("data/supporting/entry_signals.csv"), show_col_types = FALSE)
  pxf <- read_csv(p("data/supporting/prices_full.csv"), show_col_types = FALSE)
  Rest <- read_csv(p("data/supporting/returns_estimation_window.csv"), show_col_types = FALSE)
  bw0 <- read_csv(p("data/raw/nifty50_sector_weights_20260731.csv"), show_col_types = FALSE)
  s   <- read_csv(p("data/supporting/perf_summary.csv"), show_col_types = FALSE)
  V0  <- CFG$capital_inr
  versions <- tibble::tribble(
    ~key, ~label, ~wcol, ~timing, ~price_col,
    "equal_weight", "(i) Equal weight (baseline, timed)", "w_equal", TRUE, "close",
    "implemented", "(ii) Minimum variance (implemented, timed)", "w_minvar", TRUE, "close",
    "max_sharpe", "(iii) Maximum Sharpe (timed)", "w_maxsharpe", TRUE, "close",
    "implemented_no_timing", "(iv-a) Minimum variance, bought 31-Jul (no timing)", "w_minvar", FALSE, "close",
    "implemented_total_ret", "(iv-b) Minimum variance, dividends included", "w_minvar", TRUE, "adjusted")

  # benchmark sector weights and returns (same as Part E)
  idx_ret <- function(sym) { d <- pxf |> filter(symbol == sym, date >= CFG$formation_date, date <= CFG$window_end) |> arrange(date); last(d$close) / first(d$close) - 1 }
  b <- pxf |> filter(symbol == CFG$benchmark_symbol, date >= CFG$formation_date, date <= CFG$window_end) |> arrange(date)
  rb_total <- last(b$close) / first(b$close) - 1
  held <- unique(W$sector)
  bw <- bw0 |> mutate(sector = ifelse(sector %in% held, sector, "Other sectors")) |> group_by(sector) |>
    summarise(wb = sum(weight) / 100, .groups = "drop"); bw$wb <- bw$wb / sum(bw$wb)
  bw$rb <- sapply(bw$sector, function(x) if (x %in% names(SECTOR_INDEX)) idx_ret(SECTOR_INDEX[[x]]) else NA)
  bw$proxy <- ifelse(bw$sector %in% names(SECTOR_INDEX), SECTOR_INDEX[bw$sector], "Backed out (residual)")
  o <- bw$sector == "Other sectors"; bw$rb[o] <- (rb_total - sum(bw$wb[!o] * bw$rb[!o])) / bw$wb[o]

  # covariance matrices for risk contribution: ex-ante (estimation window) and realised (window)
  S_est <- cov(as.matrix(Rest[, W$symbol]))
  Rwin <- pxf |> filter(symbol %in% W$symbol, date >= CFG$formation_date, date <= CFG$window_end) |> arrange(date) |>
    group_by(symbol) |> mutate(r = close / lag(close) - 1) |> ungroup() |> select(date, symbol, r) |>
    pivot_wider(names_from = symbol, values_from = r) |> drop_na()
  S_win <- cov(as.matrix(Rwin[, W$symbol]))

  ctr <- list(); att <- list()
  for (i in seq_len(nrow(versions))) {
    v <- versions[i, ]; w <- setNames(W[[v$wcol]], W$symbol)
    pr <- pxf |> filter(symbol %in% W$symbol) |> transmute(date, symbol, close = .data[[v$price_col]])
    sl <- simulate_portfolio(pr, w, sig, CFG$formation_date, CFG$window_end, V0, CFG$rf_annual, CFG$txn_cost_bps, use_timing = v$timing)
    rp_total <- sl$value[nrow(sl)] / V0 - 1
    c1 <- data.frame(symbol = W$symbol, sector = W$sector, weight = unname(w),
                     start_value = V0 * unname(w), end_value = as.numeric(sl[nrow(sl), W$symbol])) |>   # capital allocated, so entry costs sit in the sleeve
      mutate(stock_return = end_value / start_value - 1, return_contribution = (end_value - start_value) / V0,
             share_of_portfolio_return = return_contribution / rp_total, pnl_inr = end_value - start_value,
             risk_contribution_ex_ante = risk_contrib(unname(w), S_est), risk_contribution_window = risk_contrib(unname(w), S_win),
             portfolio_return = rp_total)
    stopifnot(abs(sum(c1$return_contribution) - rp_total) < 1e-9)
    ctr[[i]] <- c1 |> mutate(portfolio_key = v$key, portfolio = v$label, .before = 1)
    ps <- c1 |> group_by(sector) |> summarise(wp = sum(weight), start = sum(start_value), end = sum(end_value), .groups = "drop") |> mutate(rp = end / start - 1)
    bf <- bw |> left_join(ps |> select(sector, wp, rp), by = "sector") |> mutate(wp = coalesce(wp, 0)) |> select(sector, proxy, wp, wb, rp, rb)
    bf <- brinson_fachler(bf, rb_total)
    bf <- bind_rows(bf, data.frame(sector = "TOTAL", proxy = "", wp = sum(bf$wp), wb = sum(bf$wb), rp = rp_total, rb = rb_total,
                                   allocation = sum(bf$allocation), selection = sum(bf$selection), interaction = sum(bf$interaction), total = sum(bf$total)))
    stopifnot(abs(bf$total[nrow(bf)] - (rp_total - rb_total)) < 1e-9)
    att[[i]] <- bf |> mutate(portfolio_key = v$key, portfolio = v$label, .before = 1)
  }
  ctr <- bind_rows(ctr); att <- bind_rows(att)
  write_csv(ctr, p("data/risk_return_contribution_all_portfolios.csv"))
  write_csv(att, p("data/return_attribution_all_portfolios.csv"))

  # performance master report: 20 metrics x 5 portfolio versions (wide, one column per portfolio)
  keep <- c(cum_return = "Cumulative return", bench_cum_return = "NIFTY 50 return", active_return = "Active return",
            ann_return = "Annualised return", vol = "Annualised volatility", beta = "Beta", r_squared = "R-squared",
            downside_dev = "Downside deviation (MAR = Rf)", tracking_error = "Tracking error", sharpe = "Sharpe ratio",
            sortino = "Sortino ratio", treynor = "Treynor ratio", info_ratio = "Information ratio", m2 = "M-squared",
            m2_excess = "M-squared minus benchmark", jensen_alpha_ann = "Jensen's alpha (annualised)", jensen_alpha_t = "Jensen's alpha t-stat",
            max_drawdown = "Maximum drawdown", dd_duration = "Drawdown duration (sessions)", var_hist = "Historical VaR 95% (1-day)",
            es_hist = "Historical ES 95% (1-day)", var_param = "Parametric VaR 95% (1-day)")
  master <- s |> select(scheme, all_of(names(keep))) |> pivot_longer(-scheme, names_to = "metric", values_to = "value") |>
    mutate(portfolio = versions$label[match(scheme, versions$key)]) |> select(-scheme) |>
    pivot_wider(names_from = portfolio, values_from = value) |>
    mutate(metric_name = keep[metric], .after = metric) |> select(metric, metric_name, all_of(versions$label)) |>
    mutate(window = "31-Jul-2026 base to 30-Oct-2026 (last NSE session before 31-Oct-2026), 62 daily returns",
           rf_annual = CFG$rf_annual, benchmark = CFG$benchmark_name)
  write_csv(master, p("data/performance_evaluation_master.csv"))
  print(att |> filter(sector == "TOTAL") |> select(portfolio, rp, rb, allocation, selection, interaction, total), width = 200)
})

# ---- RDS files: one list object holding every dashboard input ------------------------
local({
  rs <- function(f) read_csv(p("data/supporting", f), show_col_types = FALSE)
  dir.create(p("data/rds"), showWarnings = FALSE)
  stk <- read_csv(p("data/stock_prices_returns.csv"), show_col_types = FALSE)
  dash <- list(
    config = rs("config.csv"), map = read_csv(p("data/portfolio_weights_sector_mapping.csv"), show_col_types = FALSE),
    prices_window = stk |> filter(date >= CFG$formation_date) |> select(symbol, company, sector, date, close = close_adj_split, simple_return),
    daily = rs("daily_portfolio_values.csv"), weights = rs("weights.csv"), selected = rs("selected_stocks.csv"),
    signals = rs("entry_signals.csv"), indicators = rs("indicators_selected.csv") |> filter(date >= CFG$formation_date - 200),
    contribution = rs("contribution.csv"), contribution_path = rs("contribution_path.csv"), brinson = rs("brinson_fachler.csv"),
    frontier = rs("frontier.csv"), weight_sensitivity = rs("weight_sensitivity.csv"), diversification = rs("diversification.csv"),
    corr_est = rs("correlation_est.csv"), corr_win = rs("correlation_window.csv"), returns_est = rs("returns_estimation_window.csv"),
    asset_stats = rs("asset_stats_est.csv"), thesis = rs("thesis.csv"),
    contribution_all = read_csv(p("data/risk_return_contribution_all_portfolios.csv"), show_col_types = FALSE),
    attribution_all = read_csv(p("data/return_attribution_all_portfolios.csv"), show_col_types = FALSE),
    performance_master = read_csv(p("data/performance_evaluation_master.csv"), show_col_types = FALSE))
  saveRDS(dash, p("data/rds/dashboard_data.rds"))
  for (k in names(dash)) saveRDS(dash[[k]], p("data/rds", paste0(k, ".rds")))
  message("Saved data/rds/dashboard_data.rds (", length(dash), " objects)")
})
