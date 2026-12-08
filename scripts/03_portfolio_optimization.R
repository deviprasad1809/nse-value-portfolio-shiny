# =============================================================================
# 03_portfolio_optimization.R
# Practical Assignment - Financial Analytics (2026-27)
# Equity Portfolio Construction, Performance Attribution and Interactive
# Dashboard Development using R Shiny
# Student : Devi Prasad Samantaray | Roll No. MM2527104
# Program : MBA (Data Science and Business Analytics), 2025-2027
# Institute: Balaji Institute of Modern Management (BIMM), Sri Balaji University, Pune
# -----------------------------------------------------------------------------
# Stage 2 Part B: baseline vs optimised weights, diversification, look-back sensitivity.
# Run from the project root:  source("scripts/03_portfolio_optimization.R")
# =============================================================================
source("scripts/00_config.R"); source("scripts/fa_functions.R")
sel <- read_csv(p("data/supporting/selected_stocks.csv"), show_col_types = FALSE)
px  <- read_csv(p("data/supporting/prices_preformation.csv"), show_col_types = FALSE) |>
       filter(symbol %in% sel$symbol, date <= CFG$formation_date)

ret_matrix <- function(from) {
  px |> filter(date >= from) |> select(date, symbol, close) |>
    pivot_wider(names_from = symbol, values_from = close) |> arrange(date) |>
    mutate(across(-date, ~ .x / lag(.x) - 1)) |> slice(-1) |> drop_na() |>
    select(date, all_of(sel$symbol))
}
R <- ret_matrix(CFG$est_start); Rm <- as.matrix(R[, -1])
sectors <- sel$sector[match(colnames(Rm), sel$symbol)]
ef <- efficient_frontier(Rm, CFG$rf_annual, CFG$min_weight, CFG$max_weight, sectors, CFG$max_sector)
n  <- ncol(Rm)
w_eq <- setNames(rep(1 / n, n), colnames(Rm))

W <- data.frame(symbol = colnames(Rm), sector = sectors,
                w_equal = w_eq, w_minvar = ef$w_minvar, w_maxsharpe = ef$w_maxsharpe[colnames(Rm)])
W$implemented <- W$w_minvar
W$amount_inr  <- W$implemented * CFG$capital_inr
stopifnot(abs(colSums(W[, c("w_equal", "w_minvar", "w_maxsharpe")]) - 1) < 1e-6)

S <- ef$S; mu <- ef$mu
div <- lapply(c("w_equal", "w_minvar", "w_maxsharpe"), function(k) {
  w <- W[[k]]; names(w) <- W$symbol
  sec_w <- tapply(w, W$sector, sum)
  data.frame(scheme = k, exp_return = sum(w * mu), exp_vol = sqrt(drop(t(w) %*% S %*% w)),
             exp_sharpe = (sum(w * mu) - CFG$rf_annual) / sqrt(drop(t(w) %*% S %*% w)),
             effective_n = effective_n(w), sector_effective_n = 1 / sum(sec_w^2),
             max_stock_w = max(w), max_sector_w = max(sec_w),
             diversification_ratio = div_ratio(w, S),
             avg_pairwise_corr = mean(cor(Rm)[upper.tri(cor(Rm))]))
}) |> bind_rows()
rc <- data.frame(symbol = W$symbol, rc_equal = risk_contrib(W$w_equal, S),
                 rc_minvar = risk_contrib(W$w_minvar, S), rc_maxsharpe = risk_contrib(W$w_maxsharpe, S))

sens <- lapply(c("1y" = 1, "2y" = 2, "3y" = 3, "5y" = 5), function(y) {
  Ry <- as.matrix(ret_matrix(CFG$formation_date - round(365.25 * y))[, -1])
  e <- efficient_frontier(Ry, CFG$rf_annual, CFG$min_weight, CFG$max_weight, sectors, CFG$max_sector)
  data.frame(lookback = paste0(y, "y"), symbol = colnames(Ry),
             w_minvar = e$w_minvar[colnames(Ry)], w_maxsharpe = e$w_maxsharpe[colnames(Ry)],
             ann_mean = e$mu[colnames(Ry)], ann_vol = sqrt(diag(e$S))[colnames(Ry)])
}) |> bind_rows()

write_csv(W |> left_join(rc, by = "symbol"), p("data/supporting/weights.csv"))
write_csv(ef$frontier, p("data/supporting/frontier.csv"))
write_csv(data.frame(symbol = colnames(Rm), ann_mean = mu, ann_vol = sqrt(diag(S))), p("data/supporting/asset_stats_est.csv"))
write_csv(as.data.frame(cor(Rm)) |> mutate(symbol = colnames(Rm), .before = 1), p("data/supporting/correlation_est.csv"))
write_csv(sens, p("data/supporting/weight_sensitivity.csv"))
write_csv(div, p("data/supporting/diversification.csv"))
write_csv(R, p("data/supporting/returns_estimation_window.csv"))
print(W, digits = 3); print(div, digits = 3)

# ---- clean export: weights and sector mapping -----------------------------------
sig <- read_csv(p("data/supporting/entry_signals.csv"), show_col_types = FALSE)
sel <- read_csv(p("data/supporting/selected_stocks.csv"), show_col_types = FALSE)
W |> left_join(sel |> select(symbol, company), by = "symbol") |>
  left_join(sig |> select(symbol, entry_date, entry_price, entry_type), by = "symbol") |>
  transmute(ticker = symbol, nse_symbol = paste0(symbol, ".NS"), company, sector, formation_date = CFG$formation_date,
            weight_baseline_equal = w_equal, weight_min_variance = w_minvar, weight_max_sharpe = w_maxsharpe,
            weight_implemented = implemented, amount_inr = amount_inr, entry_date, entry_price, entry_type,
            constraints = "long-only; 5%-25% per stock; <=30% per sector; fully invested; 15 bps one-way cost") |>
  write_csv(p("data/portfolio_weights_sector_mapping.csv"))
