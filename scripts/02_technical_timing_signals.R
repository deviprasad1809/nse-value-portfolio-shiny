# =============================================================================
# 02_technical_timing_signals.R
# Practical Assignment - Financial Analytics (2026-27)
# Equity Portfolio Construction, Performance Attribution and Interactive
# Dashboard Development using R Shiny
# Student : Devi Prasad Samantaray | Roll No. MM2527104
# Program : MBA (Data Science and Business Analytics), 2025-2027
# Institute: Balaji Institute of Modern Management (BIMM), Sri Balaji University, Pune
# -----------------------------------------------------------------------------
# Stage 2 Part A: rule-based simulated entry timing (see rule definition below).
# Run from the project root:  source("scripts/02_technical_timing_signals.R")
# =============================================================================
source("scripts/00_config.R"); source("scripts/fa_functions.R")
suppressPackageStartupMessages(library(ggplot2))
sel <- read_csv(p("data/supporting/selected_stocks.csv"), show_col_types = FALSE)
px  <- read_csv(p("data/supporting/prices_full.csv"), show_col_types = FALSE)

sessions <- px |> filter(symbol == CFG$benchmark_symbol, date >= CFG$formation_date) |> pull(date) |> sort()
STOP <- -0.20

ind_all <- list(); sig_all <- list()
for (s in sel$symbol) {
  d <- px |> filter(symbol == s) |> arrange(date)
  d$sma50  <- SMA(d$close, 50); d$sma200 <- SMA(d$close, 200)
  d$rsi14  <- RSI(d$close, 14)
  m <- MACD(d$close, 12, 26, 9, maType = "EMA", percent = FALSE)
  d$macd <- m[, "macd"]; d$macd_signal <- m[, "signal"]
  d$sma50_slope10 <- d$sma50 - dplyr::lag(d$sma50, 10)
  d$trend_ok    <- d$close > d$sma200 | d$sma50_slope10 > 0
  d$stretch_ok  <- d$rsi14 < 70
  d$momentum_ok <- d$macd > d$macd_signal
  d$signal      <- d$trend_ok & d$stretch_ok & d$momentum_ok
  ind_all[[s]] <- d |> mutate(symbol = s)

  w <- d |> filter(date >= CFG$formation_date, date <= CFG$window_end)
  first_sig <- which(w$signal)[1]
  forced <- is.na(first_sig) || first_sig > CFG$max_wait_days
  obs_idx <- if (forced) CFG$max_wait_days + 1 else first_sig
  ent_idx <- obs_idx + if (forced) 0 else 1
  entry <- w[ent_idx, ]
  # stop-loss scan after entry (close-to-close)
  post <- w[(ent_idx + 1):nrow(w), ]
  hit  <- which(post$close / entry$close - 1 <= STOP)[1]
  exit_date <- if (!is.na(hit) && hit < nrow(post)) post$date[hit + 1] else as.Date(NA)
  f <- w[1, ]
  sig_all[[s]] <- data.frame(
    symbol = s, observation_date = w$date[obs_idx], entry_date = entry$date, entry_price = entry$close,
    entry_type = if (forced) "Time stop (no signal in 20 sessions)" else "Technical signal",
    sessions_waited = ent_idx - 1, exit_date = exit_date,
    exit_reason = ifelse(is.na(exit_date), "Held to window end", "Stop-loss -20%"),
    form_close = f$close, form_sma50 = f$sma50, form_sma200 = f$sma200, form_rsi14 = f$rsi14,
    form_macd = f$macd, form_macd_signal = f$macd_signal,
    form_trend_ok = f$trend_ok, form_stretch_ok = f$stretch_ok, form_momentum_ok = f$momentum_ok,
    form_signal = f$signal, price_convention = "Close of NSE session t+1 after close-of-day signal")

  # evidence chart: price + MAs, RSI, MACD; formation & entry marked
  cd <- d |> filter(date >= CFG$formation_date - 270, date <= CFG$window_end)
  g1 <- ggplot(cd, aes(date)) + geom_line(aes(y = close, colour = "Close")) +
    geom_line(aes(y = sma50, colour = "SMA 50")) + geom_line(aes(y = sma200, colour = "SMA 200")) +
    geom_vline(xintercept = CFG$formation_date, linetype = 2) +
    geom_point(data = entry, aes(x = date, y = close), colour = "black", shape = 17, size = 3) +
    scale_colour_manual(values = c("Close" = "black", "SMA 50" = "grey45", "SMA 200" = "grey70")) +
    labs(title = sprintf("%s  |  formation 31-Jul-2026 (dashed)  |  entry %s @ Rs %.1f (triangle)", s,
                         format(entry$date, "%d-%b"), entry$close), x = NULL, y = "Rs", colour = NULL) +
    theme_bw(base_size = 10) + theme(legend.position = "top", panel.grid.minor = element_blank())
  ggsave(p(sprintf("output/charts_and_tables/technical_entry_%s.png", s)), g1, width = 9, height = 4.2, dpi = 120)
}
ind <- bind_rows(ind_all); sig <- bind_rows(sig_all)
write_csv(ind |> filter(date >= CFG$formation_date - 400), p("data/supporting/indicators_selected.csv"))
write_csv(sig, p("data/supporting/entry_signals.csv"))
print(sig |> select(symbol, form_signal, observation_date, entry_date, entry_price, entry_type, exit_reason))
