# =============================================================================
# 05_build_workbook_and_charts.R
# Builds (i) the screening / scorecard workbook (5 tabs) and (ii) the clean
# grayscale charts used in the report and dashboard screenshots folder.
# Student: Devi Prasad Samantaray | Roll No. MM2527104 | MBA (DSBA) 2025-2027, BIMM, SBUP
# Inputs : data/supporting/*.csv (written by scripts 01-04). Nothing is typed in by hand
#          except the qualitative sector notes (data/supporting/sector_assessment.csv).
# =============================================================================
source("scripts/00_config.R")
suppressPackageStartupMessages({ library(openxlsx); library(ggplot2) })
s_ <- function(f) read_csv(p("data/supporting", f), show_col_types = FALSE)
sc <- s_("scorecard.csv"); sel <- s_("selected_stocks.csv"); W <- s_("weights.csv"); sig <- s_("entry_signals.csv")
sect <- s_("sector_assessment.csv"); src <- s_("sources.csv"); div <- s_("diversification.csv")
CH <- p("output/charts_and_tables"); dir.create(CH, showWarnings = FALSE, recursive = TRUE)

# =============================== CHARTS (grayscale) ===============================
thm <- theme_bw(base_size = 10, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "top", plot.title = element_text(face = "bold", size = 11),
        plot.caption = element_text(size = 8, colour = "grey30", hjust = 0))
cap <- "Source: Yahoo Finance (NSE closes), author's calculations. Historical simulation."
daily <- s_("daily_portfolio_values.csv"); con <- s_("contribution.csv"); bf <- s_("brinson_fachler.csv")
mon <- s_("monthly_returns.csv"); cor_e <- s_("correlation_est.csv"); fr <- s_("frontier.csv"); as <- s_("asset_stats_est.csv")
save <- function(g, f, w = 8, h = 3.8) ggsave(file.path(CH, f), g, width = w, height = h, dpi = 300)

imp <- daily |> filter(scheme == "implemented")
g <- imp |> transmute(date, Portfolio = value, `NIFTY 50` = bench_value) |> pivot_longer(-date) |>
  ggplot(aes(date, value, linetype = name, colour = name)) + geom_line(linewidth = .8) +
  scale_colour_manual(values = c(Portfolio = "black", `NIFTY 50` = "grey55")) +
  scale_linetype_manual(values = c(Portfolio = "solid", `NIFTY 50` = "dashed")) + scale_y_continuous(labels = scales::comma) +
  labs(title = "Figure 1. Growth of INR 20 lakh: portfolio vs NIFTY 50 (31-Jul to 30-Oct-2026)", x = NULL, y = "Value (INR)",
       colour = NULL, linetype = NULL, caption = cap) + thm
save(g, "fig01_portfolio_vs_benchmark_growth.png")

g <- imp |> mutate(Portfolio = value / cummax(value) - 1, `NIFTY 50` = bench_close / cummax(bench_close) - 1) |>
  select(date, Portfolio, `NIFTY 50`) |> pivot_longer(-date) |>
  ggplot(aes(date, value, linetype = name, colour = name)) + geom_line(linewidth = .8) +
  scale_colour_manual(values = c(Portfolio = "black", `NIFTY 50` = "grey55")) +
  scale_linetype_manual(values = c(Portfolio = "solid", `NIFTY 50` = "dashed")) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Figure 2. Drawdown from running peak", x = NULL, y = NULL, colour = NULL, linetype = NULL, caption = cap) + thm
save(g, "fig02_drawdown.png", h = 3.2)

g <- cor_e |> pivot_longer(-symbol, names_to = "s2") |> mutate(symbol = factor(symbol, cor_e$symbol), s2 = factor(s2, rev(cor_e$symbol))) |>
  ggplot(aes(symbol, s2, fill = value)) + geom_tile(colour = "white") + geom_text(aes(label = sprintf("%.2f", value), colour = value > .6), size = 3, family = "serif") +
  scale_fill_gradient(low = "white", high = "grey15", limits = c(0, 1)) + scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none") +
  labs(title = "Figure 3. Correlation of daily returns (01-Aug-2023 to 31-Jul-2026)", x = NULL, y = NULL, fill = "rho", caption = cap) + thm +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right")
save(g, "fig03_correlation_heatmap.png", w = 6.5, h = 5.2)

g <- con |> mutate(symbol = reorder(symbol, contribution), sign = ifelse(contribution >= 0, "Positive", "Negative")) |>
  ggplot(aes(contribution, symbol, fill = sign)) + geom_col(colour = "black", linewidth = .2) +
  geom_text(aes(label = sprintf("%.2f%%", 100 * contribution), hjust = ifelse(contribution >= 0, -0.15, 1.15)), size = 3, family = "serif") +
  scale_fill_manual(values = c(Positive = "grey35", Negative = "grey80"), guide = "none") +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = .25)) +
  labs(title = "Figure 4. Contribution of each stock to portfolio return", x = "Contribution (percentage points)", y = NULL, caption = cap) + thm
save(g, "fig04_stock_contribution.png", w = 7, h = 3.6)

g <- mon |> transmute(Month = format(as.Date(paste0(month, "-01")), "%b-%Y"), Portfolio = port_return, `NIFTY 50` = bench_return) |>
  pivot_longer(-Month) |> mutate(Month = factor(Month, unique(Month))) |>
  ggplot(aes(Month, value, fill = name)) + geom_col(position = "dodge", colour = "black", linewidth = .2) +
  geom_hline(yintercept = 0) + scale_fill_manual(values = c(Portfolio = "grey25", `NIFTY 50` = "grey75")) +
  scale_y_continuous(labels = scales::percent) + labs(title = "Figure 5. Monthly returns", x = NULL, y = NULL, fill = NULL, caption = cap) + thm
save(g, "fig05_monthly_returns.png", w = 6.5, h = 3.4)

S <- cov(as.matrix(s_("returns_estimation_window.csv")[, W$symbol])) * 252
pts <- data.frame(name = c("Equal weight", "Minimum variance (implemented)", "Maximum Sharpe"),
                  vol = sapply(c("w_equal", "w_minvar", "w_maxsharpe"), function(k) sqrt(drop(t(W[[k]]) %*% S %*% W[[k]]))),
                  ret = sapply(c("w_equal", "w_minvar", "w_maxsharpe"), function(k) sum(W[[k]] * as$ann_mean[match(W$symbol, as$symbol)])))
g <- ggplot() + geom_path(data = fr, aes(vol, ret), colour = "black") + geom_point(data = as, aes(ann_vol, ann_mean), colour = "grey50") +
  geom_text(data = as, aes(ann_vol, ann_mean, label = symbol), size = 2.6, vjust = -0.8, family = "serif") +
  geom_point(data = pts, aes(vol, ret, shape = name), size = 3) + scale_shape_manual(values = c(1, 17, 15)) +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Figure 6. Constrained efficient frontier (estimation window)", x = "Annualised volatility", y = "Annualised mean return (historical)",
       shape = NULL, caption = "Constraints: long-only, 5%-25% per stock, max 30% per sector. Author's calculations.") + thm
save(g, "fig06_efficient_frontier.png", w = 7.5, h = 4.3)

b <- bf |> filter(sector != "TOTAL") |> select(sector, Allocation = allocation, Selection = selection, Interaction = interaction) |>
  pivot_longer(-sector) |> mutate(sector = sub("Oil Gas", "Oil & Gas", gsub(" and Auto Components| & Consumable Fuels", "", sector)))
g <- ggplot(b, aes(value, sector, fill = name)) + geom_col(position = "dodge", colour = "black", linewidth = .2) + geom_vline(xintercept = 0) +
  scale_fill_manual(values = c(Allocation = "grey20", Selection = "grey60", Interaction = "white")) + scale_x_continuous(labels = scales::percent) +
  labs(title = "Figure 7. Brinson-Fachler effects by sector vs NIFTY 50", x = NULL, y = NULL, fill = NULL, caption = "Benchmark weights: NSE Indices factsheet 31-Jul-2026; sector returns proxied by NSE sectoral indices.") + thm
save(g, "fig07_brinson_effects.png", w = 7.5, h = 3.8)

# key tables as CSV alongside the charts
file.copy(p("data/supporting/perf_summary.csv"), file.path(CH, "table_performance_summary.csv"), overwrite = TRUE)
file.copy(p("data/supporting/brinson_fachler.csv"), file.path(CH, "table_brinson_fachler.csv"), overwrite = TRUE)
file.copy(p("data/supporting/tail_risk.csv"), file.path(CH, "table_tail_risk.csv"), overwrite = TRUE)
file.copy(p("data/supporting/monthly_returns.csv"), file.path(CH, "table_monthly_returns.csv"), overwrite = TRUE)

# =============================== WORKBOOK (5 tabs) ===============================
wb <- createWorkbook(creator = CFG$student, title = CFG$title)
modifyBaseFont(wb, fontSize = 10, fontName = "Calibri")
B  <- c("top", "bottom", "left", "right")
st <- list(
  title = createStyle(fontSize = 13, textDecoration = "bold"),
  sub   = createStyle(fontSize = 10, textDecoration = "italic", fontColour = "#404040"),
  sec   = createStyle(fontSize = 11, textDecoration = "bold", border = "bottom", borderColour = "black"),
  hdr   = createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = B, borderColour = "black", wrapText = TRUE, valign = "center", halign = "center"),
  cell  = createStyle(border = B, borderColour = "black", valign = "top"),
  wrap  = createStyle(border = B, borderColour = "black", wrapText = TRUE, valign = "top"),
  pct   = createStyle(numFmt = "0.00%", border = B, borderColour = "black"),
  x     = createStyle(numFmt = '0.00"x"', border = B, borderColour = "black"),
  inr   = createStyle(numFmt = "₹#,##0.00", border = B, borderColour = "black"),
  inr0  = createStyle(numFmt = "₹#,##0", border = B, borderColour = "black"),
  n2    = createStyle(numFmt = "0.00", border = B, borderColour = "black"),
  n0    = createStyle(numFmt = "#,##0", border = B, borderColour = "black"),
  date  = createStyle(numFmt = "dd-mmm-yyyy", border = B, borderColour = "black"),
  bold  = createStyle(textDecoration = "bold", border = B, borderColour = "black"),
  note  = createStyle(fontSize = 9, fontColour = "#404040", wrapText = TRUE, valign = "top"))

put_table <- function(sh, df, row, fmt = list(), widths = NULL) {
  writeData(wb, sh, df, startRow = row, headerStyle = st$hdr, borders = "all", borderColour = "black")
  r <- (row + 1):(row + nrow(df))
  addStyle(wb, sh, st$cell, rows = r, cols = seq_along(df), gridExpand = TRUE, stack = TRUE)
  for (k in names(fmt)) for (cn in fmt[[k]]) { j <- match(cn, names(df)); if (!is.na(j)) addStyle(wb, sh, st[[k]], rows = r, cols = j, gridExpand = TRUE) }
  setRowHeights(wb, sh, row, 30)
  row + nrow(df) + 2
}
head_block <- function(sh, title, subtitle) {
  writeData(wb, sh, title, startRow = 1); addStyle(wb, sh, st$title, 1, 1)
  writeData(wb, sh, paste0(CFG$student, " | Roll No. ", CFG$roll_no, " | MBA (DSBA) 2025-2027 | BIMM, Sri Balaji University, Pune"), startRow = 2); addStyle(wb, sh, st$sub, 2, 1)
  writeData(wb, sh, subtitle, startRow = 3); addStyle(wb, sh, st$note, 3, 1)
  5
}
section <- function(sh, txt, row) { writeData(wb, sh, txt, startRow = row); addStyle(wb, sh, st$sec, row, 1); row + 1 }
note <- function(sh, txt, row, ncol = 8) { writeData(wb, sh, txt, startRow = row); mergeCells(wb, sh, cols = 1:ncol, rows = row)
  addStyle(wb, sh, st$note, row, 1); setRowHeights(wb, sh, row, 15 * ceiling(nchar(txt) / 140)); row + 1 }

# ---- Tab 1: Cover & Methodology --------------------------------------------------
sh <- "Cover_&_Methodology"; addWorksheet(wb, sh, gridLines = FALSE)
r <- head_block(sh, "Practical Assignment - Financial Analytics (2026-27): Screening and Scorecard Workbook",
                "Sources and dates are stated on every sheet. Figures are reported facts (company filings via Screener.in; NSE; RBI) unless labelled as author's calculation or assumption.")
r <- section(sh, "A. Student and assignment details", r)
cover <- data.frame(Item = c("Student name", "Roll number", "Program / batch", "Institute", "Subject", "Assignment title",
                             "Initial capital (assumed)", "Investment objective", "Eligible universe", "Formation (decision) date",
                             "Performance window", "Benchmark", "Risk-free rate", "Nature of exercise"),
  Detail = c(CFG$student, CFG$roll_no, "MBA (Data Science and Business Analytics), 2025-2027",
             "Balaji Institute of Modern Management (BIMM), Sri Balaji University, Pune (SBUP)", "Practical Assignment - Financial Analytics (2026-27)", CFG$title,
             "INR 20,00,000 (20 lakh), long-only Indian equities", "Long-term capital growth; horizon greater than 3 years",
             "NSE-listed NIFTY 500 constituents", "Friday 31-Jul-2026 (close). Only information available on or before this date was used for selection, valuation, weights and entry decisions.",
             "Base 31-Jul-2026 close; first return Mon 03-Aug-2026; last NSE session on or before 31-Oct-2026 = Fri 30-Oct-2026",
             "NIFTY 50 price index", paste0(sprintf("%.2f%%", 100 * CFG$rf_annual), " p.a. - ", CFG$rf_source),
             "Historical simulation (backtest), prepared December 2026 after the performance window"))
r <- put_table(sh, cover, r, fmt = list(wrap = "Detail"))
r <- section(sh, "B. Top-down view at the formation date", r)
r <- note(sh, paste("Macro: RBI MPC (Jun-2026) held the repo rate at 5.25% with a neutral stance; FY27 GDP growth projected at 6.6% and CPI inflation at 5.1%.",
                    "The 10-year G-Sec yield rose to about 6.85% in July 2026. The NIFTY 50 was down 6.68% year-to-date at 31-Jul-2026 and traded at 20.8x P/E and 3.0x P/B (NSE factsheet).",
                    "Oil-price volatility (West Asia) and global trade-policy uncertainty were the main external risks. This favoured cash-generative, lowly geared businesses trading below their own valuation history."), r, 7)
r <- r + 1
r <- put_table(sh, sect |> transmute(Sector = sector, Verdict = verdict, `NIFTY 50 weight (%)` = nifty50_weight_pct, `Structural drivers` = structural_drivers,
                                     Cyclicality = cyclicality, `Earnings visibility` = earnings_visibility, `Key regulatory / execution risk` = regulatory_execution_risk, Rationale = rationale),
               r, fmt = list(wrap = c("Structural drivers", "Cyclicality", "Earnings visibility", "Key regulatory / execution risk", "Rationale"), n2 = "NIFTY 50 weight (%)"))
r <- section(sh, "C. Screening funnel and criteria", r)
funnel <- data.frame(Step = 1:6,
  Stage = c("Universe", "Top-down sector filter", "Fundamental metrics", "Quality, stability, value and liquidity gates", "Weighted scorecard (1-5)", "Selection rule"),
  Description = c("NIFTY 500 constituents (NSE list) - 500 companies",
                  paste0("Seven favoured sectors retained - ", nrow(sc), " companies screened"),
                  "Growth (5-yr sales/EBITDA/EPS CAGR), profitability (OPM, ROE, ROCE), strength (D/E, interest cover, CFO/EBITDA, FCF), valuation (P/E, P/B, EV/EBITDA vs peers and own 5-yr median), governance (promoter holding change, dilution)",
                  "EPS > 0 and 5-yr EPS CAGR > -5%; stable operating profit (no loss FY23-26, FY26 >= 85% of FY25, FY26 <= 2.5x FY23-25 average); ROCE >= 15% and ROE >= 12% (utilities and financials: ROE >= 12%); D/E <= 1 (utilities <= 2 and interest cover >= 2.5x); CFO positive in 4 of 5 years; margin of safety >= 10% and cheaper than own 5-yr median or sector median; average traded value >= INR 20 crore/day",
                  "Within-sector percentile quintiles mapped to 1 (weak) - 5 (strong); weights in Weighted_Scorecard",
                  paste0("Best gate-passing stock in each sector, then fill to 8 by score with at most 2 per sector. Passed all gates: ", sum(sc$passes_all), "; selected: 8")))
r <- put_table(sh, funnel, r, fmt = list(wrap = c("Stage", "Description")))
r <- note(sh, "Sources: NSE NIFTY 500 list (accessed 08-Dec-2026); NSE Indices NIFTY 50 factsheet as on 31-Jul-2026; RBI Monetary Policy Statement (Jun-2026); Business Today (10-yr G-Sec, Jul-2026). Sector assessment is the author's qualitative judgement.", r, 7)
setColWidths(wb, sh, 1:8, c(26, 60, 14, 40, 26, 26, 30, 50))

# ---- Tab 2: Universe screening ----------------------------------------------------
sh <- "Universe_Screening"; addWorksheet(wb, sh, gridLines = FALSE)
r <- head_block(sh, "Universe screening: fundamental ratios and gate results (273 companies)",
                "Data period: FY2021-FY2026 annual statements (latest fiscal year ended on/before 31-Mar-2026); prices and multiples at 31-Jul-2026; promoter holding Sep-2025 and Jun-2026. Source: Screener.in compilation of company filings; Yahoo Finance prices; author's calculations.")
uni <- sc |> arrange(sector, desc(passes_all), desc(score)) |>
  transmute(Symbol = symbol, Company = company, Sector = sector, `Latest FY` = fy0, `Statements` = basis, `Price 31-Jul (INR)` = price,
            `Mkt cap (INR cr)` = mcap_cr, `Sales CAGR 5y` = sales_cagr5, `EBITDA CAGR 5y` = ebitda_cagr5, `EPS CAGR 5y` = eps_cagr5,
            `EBITDA margin` = opm, `Net margin` = net_margin, ROE = roe, ROCE = roce, ROA = roa, `Debt/Equity` = debt_equity,
            `Interest cover` = interest_cover, `CFO/EBITDA 5y` = cfo_to_ebitda_5y, `CFO +ve years (of 5)` = cfo_positive_yrs,
            `FCF 3y avg (INR cr)` = fcf_3y_avg, `P/E` = pe, `P/E own 5y median` = pe_5y_median, `Sector median P/E` = sector_median_pe,
            `P/B` = pb, `EV/EBITDA` = ev_ebitda, `Dividend yield` = div_yield, `Promoter holding Jun-26 (%)` = promoter_pct,
            `Promoter change Sep-25 to Jun-26 (pp)` = promoter_chg_3q, `Share dilution 5y` = share_dilution_5y, `Avg traded value (INR cr/day)` = avg_traded_value_cr,
            `Margin of safety` = margin_of_safety,
            `Gate: profitable` = ifelse(gate_profitable, "Pass", "Fail"), `Gate: stability` = ifelse(gate_stability, "Pass", "Fail"),
            `Gate: returns` = ifelse(gate_returns, "Pass", "Fail"), `Gate: balance sheet` = ifelse(gate_balance, "Pass", "Fail"),
            `Gate: value` = ifelse(coalesce(gate_value, FALSE), "Pass", "Fail"), `Gate: liquidity` = ifelse(gate_liquidity, "Pass", "Fail"),
            `Passes all gates` = ifelse(passes_all, "YES", "no"), `Composite score (1-5)` = score)
r0 <- r
r <- put_table(sh, uni, r, fmt = list(inr = "Price 31-Jul (INR)", n0 = c("Mkt cap (INR cr)", "FCF 3y avg (INR cr)", "Avg traded value (INR cr/day)"),
  pct = c("Sales CAGR 5y", "EBITDA CAGR 5y", "EPS CAGR 5y", "EBITDA margin", "Net margin", "ROE", "ROCE", "ROA", "Dividend yield", "Share dilution 5y", "Margin of safety"),
  x = c("Debt/Equity", "Interest cover", "P/E", "P/E own 5y median", "Sector median P/E", "P/B", "EV/EBITDA"), n2 = c("CFO/EBITDA 5y", "Promoter holding Jun-26 (%)", "Promoter change Sep-25 to Jun-26 (pp)", "Composite score (1-5)")))
addStyle(wb, sh, st$bold, rows = which(uni$`Passes all gates` == "YES") + r0, cols = 1, gridExpand = TRUE, stack = TRUE)
note(sh, "Notes: EV = market cap + borrowings (cash not deducted - approximation). Financial-sector companies are assessed on P/B, ROE, ROA and leverage; EBITDA, ROCE and D/E are not applicable (blank). Governance: promoter pledging, related-party and auditor observations were not available systematically from the source and were reviewed qualitatively for the final eight only.", r, 12)
freezePane(wb, sh, firstActiveRow = r0 + 1, firstActiveCol = 3)
setColWidths(wb, sh, 1:ncol(uni), c(12, 30, 24, rep(11, ncol(uni) - 3)))

# ---- Tab 3: Weighted scorecard ----------------------------------------------------
sh <- "Weighted_Scorecard"; addWorksheet(wb, sh, gridLines = FALSE)
r <- head_block(sh, "Weighted scorecard for the shortlist (companies passing all gates)",
                "Scale: each criterion is scored 1 (weakest) to 5 (strongest) using within-sector percentile quintiles of the underlying metric across all screened companies in the same NSE sector (sector-aware). Missing evidence scores 2 (conservative).")
r <- section(sh, "A. Criteria, weights, data period and source", r)
crit <- tibble::tribble(
  ~key, ~group, ~criterion, ~metric, ~direction, ~weight, ~period, ~fmt,
  "val_pe", "Non-financial", "Valuation: P/E", "pe", "lower is better", .10, "Price 31-Jul-2026 / FY26 EPS", "x",
  "val_evebitda", "Non-financial", "Valuation: EV/EBITDA", "ev_ebitda", "lower is better", .10, "31-Jul-2026 / FY26", "x",
  "val_vs_hist", "Non-financial", "Valuation: P/E vs own 5-yr median", "pe_rel", "lower is better", .10, "FY21-FY26 March closes", "x",
  "q_roce", "Non-financial", "Quality: ROCE", "roce", "higher is better", .125, "FY26", "pct",
  "q_cfo", "Non-financial", "Quality: CFO / EBITDA", "cfo_to_ebitda_5y", "higher is better", .075, "FY22-FY26", "x",
  "q_margin", "Non-financial", "Quality: EBITDA margin", "opm", "higher is better", .05, "FY26", "pct",
  "g_sales", "Non-financial", "Growth: sales CAGR", "sales_cagr5", "higher is better", .075, "FY21-FY26", "pct",
  "g_eps", "Both", "Growth: EPS CAGR", "eps_cagr5", "higher is better", .075, "FY21-FY26", "pct",
  "s_de", "Non-financial", "Strength: debt/equity", "debt_equity", "lower is better", .10, "FY26", "x",
  "s_icr", "Non-financial", "Strength: interest cover", "interest_cover", "higher is better", .05, "FY26", "x",
  "s_fcf", "Non-financial", "Strength: FCF yield", "fcf_yield", "higher is better", .05, "FY24-FY26 avg FCF / mkt cap", "pct",
  "gov_prom", "Both", "Governance: promoter holding change", "promoter_chg_3q", "higher is better", .05, "Sep-2025 to Jun-2026", "n2",
  "gov_dil", "Both", "Governance: share dilution", "share_dilution_5y", "lower is better", .05, "FY21-FY26", "pct",
  "val_pb", "Financial", "Valuation: P/B", "pb", "lower is better", .15, "31-Jul-2026 / FY26", "x",
  "val_pe_f", "Financial", "Valuation: P/E", "pe", "lower is better", .075, "31-Jul-2026 / FY26", "x",
  "val_vs_hist_f", "Financial", "Valuation: P/B vs own 5-yr median", "pb_rel", "lower is better", .075, "FY21-FY26", "x",
  "q_roe", "Financial", "Quality: ROE", "roe", "higher is better", .15, "FY26", "pct",
  "q_roa", "Financial", "Quality: ROA", "roa", "higher is better", .15, "FY26", "pct",
  "g_rev", "Financial", "Growth: revenue CAGR", "sales_cagr5", "higher is better", .10, "FY21-FY26", "pct",
  "s_lev", "Financial", "Strength: assets / equity", "assets_to_equity", "lower is better", .10, "FY26", "x")
crit$weight_fin <- ifelse(crit$group == "Financial", crit$weight, NA); crit$weight_nonfin <- ifelse(crit$group == "Non-financial", crit$weight, NA)
crit$weight_fin[crit$key %in% c("g_eps")] <- .10; crit$weight_nonfin[crit$key %in% c("g_eps")] <- .075
crit$weight_fin[crit$key %in% c("gov_prom", "gov_dil")] <- .05; crit$weight_nonfin[crit$key %in% c("gov_prom", "gov_dil")] <- .05
critx <- crit |> transmute(Criterion = criterion, Applies = group, Direction = direction, `Weight (non-financials)` = weight_nonfin,
                           `Weight (financials)` = weight_fin, `Data period` = period, Source = "Screener.in (company filings); Yahoo Finance; author's calculation")
r <- put_table(sh, critx, r, fmt = list(pct = c("Weight (non-financials)", "Weight (financials)"), wrap = c("Criterion", "Data period", "Source")))
writeData(wb, sh, "Total weight", startRow = r - 1, startCol = 3); addStyle(wb, sh, st$bold, r - 1, 3)
for (j in 4:5) { writeFormula(wb, sh, sprintf("SUM(%s%d:%s%d)", int2col(j), r - 1 - nrow(critx), int2col(j), r - 2), startCol = j, startRow = r - 1); addStyle(wb, sh, st$pct, r - 1, j) }
r <- r + 1

short <- sc |> filter(passes_all) |> arrange(desc(score)) |> mutate(selected = symbol %in% sel$symbol)
r <- section(sh, "B. Score matrix (1-5) for the shortlist", r)
mat <- short |> transmute(Symbol = symbol, Company = company, Sector = sector, Selected = ifelse(selected, "Yes", "No"),
  `P/E` = ifelse(financial, val_pe, val_pe), `EV/EBITDA or P/B` = ifelse(financial, val_pb, val_evebitda), `Vs own history` = val_vs_hist,
  `ROCE or ROE` = ifelse(financial, q_roe, q_roce), `CFO/EBITDA or ROA` = ifelse(financial, q_roa, q_cfo), `EBITDA margin` = ifelse(financial, NA, q_margin),
  `Sales/revenue growth` = ifelse(financial, g_rev, g_sales), `EPS growth` = g_eps, `D/E or leverage` = ifelse(financial, s_lev, s_de),
  `Interest cover` = ifelse(financial, NA, s_icr), `FCF yield` = ifelse(financial, NA, s_fcf), `Promoter change` = gov_prom, Dilution = gov_dil,
  `Weighted score` = score, `Rank in sector` = sector_rank)
r0 <- r; r <- put_table(sh, mat, r, fmt = list(n2 = "Weighted score"))
addStyle(wb, sh, st$bold, rows = which(mat$Selected == "Yes") + r0, cols = 1:4, gridExpand = TRUE, stack = TRUE)
r <- section(sh, "C. Evidence log: metric, sector comparison, score and rationale for each material score", r)
med <- sc |> group_by(sector) |> summarise(across(c(pe, ev_ebitda, roce, cfo_to_ebitda_5y, opm, sales_cagr5, eps_cagr5, debt_equity, interest_cover,
                                                   pb, roe, roa, assets_to_equity, promoter_chg_3q, share_dilution_5y), ~ median(.x, na.rm = TRUE)), .groups = "drop")
fmtv <- function(v, f) ifelse(is.na(v), "n.a.", switch(f, x = sprintf("%.2fx", v), pct = sprintf("%.1f%%", 100 * v), n2 = sprintf("%.2f", v)))
ev <- list()
for (i in seq_len(nrow(short))) {
  z <- short[i, ]; m <- med[med$sector == z$sector, ]
  keys <- if (z$financial) c("val_pb", "val_pe_f", "val_vs_hist_f", "q_roe", "q_roa", "g_rev", "g_eps", "s_lev", "gov_prom", "gov_dil")
          else c("val_pe", "val_evebitda", "val_vs_hist", "q_roce", "q_cfo", "q_margin", "g_sales", "g_eps", "s_de", "s_icr", "s_fcf", "gov_prom", "gov_dil")
  for (k in keys) {
    cr <- crit[crit$key == k, ]; sk <- sub("_f$", "", k)
    val <- switch(cr$metric, pe_rel = z$pe / z$pe_5y_median, pb_rel = z$pb / z$pb_5y_median, fcf_yield = z$fcf_3y_avg / z$mcap_cr, z[[cr$metric]])
    secm <- switch(cr$metric, pe_rel = NA, pb_rel = NA, fcf_yield = NA, m[[cr$metric]])
    score <- z[[sk]]; w <- if (z$financial) cr$weight_fin else cr$weight_nonfin
    rat <- if (cr$metric %in% c("pe_rel", "pb_rel")) sprintf("Trades at %.0f%% of own 5-yr median multiple; %s", 100 * val, ifelse(val < 1, "below history supports value case", "above history"))
           else if (is.na(secm)) sprintf("%s %s; scored on within-sector percentile", cr$criterion, fmtv(val, cr$fmt))
           else sprintf("%s vs sector median %s (%s)", fmtv(val, cr$fmt), fmtv(secm, cr$fmt),
                        ifelse((val < secm) == (cr$direction == "lower is better"), "favourable", "unfavourable"))
    ev[[length(ev) + 1]] <- data.frame(Symbol = z$symbol, Criterion = cr$criterion, `Metric value` = fmtv(val, cr$fmt),
      `Sector median` = fmtv(secm, cr$fmt), `Score (1-5)` = score, Weight = w, `Weighted points` = score * w, `Data period` = cr$period,
      Source = ifelse(grepl("Price|31-Jul|March", cr$period), "Screener.in filings + NSE close (Yahoo Finance)", "Screener.in (annual report / exchange filings)"),
      Rationale = rat, check.names = FALSE)
  }
}
ev <- bind_rows(ev)
r <- put_table(sh, ev, r, fmt = list(pct = "Weight", n2 = "Weighted points", wrap = c("Criterion", "Rationale", "Source")))
note(sh, "The weighted score is the sum of weighted points for each company. A high score or a low multiple alone does not qualify a stock: every company shown here also passed the quality, stability, value and liquidity gates (see Cover_&_Methodology).", r, 10)
freezePane(wb, sh, firstActiveRow = 6)
setColWidths(wb, sh, 1:19, c(14, 34, 22, 12, 12, 12, 12, 12, 30, 52, rep(11, 9)))

# ---- Tab 4: Valuation & MoS -------------------------------------------------------
sh <- "Valuation_&_MoS"; addWorksheet(wb, sh, gridLines = FALSE)
r <- head_block(sh, "Intrinsic value range and margin of safety for the selected stocks",
                "Point estimate = median of three methods. CMP = NSE close on 31-Jul-2026 (formation date). Margin of safety = 1 - CMP / intrinsic value. All per-share values in INR.")
r <- section(sh, "A. Assumptions", r)
ass <- data.frame(Assumption = c("Risk-free rate for cost of equity", "Equity risk premium (India)", "Beta", "Cost of equity (Ke)", "Stage-1 growth (5 years)",
                                 "Terminal growth", "Reinvestment / FCFE", "Method A", "Method B", "Method C (non-financials)", "Method C (financials)"),
  Value = c("6.85% (10-yr G-Sec, Jul-2026, Business Today)", "6.50% (author's assumption)", "3-yr daily beta vs NIFTY 50, Blume adjusted: 0.67 x raw + 0.33",
            "Rf + beta x ERP, bounded to 11%-16%", "Historical 5-yr EPS CAGR capped between 0% and 15%", "5.0% nominal (author's assumption)",
            "FCFE = EPS x (1 - g / ROE); ROE = 5-yr average, bounded 6%-40%", "Two-stage FCFE (discounted cash flow to equity)",
            "Own 5-yr median P/E x FY26 EPS (P/B x BVPS for financials)", "Sector median P/E (31-Jul-2026) x FY26 EPS", "Justified P/B = (ROE - g) / (Ke - g) x BVPS"),
  Type = c("Reported fact", "Assumption", "Author's calculation", "Author's calculation", "Author's calculation", "Assumption", "Author's calculation", "Method", "Method", "Method", "Method"))
r <- put_table(sh, ass, r, fmt = list(wrap = "Value"))
r <- section(sh, "B. Valuation by method", r)
va <- sel |> arrange(desc(margin_of_safety)) |>
  transmute(Symbol = symbol, Company = company, Sector = sector, `CMP 31-Jul-2026` = price, `FY26 EPS` = eps, `BVPS` = bvps,
            `Beta (adj.)` = beta_adj, Ke = ke, `Stage-1 g` = g1, `ROE used` = roe_use, `A: FCFE` = iv_fcfe, `B: own-history multiple` = iv_hist,
            `C: peer / justified P/B` = iv_c, `IV low` = iv_low, `IV point (median)` = iv_mid, `IV high` = iv_high, `Margin of safety` = margin_of_safety,
            `P/E` = pe, `P/E own 5y median` = pe_5y_median, `Sector median P/E` = sector_median_pe, `P/B` = pb)
r0 <- r; r <- put_table(sh, va, r, fmt = list(inr = c("CMP 31-Jul-2026", "FY26 EPS", "BVPS", "A: FCFE", "B: own-history multiple", "C: peer / justified P/B", "IV low", "IV point (median)", "IV high"),
                                             pct = c("Ke", "Stage-1 g", "ROE used", "Margin of safety"), n2 = "Beta (adj.)", x = c("P/E", "P/E own 5y median", "Sector median P/E", "P/B")))
# live Excel formula for MoS so the reader can audit it
mcol <- match("Margin of safety", names(va)); pcol <- match("CMP 31-Jul-2026", names(va)); icol <- match("IV point (median)", names(va))
for (i in seq_len(nrow(va))) { rr <- r0 + i
  writeFormula(wb, sh, sprintf("1-%s%d/%s%d", int2col(pcol), rr, int2col(icol), rr), startCol = mcol, startRow = rr); addStyle(wb, sh, st$pct, rr, mcol) }
r <- note(sh, "Margin of safety cells are live formulas (1 - CMP / IV point). A Graham-number method was tested and rejected before any post-formation data was viewed because it structurally undervalues high-ROE businesses. EPS and BVPS are FY26 values; shares derived as net profit / EPS. Sources: Screener.in (filings), Yahoo Finance (prices), Business Today (G-Sec); remaining items are author's calculations.", r, 12)
setColWidths(wb, sh, 1:ncol(va), c(30, 32, 26, rep(13, ncol(va) - 3)))

# ---- Tab 5: Final portfolio & weights ---------------------------------------------
sh <- "Final_Portfolio_&_Weights"; addWorksheet(wb, sh, gridLines = FALSE)
r <- head_block(sh, "Final portfolio: baseline vs optimised weights and technical entry summary",
                "Estimation window for optimisation: 01-Aug-2023 to 31-Jul-2026 (738 daily simple returns). Constraints: long-only; 5%-25% per stock; at most 30% per sector; fully invested; transaction cost 15 bps one-way. Implemented portfolio = constrained minimum variance (decided before the window).")
fp <- W |> left_join(sel |> select(symbol, company, score, margin_of_safety), by = "symbol") |>
  left_join(sig |> select(symbol, form_signal, observation_date, entry_date, entry_price, entry_type, exit_reason, exit_date), by = "symbol") |>
  transmute(Ticker = symbol, Company = company, Sector = sector, `Formation date` = CFG$formation_date, `Score (1-5)` = score, `Margin of safety` = margin_of_safety,
            `Baseline: equal weight` = w_equal, `Min-variance (implemented)` = w_minvar, `Max-Sharpe (alternative)` = w_maxsharpe,
            `Amount invested (INR)` = amount_inr, `Signal on 31-Jul` = ifelse(form_signal, "Yes", "No"), `Signal / observation date` = observation_date,
            `Entry date (close)` = entry_date, `Entry price (INR)` = entry_price, `Entry basis` = entry_type,
            `Exit` = ifelse(is.na(exit_date), exit_reason, paste(exit_reason, "on", format(exit_date, "%d-%b-%Y"))))
r0 <- r; r <- put_table(sh, fp, r, fmt = list(date = c("Formation date", "Signal / observation date", "Entry date (close)"), n2 = "Score (1-5)",
                                             pct = c("Margin of safety", "Baseline: equal weight", "Min-variance (implemented)", "Max-Sharpe (alternative)"),
                                             inr = c("Amount invested (INR)", "Entry price (INR)"), wrap = c("Entry basis", "Exit")))
tr <- r - 1; writeData(wb, sh, "Total", startRow = tr, startCol = 1); addStyle(wb, sh, st$bold, tr, 1)
for (cn in c("Baseline: equal weight", "Min-variance (implemented)", "Max-Sharpe (alternative)", "Amount invested (INR)")) {
  j <- match(cn, names(fp)); writeFormula(wb, sh, sprintf("SUM(%s%d:%s%d)", int2col(j), r0 + 1, int2col(j), r0 + nrow(fp)), startCol = j, startRow = tr)
  addStyle(wb, sh, if (grepl("Amount", cn)) st$inr else st$pct, tr, j); addStyle(wb, sh, createStyle(textDecoration = "bold"), tr, j, stack = TRUE) }
r <- r + 1
r <- section(sh, "Diversification of the three weighting schemes (estimation window)", r)
r <- put_table(sh, div |> transmute(Scheme = c("Equal weight (baseline)", "Minimum variance (implemented)", "Maximum Sharpe (alternative)"),
                                    `Expected volatility` = exp_vol, `Historical mean return` = exp_return, `Effective N (stocks)` = effective_n,
                                    `Effective N (sectors)` = sector_effective_n, `Largest stock` = max_stock_w, `Largest sector` = max_sector_w,
                                    `Diversification ratio` = diversification_ratio),
               r, fmt = list(pct = c("Expected volatility", "Historical mean return", "Largest stock", "Largest sector"), n2 = c("Effective N (stocks)", "Effective N (sectors)", "Diversification ratio")))
r <- note(sh, "Entry rule (fixed before the window): buy signal at close t when (Close > SMA200 or SMA50 rising over 10 sessions) and RSI(14) < 70 and MACD(12,26) > signal(9); entry at the close of session t+1; time stop at session 21 if no signal; hard stop-loss at -20% from entry (close basis). Sources: Yahoo Finance prices; author's calculations.", r, 12)
r <- r + 1
r <- section(sh, "Research notes: why each stock is a value stock and is included", r)
th <- s_("thesis.csv") |> inner_join(sel |> select(symbol, pe, pe_5y_median, sector_median_pe, pb, roe, margin_of_safety), by = "symbol") |>
  transmute(Ticker = symbol, Company = company, `Business model` = business, Competitors = competitors, `Sector KPIs watched` = sector_kpis,
            `Value evidence (31-Jul-2026)` = sprintf("P/E %.1fx vs own 5-yr median %.1fx and sector median %.1fx; P/B %.2fx; ROE %.1f%%; margin of safety %.1f%%",
                                                    pe, pe_5y_median, sector_median_pe, pb, 100 * roe, 100 * margin_of_safety),
            `Investment thesis` = thesis, Catalysts = catalysts, `Key risks` = risks, `Thesis invalidated if` = invalidation)
r0n <- r; r <- put_table(sh, th, r, fmt = list(wrap = names(th)[-1]))
setRowHeights(wb, sh, (r0n + 1):(r0n + nrow(th)), 150)
r <- note(sh, "Sources: company annual reports and exchange filings (via Screener.in), company websites and investor presentations for business descriptions; valuation figures from the Valuation_&_MoS tab. Theses and invalidation triggers are the author's judgement at 31-Jul-2026.", r, 12)
setColWidths(wb, sh, 1:16, c(26, 32, 34, 30, 30, 34, 44, 34, 34, 30, 11, 14, 14, 13, 30, 28))

f <- p(sprintf("reports/%s_Devi_Prasad_Samantaray_Screening_Scorecard.xlsx", CFG$roll_no))
saveWorkbook(wb, f, overwrite = TRUE)
# remove dangling drawing relationships written by openxlsx (avoids an Excel "repair" prompt)
fix_xlsx <- function(path) {
  td <- tempfile(); dir.create(td); utils::unzip(path, exdir = td)
  for (rl in list.files(file.path(td, "xl/worksheets/_rels"), full.names = TRUE)) {
    x <- paste(readLines(rl, warn = FALSE, encoding = "UTF-8"), collapse = "")
    rels <- regmatches(x, gregexpr("<Relationship [^>]*/>", x))[[1]]
    sheet <- file.path(td, "xl/worksheets", sub("[.]rels$", "", basename(rl)))
    sx <- paste(readLines(sheet, warn = FALSE, encoding = "UTF-8"), collapse = "")
    for (rel in rels) {
      tgt <- sub('.*Target="([^"]+)".*', "\\1", rel); id <- sub('.*Id="([^"]+)".*', "\\1", rel)
      if (!file.exists(normalizePath(file.path(td, "xl/worksheets", tgt), mustWork = FALSE))) {
        x <- sub(rel, "", x, fixed = TRUE)
        sx <- gsub(sprintf('<(drawing|legacyDrawing|pageSetup)[^>]*r:id="%s"[^>]*/>', id), "", sx)
      }
    }
    writeLines(x, rl, useBytes = TRUE); writeLines(sx, sheet, useBytes = TRUE)
  }
  unlink(path); owd <- setwd(td); on.exit(setwd(owd))
  zip::zip(path, files = list.files(".", recursive = TRUE, all.files = TRUE), mode = "mirror")
}
fix_xlsx(f); message("Saved ", f, " and charts in output/charts_and_tables")
