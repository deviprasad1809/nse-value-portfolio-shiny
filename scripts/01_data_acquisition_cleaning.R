# =============================================================================
# 01_data_acquisition_cleaning.R
# Practical Assignment - Financial Analytics (2026-27)
# Equity Portfolio Construction, Performance Attribution and Interactive
# Dashboard Development using R Shiny
# Student : Devi Prasad Samantaray | Roll No. MM2527104
# Program : MBA (Data Science and Business Analytics), 2025-2027
# Institute: Balaji Institute of Modern Management (BIMM), Sri Balaji University, Pune
# -----------------------------------------------------------------------------
# Stage 1 + data layer:
#  A. Fundamentals: NIFTY 500 list -> top-down sector filter -> Screener.in annual
#     statements FY2015-FY2026 (TTM/post-formation columns dropped). Optional refresh.
#  B. Prices up to the formation date (31-Jul-2026) only. Optional refresh.
#  C. Fundamental metrics, sector-aware 1-5 scorecard, gates, intrinsic value,
#     margin of safety and rule-based selection of the final stocks (frozen).
#  D. Prices to 30-Oct-2026 for the selected stocks, downloaded only after C.
#  E. Clean exports: data/stock_prices_returns.csv, data/benchmark_prices_returns.csv
# Set REFRESH_FUNDAMENTALS / REFRESH_PRICES <- TRUE before sourcing to re-download.
# Run from the project root:  source("scripts/01_data_acquisition_cleaning.R")
# =============================================================================
source("scripts/00_config.R"); source("scripts/fa_functions.R")

# ---- A. Fundamentals (Screener.in) ------------------------------------------
if (REFRESH_FUNDAMENTALS) local({
suppressPackageStartupMessages({ library(rvest); library(xml2); library(dplyr); library(readr) })

proj  <- PROJ
cache <- p("data/raw/screener_html")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)

ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/120 Safari/537.36"
universe <- read_csv(file.path(proj, "data/raw/nifty500_constituents_NSE.csv"), show_col_types = FALSE)

# ---- TOP-DOWN SECTOR FILTER (see report Section 2) ---------------------------
# Macro view at 31-Jul-2026: GDP growth 6.6% (RBI Jun-26), CPI rising to 5.1%,
# repo 5.25% with hike risk, oil volatility (West Asia), NIFTY 50 YTD -6.7%.
# Favoured: sectors with structural demand, cash generation and/or defensiveness.
# Excluded: Capital Goods, Consumer Services, Realty, Chemicals, Metals, Telecom,
# Construction, Durables, Textiles, Media (rich valuations, high rate/commodity
# sensitivity or weak earnings visibility at formation).
FAVOURED_SECTORS <- c("Financial Services", "Information Technology", "Fast Moving Consumer Goods",
                      "Healthcare", "Automobile and Auto Components", "Oil Gas & Consumable Fuels", "Power")
universe <- universe |> filter(Industry %in% FAVOURED_SECTORS)
message("Screening universe after top-down sector filter: ", nrow(universe), " companies")

fetch_page <- function(sym, type = c("consolidated", "standalone")) {
  type <- match.arg(type)
  f <- file.path(cache, sprintf("%s_%s.html", gsub("[^A-Za-z0-9]", "_", sym), type))
  if (file.exists(f) && file.size(f) > 20000) return(f)
  url <- sprintf("https://www.screener.in/company/%s/%s", utils::URLencode(sym, reserved = TRUE),
                 if (type == "consolidated") "consolidated/" else "")
  for (attempt in 1:6) {
    ok <- try(download.file(url, f, quiet = TRUE, headers = c("User-Agent" = ua)), silent = TRUE)
    Sys.sleep(3.5)                                     # polite crawl rate
    if (!inherits(ok, "try-error") && file.exists(f) && file.size(f) > 20000) return(f)
    if (file.exists(f)) unlink(f)
    Sys.sleep(30 * attempt)                            # back off on HTTP 429
  }
  NA_character_
}

num <- function(x) {
  x <- gsub("[,%\u00a0 ]|&nbsp;|\\+", "", x)
  suppressWarnings(as.numeric(x))
}

parse_section <- function(doc, id) {
  tb <- html_element(doc, paste0("section#", id, " table.data-table"))
  if (inherits(tb, "xml_missing")) return(NULL)
  sq   <- function(z) trimws(gsub("\\s+", " ", gsub("[ \r\n]", " ", z)))
  hdr  <- sq(html_text2(html_elements(tb, "thead th")))
  rows <- html_elements(tb, "tbody tr")
  out <- lapply(rows, function(r) {
    cells <- html_text2(html_elements(r, "td"))
    if (length(cells) < 2) return(NULL)
    item <- sq(gsub("\\+", " ", cells[1]))
    data.frame(section = id, item = item, period = hdr[-1][seq_len(length(cells) - 1)],
               value = num(cells[-1]), stringsAsFactors = FALSE)
  })
  bind_rows(out)
}

parse_company <- function(f) {
  doc <- read_html(f)
  tr  <- html_elements(doc, "#top-ratios li")
  top <- setNames(html_text2(html_elements(tr, ".number"))[seq_along(tr)],
                  trimws(html_text2(html_elements(tr, ".name"))))
  peers_sector <- html_text2(html_elements(doc, "#peers a[href*='/market/']"))
  list(
    tables = bind_rows(lapply(c("profit-loss", "balance-sheet", "cash-flow", "ratios", "shareholding"),
                              function(s) parse_section(doc, s))),
    face_value = num(top["Face Value"]),
    screener_sector = paste(peers_sector, collapse = " > ")
  )
}

all_long <- list(); meta <- list()
for (i in seq_len(nrow(universe))) {
  sym <- universe$Symbol[i]
  basis <- "consolidated"
  f <- fetch_page(sym, "consolidated")
  res <- if (!is.na(f)) try(parse_company(f), silent = TRUE) else NULL
  has_pl <- !inherits(res, "try-error") && !is.null(res) && !is.null(res$tables) &&
            any(res$tables$section == "profit-loss" & grepl("202[56]$", res$tables$period) & !is.na(res$tables$value))
  if (!has_pl) {                                     # fall back to standalone statements
    basis <- "standalone"
    f <- fetch_page(sym, "standalone")
    res <- if (!is.na(f)) try(parse_company(f), silent = TRUE) else NULL
  }
  if (inherits(res, "try-error") || is.null(res) || is.null(res$tables) || nrow(res$tables) == 0) {
    meta[[sym]] <- data.frame(symbol = sym, basis = NA, face_value = NA, screener_sector = NA, status = "failed")
    next
  }
  tb <- res$tables
  # ---- point-in-time filter: keep FY columns <= Mar 2026; shareholding <= Jun 2026 ----
  # annual columns whose fiscal year ended on/before 31-Mar-2026 (handles Dec/Jun year-ends)
  pd <- suppressWarnings(as.Date(paste("01", tb$period), "%d %b %Y"))
  keep_fy <- !is.na(pd) & pd <= as.Date("2026-03-01") & pd >= as.Date("2015-01-01")
  keep_sh <- tb$section == "shareholding" & tb$period %in% c("Mar 2026", "Jun 2026", "Dec 2025", "Sep 2025")
  tb <- tb[(keep_fy & tb$section != "shareholding") | keep_sh, ]
  tb$symbol <- sym; tb$basis <- basis
  all_long[[sym]] <- tb
  meta[[sym]] <- data.frame(symbol = sym, basis = basis, face_value = res$face_value,
                            screener_sector = res$screener_sector, status = "ok")
  if (i %% 25 == 0) message(sprintf("[%s] %d/%d done", format(Sys.time(), "%H:%M:%S"), i, nrow(universe)))
}

long <- bind_rows(all_long)
meta <- bind_rows(meta) |>
  left_join(universe |> select(symbol = Symbol, company = `Company Name`, nse_industry = Industry), by = "symbol") |>
  mutate(source = "screener.in company page (compiled from company filings)", access_date = as.character(Sys.Date()))
write_csv(long, file.path(proj, "data/raw/fundamentals_long.csv"))
write_csv(meta, file.path(proj, "data/raw/fundamentals_meta.csv"))
message("Saved ", nrow(long), " rows for ", n_distinct(long$symbol), " companies.")

})

# ---- B. Pre-formation prices ------------------------------------------------
if (REFRESH_PRICES) local({
meta <- read_csv(p("data/raw/fundamentals_meta.csv"), show_col_types = FALSE) |> filter(status == "ok")
syms <- c(meta$symbol, CFG$benchmark_symbol, unique(SECTOR_INDEX))

out <- list()
for (s in syms) {
  x <- get_px(s, CFG$hist_start, CFG$formation_date)
  if (is.null(x)) { message("no data: ", s); next }
  x <- x[index(x) <= CFG$formation_date]
  out[[s]] <- data.frame(symbol = s, date = index(x), close = as.numeric(x$Close),
                         adjusted = as.numeric(x$Adjusted), volume = as.numeric(x$Volume),
                         high = as.numeric(x$High), low = as.numeric(x$Low))
  Sys.sleep(0.3)
}
px <- bind_rows(out) |> filter(!is.na(close))
stopifnot(max(px$date) <= CFG$formation_date)          # integrity check: nothing after formation
write_csv(px, p("data/supporting/prices_preformation.csv"))
message("Saved ", n_distinct(px$symbol), " series, last date ", max(px$date))

})

# ---- C. Screening, scorecard, valuation and selection ------------------------
local({
fl   <- read_csv(p("data/raw/fundamentals_long.csv"), show_col_types = FALSE)
meta <- read_csv(p("data/raw/fundamentals_meta.csv"), show_col_types = FALSE) |> filter(status == "ok")
px   <- read_csv(p("data/supporting/prices_preformation.csv"), show_col_types = FALSE)
stopifnot(max(px$date) <= CFG$formation_date)

KE_RF  <- 0.0685   # 10-yr G-Sec yield, end-Jul-2026 (Business Today, 05-Aug-2026 report of July close)
KE_ERP <- 0.065    # equity risk premium for India - student assumption (disclosed)
G_TERM <- 0.05     # terminal growth (nominal) - conservative assumption

fy <- fl |> filter(section != "shareholding") |>
  mutate(pdate = as.Date(paste("01", period), "%d %b %Y")) |>
  group_by(symbol) |> mutate(fy_rank = dense_rank(desc(pdate))) |> ungroup()   # 1 = FY0

getv <- function(d, it, k = 1) { v <- d$value[d$item == it & d$fy_rank == k]; if (length(v)) v[1] else NA_real_ }
gets <- function(d, it, ks) sapply(ks, function(k) getv(d, it, k))
cagr <- function(a, b, n) ifelse(is.finite(a) & is.finite(b) & a > 0 & b > 0, (a / b)^(1 / n) - 1, NA_real_)

# ---- price-based inputs (formation price, beta, March prices for history) ----
bench <- px |> filter(symbol == CFG$benchmark_symbol) |> arrange(date) |>
  mutate(rb = close / lag(close) - 1) |> select(date, rb)
price_inputs <- px |> filter(symbol %in% meta$symbol) |> group_by(symbol) |> arrange(date) |>
  summarise(price = last(close), price_date = last(date),
            avg_traded_value_cr = mean(tail(close * volume, 120), na.rm = TRUE) / 1e7,
            .groups = "drop")
beta_tbl <- px |> filter(symbol %in% meta$symbol, date >= CFG$est_start) |> group_by(symbol) |>
  arrange(date) |> mutate(r = close / lag(close) - 1) |> inner_join(bench, by = "date") |>
  summarise(beta_raw = cov(r, rb, use = "complete.obs") / var(rb, na.rm = TRUE), .groups = "drop") |>
  mutate(beta_adj = 0.67 * beta_raw + 0.33)               # Blume adjustment
march_px <- px |> filter(symbol %in% meta$symbol, format(date, "%m") == "03") |>
  mutate(yr = as.integer(format(date, "%Y"))) |> group_by(symbol, yr) |>
  summarise(mar_close = last(close), .groups = "drop")

is_fin <- function(sym) meta$nse_industry[match(sym, meta$symbol)] == "Financial Services"

# ---- per-company metric engine ----
metrics <- lapply(unique(fy$symbol), function(s) {
  d <- fy |> filter(symbol == s)
  fin <- isTRUE(is_fin(s)) || any(d$item == "Financing Profit")
  fy0 <- d$pdate[d$fy_rank == 1][1]
  eps  <- gets(d, "EPS in Rs", 1:6)
  np   <- gets(d, "Net Profit", 1:6)
  eqc  <- gets(d, "Equity Capital", 1:6); res <- gets(d, "Reserves", 1:6)
  nw   <- eqc + res
  shares_cr <- np[1] / eps[1]                                  # crore shares (owners' EPS basis)
  shares_cr5 <- np[6] / eps[6]
  bvps <- nw[1] / shares_cr
  rev_item <- if (fin) "Revenue" else "Sales"
  sales <- gets(d, rev_item, 1:6)
  op    <- gets(d, "Operating Profit", 1:6)
  cfo   <- gets(d, "Cash from Operating Activity", 1:5)
  fcf   <- gets(d, "Free Cash Flow", 1:3)
  borr  <- getv(d, if (fin) "Borrowing" else "Borrowings")
  intr  <- getv(d, "Interest"); pbt <- getv(d, "Profit before tax")
  ta    <- getv(d, "Total Assets")
  roce  <- getv(d, "ROCE %"); roe_r <- getv(d, "ROE %")
  wc_days <- getv(d, "Working Capital Days")
  payout <- getv(d, "Dividend Payout %") / 100
  roe <- np[1] / mean(nw[1:2], na.rm = TRUE)
  roe5 <- mean(np[1:5] / ((nw[1:5] + nw[2:6]) / 2), na.rm = TRUE)
  pi <- price_inputs |> filter(symbol == s)
  price <- if (nrow(pi)) pi$price else NA
  mcap <- price * shares_cr
  # historical valuation: P/E and P/B at each FY-end March close (FY-1..FY-5, i.e. pre-formation)
  fy_years <- as.integer(format(d$pdate[match(1:6, d$fy_rank)], "%Y"))
  mp <- march_px |> filter(symbol == s)
  hist_pe <- sapply(1:5, function(k) { m <- mp$mar_close[mp$yr == fy_years[k]]; if (length(m) && isTRUE(eps[k] > 0)) m / eps[k] else NA })
  hist_pb <- sapply(1:5, function(k) { m <- mp$mar_close[mp$yr == fy_years[k]]; sh <- np[k] / eps[k]
                       if (length(m) && isTRUE(is.finite(sh) && sh > 0)) m / (nw[k] / sh) else NA })
  sh <- fl |> filter(symbol == s, section == "shareholding", item == "Promoters")
  prom_now  <- sh$value[sh$period == "Jun 2026"][1]
  prom_prev <- sh$value[sh$period == "Sep 2025"][1]
  data.frame(
    symbol = s, financial = fin, fy0 = format(fy0, "%b-%Y"), basis = meta$basis[match(s, meta$symbol)],
    price = price, shares_cr = shares_cr, mcap_cr = mcap,
    eps = eps[1], bvps = bvps, dps = eps[1] * payout,
    eps_fy25 = eps[2], eps_avg_prior3 = mean(eps[2:4]), eps_min_4y = min(eps[1:4]),
    # stability measure: operating profit (pre-exceptional) for non-financials, EPS for financials
    stab_fy0 = if (fin) eps[1] else op[1], stab_fy25 = if (fin) eps[2] else op[2],
    stab_avg_prior3 = if (fin) mean(eps[2:4]) else mean(op[2:4]), stab_min_4y = if (fin) min(eps[1:4]) else min(op[1:4]),
    sales_cagr5 = cagr(sales[1], sales[6], 5), ebitda_cagr5 = if (fin) NA else cagr(op[1], op[6], 5),
    eps_cagr5 = cagr(eps[1], eps[6], 5), cfo_cagr4 = if (fin) NA else cagr(cfo[1], cfo[5], 4),
    opm = if (fin) NA else op[1] / sales[1], net_margin = np[1] / sales[1],
    roe = roe, roe_5y_avg = roe5, roce = if (fin) NA else roce / 100,
    roa = if (fin) np[1] / ta else NA,
    debt_equity = if (fin) NA else borr / nw[1],
    assets_to_equity = if (fin) ta / nw[1] else NA,
    interest_cover = if (fin) NA else ifelse(intr > 0, (pbt + intr) / intr, 99),
    cfo_to_ebitda_5y = if (fin) NA else sum(cfo, na.rm = TRUE) / sum(op[1:5], na.rm = TRUE),
    cfo_positive_yrs = sum(cfo > 0, na.rm = TRUE),
    fcf_3y_avg = if (fin) NA else mean(fcf, na.rm = TRUE),
    wc_days = wc_days,
    pe = ifelse(eps[1] > 0, price / eps[1], NA), pb = price / bvps,
    ev_ebitda = if (fin) NA else (mcap + borr) / op[1],          # EV approx: no cash deduction (disclosed)
    div_yield = (eps[1] * payout) / price,
    pe_5y_median = median(hist_pe, na.rm = TRUE), pb_5y_median = median(hist_pb, na.rm = TRUE),
    promoter_pct = prom_now, promoter_chg_3q = prom_now - prom_prev,
    share_dilution_5y = shares_cr / shares_cr5 - 1,
    stringsAsFactors = FALSE)
}) |> bind_rows() |>
  left_join(beta_tbl, by = "symbol") |>
  left_join(price_inputs |> select(symbol, avg_traded_value_cr), by = "symbol") |>
  left_join(meta |> select(symbol, company, sector = nse_industry), by = "symbol") |>
  relocate(company, sector, .after = symbol)

# ---- intrinsic value: three methods, median = point estimate -----------------
metrics <- metrics |> group_by(sector) |>
  mutate(sector_median_pe = median(pe[pe > 0 & pe < 150], na.rm = TRUE),
         sector_median_pb = median(pb[pb > 0], na.rm = TRUE)) |> ungroup() |> mutate(
  ke =pmin(pmax(KE_RF + coalesce(beta_adj, 1) * KE_ERP, 0.11), 0.16),
  g1 = pmin(pmax(coalesce(eps_cagr5, 0), 0), 0.15),
  roe_use = pmax(pmin(coalesce(roe_5y_avg, roe), 0.40), 0.06),
  # (A) two-stage FCFE: FCFE = EPS x (1 - g/ROE); 5 yrs at g1, then terminal at G_TERM
  iv_fcfe = mapply(function(e, g, r, k) {
    if (!is.finite(e) || e <= 0) return(NA)
    t <- 1:5; epst <- e * (1 + g)^t
    pv1 <- sum(epst * (1 - min(g / r, 0.9)) / (1 + k)^t)
    tv  <- epst[5] * (1 + G_TERM) * (1 - G_TERM / r) / (k - G_TERM)
    pv1 + tv / (1 + k)^5 }, eps, g1, roe_use, ke),
  # (B) historical-multiple reversion: own 5-yr median P/E (P/B for financials)
  iv_hist = ifelse(financial, pb_5y_median * bvps, pe_5y_median * eps),
  # (C) peer-relative: sector median P/E x EPS (non-financials) / justified P/B (financials)
  #     (Graham number was tested and rejected: it structurally undervalues high-ROE franchises)
  iv_c = ifelse(financial, bvps * (roe_use - G_TERM) / (ke - G_TERM),
                ifelse(eps > 0, sector_median_pe * eps, NA)),
  iv_low  = pmin(iv_fcfe, iv_hist, iv_c, na.rm = TRUE),
  iv_high = pmax(iv_fcfe, iv_hist, iv_c, na.rm = TRUE),
  iv_mid  = apply(cbind(iv_fcfe, iv_hist, iv_c), 1, function(v) median(v, na.rm = TRUE)),
  margin_of_safety = 1 - price / iv_mid
)

# ---- sector-aware 1-5 scores --------------------------------------------------
score15 <- function(x, higher_better = TRUE) {
  r <- percent_rank(if (higher_better) x else -x)
  out <- 1 + floor(pmin(r, 0.9999) * 5)
  ifelse(is.na(x), 2, out)                    # missing evidence scores a conservative 2
}
W_NONFIN <- c(val_pe = .10, val_evebitda = .10, val_vs_hist = .10, q_roce = .125, q_cfo = .075, q_margin = .05,
              g_sales = .075, g_eps = .075, s_de = .10, s_icr = .05, s_fcf = .05, gov_prom = .05, gov_dil = .05)
W_FIN    <- c(val_pb = .15, val_pe = .075, val_vs_hist = .075, q_roe = .15, q_roa = .15,
              g_rev = .10, g_eps = .10, s_lev = .10, gov_prom = .05, gov_dil = .05)

scored <- metrics |> group_by(sector) |> mutate(
  # non-financial criteria
  val_pe = score15(ifelse(pe > 0, pe, NA), FALSE), val_evebitda = score15(ev_ebitda, FALSE),
  val_vs_hist = score15(ifelse(financial, pb / pb_5y_median, pe / pe_5y_median), FALSE),
  q_roce = score15(roce), q_cfo = score15(cfo_to_ebitda_5y), q_margin = score15(opm),
  g_sales = score15(sales_cagr5), g_eps = score15(eps_cagr5),
  s_de = score15(debt_equity, FALSE), s_icr = score15(pmin(interest_cover, 50)), s_fcf = score15(fcf_3y_avg / mcap_cr),
  gov_prom = score15(coalesce(promoter_chg_3q, 0)), gov_dil = score15(share_dilution_5y, FALSE),
  # financial criteria
  val_pb = score15(pb, FALSE), q_roe = score15(roe), q_roa = score15(roa), g_rev = score15(sales_cagr5),
  s_lev = score15(assets_to_equity, FALSE)
) |> ungroup()

wsum <- function(df, w) as.numeric(as.matrix(df[, names(w)]) %*% w)
scored$score <- ifelse(scored$financial, wsum(scored, W_FIN), wsum(scored, W_NONFIN))

# ---- quality & value gates (avoid "cheap for a reason") ------------------------
scored <- scored |> mutate(
  gate_profitable = eps > 0 & coalesce(eps_cagr5, -1) > -0.05,
  # sector-aware: regulated utilities (Power) earn assured ROE on leveraged balance sheets,
  # so ROCE >= 15% and D/E <= 1 are replaced by ROE >= 12%, D/E <= 2 and interest cover >= 2.5x
  gate_returns    = case_when(financial ~ roe >= 0.12,
                              sector == "Power" ~ roe >= 0.12,
                              TRUE ~ coalesce(roce, 0) >= 0.15 & roe >= 0.12),
  gate_balance    = case_when(financial ~ TRUE,
                              sector == "Power" ~ coalesce(debt_equity, 9) <= 2 & coalesce(interest_cover, 0) >= 2.5 & cfo_positive_yrs >= 4,
                              TRUE ~ coalesce(debt_equity, 9) <= 1 & cfo_positive_yrs >= 4),
  # value: positive margin of safety AND cheaper than own history or than sector peers
  # earnings stability / value-trap filter (operating profit for non-financials so that exceptional
  # items such as demerger gains do not distort; EPS for financials): no loss in FY23-FY26; no current
  # earnings cliff (FY26 >= 85% of FY25); no one-off spike (FY26 <= 2.5x the FY23-FY25 average)
  gate_stability  = coalesce(eps_min_4y > 0 & stab_min_4y > 0 & stab_fy0 >= 0.85 * stab_fy25 & stab_fy0 <= 2.5 * stab_avg_prior3, FALSE),
  # value: margin of safety >= 10% AND cheaper than own history or than sector peers
  gate_value      = margin_of_safety >= 0.10 &
                    ifelse(financial, pb < pb_5y_median | pb < sector_median_pb,
                                      pe < pe_5y_median | pe < sector_median_pe),
  gate_liquidity  = avg_traded_value_cr >= 20,                     # Rs 20 cr/day ADV
  passes_all      = gate_profitable & gate_stability & gate_returns & gate_balance & gate_value & gate_liquidity
) |> group_by(sector) |> mutate(sector_rank = rank(-score, ties.method = "first")) |> ungroup()

# ---- selection rule: best passing stock per sector, then fill to 8 (max 2/sector)
TARGET_N <- 8
cand <- scored |> filter(passes_all) |> arrange(desc(score))
pick <- cand |> group_by(sector) |> slice_max(score, n = 1, with_ties = FALSE) |> ungroup()
while (nrow(pick) < TARGET_N && nrow(cand) > nrow(pick)) {
  rest <- cand |> filter(!symbol %in% pick$symbol, !sector %in% names(which(table(pick$sector) >= 2)))
  if (!nrow(rest)) break
  pick <- bind_rows(pick, rest[1, ])
}
pick <- pick |> arrange(desc(score)) |> slice_head(n = TARGET_N)

write_csv(metrics, p("data/supporting/screen_metrics.csv"))
write_csv(scored,  p("data/supporting/scorecard.csv"))
write_csv(scored |> select(symbol, company, sector, price, eps, bvps, ke, g1, roe_use, iv_fcfe, iv_hist, iv_c,
                           iv_low, iv_mid, iv_high, margin_of_safety), p("data/supporting/valuation_mos.csv"))
write_csv(pick, p("data/supporting/selected_stocks.csv"))
print(scored |> count(sector, passes_all))
print(pick |> select(symbol, sector, score, pe, pe_5y_median, pb, roe, roce, margin_of_safety), width = 200)

})

# ---- D. Performance-window prices (after selection is frozen) ----------------
if (REFRESH_PRICES) local({
sel  <- read_csv(p("data/supporting/selected_stocks.csv"), show_col_types = FALSE)
syms <- c(sel$symbol, CFG$benchmark_symbol, unique(SECTOR_INDEX))
out <- list()
for (s in syms) {
  x <- get_px(s, CFG$hist_start, CFG$window_end)
  if (is.null(x)) { warning("no data for ", s); next }
  x <- x[index(x) <= CFG$window_end]
  out[[s]] <- data.frame(symbol = s, date = index(x), open = as.numeric(x$Open), high = as.numeric(x$High),
                         low = as.numeric(x$Low), close = as.numeric(x$Close),
                         adjusted = as.numeric(x$Adjusted), volume = as.numeric(x$Volume))
}
px <- bind_rows(out) |> filter(!is.na(close))
write_csv(px, p("data/supporting/prices_full.csv"))
cat("Last observation:", format(max(px$date)), "| first window session:",
    format(min(px$date[px$date >= CFG$window_start])), "\n")

})

# ---- E. Clean price/return exports for submission -----------------------------
# Corporate actions: Close = split/bonus-adjusted close (Yahoo adjustment factors);
# adj_close_div = split + dividend adjusted. Returns are simple daily returns.
local({
  sel <- read_csv(p("data/supporting/selected_stocks.csv"), show_col_types = FALSE)
  pf  <- read_csv(p("data/supporting/prices_full.csv"), show_col_types = FALSE)
  ca_note <- "Split/bonus-adjusted close (Yahoo Finance adjustment factors); dividends excluded from price return"
  stk <- pf |> filter(symbol %in% sel$symbol) |> arrange(symbol, date) |> group_by(symbol) |>
    mutate(simple_return = close / lag(close) - 1, total_return = adjusted / lag(adjusted) - 1,
           period = ifelse(date <= CFG$formation_date, "pre-formation (estimation)", "performance window")) |> ungroup() |>
    left_join(sel |> select(symbol, company, sector), by = "symbol") |>
    transmute(date, symbol, company, sector, open, high, low, close_adj_split = close, adj_close_div = adjusted, volume,
              simple_return, total_return, period, corporate_action_note = ca_note, source = "Yahoo Finance via quantmod (NSE .NS)")
  write_csv(stk, p("data/stock_prices_returns.csv"))
  bm <- pf |> filter(symbol %in% c(CFG$benchmark_symbol, unique(SECTOR_INDEX))) |> arrange(symbol, date) |> group_by(symbol) |>
    mutate(simple_return = close / lag(close) - 1) |> ungroup() |>
    mutate(index_name = recode(symbol, "^NSEI" = "NIFTY 50 (benchmark)", "NIFTY_FIN_SERVICE.NS" = "NIFTY Financial Services",
                               "^CNXIT" = "NIFTY IT", "^CNXFMCG" = "NIFTY FMCG", "^CNXPHARMA" = "NIFTY Pharma", "^CNXAUTO" = "NIFTY Auto",
                               "^CNXENERGY" = "NIFTY Energy", "^CNXMETAL" = "NIFTY Metal"),
           role = ifelse(symbol == CFG$benchmark_symbol, "benchmark", "sector proxy (Brinson)")) |>
    transmute(date, symbol, index_name, role, close, simple_return, note = "Price index; dividends excluded", source = "Yahoo Finance via quantmod")
  write_csv(bm, p("data/benchmark_prices_returns.csv"))
  message("Exported data/stock_prices_returns.csv and data/benchmark_prices_returns.csv")
})
