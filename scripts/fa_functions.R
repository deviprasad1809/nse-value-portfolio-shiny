# =============================================================================
# fa_functions.R -- shared analytics library (sourced by scripts AND the Shiny app)
# Return convention: SIMPLE (discrete) daily returns everywhere for aggregation
# and reporting. Annualisation: volatility x sqrt(252); returns are reported as
# holding-period (cumulative) values, annualised figures are flagged as such.
# Risk-free: constant annual rate converted to daily as (1+rf)^(1/252)-1.
# =============================================================================

rf_daily <- function(rf_annual, n = 252) (1 + rf_annual)^(1 / n) - 1

# ---- simulate a buy-and-hold portfolio with technical entry/exit timing -------
# prices: data.frame(date, symbol, close); weights: named numeric (sum 1)
# signals: data.frame(symbol, entry_date, exit_date); costs in bps one-way
simulate_portfolio <- function(prices, weights, signals, start_date, end_date, capital,
                               rf_annual, cost_bps = 15, use_timing = TRUE) {
  dates <- sort(unique(prices$date[prices$date >= start_date & prices$date <= end_date]))
  rfd <- rf_daily(rf_annual)
  sleeves <- sapply(names(weights), function(s) {
    pr <- as.data.frame(prices[prices$symbol == s, ]); pr <- pr$close[match(dates, pr$date)]
    pr <- zoo::na.locf(pr, na.rm = FALSE)
    a0 <- capital * weights[[s]]
    ent <- if (use_timing) as.Date(signals$entry_date[signals$symbol == s]) else dates[1]
    ex  <- if (use_timing) as.Date(signals$exit_date[signals$symbol == s]) else as.Date(NA)
    v <- numeric(length(dates)); cash <- a0; sh <- 0; state <- "cash"
    for (t in seq_along(dates)) {
      if (t > 1 && state %in% c("cash", "exited")) cash <- cash * (1 + rfd)
      if (state == "cash" && dates[t] >= ent) { sh <- cash * (1 - cost_bps / 1e4) / pr[t]; cash <- 0; state <- "held" }
      if (state == "held" && !is.na(ex) && dates[t] >= ex) { cash <- sh * pr[t] * (1 - cost_bps / 1e4); sh <- 0; state <- "exited" }
      v[t] <- cash + sh * pr[t]
    }
    v
  })
  sleeves <- matrix(sleeves, nrow = length(dates), dimnames = list(NULL, names(weights)))
  data.frame(date = dates, sleeves, value = rowSums(sleeves), check.names = FALSE)
}

# ---- core performance & risk metrics from aligned daily simple returns --------
perf_metrics <- function(rp, rb, rf_annual, mar_annual = rf_annual, conf = 0.95, n = 252) {
  ok <- is.finite(rp) & is.finite(rb); rp <- rp[ok]; rb <- rb[ok]
  rfd <- rf_daily(rf_annual, n); mard <- rf_daily(mar_annual, n)
  T <- length(rp)
  cum_p <- prod(1 + rp) - 1; cum_b <- prod(1 + rb) - 1
  ann_p <- (1 + cum_p)^(n / T) - 1; ann_b <- (1 + cum_b)^(n / T) - 1
  vol_p <- sd(rp) * sqrt(n); vol_b <- sd(rb) * sqrt(n)
  fit  <- lm(I(rp - rfd) ~ I(rb - rfd))
  beta <- unname(coef(fit)[2])
  alpha_d <- unname(coef(fit)[1]); alpha_se <- summary(fit)$coefficients[1, 2]
  dd_dev <- sqrt(mean(pmin(rp - mard, 0)^2)) * sqrt(n)
  active <- rp - rb; te <- sd(active) * sqrt(n)
  wealth <- cumprod(1 + rp); dd <- wealth / cummax(wealth) - 1
  # drawdown duration (longest run below previous peak, in sessions)
  runs <- rle(dd < 0); dd_dur <- if (any(runs$values)) max(runs$lengths[runs$values]) else 0
  ann_ex <- ann_p - rf_annual
  z <- qnorm(1 - conf)
  q <- quantile(rp, 1 - conf, type = 7)
  list(
    n_obs = T, cum_return = cum_p, bench_cum_return = cum_b, active_return = cum_p - cum_b,
    ann_return = ann_p, bench_ann_return = ann_b, vol = vol_p, bench_vol = vol_b, beta = beta,
    r_squared = summary(fit)$r.squared, downside_dev = dd_dev, tracking_error = te,
    sharpe = ann_ex / vol_p, bench_sharpe = (ann_b - rf_annual) / vol_b,
    sortino = (ann_p - mar_annual) / dd_dev, treynor = ann_ex / beta,
    info_ratio = (ann_p - ann_b) / te,
    m2 = rf_annual + (ann_ex / vol_p) * vol_b, m2_excess = rf_annual + (ann_ex / vol_p) * vol_b - ann_b,
    jensen_alpha_daily = alpha_d, jensen_alpha_ann = (1 + alpha_d)^n - 1, jensen_alpha_t = alpha_d / alpha_se,
    jensen_alpha_p = summary(fit)$coefficients[1, 4],
    max_drawdown = min(dd), dd_duration = dd_dur,
    var_hist = -q, es_hist = -mean(rp[rp <= q]),
    var_param = -(mean(rp) + z * sd(rp)), es_param = -(mean(rp) - sd(rp) * dnorm(z) / (1 - conf))
  )
}

# Monte-Carlo VaR/ES from a multivariate-normal fitted to the estimation window
mc_var_es <- function(R, w, conf = 0.95, nsim = 20000, seed = 2026) {
  set.seed(seed)
  mu <- colMeans(R); S <- cov(R)
  L <- chol(S); Z <- matrix(rnorm(nsim * ncol(R)), nsim) %*% L
  sim <- sweep(Z, 2, mu, "+") %*% w
  q <- quantile(sim, 1 - conf)
  c(var_mc = -unname(q), es_mc = -mean(sim[sim <= q]))
}

drawdown_series <- function(r) { w <- cumprod(1 + r); w / cummax(w) - 1 }

# ---- long-only constrained optimisation (quadprog) -----------------------------
# min w'Sw - lambda*mu'w  s.t. sum w = 1, lb <= w <= ub, sector sums <= cap
solve_qp <- function(S, mu = NULL, target = NULL, lb, ub, sectors, cap) {
  n <- ncol(S); D <- 2 * (S + diag(1e-10, n)); d <- rep(0, n)
  A <- cbind(rep(1, n)); b <- 1; meq <- 1
  if (!is.null(target)) { A <- cbind(A, mu); b <- c(b, target); meq <- 2 }
  A <- cbind(A, diag(n), -diag(n)); b <- c(b, rep(lb, n), rep(-ub, n))
  for (s in unique(sectors)) { A <- cbind(A, -as.numeric(sectors == s)); b <- c(b, -cap) }
  sol <- try(quadprog::solve.QP(D, d, A, b, meq = meq), silent = TRUE)
  if (inherits(sol, "try-error")) return(NULL)
  w <- pmax(sol$solution, 0); setNames(w / sum(w), colnames(S))
}

efficient_frontier <- function(R, rf_annual, lb, ub, sectors, cap, n_pts = 40, n = 252) {
  mu <- colMeans(R) * n; S <- cov(R) * n
  wmv <- solve_qp(S, lb = lb, ub = ub, sectors = sectors, cap = cap)
  lo <- sum(wmv * mu)
  hi <- max(sapply(seq_along(mu), function(i) mu[i]))   # upper bound; infeasible targets dropped
  pts <- lapply(seq(lo, hi, length.out = n_pts), function(tg) {
    w <- solve_qp(S, mu, tg, lb, ub, sectors, cap); if (is.null(w)) return(NULL)
    data.frame(ret = sum(w * mu), vol = sqrt(drop(t(w) %*% S %*% w)), t(w), check.names = FALSE)
  })
  fr <- do.call(rbind, pts); fr$sharpe <- (fr$ret - rf_annual) / fr$vol
  list(frontier = fr, w_minvar = wmv,
       w_maxsharpe = unlist(fr[which.max(fr$sharpe), colnames(S)]), mu = mu, S = S)
}

effective_n <- function(w) 1 / sum(w^2)
div_ratio  <- function(w, S) sum(w * sqrt(diag(S))) / sqrt(drop(t(w) %*% S %*% w))
risk_contrib <- function(w, S) { pv <- drop(t(w) %*% S %*% w); w * drop(S %*% w) / pv }

# ---- Brinson-Fachler -----------------------------------------------------------
brinson_fachler <- function(df, rb_total) {
  # df: sector, wp, wb, rp (portfolio sector return), rb (benchmark sector return)
  df$rp[df$wp == 0 | is.na(df$rp)] <- df$rb[df$wp == 0 | is.na(df$rp)]
  df$allocation  <- (df$wp - df$wb) * (df$rb - rb_total)
  df$selection   <- df$wb * (df$rp - df$rb)
  df$interaction <- (df$wp - df$wb) * (df$rp - df$rb)
  df$total       <- df$allocation + df$selection + df$interaction
  df
}
