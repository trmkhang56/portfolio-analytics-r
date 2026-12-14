# =============================================================================
# REGENTS PORTFOLIO - PERFORMANCE EVALUATION
# UNM Investment Advisory Council | MGMT 479/579 Portfolio Management
# As of April 20, 2026
# =============================================================================
# Blended Benchmark Construction (asset-class weighted):
#
#   U.S. Large Cap Equity  -> S&P 500          (IVV proxy)   49.5%
#   U.S. Mid Cap Equity    -> S&P 400          (IJH proxy)    9.8%
#   U.S. Small Cap Equity  -> Russell 2000     (IWM proxy)    5.7%
#   Intl Developed Equity  -> MSCI EAFE        (IEFA proxy)  18.7%
#   Emerging Markets       -> MSCI EM          (EEM proxy)    3.4%
#   Fixed Income           -> Bloomberg Agg    (AGG proxy)    8.4%
#   Infrastructure/Alt     -> S&P Global Infra (IGF proxy)    4.4%
#
# All weights are each segment's share of the INVESTED portfolio (sum = 100%).
# Cash (about 1.9% of AUM) is left out of both the portfolio and the benchmark.
# Returns are DAILY, so every annualized number uses 252 trading days.
# =============================================================================

# ── 0. Packages ---------------------------------------------------------------
pkgs <- c("quantmod", "PerformanceAnalytics", "tidyquant",
          "tidyverse", "xts", "zoo", "scales", "knitr")
invisible(lapply(pkgs, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}))

# ── 1. Portfolio Definition ---------------------------------------------------

# Current holdings (as of 04/20/2026). Weights sum to 1 (cash excluded).
assets <- c("IUSB","EMXF","IGF","IEFA","VWICX",
            "AMAT","BIAWX","COST","IVV","JNJ","LUV",
            "SUSL","VFQY","XOM","BROS","XMHQ","VB")

port_weights <- c(
  IUSB  = 0.083893,   # Broad U.S. Bonds
  EMXF  = 0.034490,   # Emerging Markets
  IGF   = 0.044487,   # Infrastructure / Alt
  IEFA  = 0.071259,   # Intl Developed
  VWICX = 0.116001,   # Intl Developed
  AMAT  = 0.020358,   # U.S. Large Cap
  BIAWX = 0.098977,   # U.S. Large Cap
  COST  = 0.019535,   # U.S. Large Cap
  IVV   = 0.059712,   # U.S. Large Cap
  JNJ   = 0.020349,   # U.S. Large Cap
  LUV   = 0.018693,   # U.S. Large Cap
  SUSL  = 0.114685,   # U.S. Large Cap
  VFQY  = 0.118780,   # U.S. Large Cap
  XOM   = 0.023589,   # U.S. Large Cap
  BROS  = 0.006377,   # U.S. Mid Cap
  XMHQ  = 0.092027,   # U.S. Mid Cap
  VB    = 0.056788    # U.S. Small Cap
)
stopifnot(abs(sum(port_weights) - 1) < 1e-5)

# Asset-class metadata
asset_class <- c(
  IUSB  = "Fixed Income",
  EMXF  = "Intl Emerging",
  IGF   = "Infrastructure",
  IEFA  = "Intl Developed",
  VWICX = "Intl Developed",
  AMAT  = "US Large Cap",
  BIAWX = "US Large Cap",
  COST  = "US Large Cap",
  IVV   = "US Large Cap",
  JNJ   = "US Large Cap",
  LUV   = "US Large Cap",
  SUSL  = "US Large Cap",
  VFQY  = "US Large Cap",
  XOM   = "US Large Cap",
  BROS  = "US Mid Cap",
  XMHQ  = "US Mid Cap",
  VB    = "US Small Cap"
)

# ── 2. Blended Benchmark Definition ------------------------------------------
# Each benchmark proxy weighted by the portfolio's exposure to that asset class

bm_tickers <- c("AGG",  # U.S. Aggregate Bond
                "EEM",  # Emerging Markets
                "IGF",  # Global Infrastructure
                "IEFA", # MSCI EAFE (Intl Developed)
                "IVV",  # S&P 500 (U.S. Large Cap)
                "IJH",  # S&P 400 (U.S. Mid Cap)
                "IWM")  # Russell 2000 (U.S. Small Cap)

# Weights match portfolio's asset-class exposure
bm_weights <- c(
  AGG  = 0.0839,  # Fixed Income
  EEM  = 0.0345,  # Intl Emerging
  IGF  = 0.0445,  # Infrastructure
  IEFA = 0.1873,  # Intl Developed (IEFA + VWICX)
  IVV  = 0.4947,  # US Large Cap (sum of the 9 large-cap holdings)
  IJH  = 0.0983,  # US Mid Cap (BROS + XMHQ)
  IWM  = 0.0568   # US Small Cap
)
stopifnot(abs(sum(bm_weights) - 1) < 1e-3)   # weights match the portfolio mix
bm_weights <- bm_weights / sum(bm_weights)     # remove rounding residue

# ── 3. Fetch Price Data -------------------------------------------------------
start_date <- as.Date("2025-04-20")   # one-year look-back
end_date   <- as.Date("2026-04-20")

fetch_prices <- function(ticker, from, to) {
  tryCatch({
    p <- Ad(getSymbols(ticker, from = from, to = to, auto.assign = FALSE))
    colnames(p) <- ticker
    p
  }, error = function(e) {
    warning(paste("Failed to fetch:", ticker)); NULL
  })
}

cat("Fetching portfolio asset prices...\n")
asset_prices <- lapply(assets,      fetch_prices, from = start_date, to = end_date)
names(asset_prices) <- assets

cat("Fetching benchmark component prices...\n")
bm_prices    <- lapply(bm_tickers,  fetch_prices, from = start_date, to = end_date)
names(bm_prices) <- bm_tickers

# Merge into aligned xts matrices
port_px <- do.call(merge, Filter(Negate(is.null), asset_prices))
bm_px   <- do.call(merge, Filter(Negate(is.null), bm_prices))

# ── 4. Compute Daily Returns --------------------------------------------------
port_ret <- na.omit(Return.calculate(port_px,  method = "discrete"))
bm_ret   <- na.omit(Return.calculate(bm_px,    method = "discrete"))

# Keep only columns for which we have data
valid_assets <- intersect(colnames(port_ret), names(port_weights))
valid_bm     <- intersect(colnames(bm_ret),   names(bm_weights))

w_port <- port_weights[valid_assets]
w_port <- w_port / sum(w_port)   # renormalise if any asset dropped

w_bm   <- bm_weights[valid_bm]
w_bm   <- w_bm / sum(w_bm)

# ── 5. Portfolio & Benchmark Return Series -----------------------------------
# Monthly rebalancing (consistent with IAC practice)
port_returns <- Return.portfolio(port_ret[, valid_assets],
                                 weights     = w_port,
                                 rebalance_on = "months",
                                 verbose     = FALSE)
colnames(port_returns) <- "Regents_Portfolio"

bm_returns   <- Return.portfolio(bm_ret[, valid_bm],
                                 weights     = w_bm,
                                 rebalance_on = "months",
                                 verbose     = FALSE)
colnames(bm_returns) <- "Blended_Benchmark"

# Align
combined <- merge(port_returns, bm_returns)
combined <- na.omit(combined)

# Risk-free rate: 3-month T-bill (FRED: DTB3), averaged over the same period.
# If FRED cannot be reached, fall back to an assumed rate (edit as needed).
Rf_annual <- tryCatch({
  tb <- getSymbols("DTB3", src = "FRED", auto.assign = FALSE)
  mean(na.omit(tb[paste0(start_date, "/", end_date)])) / 100
}, error = function(e) {
  warning("DTB3 download failed; using assumed 4.0% risk-free rate")
  0.040
})
Rf_daily <- Rf_annual / 252
cat(sprintf("Risk-free rate used: %.2f%% a year\n", Rf_annual * 100))

# ── 6. Performance Metrics ---------------------------------------------------
cat("\n", strrep("=", 65), "\n")
cat("  REGENTS PORTFOLIO - PERFORMANCE SUMMARY (12-Month)\n")
cat(strrep("=", 65), "\n\n")

metrics <- function(ret_xts, bm_xts, Rf_d, label) {
  ann_ret   <- as.numeric(Return.annualized(ret_xts, scale = 252, geometric = TRUE))
  ann_vol   <- as.numeric(StdDev.annualized(ret_xts, scale = 252))
  sharpe    <- as.numeric(SharpeRatio.annualized(ret_xts, Rf = Rf_d, scale = 252))
  sortino   <- as.numeric(SortinoRatio(ret_xts, MAR = Rf_d)) * sqrt(252)  # annualized
  max_dd    <- as.numeric(maxDrawdown(ret_xts))
  avg_dd    <- as.numeric(AverageDrawdown(ret_xts))
  te        <- as.numeric(TrackingError(ret_xts, bm_xts, scale = 252))
  ir        <- as.numeric(InformationRatio(ret_xts, bm_xts, scale = 252))
  beta_v    <- as.numeric(CAPM.beta(ret_xts, bm_xts, Rf = Rf_d))
  alpha_v   <- as.numeric(CAPM.alpha(ret_xts, bm_xts, Rf = Rf_d)) * 252
  treynor   <- as.numeric(TreynorRatio(ret_xts, bm_xts, Rf = Rf_d, scale = 252))
  calmar    <- ann_ret / abs(max_dd)
  upside    <- as.numeric(UpsideFrequency(ret_xts))

  cat(sprintf("%-30s %s\n", "Metric", label))
  cat(strrep("-", 50), "\n")
  cat(sprintf("%-30s %s\n",  "Annualized Return",    percent(ann_ret, 0.01)))
  cat(sprintf("%-30s %s\n",  "Annualized Volatility", percent(ann_vol, 0.01)))
  cat(sprintf("%-30s %.4f\n","Sharpe Ratio",          sharpe))
  cat(sprintf("%-30s %.4f\n","Sortino Ratio",         sortino))
  cat(sprintf("%-30s %.4f\n","Calmar Ratio",          calmar))
  cat(sprintf("%-30s %.4f\n","Treynor Ratio",         treynor))
  cat(sprintf("%-30s %s\n",  "Max Drawdown",          percent(max_dd, 0.01)))
  cat(sprintf("%-30s %s\n",  "Average Drawdown",      percent(avg_dd, 0.01)))
  cat(sprintf("%-30s %s\n",  "Tracking Error",        percent(te, 0.01)))
  cat(sprintf("%-30s %.4f\n","Information Ratio",     ir))
  cat(sprintf("%-30s %.4f\n","Beta vs Blended BM",    beta_v))
  cat(sprintf("%-30s %s\n",  "Jensen's Alpha (ann.)", percent(alpha_v, 0.01)))
  cat(sprintf("%-30s %s\n",  "Upside Frequency",      percent(upside, 0.1)))
  cat("\n")
}

metrics(combined[, "Regents_Portfolio"], combined[, "Blended_Benchmark"],
        Rf_daily, "Regents Portfolio")
metrics(combined[, "Blended_Benchmark"], combined[, "Blended_Benchmark"],
        Rf_daily, "Blended Benchmark")

# ── 7. Side-by-Side Comparison Table -----------------------------------------
cat(strrep("=", 65), "\n")
cat("  HEAD-TO-HEAD vs BLENDED BENCHMARK\n")
cat(strrep("=", 65), "\n")

tbl <- data.frame(
  Metric = c("Annualized Return", "Annualized Volatility",
             "Sharpe Ratio", "Max Drawdown",
             "Tracking Error", "Information Ratio",
             "Beta", "Jensen's Alpha (ann.)"),
  Portfolio = c(
    percent(as.numeric(Return.annualized(combined[,"Regents_Portfolio"], scale=252)), 0.01),
    percent(as.numeric(StdDev.annualized(combined[,"Regents_Portfolio"], scale=252)), 0.01),
    round(as.numeric(SharpeRatio.annualized(combined[,"Regents_Portfolio"], Rf=Rf_daily, scale=252)), 3),
    percent(as.numeric(maxDrawdown(combined[,"Regents_Portfolio"])), 0.01),
    percent(as.numeric(TrackingError(combined[,"Regents_Portfolio"], combined[,"Blended_Benchmark"], scale=252)), 0.01),
    round(as.numeric(InformationRatio(combined[,"Regents_Portfolio"], combined[,"Blended_Benchmark"], scale=252)), 3),
    round(as.numeric(CAPM.beta(combined[,"Regents_Portfolio"], combined[,"Blended_Benchmark"], Rf=Rf_daily)), 3),
    percent(as.numeric(CAPM.alpha(combined[,"Regents_Portfolio"], combined[,"Blended_Benchmark"], Rf=Rf_daily))*252, 0.01)
  ),
  Benchmark = c(
    percent(as.numeric(Return.annualized(combined[,"Blended_Benchmark"], scale=252)), 0.01),
    percent(as.numeric(StdDev.annualized(combined[,"Blended_Benchmark"], scale=252)), 0.01),
    round(as.numeric(SharpeRatio.annualized(combined[,"Blended_Benchmark"], Rf=Rf_daily, scale=252)), 3),
    percent(as.numeric(maxDrawdown(combined[,"Blended_Benchmark"])), 0.01),
    "-", "-", "1.000", "0.00%"
  )
)
print(tbl, row.names = FALSE)

# ── 8. Wealth Index Plot ------------------------------------------------------
wi_port <- Return.portfolio(port_ret[, valid_assets], weights = w_port,
                            rebalance_on = "months", wealth.index = TRUE)
wi_bm   <- Return.portfolio(bm_ret[, valid_bm],      weights = w_bm,
                            rebalance_on = "months", wealth.index = TRUE)

wi_combined <- merge(wi_port, wi_bm)
colnames(wi_combined) <- c("Regents Portfolio", "Blended Benchmark")

chart.TimeSeries(
  wi_combined,
  main       = "Regents Portfolio vs. Blended Benchmark - Wealth Index",
  ylab       = "Growth of $1.00",
  colorset   = c("#003366", "#CC0000"),
  legend.loc = "topleft",
  lwd        = 2
)

# ── 9. Drawdown Chart ---------------------------------------------------------
chart.Drawdown(
  merge(combined[,"Regents_Portfolio"], combined[,"Blended_Benchmark"]),
  main       = "Drawdown: Regents Portfolio vs. Blended Benchmark",
  ylab       = "Drawdown",
  colorset   = c("#003366", "#CC0000"),
  legend.loc = "bottomleft",
  lwd        = 2
)

# ── 10. Rolling Sharpe Ratio (6-month window = 126 trading days) -------------
chart.RollingPerformance(
  combined,
  width      = 126,
  FUN        = "SharpeRatio.annualized",
  Rf         = Rf_daily,
  scale      = 252,
  main       = "Rolling 6-Month Sharpe Ratio",
  colorset   = c("#003366", "#CC0000"),
  legend.loc = "topleft"
)

cat("\nDone. Charts rendered.\n")
