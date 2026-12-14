# =============================================================================
# RISK MEASURES: VOLATILITY, BETA, VaR, ES, DRAWDOWN, TRACKING ERROR
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Kurtosis from PerformanceAnalytics is excess kurtosis (normal = 0).
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PerformanceAnalytics", "xts", "zoo", "TTR", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# -------------------- Parameters --------------------
tickers   <- c("AAPL","MSFT")    # <- change tickers here
benchmark <- "SPY"               # market proxy for beta/TE/IR
start     <- "2015-01-01"        # data start date
pVaR      <- 0.95                # VaR / ES confidence (e.g., 0.95 => 5% left-tail)
roll_win  <- 252                 # ~1y rolling window (trading days)

# -------------------- Setup --------------------
#req_pkgs <- c("quantmod","PerformanceAnalytics","xts","zoo","TTR","ggplot2")
#for (p in req_pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(quantmod)
library(PerformanceAnalytics)
library(xts)
library(zoo)
library(TTR)
library(ggplot2)

# Helper to get Adjusted Close
get_adj <- function(sym) Ad(get(sym))

# -------------------- Data Download --------------------
all_symbols <- unique(c(tickers, benchmark))
suppressWarnings(
  getSymbols(all_symbols, src = "yahoo", from = start, to = "2026-05-12", auto.assign = TRUE, warnings = FALSE)
)

# Prices & returns (simple returns, so cumulative charts and VaR are in % terms)
Px_list  <- lapply(tickers, get_adj); names(Px_list) <- tickers
Px_bench <- get_adj(benchmark)

R_list   <- lapply(Px_list, function(px) dailyReturn(px, type = "arithmetic"))
R_bench  <- dailyReturn(Px_bench, type = "arithmetic")

# Merge & align with benchmark
R <- do.call(merge, R_list)
colnames(R) <- tickers
R <- na.omit(R); R_bench <- na.omit(R_bench)
common_idx <- index(R)[index(R) %in% index(R_bench)]
R <- R[common_idx, ]; R_bench <- R_bench[common_idx, ]

# -------------------- Helper (no-Rf market model alpha) --------------------
# Market-model alpha (no risk-free): Ri = a + b*Rm + e; annualized alpha = a * 252
alpha_market_model <- function(asset_ret, bench_ret) {
  df <- na.omit(merge(asset_ret, bench_ret))
  y  <- coredata(df[,1])
  x  <- coredata(df[,2])
  fit <- lm(y ~ x)  # intercept = alpha per period
  as.numeric(coef(fit)[1]) * 252
}

# -------------------- Risk Measures (per asset) --------------------
risk_row <- function(Ra, Rb) {
  vol_ann   <- as.numeric(StdDev.annualized(Ra))
  beta      <- as.numeric(CAPM.beta(Ra, Rb))                 # beta vs market (no Rf)
  alpha_ann <- alpha_market_model(Ra, Rb)                    # market-model alpha (annualized)
  sharpe0   <- as.numeric(SharpeRatio.annualized(Ra, Rf = 0))# 0% Rf
  sortino0  <- as.numeric(SortinoRatio(Ra, MAR = 0))         # 0% MAR
  var_h     <- as.numeric(VaR(Ra, p = pVaR, method = "historical"))
  es_h      <- as.numeric(ES(Ra,  p = pVaR, method = "historical"))  # CVaR
  skew      <- as.numeric(PerformanceAnalytics::skewness(Ra))
  kurt      <- as.numeric(PerformanceAnalytics::kurtosis(Ra))
  maxdd     <- as.numeric(maxDrawdown(Ra))
  dd_dev0   <- as.numeric(DownsideDeviation(Ra, MAR = 0))
  te_ann    <- as.numeric(TrackingError(Ra, Rb, scale = 252))
  ir_ann    <- as.numeric(InformationRatio(Ra, Rb, scale = 252))
  calmar    <- as.numeric(CalmarRatio(Ra))
  
  vals <- c(vol_ann, beta, alpha_ann, var_h, es_h, sharpe0, sortino0,
            skew, kurt, maxdd, dd_dev0, te_ann, ir_ann, calmar)
  nms  <- c("Vol_Ann","Beta","Alpha_Ann",
            paste0("VaR", pVaR*100, "%"),
            paste0("ES",  pVaR*100, "%"),
            "Sharpe_Ann_Rf0","Sortino_MAR0",
            "Skewness","Kurtosis","MaxDrawdown","DownsideDev_MAR0",
            "TrackingErr_Ann","InfoRatio_Ann","Calmar")
  setNames(vals, nms)
}

risk_table <- do.call(rbind, lapply(colnames(R), function(sym) {
  t(risk_row(R[, sym, drop = FALSE], R_bench))
}))
risk_table <- as.data.frame(risk_table, stringsAsFactors = FALSE)
risk_table$Asset <- rownames(risk_table); rownames(risk_table) <- NULL

cat("==== Summary Risk Measures ====\n")
num_cols <- setdiff(names(risk_table), "Asset")
print_table <- cbind(Asset = risk_table$Asset, round(risk_table[, num_cols, drop = FALSE], 4))
print(print_table)

# -------------------- Charts --------------------
# 1) Performance summary (cumulative, drawdown, rolling 12m return)
chart_title <- paste("Performance Summary:", paste(tickers, collapse = ", "))
suppressWarnings(charts.PerformanceSummary(R, main = chart_title))

# 2) Drawdown chart
suppressWarnings(chart.Drawdown(R, legend.loc = "topleft", main = "Drawdowns"))

# 3) Historical VaR per asset (ggplot hist with VaR cutoff)
for (sym in tickers) {
  ret <- as.numeric(R[, sym])
  VaR_cut <- as.numeric(quantile(ret, probs = 1 - pVaR, na.rm = TRUE))  # e.g., 5th pct for 95% VaR
  df <- data.frame(Returns = ret)
  
  p <- ggplot(df, aes(x = Returns)) +
    geom_histogram(bins = 60, color = "black", fill = "skyblue", alpha = 0.6) +
    geom_vline(xintercept = VaR_cut, color = "red", linewidth = 1.2, linetype = "dashed") +
    labs(title = paste0(sym, " - Historical VaR (", pVaR*100, "%)"),
         subtitle = paste0("VaR cutoff = ", round(VaR_cut, 4)),
         x = "Daily Returns", y = "Frequency") +
    theme_minimal(base_size = 14)
  print(p)
}

# 4) Rolling annualized volatility (252d)
roll_vol <- rollapply(R, width = roll_win,
                      FUN = function(x) StdDev.annualized(x), by.column = TRUE, align = "right")
colnames(roll_vol) <- paste0(colnames(R), "_VolAnn")
suppressWarnings(chart.TimeSeries(roll_vol, legend.loc = "topright",
                                  main = "Rolling Annualized Volatility (252d)"))

# 5) Rolling beta vs benchmark (252d)
roll_beta <- xts(matrix(NA_real_, nrow = NROW(R), ncol = NCOL(R)), order.by = index(R))
colnames(roll_beta) <- paste0(colnames(R), "_Beta")
for (i in seq_len(NROW(R))) {
  idx_start <- i - roll_win + 1
  if (idx_start > 0) {
    window_R <- R[idx_start:i, ]
    window_B <- R_bench[idx_start:i, ]
    roll_beta[i, ] <- sapply(colnames(window_R), function(sym) CAPM.beta(window_R[, sym], window_B))
  }
}
suppressWarnings(chart.TimeSeries(roll_beta, legend.loc = "topright",
                                  main = "Rolling Beta (252d) vs Benchmark"))

# 6) Rolling correlation with benchmark (252d)
roll_corr <- do.call(merge, lapply(colnames(R), function(sym) {
  rc <- runCor(R[, sym], R_bench, n = roll_win)
  colnames(rc) <- paste0(sym, "_CorrSPY")
  rc
}))
suppressWarnings(chart.TimeSeries(roll_corr, legend.loc = "topright",
                                  main = "Rolling Correlation (252d) with Benchmark"))

# 7) Return distributions (simple histograms with rugs, base R)
par(mfrow = c(1, length(tickers)))
for (sym in tickers) {
  hist(as.numeric(R[, sym]), breaks = 60, main = paste(sym,"Daily Returns"),
       xlab = "Return")
  rug(as.numeric(R[, sym]))
}
par(mfrow = c(1,1))


