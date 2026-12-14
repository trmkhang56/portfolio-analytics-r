# =============================================================================
# PRIVATE EQUITY ETF PORTFOLIO AND RETURN AUTOCORRELATION
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: simple (discrete) returns, as Return.portfolio and cumprod(1 + r) require.
# Note: PSP and PEX trade daily, so low autocorrelation is expected; stale
# pricing is a bigger issue for private funds than for listed PE ETFs.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PerformanceAnalytics", "ggplot2", "gridExtra", "scales", "xts", "zoo")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

#Private Equity ETFs portfolio


library(quantmod)
library(PerformanceAnalytics)
library(ggplot2)
library(gridExtra)
library(scales)
library(xts)
library(zoo)

# ── Helper: cumulative return + drawdown plots ─────────────────────────────────
plot_port <- function(port_xts, title_str) {
  df <- data.frame(
    date = index(port_xts),
    ret  = as.numeric(port_xts)
  )
  df$cum_ret  <- cumprod(1 + df$ret) - 1
  df$cum_idx  <- cumprod(1 + df$ret)
  df$roll_max <- cummax(df$cum_idx)
  df$drawdown <- df$cum_idx / df$roll_max - 1
  
  p1 <- ggplot(df, aes(x = date, y = cum_ret)) +
    geom_line(color = "steelblue") +
    scale_y_continuous(labels = percent) +
    labs(title = title_str, x = "Date", y = "Cumulative Returns") +
    theme_classic()
  
  p2 <- ggplot(df, aes(x = date, y = drawdown)) +
    geom_area(fill = "tomato", alpha = 0.5) +
    scale_y_continuous(labels = percent) +
    labs(x = "Date", y = "Drawdown", caption = "Data Source: Yahoo Finance") +
    theme_classic()
  
  grid.arrange(p1, p2)
}

# ── Data ───────────────────────────────────────────────────────────────────────
PE.tickers <- c("PSP", "PEX")
# PSP = Invesco Global Listed Private Equity ETF
# PEX = ProShares Global Listed Private Equity ETF

getSymbols(PE.tickers, from = "2014-01-01", periodicity = "daily")
PE.prices <- merge(Ad(PSP), Ad(PEX))
colnames(PE.prices) <- PE.tickers

PE.ret     <- Return.calculate(PE.prices, method = "discrete")[-1]
PE.weights <- rep(1 / ncol(PE.ret), ncol(PE.ret))

PE.Port <- Return.portfolio(PE.ret, weights = PE.weights, rebalance_on = "years")
colnames(PE.Port) <- "Private Equity ETFs"

# ── Output ─────────────────────────────────────────────────────────────────────
plot_port(PE.Port, "Private Equity ETF Portfolio")
table.AnnualizedReturns(PE.Port, Rf = 0.0303 / 252, digits = 2)




# ── Install & Load ─────────────────────────────────────────────────────────────

library(quantmod)
library(PerformanceAnalytics)
library(ggplot2)
library(scales)
library(xts)
library(zoo)

# ── Data ───────────────────────────────────────────────────────────────────────
getSymbols(c("PSP", "PEX", "SPY"), from = "2014-01-01", periodicity = "daily")

PSP.ret <- na.omit(Return.calculate(Ad(PSP), method = "discrete")[-1])
PEX.ret <- na.omit(Return.calculate(Ad(PEX), method = "discrete")[-1])
SPY.ret <- na.omit(Return.calculate(Ad(SPY), method = "discrete")[-1])

# ── Test 1: Autocorrelation (Ljung-Box Test) ───────────────────────────────────
# H0: No autocorrelation (like a liquid market-priced asset)
# If p < 0.05 → significant autocorrelation → stale valuation still present

lb_PSP <- Box.test(PSP.ret, lag = 8, type = "Ljung-Box")
lb_PEX <- Box.test(PEX.ret, lag = 8, type = "Ljung-Box")
lb_SPY <- Box.test(SPY.ret, lag = 8, type = "Ljung-Box")

results_lb <- data.frame(
  Asset       = c("PSP (PE ETF)", "PEX (PE ETF)", "SPY (Benchmark)"),
  LjungBox_stat = round(c(lb_PSP$statistic, lb_PEX$statistic, lb_SPY$statistic), 3),
  p_value     = round(c(lb_PSP$p.value,    lb_PEX$p.value,    lb_SPY$p.value),    4),
  Conclusion  = ifelse(c(lb_PSP$p.value, lb_PEX$p.value, lb_SPY$p.value) < 0.05,
                       "Autocorrelation present (stale)", 
                       "No autocorrelation (liquid)")
)
print(results_lb)

# ── Test 2: Plot ACF for visual comparison ─────────────────────────────────────
par(mfrow = c(1, 3))
acf(PSP.ret, main = "PSP Autocorrelation", lag.max = 20, col = "steelblue")
acf(PEX.ret, main = "PEX Autocorrelation", lag.max = 20, col = "tomato")
acf(SPY.ret, main = "SPY Autocorrelation (Benchmark)", lag.max = 20, col = "darkgreen")
par(mfrow = c(1, 1))

# ── Test 3: First-order autocorrelation coefficient comparison ─────────────────
# True PE funds typically show AR(1) of 0.3-0.6 due to appraisal smoothing
# Market-traded assets should be near 0

ar1 <- data.frame(
  Asset  = c("PSP", "PEX", "SPY"),
  AR1    = round(c(
    cor(as.numeric(PSP.ret[-1]),   as.numeric(PSP.ret[-length(PSP.ret)])),
    cor(as.numeric(PEX.ret[-1]),   as.numeric(PEX.ret[-length(PEX.ret)])),
    cor(as.numeric(SPY.ret[-1]),   as.numeric(SPY.ret[-length(SPY.ret)]))
  ), 4),
  Interpretation = c(
    "AR(1) > 0.1 = stale valuation likely",
    "AR(1) > 0.1 = stale valuation likely",
    "AR(1) near 0 = fully liquid benchmark"
  )
)
print(ar1)

# ── How to interpret results ───────────────────────────────────────────────────
# PSP/PEX AR(1) near SPY    → ETFs solved the appraisal lag
# PSP/PEX AR(1) >> SPY AR(1) → ETFs still carry stale valuation smoothing
# True PE fund AR(1) benchmark: typically 0.30-0.60 per Woodward-Hall (2004)