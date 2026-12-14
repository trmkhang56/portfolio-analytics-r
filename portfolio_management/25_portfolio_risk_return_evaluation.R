# =============================================================================
# RISK AND RETURN EVALUATION OF FOUR IAC HOLDINGS VS S&P 500
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: YouTube tutorial (https://www.youtube.com/watch?v=2EpIdnA0pPo), used in MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: daily risk-free rate and 252-day annualizing to match daily data; weights sum to 100%.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("PerformanceAnalytics", "quantmod", "tidyr", "tidyquant", "dplyr")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(PerformanceAnalytics)
library(quantmod)
library(tidyr)
library(tidyquant)
library(dplyr)

# Four IAC holdings, scaled so their weights add up to 1
stocks  <- c("VB", "TGT", "IVV", "FNSBX")
weights <- c(VB = 0.031785877, TGT = 0.018877899, IVV = 0.055996898, FNSBX = 0.000405069)
weights <- weights / sum(weights)

start_date <- "2024-01-01"
end_date   <- "2024-11-01"

# Benchmark: S&P 500
BM <- tq_get("^GSPC", from = start_date, to = end_date)
BMxts <- xts(BM$adjusted, order.by = BM$date)
bmreturns <- na.omit(Return.calculate(BMxts))
colnames(bmreturns) <- "SP500"

# Holdings
sp <- tq_get(stocks, get = "stock.prices", from = start_date, to = end_date)
SPpivot <- sp %>%
  select(symbol, date, adjusted) %>%
  pivot_wider(names_from = symbol, values_from = adjusted)
stocksxts <- xts(SPpivot[, stocks], order.by = SPpivot$date)   # columns in the same order as weights
stockreturns <- na.omit(Return.calculate(stocksxts, method = "discrete"))

# Portfolio returns (rebalanced monthly) and growth of $1
portreturns      <- Return.portfolio(stockreturns, weights = weights[stocks], rebalance_on = "months")
portwealthindex  <- Return.portfolio(stockreturns, weights = weights[stocks], rebalance_on = "months", wealth.index = TRUE)
bmwealthindex    <- cumprod(1 + bmreturns)

plot(portwealthindex, main = "Portfolio vs S&P 500: Growth of $1")
lines(bmwealthindex, col = "blue")

# Risk-adjusted measures (DAILY data: 252 periods a year)
rf_annual <- 0.05   # ASSUMPTION: 5% annual T-bill rate in 2024
rf_daily  <- rf_annual / 252
sharpe   <- SharpeRatio.annualized(portreturns, Rf = rf_daily, scale = 252)
avg_dd   <- AverageDrawdown(portreturns)
trerror  <- TrackingError(portreturns, bmreturns, scale = 252)
treynor  <- TreynorRatio(portreturns, bmreturns, Rf = rf_daily, scale = 252)
sortino  <- SortinoRatio(portreturns, MAR = 0)
infratio <- InformationRatio(portreturns, bmreturns, scale = 252)

results <- data.frame(
  Measure = c("Sharpe (ann.)", "Average drawdown", "Tracking error (ann.)",
              "Treynor (ann.)", "Sortino (daily, MAR = 0)", "Information ratio (ann.)"),
  Value   = round(c(sharpe, avg_dd, trerror, treynor, sortino, infratio), 4)
)
print(results)
