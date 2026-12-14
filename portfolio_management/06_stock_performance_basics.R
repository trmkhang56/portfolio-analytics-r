# =============================================================================
# STOCK PRICE CHARTS AND PERFORMANCE STATISTICS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Assumption: 1% annual risk-free rate.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PerformanceAnalytics")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(quantmod)
symbolBasket <- c('AAPL', 'AMZN', 'BRK-B', 'SPY')
getSymbols(symbolBasket , src='yahoo',from = "2018-01-01", to = "2023-12-31")
chartSeries(AMZN$AMZN.Close, type = "line", name = "AMZN Closing Price")
library(PerformanceAnalytics)
ibm <-dailyReturn(Ad(getSymbols("IBM", auto.assign = F, from = "2018-01-01", to = "2023-12-31")))
ibm_month <-monthlyReturn(Ad(getSymbols("IBM", auto.assign = F, from = "2018-01-01", to = "2023-12-31")))
charts.PerformanceSummary(ibm_month)
ge_month <-monthlyReturn(Ad(getSymbols("GE", auto.assign = F, from = "2018-01-01", to = "2023-12-31")))
charts.PerformanceSummary(ge_month)
ibmVsge<-merge(ibm_month, ge_month)
dim(ibmVsge)
colnames(ibmVsge) <- c("IBM", "GE")
# Monthly returns: annualize with 12 periods and a monthly risk-free rate
table.AnnualizedReturns(ibmVsge, scale = 12, Rf = 0.01/12)


# Step 1: Install and load necessary libraries
#install.packages("PerformanceAnalytics")
#install.packages("quantmod")
#library(PerformanceAnalytics)
#library(quantmod)

# Step 2: Download stock data (e.g., AAPL)
getSymbols("AAPL", src = "yahoo", from = "2010-01-01", to = "2023-01-01")

# Step 3: Calculate daily returns
aapl_returns <- dailyReturn(Ad(AAPL))   # adjusted close includes dividends

# Step 4: Summarize performance using PerformanceAnalytics
# Calculate key performance metrics
performance_summary <- table.Stats(aapl_returns)
print(performance_summary)

# Calculate annualized returns
annualized_return <- Return.annualized(aapl_returns)
cat("Annualized Return:", annualized_return, "\n")

# Calculate annualized volatility
annualized_volatility <- StdDev.annualized(aapl_returns)
cat("Annualized Volatility:", annualized_volatility, "\n")

# Calculate Sharpe ratio (assuming risk-free rate = 0)
sharpe_ratio <- SharpeRatio.annualized(aapl_returns, Rf = 0)
cat("Sharpe Ratio:", sharpe_ratio, "\n")

# Calculate maximum drawdown
max_drawdown <- maxDrawdown(aapl_returns)
cat("Maximum Drawdown:", max_drawdown, "\n")

# Step 5: Visualize performance
# Chart of cumulative returns
charts.PerformanceSummary(aapl_returns, main = "AAPL Performance Summary")

# Drawdown chart
chart.Drawdown(aapl_returns, main = "AAPL Drawdowns")

# Rolling annualized volatility
chart.RollingPerformance(aapl_returns, width = 252, FUN = "StdDev.annualized", main = "Rolling Annualized Volatility (AAPL)")