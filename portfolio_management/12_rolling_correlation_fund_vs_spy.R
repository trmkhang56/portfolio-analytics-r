# =============================================================================
# 30-DAY ROLLING CORRELATION: FIDELITY GLOBAL FUND (FSGGX) VS SPY
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: uses adjusted prices, so fund payouts do not show up as price drops.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "fPortfolio", "PortfolioAnalytics", "PerformanceAnalytics")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)


library(quantmod)
library(fPortfolio)
library(PortfolioAnalytics)
library(PerformanceAnalytics)


tickers <- c("FSGGX", "SPY")

#Calculate Returns: Daily
portfolioPrices <- NULL
for (Ticker in tickers)
portfolioPrices <- cbind(portfolioPrices, Ad(getSymbols(Ticker, from="2014-01-01", to="2026-05-12", auto.assign=FALSE)))

#Delete all dates with no prices
portfolioPrices <- portfolioPrices[apply(portfolioPrices,1,function(x) all(!is.na(x))),]
#Rename Columns
colnames(portfolioPrices) <- tickers

#Calculate Returns: Daily RoC
portfolioReturns <- na.omit(ROC(portfolioPrices, type="discrete"))
print(head(portfolioReturns))
correlation <- rollapply(portfolioReturns, width = 30, function(x) cor(x[,1], x[,2]), by.column = FALSE )
plot(correlation, main = "FSGGX vs SPY: 30-Day Rolling Correlation", ylab = "Correlation")
