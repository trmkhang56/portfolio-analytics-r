# =============================================================================
# RANDOM SAMPLING OF S&P 500 STOCKS WITH TECHNICAL CHARTS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Data: data/snp500list.csv (S&P 500 constituents) and Yahoo Finance.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("readr", "quantmod", "TTR")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(readr)
library(quantmod)
library(TTR)


# S&P 500 list (columns: Symbol, Security, GICS.Sector, ...) saved in data/
companylist <- read.csv("data/snp500list.csv", stringsAsFactors = FALSE)
# Yahoo uses "-" instead of "." in tickers such as BRK.B
companylist$Symbol <- gsub(".", "-", companylist$Symbol, fixed = TRUE)

head(companylist)
stockSymbols<-companylist["Symbol"]

numberStocks<-nrow(stockSymbols)
set.seed(2026)   # makes the random sample repeatable
idx<-sample(1:numberStocks, 10)
idx
sampledStocks<-stockSymbols[idx,"Symbol"]
sampledStocks

#store data in a new environment
stocksEnv<-new.env()
randomport<-getSymbols(sampledStocks,env = stocksEnv,
           from = "2022-01-01", src = "yahoo")
# Adjusted close prices for the sampled stocks (reuses the download above)
portfolioPrices <- do.call(merge, lapply(randomport, function(s) Ad(stocksEnv[[s]])))
colnames(portfolioPrices) <- randomport


for(stock in randomport){
  chartSeries(stocksEnv[[stock]], theme = "white",name = stock,
              TA = "addVo();addBBands();addRSI(14); 
              addSMA(20, col='red'); addSMA(50, col='blue')")}

selected10 <-companylist[idx, ]

