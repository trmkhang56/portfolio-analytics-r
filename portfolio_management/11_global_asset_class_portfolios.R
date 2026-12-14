# =============================================================================
# U.S. EQUITY, GLOBAL EQUITY AND BOND ETF PORTFOLIOS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: Henry Bowers, RPubs (https://rpubs.com/Henry_Bowers/913002), used in MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Assumption: 3.03% annual risk-free rate (from the original tutorial).
# Method: returns are simple (discrete), as Return.portfolio requires.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "fPortfolio", "PerformanceAnalytics", "PortfolioAnalytics", "xts", "zoo", "ggplot2", "gridExtra")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

#Source:https://rpubs.com/Henry_Bowers/913002

library(quantmod)
library(fPortfolio)
library(PerformanceAnalytics)
library(PortfolioAnalytics)
library(xts)
library(zoo)
library(ggplot2)
library(gridExtra)

US.tickers <- c("SPY", "DIA", "QQQ", "MDY", "IJR", "IWC")
#S&P500, Dow Jones, Nasdaq, S&P Midcap index, iShares Core S&P Small-Cap ETF, and iShares Micro-Cap ETF
getSymbols(US.tickers, from = "2014-1-1", periodicity = "daily")
US.prices <- merge(Ad(SPY), Ad(DIA), Ad(QQQ), Ad(MDY), Ad(IJR), Ad(IWC))

colnames(US.prices) <- US.tickers

US.ret <- Return.calculate(US.prices, method = "discrete")[-1]

US.weights <- rep(1 / ncol(US.ret), ncol(US.ret))

US_Equities.Port <- Return.portfolio(US.ret, weights = US.weights, rebalance_on = "years")                         

colnames(US_Equities.Port) <- "U.S. Equities"
p1 <- chart.CumReturns(US_Equities.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(title = "U.S. Equities Portfolio", x = "Date", y = "Cumulative Returns") + 
  scale_y_continuous(labels = scales::percent, breaks = seq(-1,2,0.20))

p2 <- chart.Drawdown(US_Equities.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(x = "Date", y = "Drawdown", caption = "Data Source: Yahoo Finance") + 
  scale_y_continuous(labels = scales::percent)
grid.arrange(p1, p2)

table.AnnualizedReturns(US_Equities.Port, Rf = 0.0303/252, digits = 2)

Global.tickers <- c("ACWI", "BKEM", "SPDW", "VEA", "IEFA")

getSymbols(Global.tickers, from = "2014-1-1", periodicity = "daily")

#iShares MSCI ACWI ETF, BNY Mellon Emerging Markets EquitY ETF, SPDR Portfolio Developed World ex-US ETF, 
#Vanguard Tax Managed Fund FTSE Developed Markets ETF, iShares Core MSCI EAFE ETF

Global.prices <- merge(Ad(ACWI), Ad(BKEM), Ad(SPDW), Ad(VEA), Ad(IEFA))

colnames(Global.prices) <- Global.tickers

Global.ret <- Return.calculate(Global.prices, method = "discrete")[-1]

Global.weights <- rep(1 / ncol(Global.ret), ncol(Global.ret))

Global_Equities.Port <- Return.portfolio(Global.ret, weights = Global.weights, rebalance_on = "years")

colnames(Global_Equities.Port) <- "Global Equities"

p3 <- chart.CumReturns(Global_Equities.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(title = "Global Equities Portfolio", x = "Date", y = "Cumulative Returns") + 
  scale_y_continuous(labels = scales::percent, breaks = seq(-1,2,0.10)) 

p4 <- chart.Drawdown(Global_Equities.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(x = "Date", y = "Drawdown", caption = "Data Source: Yahoo Finance") + 
  scale_y_continuous(labels = scales::percent)

grid.arrange(p3, p4)

table.AnnualizedReturns(Global_Equities.Port, Rf = 0.0303/252, digits = 2)


#Bond Market Performance

Bonds.tickers <- c("TLT", "BND", "TIP", "PHB", "BWX")

#iShares 20+ Year Treasury Bond ETF,Vanguard Total Bond Market Index Fund ETF, iShares TIPS Bond ETF
#Invesco Fundamental High Yield Corp Bd ETF, SPDR Bloomberg International Treasury Bond ETF

getSymbols(Bonds.tickers, from = "2014-1-1", periodicity = "daily")


IntBonds.tickers <- c("JPMB", "FEMB", "IHY", "CBON", "PGHY")

#JPMorgan USD Emerging Markets Sovereign Bond ETF, 	First Trust Emerging Markets Local Currency Bond ETF,
#VanEck International High Yield Bond ETF, VanEck China Bond ETF, Invesco Global ex-US High Yield Corporate Bond ETF

getSymbols(IntBonds.tickers, from = "2014-1-1", periodicity = "daily")


Bonds.prices <- merge(Ad(TLT), Ad(BND), Ad(TIP), Ad(PHB), Ad(BWX))

colnames(Bonds.prices) <- Bonds.tickers

Bonds.ret <- Return.calculate(Bonds.prices, method = "discrete")[-1]

Bonds.weights <- rep(1 / ncol(Bonds.ret), ncol(Bonds.ret))

Bonds.Port <- Return.portfolio(Bonds.ret, weights = Bonds.weights, rebalance_on = "years")

colnames(Bonds.Port) <- "Bonds"

p5 <- chart.CumReturns(Bonds.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(title = "Bonds Portfolio", x = "Date", y = "Cumulative Returns") + 
  scale_y_continuous(labels = scales::percent, breaks = seq(-1,2,0.05))

p6 <- chart.Drawdown(Bonds.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(x = "Date", y = "Drawdown", caption = "Data Source: Yahoo Finance") + 
  scale_y_continuous(labels = scales::percent)

grid.arrange(p5, p6)

#International Bonds

IntBonds.prices <- merge(Ad(JPMB), Ad(FEMB), Ad(IHY), Ad(CBON), Ad(PGHY))


colnames(IntBonds.prices) <- IntBonds.tickers

IntBonds.ret <- Return.calculate(IntBonds.prices, method = "discrete")[-1]

IntBonds.weights <- rep(1 / ncol(IntBonds.ret), ncol(IntBonds.ret))

IntBonds.Port <- Return.portfolio(IntBonds.ret, weights = IntBonds.weights, rebalance_on = "years")

colnames(IntBonds.Port) <- "Int.Bonds"

p7 <- chart.CumReturns(IntBonds.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(title = "International Bonds Portfolio", x = "Date", y = "Cumulative Returns") + 
  scale_y_continuous(labels = scales::percent, breaks = seq(-1,2,0.05))

p8 <- chart.Drawdown(IntBonds.Port, plot.engine = "ggplot2") + theme_classic() + 
  labs(x = "Date", y = "Drawdown", caption = "Data Source: Yahoo Finance") + 
  scale_y_continuous(labels = scales::percent)

grid.arrange(p7, p8)



