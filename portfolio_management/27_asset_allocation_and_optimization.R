# =============================================================================
# STRATEGIC VS TACTICAL ALLOCATION, CONSTRAINED OPTIMIZATION, BACKTEST, SIMULATION
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: constraints apply to the optimized portfolio, rolling windows are in
# trading days, and backtest returns are computed from the portfolio weights.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PortfolioAnalytics", "PerformanceAnalytics", "TTR", "timeSeries", "fPortfolio", "caTools", "dplyr", "ggplot2", "fCopulae")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(quantmod)
library(PortfolioAnalytics)





# ---- Tactical Asset Allocation Strategic Asset Allocation ----
# ---------------------------------------------------------------
# Strategic vs Tactical Asset Allocation
# ---------------------------------------------------------------
library(quantmod)
library(PerformanceAnalytics)
library(TTR)

# ---------------------------------------------------------------
# 1. Get Data: Stocks (SPY = S&P500 ETF), Bonds (TLT = Treasury ETF)
# ---------------------------------------------------------------
symbols <- c("SPY", "TLT")
getSymbols(symbols, from = "2015-01-01", to = "2024-01-01")

prices <- na.omit(merge(Ad(SPY), Ad(TLT)))
colnames(prices) <- c("Stocks","Bonds")

returns <- na.omit(Return.calculate(prices))

# ---------------------------------------------------------------
# 2. Strategic Asset Allocation (SAA): Fixed 60/40 Portfolio
# ---------------------------------------------------------------
w_strategic <- c(0.6, 0.4)

ret_SAA <- Return.portfolio(R = returns,
                            weights = w_strategic,
                            rebalance_on = "years")
colnames(ret_SAA) <- "Strategic_60_40"

# ---------------------------------------------------------------
# 3. Tactical Asset Allocation (TAA): Momentum-based Rule
#    Rule: If Stocks > 200-day moving average → 80% stocks
#          Else → 30% stocks
# ---------------------------------------------------------------
stock_ma200 <- SMA(prices$Stocks, 200)

# Generate stock weights based on momentum rule
w_stock <- ifelse(prices$Stocks > stock_ma200, 0.8, 0.3)

# Handle NA periods (first 200 days) with neutral 60/40
w_stock[is.na(w_stock)] <- 0.6

# Bonds weight = 1 - stock weight
weights_tactical <- cbind(w_stock, 1 - w_stock)
colnames(weights_tactical) <- c("Stocks","Bonds")

# Keep only month-end weights so the portfolio really rebalances monthly
# (Return.portfolio rebalances on every date that has a weight row)
weights_tactical <- weights_tactical[endpoints(weights_tactical, on = "months")]

# Verify each row sums to 1
stopifnot(all(abs(rowSums(weights_tactical) - 1) < 1e-8))

# Run tactical portfolio
ret_TAA <- Return.portfolio(R = returns,
                            weights = weights_tactical,
                            rebalance_on = "months")
colnames(ret_TAA) <- "Tactical_Momentum"

# ---------------------------------------------------------------
# 4. Compare SAA vs TAA
# ---------------------------------------------------------------
combined <- na.omit(cbind(ret_SAA, ret_TAA))

# Performance chart
charts.PerformanceSummary(combined,
                          main = "Strategic vs Tactical Asset Allocation",
                          legend.loc = "topleft")

# Table of returns, risk, Sharpe
print(table.AnnualizedReturns(combined))

# ---------------------------------------------------------------
# 5. Plot Tactical Weights Over Time
# ---------------------------------------------------------------
chart.TimeSeries(weights_tactical,
                 main = "Tactical Asset Allocation Weights",
                 legend.loc = "topright",
                 colorset = c("blue","red"))


MyPort <- c('AMZN','MSFT','XOM','JNJ','HD','NKE')
getSymbols(MyPort, from = as.Date('2013/01/01'), to= as.Date('2023/12/31'))
Port1 <- list(AMZN,MSFT,XOM,JNJ,HD,NKE)
names(Port1) <- MyPort
Port1 <- lapply(Port1, '[', i =,j = 6) #Select only Adjusted Close Price
Port1 <- do.call(cbind.data.frame, Port1) #List To Dataframe
names(Port1) <- MyPort #Change Colnames

Port1 <- as.xts(Port1)
Port1_return <- Return.calculate(Port1)
Port1_return <- Port1_return[-1,]
port_spec <- portfolio.spec(MyPort)
port_spec <- add.objective(port_spec, type = 'risk', name = 'StdDev')
port_spec <- add.objective(port_spec, type = 'return', name = 'mean')

# Add a full investment constraint such that the weights sum to 1
port_spec <- add.constraint(portfolio =port_spec, type = "full_investment")


# Add a long only constraint such that the weight of an asset is between 0 and 1
port_spec <- add.constraint(portfolio = port_spec, type = "long_only")
opt <- optimize.portfolio(Port1_return, port_spec, optimize_method = 'random')
extractWeights(opt)


#Diversification
remove(port_spec)
MyPort <- c('AMZN','MSFT','XOM','JNJ','HD','NKE')
getSymbols(MyPort, from = as.Date('2013/01/01'), to= as.Date('2023/12/31'))
Port1 <- list(AMZN,MSFT,XOM,JNJ,HD,NKE)
names(Port1) <- MyPort
Port1 <- lapply(Port1, '[', i =,j = 6) #Select only Adjusted Close Price
Port1 <- do.call(cbind.data.frame, Port1) #List To Dataframe
names(Port1) <- MyPort #Change Colnames
Port1 <- as.xts(Port1)
Port1_return <- Return.calculate(Port1)
Port1_return <- Port1_return[-1,]
port_spec <- portfolio.spec(MyPort)
port_spec <- add.objective(port_spec, type = 'risk', name = 'StdDev')
port_spec <- add.objective(port_spec, type = 'return', name = 'mean')
port_spec <- add.constraint(portfolio = port_spec, type = "long_only")
port_spec <- add.constraint(portfolio = port_spec, type = "full_investment")
pspec <- add.constraint(portfolio=port_spec, type="diversification", div_target=0.7)
opt <- optimize.portfolio(Port1_return, pspec, optimize_method = 'random')   # use the spec WITH the constraint
extractWeights(opt)


#Target Return
remove(port_spec)
port_spec <- portfolio.spec(MyPort)
port_spec <- add.objective(port_spec, type = 'risk', name = 'StdDev')
port_spec <- add.objective(port_spec, type = 'return', name = 'mean')
port_spec <- add.constraint(portfolio = port_spec, type = "long_only")
port_spec <- add.constraint(portfolio = port_spec, type = "full_investment")
# Returns are daily, so a 10% annual target is 0.10 / 252 per day
pspec <- add.constraint(portfolio=port_spec, type="return", return_target=0.10/252)
opt <- optimize.portfolio(Port1_return, pspec, optimize_method = 'random')
extractWeights(opt)


# ---- Portfolio Rebalancing ----
opt_rebal <- optimize.portfolio.rebalancing(R = Port1_return, portfolio = port_spec, optimize_method = "random", trace = TRUE, search_size = 1000, rebalance_on = "quarters", training_period = 504, rolling_window = 504)   # 504 trading days = 2 years
extractObjectiveMeasures(opt)
#head(extractObjectiveMeasures(opt_rebal))
#chart.Weights(opt_rebal)
#print(opt_rebal$R)

# Extract weights over time
all_weights <- extractWeights(opt_rebal)

# Get the weights at the last rebalance date
last_weights <- tail(all_weights, 1)

print("Optimal portfolio weights at the last rebalance date:")
print(last_weights)

barplot(as.numeric(last_weights),
        names.arg = colnames(last_weights),
        main = "Final Optimal Portfolio Weights",
        col = "steelblue", las = 2)

# ---- Maximizing Returns ----
remove(port_spec)
port_spec <- portfolio.spec(MyPort)
port_spec <- add.objective(port_spec, type = 'risk', name = 'StdDev')
port_spec <- add.objective(port_spec, type = 'return', name = 'mean')
port_spec <- add.constraint(portfolio = port_spec, type = "long_only")
portf_maxret <- portfolio.spec(MyPort)
# Add constraints to the portfolio object
portf_maxret <- add.constraint(portfolio = portf_maxret, type = "full_investment")
portf_maxret <- add.constraint(portfolio = portf_maxret, type = "long_only")
# Add objective to the portfolio object
portf_maxret <- add.objective(portfolio = portf_maxret, type="return", name="mean")
opt <- optimize.portfolio(Port1_return, portf_maxret, optimize_method = 'random')
extractWeights(opt)


# ---- Maximizing Quadratic Utility ----


library(timeSeries)
library(fPortfolio)
library(quantmod)
library(caTools)
library(dplyr)
library(PerformanceAnalytics)
library(ggplot2)
library(PortfolioAnalytics)
library(fCopulae)
library(fPortfolio)

# -----------------------------------------------------------
# Quadratic Utility Portfolio Optimization Example
# -----------------------------------------------------------
# Packages
library(quantmod)
library(PerformanceAnalytics)
library(PortfolioAnalytics)

# -----------------------------------------------------------
# 1. Get Data: Adjusted Prices for Selected Stocks
# -----------------------------------------------------------
MyPort <- c('AMZN','MSFT','XOM','JNJ','HD','NKE')

# Download prices
getSymbols(MyPort, from = as.Date('2013/01/01'), to= as.Date('2023/12/31'))

# Collect Adjusted Close prices into a list
Port1 <- list(AMZN, MSFT, XOM, JNJ, HD, NKE)
names(Port1) <- MyPort

# Extract only adjusted close (6th column)
Port1 <- lapply(Port1, function(x) x[,6])

# Convert list to a single data frame
Port1 <- do.call(cbind, Port1)
colnames(Port1) <- MyPort
Port1 <- as.xts(Port1)

# Compute daily returns
Port1_return <- Return.calculate(Port1)
Port1_return <- Port1_return[-1,]

# -----------------------------------------------------------
# 2. Set Up Portfolio Specification
# -----------------------------------------------------------
port_spec <- portfolio.spec(MyPort)

# Constraints:
#  - full investment (weights sum to 1)
#  - long only (no short positions)
port_spec <- add.constraint(port_spec, type = "full_investment")
port_spec <- add.constraint(port_spec, type = "long_only")

# -----------------------------------------------------------
# 3. Add Objectives (Quadratic Utility)
# -----------------------------------------------------------
# Quadratic utility in finance is:
#     U = E[R_p] - (lambda/2) * Var(R_p)
#
# In PortfolioAnalytics, this is implemented by:
#   (a) maximizing expected mean return
#   (b) penalizing variance (risk), with a penalty parameter
#       specified by risk_aversion (lambda).
#
# Here, lambda = 0.25 (moderate risk aversion).
# -----------------------------------------------------------
port_spec <- add.objective(port_spec, type = "return", name = "mean")
port_spec <- add.objective(port_spec, type = "risk", name = "var", risk_aversion = 0.25)

# -----------------------------------------------------------
# 4. Run Optimization
# -----------------------------------------------------------
opt_qu <- optimize.portfolio(R = Port1_return,
                             portfolio = port_spec,
                             optimize_method = "ROI",
                             trace = TRUE)

# -----------------------------------------------------------
# 5. Results
# -----------------------------------------------------------
# Extract and print the optimal weights
print("Optimal Portfolio Weights (Quadratic Utility):")
print(extractWeights(opt_qu))

# Plot weights as a bar chart
chart.Weights(opt_qu, main = "Quadratic Utility Optimal Weights")

# Portfolio summary
print("Portfolio Objective Measures:")
print(extractObjectiveMeasures(opt_qu))


#Backtesting
bt_qu <- optimize.portfolio.rebalancing(
  R = Port1_return,
  portfolio = port_spec,
  optimize_method = "random",
  rebalance_on = "quarters",
  training_period = 756,  # daily data: 756 trading days = 3 years
  rolling_window = 756,   # rolling 3-year training window
  trace = TRUE
)

# -----------------------------------------------------------
# Results
# -----------------------------------------------------------
# Portfolio returns from backtest
# Turn the rebalancing weights into portfolio returns
bt_returns <- Return.portfolio(Port1_return, weights = extractWeights(bt_qu))
head(bt_returns)

# Plot portfolio weights over time
chart.Weights(bt_qu, main = "Quadratic Utility Backtest Weights")

# Performance summary
charts.PerformanceSummary(bt_returns, main = "Quadratic Utility Backtest Performance")

# ---- Simulation ----
getSymbols("SPY", from = '2011-09-08', to = "2024-09-08", auto.assign = TRUE, warnings = FALSE)
daily_mean <- mean(dailyReturn(SPY))
daily_std_dev <- sd(dailyReturn(SPY))
no_of_days <- 120 # Set variable to 120 days
starting_price <- last(SPY$SPY.Close)[[1]] 
set.seed(101)
returns <- 1+rnorm(no_of_days, mean=daily_mean, sd=daily_std_dev) #Generate random variables
prices <- cumprod(c(starting_price, returns)) #Calculate cumulative product
plot(prices, type='l', ylab="Simulated price of SPY", xlab="Days")