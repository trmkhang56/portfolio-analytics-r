# =============================================================================
# LOW P/E PORTFOLIO VS S&P 500
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Data: data/CompanieswithLowPERatiosforMar2025_1.xlsx (screen as of March 2025).
# Method: the test window starts after the screen date, so there is no look-ahead bias.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("tidyverse", "readxl", "quantmod", "PerformanceAnalytics", "xts")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Load required libraries
library(tidyverse)
library(readxl)
library(quantmod)
library(PerformanceAnalytics)
library(xts)

# Set working directory

# Read Excel file
pe_data <- read_excel("data/CompanieswithLowPERatiosforMar2025_1.xlsx", sheet = "Data")

# Clean and prepare the data
pe_data_clean <- pe_data %>%
  select(Name, Ticker, `PE Ratio`) %>%
  filter(!is.na(`PE Ratio`)) %>%
  arrange(`PE Ratio`)

# Select bottom 1/3 of companies by P/E ratio
n_companies <- nrow(pe_data_clean)
bottom_third <- floor(n_companies / 3)
low_pe_tickers <- pe_data_clean %>%
  slice_head(n = bottom_third) %>%
  pull(Ticker)

# The P/E screen is from March 2025, so test the portfolio AFTER that date.
# (Testing on 2024 would use information that was not known in 2024.)
start_date <- "2025-04-01"
end_date <- "2026-03-31"

# Function to download stock data with error handling
get_stock_data <- function(ticker) {
  tryCatch({
    data <- getSymbols(ticker, from = start_date, to = end_date, auto.assign = FALSE)
    # Keep only adjusted close prices
    Ad(data)
  }, error = function(e) {
    message(paste("Could not download data for", ticker))
    return(NULL)
  })
}

# Download data for all low P/E stocks
stock_prices <- lapply(low_pe_tickers, get_stock_data)
names(stock_prices) <- low_pe_tickers

# Remove NULL values (stocks with no data)
stock_prices <- stock_prices[!sapply(stock_prices, is.null)]

# Keep only stocks with (almost) full data over the test year
# First, get the expected number of weekdays in the test year
expected_days <- length(seq(as.Date(start_date), as.Date(end_date), by = "day")) - 
  length(which(weekdays(seq(as.Date(start_date), as.Date(end_date), by = "day")) %in% c("Saturday", "Sunday")))

# Filter stocks with complete data
complete_data <- sapply(stock_prices, function(x) nrow(x) >= expected_days * 0.95) # Allow for 5% missing days
final_stocks <- stock_prices[complete_data]

# Combine all stocks into one xts object
portfolio_prices <- do.call(merge, final_stocks)
colnames(portfolio_prices) <- names(final_stocks)

# Calculate daily returns
portfolio_returns <- na.omit(Return.calculate(portfolio_prices))

# Create equally weighted portfolio
weights <- rep(1/ncol(portfolio_returns), ncol(portfolio_returns))
portfolio_returns_ew <- Return.portfolio(portfolio_returns, weights = weights, rebalance_on = "months")

# Download benchmark data (S&P 500)
getSymbols("^GSPC", from = start_date, to = end_date)
benchmark_prices <- Ad(GSPC)
benchmark_returns <- na.omit(Return.calculate(benchmark_prices))
colnames(benchmark_returns) <- "S&P 500"

# Combine portfolio and benchmark returns
all_returns <- merge(portfolio_returns_ew, benchmark_returns)
colnames(all_returns) <- c("Low P/E Portfolio", "S&P 500")

# Performance comparison
performance_table <- table.AnnualizedReturns(all_returns)
max_drawdown <- maxDrawdown(all_returns)   # one number per series

# Plot cumulative returns
chart.CumReturns(all_returns, 
                 main = "Low P/E Portfolio vs S&P 500 (Apr 2025 - Mar 2026)",
                 legend.loc = "topleft",
                 colorset = c("blue", "red"),
                 wealth.index = TRUE)

# Print results
print("Annualized Returns:")
print(performance_table)

print("Maximum Drawdowns:")
print(max_drawdown)

# Summary statistics
print("Summary Statistics:")
print(table.Stats(all_returns))