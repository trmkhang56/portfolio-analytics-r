# =============================================================================
# DISTRIBUTION OF DAILY STOCK RETURNS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "ggplot2", "dplyr")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Load required libraries
library(quantmod)
library(ggplot2)
library(dplyr)

# Define stock symbol and time period
stock_symbol <- "AAPL"  # Change to any stock symbol
start_date <- "2020-01-01"
end_date <- as.Date("2026-05-12")   # fixed end date

# Get stock data
getSymbols(stock_symbol, from = start_date, to = end_date, src = "yahoo", auto.assign = TRUE)

# Extract adjusted closing prices (dividends and splits included)
stock_prices <- Ad(get(stock_symbol))

# Compute daily log returns
stock_returns <- dailyReturn(stock_prices, type = "log")

# Convert to data frame and explicitly name the column
returns_df <- data.frame(Date = index(stock_returns), Returns = coredata(stock_returns))

# Print structure to verify the dataframe
str(returns_df)
head(returns_df)

# Plot probability distribution (histogram + density curve)
ggplot(returns_df, aes(x = daily.returns)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "blue", alpha = 0.5) +
  geom_density(color = "red", linewidth = 1) +
  labs(title = paste("Probability Distribution of", stock_symbol, "Returns"),
       x = "Log Returns",
       y = "Density") +
  theme_minimal()

