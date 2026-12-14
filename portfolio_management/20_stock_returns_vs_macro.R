# =============================================================================
# S&P 500 RETURNS VS CAPE, INTEREST RATES AND GDP GROWTH
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Data: data/shiller_bare.xlsx (annual, from Robert Shiller's data).
# Note: about 25 yearly points, so treat the regression as a rough guide.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "dplyr", "ggplot2", "readxl")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Load necessary libraries

library(quantmod)   # For downloading financial data
library(dplyr)
library(ggplot2)
library(readxl)


# Combine data into a single data frame
# Note: Ensure all data is aligned by date


# Annual data (2000 onward): CAPE, long-term rate, GDP growth, S&P 500 return
excel_data <- read_excel("data/shiller_bare.xlsx", sheet = "Sheet1")
excel_data <- excel_data[!is.na(excel_data$`S&P500Ret`), ]   # drop empty rows
print(head(excel_data))
data <- data.frame(
  year = excel_data$Date,
  stock_returns = excel_data$`S&P500Ret`,
  GDP_growth = excel_data$GDPGrowth,
  CAPE = excel_data$CAPE,
  LongIntRate = excel_data$LongIntRate)
# Fit a linear regression model
model <- lm(stock_returns ~ CAPE + LongIntRate + GDP_growth, data = data)

# Summarize the model
summary(model)

# Plot the results
ggplot(data, aes(x = GDP_growth, y = stock_returns)) +
  geom_point() +
  geom_smooth(method = "lm", col = "blue") +
  labs(title = "Stock Returns vs GDP Growth",
       x = "Real GDP Growth (decimal)",
       y = "S&P 500 Return (decimal)")

ggplot(data, aes(x = CAPE, y = stock_returns)) +
  geom_point() +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Stock Returns vs CAPE (Shiller P/E)",
       x = "CAPE",
       y = "S&P 500 Return (decimal)")

ggplot(data, aes(x = LongIntRate, y = stock_returns)) +
  geom_point() +
  geom_smooth(method = "lm", col = "green") +
  labs(title = "Stock Returns vs Long-Term Interest Rate",
       x = "Long-Term Interest Rate (decimal)",
       y = "S&P 500 Return (decimal)")