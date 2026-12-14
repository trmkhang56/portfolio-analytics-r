# =============================================================================
# JAMES-STEIN SHRINKAGE ESTIMATOR FOR EXPECTED RETURNS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: James-Stein shrinkage toward the grand mean (formula in the function below).
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "MASS")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Load necessary libraries
library(quantmod)
library(MASS)

# Function to compute James-Stein estimator
james_stein <- function(returns) {
  # Compute sample mean returns
  mean_returns <- colMeans(returns, na.rm = TRUE)
  
  # Compute variance and number of stocks
  p <- ncol(returns)
  n <- nrow(returns)
  sample_var <- apply(returns, 2, var, na.rm = TRUE)
  
  # James-Stein shrinkage factor (shrink toward the grand mean):
  #   c = 1 - (p - 3) * s2 / sum((mean_i - grand_mean)^2),  s2 = avg variance of a mean
  # (p - 3 is used because the grand mean is itself estimated; needs p >= 4)
  grand_mean <- mean(mean_returns)
  s2 <- mean(sample_var / n)
  shrinkage_factor <- 1 - ((p - 3) * s2) / sum((mean_returns - grand_mean)^2)
  shrinkage_factor <- max(0, shrinkage_factor)  # Ensure non-negative shrinkage
  
  # Compute James-Stein estimates
  js_estimates <- grand_mean + shrinkage_factor * (mean_returns - grand_mean)
  
  return(js_estimates)
}

# Download stock data
symbols <- c("AAPL", "MSFT", "GOOG", "AMZN", "JNJ", "XOM", "JPM", "KO")  # p >= 4 needed
getSymbols(symbols, from = "2020-01-01", to = "2024-01-01")

# Compute daily returns
stock_returns <- do.call(cbind, lapply(symbols, function(sym) {
  dailyReturn(Ad(get(sym)))
}))

# Remove NAs
stock_returns <- na.omit(stock_returns)

# Apply James-Stein estimator
js_estimates <- james_stein(stock_returns)

# Print results
print("Sample Mean Returns:")
print(colMeans(stock_returns, na.rm = TRUE))
print("James-Stein Estimates:")
print(js_estimates)

# Compute sample standard deviations of returns
sample_std_devs <- apply(stock_returns, 2, sd, na.rm = TRUE)

# Compute standard deviations after James-Stein estimation
# Since James-Stein shrinks the mean estimates but does not modify the dispersion of data, 
# the standard deviation remains the same as the sample standard deviation.
js_std_devs <- sample_std_devs 

# Print results
print("Sample Standard Deviations of Mean Returns:")
print(sample_std_devs / sqrt(nrow(stock_returns)))  # Standard errors of sample means

print("Standard Deviations after James-Stein Estimation:")
print(js_std_devs / sqrt(nrow(stock_returns)))  # Standard errors remain same

