# =============================================================================
# VARIANCE, CORRELATION AND PCA: AAPL VS S&P 500
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# With only two series, PC1 is the shared market move and PC2 is AAPL's own move.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PerformanceAnalytics")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Install necessary packages (if not installed)
library(quantmod)
library(PerformanceAnalytics)

# Define stock and benchmark symbols
stock_symbol <- "AAPL"
benchmark_symbol <- "^GSPC"  # S&P 500 Index (Yahoo Finance symbol)

# Set time period for data extraction
start_date <- "2020-01-01"
end_date <- "2024-01-01"

# Fetch stock and benchmark data
getSymbols(c(stock_symbol, benchmark_symbol), from = start_date, to = end_date)

# The S&P 500 symbol gets stored as "GSPC" (without the ^), so we adjust for that
benchmark_adjusted <- "GSPC"

# Compute daily log returns
stock_returns <- dailyReturn(Ad(get(stock_symbol)), type = "log")
benchmark_returns <- dailyReturn(Ad(get(benchmark_adjusted)), type = "log")

# Merge returns into a single data frame
returns_data <- na.omit(merge(stock_returns, benchmark_returns))
colnames(returns_data) <- c("AAPL", "SP500")

# Print head of returns data to verify correctness
print(head(returns_data))

# ---------------------------------
# 1. TOTAL VARIATION OF ASSET RETURNS
# ---------------------------------
# Compute variance of AAPL and SP500
var_aapl <- var(returns_data$AAPL)
var_sp500 <- var(returns_data$SP500)

# Compute covariance and correlation between AAPL and SP500
cov_aapl_sp500 <- cov(returns_data$AAPL, returns_data$SP500)
cor_aapl_sp500 <- cor(returns_data$AAPL, returns_data$SP500)

# Print Total Variation Results
print("Total Variation (Variance) of Asset Returns:")
print(paste("Variance of AAPL:", round(var_aapl, 6)))
print(paste("Variance of S&P 500:", round(var_sp500, 6)))
print(paste("Covariance between AAPL and S&P 500:", round(cov_aapl_sp500, 6)))
print(paste("Correlation between AAPL and S&P 500:", round(cor_aapl_sp500, 6)))

# ---------------------------------
# 2. PRINCIPAL COMPONENTS MODEL (PCM)
# ---------------------------------
# Apply PCA to stock and benchmark returns
pca_model <- prcomp(returns_data, center = TRUE, scale. = TRUE)

# Get PCA summary
pca_summary <- summary(pca_model)

# Print PCA variance explained
print("Principal Components Model (PCM) Summary:")
print(pca_summary)

# Print first principal component (PC1) loadings
print("Principal Component 1 Loadings:")
print(pca_model$rotation[, 1])

# ---------------------------------
# Visualization
# ---------------------------------
# Plot PCA Variance Explained (Scree Plot)
plot(pca_model, type = "lines", main = "PCA Scree Plot")

# Plot AAPL vs. SP500 returns to visualize relationship
plot(returns_data$SP500, returns_data$AAPL, main = "AAPL vs S&P 500",
     xlab = "S&P 500 Returns", ylab = "AAPL Returns", pch = 20, col = "blue")
abline(lm(AAPL ~ SP500, data = returns_data), col = "red", lwd = 2)
