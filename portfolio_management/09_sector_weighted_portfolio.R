# =============================================================================
# EQUAL-SECTOR-WEIGHT PORTFOLIO FROM THE S&P 500 LIST
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Note: stocks are picked A to Z within each sector, not by size or quality.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("dplyr", "readr", "quantmod", "PerformanceAnalytics", "tidyr", "ggplot2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# === Load Required Libraries ===
library(dplyr)
library(readr)
library(quantmod)
library(PerformanceAnalytics)
library(tidyr)
library(ggplot2)

# === 1. Load S&P 500 List ===
df <- read_csv("data/snp500list.csv")  # needs 'Symbol' and 'GICS Sector' columns
df$Symbol <- gsub(".", "-", df$Symbol, fixed = TRUE)  # Yahoo format (BRK-B)


# === 2. Select 5 Stocks per Sector (first 5 by ticker, A to Z) ===
top_5_per_sector <- df %>%
  group_by(`GICS Sector`) %>%
  arrange(Symbol, .by_group = TRUE) %>%
  slice_head(n = 5) %>%
  ungroup()

# === 3. Each sector gets the same weight; each stock is 20% of its sector ===
assign_weights <- function(group) {
  group$Weight <- rep(1 / nrow(group), nrow(group))  # equal weight within sector
  return(group)
}

weighted_portfolio <- top_5_per_sector %>%
  group_by(`GICS Sector`) %>%
  group_modify(~ assign_weights(.x)) %>%
  ungroup()

# === 4. Normalize Weights Across All Stocks ===
total_weighted_portfolio <- weighted_portfolio %>%
  group_by(Symbol) %>%
  summarise(Weight = sum(Weight)) %>%
  mutate(Weight = Weight / sum(Weight))  # Ensure total weight sums to 1

# === 5. Download Price Data ===
symbols <- total_weighted_portfolio$Symbol
start_date <- as.Date("2020-01-01")
end_date <- as.Date("2026-05-12")   # fixed end date so results can be repeated

get_prices <- function(ticker) {
  tryCatch({
    Ad(getSymbols(ticker, from = start_date, to = end_date, auto.assign = FALSE))
  }, error = function(e) {
    message(paste("Failed to load:", ticker))
    return(NULL)
  })
}

prices_list <- lapply(symbols, get_prices)
names(prices_list) <- symbols
valid_prices <- prices_list[!sapply(prices_list, is.null)]

# Log missing tickers
missing_tickers <- setdiff(symbols, names(valid_prices))
if (length(missing_tickers) > 0) {
  cat("Missing tickers (not downloaded):", paste(missing_tickers, collapse = ", "), "\n")
}

# === 6. Merge and Clean Prices ===
price_data <- do.call(merge, valid_prices)
price_data <- na.locf(price_data)      # Fill missing values forward
price_data <- na.omit(price_data)      # Drop rows with NAs at the beginning

# === 7. Calculate Daily Returns ===
returns <- na.omit(Return.calculate(price_data))

# === 8. Align Weights with Available Tickers ===
# Strip '.Adjusted' suffix from column names
cleaned_names <- gsub("\\.Adjusted", "", colnames(returns))
colnames(returns) <- cleaned_names

# Filter weights to match available return data
valid_symbols <- colnames(returns)
final_weights <- total_weighted_portfolio %>%
  filter(Symbol %in% valid_symbols) %>%
  arrange(match(Symbol, valid_symbols))

# Re-normalize weights to sum to 1
final_weights <- final_weights %>%
  mutate(Weight = Weight / sum(Weight))

# === 9. Create Weighted Portfolio Returns ===
portfolio_returns <- Return.portfolio(R = returns, weights = final_weights$Weight, rebalance_on = "months")

# === 10. Plot and Print Summary ===
charts.PerformanceSummary(portfolio_returns, main = "Sector-Weighted S&P 500 Subset Portfolio")

cat("Final Weights:\n")
print(final_weights)
