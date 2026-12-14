# =============================================================================
# BRINSON ATTRIBUTION: IAC PORTFOLIO, MAY 2024 TO APRIL 2025
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Holdings and weights are the IAC portfolio from the 2024-25 class year.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "tidyverse")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Install and load required packages
if (!require("quantmod")) install.packages("quantmod")
if (!require("tidyverse")) install.packages("tidyverse")
library(quantmod)
library(tidyverse)

# === 1. Define Portfolio Assets and Benchmarks ===

assets <- c("TGT", "IVV", "FNSBX", "COST", "VB", "VFQY", "BIAWX", "XMHQ",
            "VWICX", "IEFA", "ICF", "IGF", "IUSB", "SUSL", "EMXF")

benchmarks <- c("^GSPC", "^GSPC", "^GSPC", "^GSPC", "^RUA", "^RUA", "^RUI", "^SP400",
                "ACWI", "ACWI", "GII", "GII", "IEF", "USSG", "USSG")

# Portfolio Weights
portfolio_weights <- c(0.03179, 0.01888, 0.05600, 0.02001, 0.03179,
                       0.12223, 0.11098, 0.02588, 0.08760, 0.06121,
                       0.03100, 0.03983, 0.09221, 0.26381, 0.02951)
# These weights add up to 1.0227, so rescale them to 1.00
portfolio_weights <- portfolio_weights / sum(portfolio_weights)

# Dates
start_date <- as.Date("2024-05-01")
end_date <- as.Date("2025-04-28")

# === 2. Fetch Asset and Benchmark Prices ===

# Function to get Adjusted Prices
get_adj_close <- function(ticker) {
  tryCatch({
    Ad(getSymbols(ticker, from = start_date, to = end_date, auto.assign = FALSE))
  }, error = function(e) {
    message(paste("Error fetching:", ticker))
    return(NULL)
  })
}

# Pull prices
asset_prices <- lapply(assets, get_adj_close)
benchmark_prices <- lapply(benchmarks, get_adj_close)

# Clean up (remove NULL if any)
valid_idx <- which(!sapply(asset_prices, is.null) & !sapply(benchmark_prices, is.null))
assets <- assets[valid_idx]
benchmarks <- benchmarks[valid_idx]
portfolio_weights <- portfolio_weights[valid_idx]
asset_prices <- asset_prices[valid_idx]
benchmark_prices <- benchmark_prices[valid_idx]

# === 3. Calculate Cumulative Returns ===

asset_returns <- sapply(asset_prices, function(prices) {
  (last(na.omit(prices)) / first(na.omit(prices))) - 1
})

benchmark_returns <- sapply(benchmark_prices, function(prices) {
  (last(na.omit(prices)) / first(na.omit(prices))) - 1
})

# === 4. Assume Benchmark Weights ===

# LIMITATION: no policy weights were given, so each holding's benchmark gets an
# equal weight (1/15). Allocation results depend on this assumption.
benchmark_weights <- rep(1/length(assets), length(assets))

# === 5. Calculate Attribution Effects ===

allocation_effect <- (portfolio_weights - benchmark_weights) * benchmark_returns
selection_effect <- benchmark_weights * (asset_returns - benchmark_returns)
interaction_effect <- (portfolio_weights - benchmark_weights) * (asset_returns - benchmark_returns)
total_effect <- allocation_effect + selection_effect + interaction_effect

# === 6. Summarize Results ===

brinson_attribution <- data.frame(
  Asset = assets,
  Benchmark = benchmarks,
  Portfolio_Weight = portfolio_weights,
  Benchmark_Weight = benchmark_weights,
  Portfolio_Return = round(asset_returns, 5),
  Benchmark_Return = round(benchmark_returns, 5),
  Allocation_Effect = round(allocation_effect, 5),
  Selection_Effect = round(selection_effect, 5),
  Interaction_Effect = round(interaction_effect, 5),
  Total_Effect = round(total_effect, 5)
)

# === 7. Print Attribution Table ===
print(brinson_attribution)

# === 8. Summarize Total Effects ===
summary_effects <- brinson_attribution %>%
  summarise(
    Total_Allocation_Effect = sum(Allocation_Effect),
    Total_Selection_Effect = sum(Selection_Effect),
    Total_Interaction_Effect = sum(Interaction_Effect),
    Total_Effect = sum(Total_Effect)
  )

print(summary_effects)
