# =============================================================================
# STOCK CLUSTER SAMPLER AND SCREENER
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: Dr. Subramanian R. Iyer, MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Data: data/snp500list.csv and Yahoo Finance.
# Method: the screen keeps stocks with annualized volatility below 40%.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("tidyverse", "quantmod", "PerformanceAnalytics", "rvest", "xml2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

############################################################
# STOCK CLUSTER SAMPLER AND SCREENER
# Adapted and cleaned version of template_stocks_cluster_sampler_and_screener.R
# Author: Dr. Subramanian R. Iyer
# Date: 2025-10-06
############################################################

# -------------------------------
# Load / Install Required Packages
# -------------------------------

packages <- c("tidyverse", "quantmod", "PerformanceAnalytics", "rvest", "xml2")

installed <- rownames(installed.packages())
for (pkg in packages) {
  if (!pkg %in% installed) install.packages(pkg, dependencies = TRUE)
}

library(tidyverse)
library(quantmod)
library(PerformanceAnalytics)
library(rvest)
library(xml2)



# -------------------------------
# Load S&P 500 Company List
# -------------------------------

companylist <- read.csv("data/snp500list.csv", stringsAsFactors = FALSE)
companylist$GICS.Sector <- as.factor(companylist$GICS.Sector)

# Convert tickers to Yahoo format (Berkshire Hathaway, Brown-Forman)
companylist$Symbol <- gsub(".", "-", companylist$Symbol, fixed = TRUE)  # BRK.B -> BRK-B, BF.B -> BF-B

# -------------------------------
# Plot Sector Distribution
# -------------------------------

ggplot(companylist, aes(x = GICS.Sector)) +
  geom_bar(fill = "steelblue") +
  coord_flip() +
  labs(title = "S&P 500 Sector Distribution",
       x = "Sector", y = "Number of Companies") +
  theme_minimal()

# -------------------------------
# Randomly Sample Stocks by Sector
# -------------------------------

set.seed(123)

total_num_stocks <- nrow(companylist)
number_stocks <- 50
GICS_sectors <- unique(companylist$GICS.Sector)
stocks_sampled_sectors <- data.frame()

for (sector in GICS_sectors) {
  company_sectors <- subset(companylist, GICS.Sector == sector)
  num_sector <- nrow(company_sectors)
  
  idx <- sample(1:num_sector, ceiling(number_stocks * num_sector / total_num_stocks))
  tmp <- company_sectors[idx, ]
  
  stocks_sampled_sectors <- rbind(stocks_sampled_sectors, tmp)
}

print(paste("Sampled", nrow(stocks_sampled_sectors), "stocks across sectors."))

# -------------------------------
# Download Historical Prices
# -------------------------------

stocksEnv <- new.env()
getSymbols(stocks_sampled_sectors$Symbol, env = stocksEnv, from = "2022-01-01", src = "yahoo")

# -------------------------------
# Candle Charts for Sampled Stocks
# -------------------------------

for (stock in stocks_sampled_sectors$Symbol) {
  tryCatch({
    candleChart(stocksEnv[[stock]], name = stock)
  }, error = function(e) {
    message("Skipping chart for ", stock)
  })
}

# -------------------------------
# Screen Stocks by Return and Volatility
# -------------------------------

goodCandidate <- data.frame()

for (stock in stocks_sampled_sectors$Symbol) {
  tryCatch({
    dret <- dailyReturn(Ad(stocksEnv[[stock]]))   # adjusted close
    pret <- Return.cumulative(dret)
    vol <- sd(dret) * sqrt(252)   # annualized volatility
    # Screen: annualized volatility below 40% and cumulative return above 15%
    if (vol < 0.40 && as.numeric(pret) > 0.15) {
      tmp <- data.frame(Symbol = stock, 
                        ann_vol = round(vol, 3), 
                        ret = round(as.numeric(pret), 3))
      goodCandidate <- rbind(goodCandidate, tmp)
    }
  }, error = function(e) {
    message("Error calculating metrics for ", stock)
  })
}

print("Screening complete.")
print(goodCandidate)

# -------------------------------
# Save Results
# -------------------------------

write.csv(goodCandidate, "goodCandidateStocks.csv", row.names = FALSE)
print("Saved good candidate stocks to 'goodCandidateStocks.csv'.")
