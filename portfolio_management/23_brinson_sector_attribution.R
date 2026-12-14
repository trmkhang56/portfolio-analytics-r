# =============================================================================
# SECTOR-LEVEL BRINSON ATTRIBUTION WITH DOWNLOADED PRICES
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Note: portfolio and benchmark hold the same 21 securities with different
# weights, so all active return comes from weighting decisions.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "dplyr", "tidyr", "writexl", "lubridate")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

##############################################
# Security-level Brinson with real prices
# - Downloads securities from Yahoo
# - Computes returns
# - Performs Brinson at sector level
##############################################

# Install if needed:

library(quantmod)
library(dplyr)
library(tidyr)
library(writexl)
library(lubridate)

##############################################
# 1. Define portfolio & benchmark structure
##############################################

# Metadata: asset class, sector, ticker, portfolio weights, benchmark weights
securities <- tribble(
  ~AssetClass, ~Sector,       ~Ticker, ~w_p,     ~w_b,
  # ---- Equities ----
  "Equity",    "Tech",        "AAPL",  0.041667, 0.08,
  "Equity",    "Tech",        "MSFT",  0.041667, 0.07,
  "Equity",    "Tech",        "NVDA",  0.041667, 0.05,
  
  "Equity",    "Financials",  "JPM",   0.041667, 0.05,
  "Equity",    "Financials",  "BAC",   0.041667, 0.05,
  "Equity",    "Financials",  "GS",    0.041667, 0.05,
  
  "Equity",    "Healthcare",  "JNJ",   0.041667, 0.06,
  "Equity",    "Healthcare",  "UNH",   0.041667, 0.05,
  "Equity",    "Healthcare",  "PFE",   0.041667, 0.04,
  
  "Equity",    "Industrials", "CAT",   0.041667, 0.04,
  "Equity",    "Industrials", "HON",   0.041667, 0.03,
  "Equity",    "Industrials", "RTX",   0.041667, 0.03,
  
  # ---- Bonds ----
  "Bond",      "Govt",        "SHY",   0.041667, 0.05,
  "Bond",      "Govt",        "IEF",   0.041667, 0.07,
  "Bond",      "Govt",        "TLT",   0.041667, 0.08,
  
  "Bond",      "Corp IG",     "LQD",   0.0625,   0.06,
  "Bond",      "Corp IG",     "VCIT",  0.0625,   0.04,
  
  "Bond",      "High Yield",  "HYG",   0.0625,   0.03,
  "Bond",      "High Yield",  "JNK",   0.0625,   0.02,
  
  "Bond",      "Muni",        "MUB",   0.0625,   0.03,
  "Bond",      "Muni",        "VTEB",  0.0625,   0.02
)

# (Optional but clean): ensure weights sum to 1 by normalizing
securities <- securities %>%
  mutate(
    w_p = w_p / sum(w_p),
    w_b = w_b / sum(w_b)
  )

##############################################
# 2. Download prices and compute security returns
##############################################

# Choose evaluation period (change as needed)
end_date   <- as.Date("2026-05-12")   # fixed end date so results repeat
start_date <- end_date - 365  # last 1 year

tickers <- unique(securities$Ticker)

# Helper: download Adjusted Close for one ticker
get_adj <- function(tkr) {
  Ad(getSymbols(tkr, src = "yahoo",
                from = start_date, to = end_date,
                auto.assign = FALSE))
}

# Download all, merge into one xts
prices_list <- lapply(tickers, get_adj)
prices_xts  <- do.call(merge, prices_list)
colnames(prices_xts) <- tickers

# Drop any rows with all NAs (in case of missing history)
prices_xts <- prices_xts[complete.cases(prices_xts), ]

# 1-period simple returns: last / first - 1
first_prices <- as.numeric(first(prices_xts))
last_prices  <- as.numeric(last(prices_xts))

sec_returns <- (last_prices / first_prices) - 1
names(sec_returns) <- colnames(prices_xts)

returns_df <- tibble(
  Ticker = names(sec_returns),
  r_sec  = as.numeric(sec_returns)
)

##############################################
# 3. Join returns back to security metadata
##############################################

securities_ret <- securities %>%
  left_join(returns_df, by = "Ticker")

# Quick sanity check
# sum(securities_ret$w_p); sum(securities_ret$w_b)
# head(securities_ret)

##############################################
# 4. Portfolio & benchmark total returns (check)
##############################################

port_total_return  <- sum(securities_ret$w_p * securities_ret$r_sec)
bench_total_return <- sum(securities_ret$w_b * securities_ret$r_sec)
active_p_minus_b   <- port_total_return - bench_total_return

cat("Portfolio total return:   ", round(port_total_return, 4), "\n")
cat("Benchmark total return:   ", round(bench_total_return, 4), "\n")
cat("Active return (P - B):    ", round(active_p_minus_b, 4), "\n\n")

##############################################
# 5. Aggregate to sector level & compute Brinson
##############################################
# Brinson needs sector-level:
#   w_p_sector, w_b_sector, r_p_sector, r_b_sector

sector_level <- securities_ret %>%
  group_by(Sector) %>%
  summarise(
    w_p_sector = sum(w_p),
    w_b_sector = sum(w_b),
    # Portfolio sector return = weighted avg of security returns
    r_p_sector = sum(w_p * r_sec) / w_p_sector,
    # Benchmark sector return = weighted avg using benchmark weights
    r_b_sector = sum(w_b * r_sec) / w_b_sector,
    .groups = "drop"
  )

# Brinson (BHB) at sector level
sector_brinson <- sector_level %>%
  mutate(
    # Brinson-Hood-Beebower allocation: (w_p - w_b) x benchmark sector return
    alloc_effect = (w_p_sector - w_b_sector) * r_b_sector,
    sel_effect   =  w_b_sector              * (r_p_sector - r_b_sector),
    inter_effect = (w_p_sector - w_b_sector) * (r_p_sector - r_b_sector)
  )

# Totals
total_alloc <- sum(sector_brinson$alloc_effect)
total_sel   <- sum(sector_brinson$sel_effect)
total_inter <- sum(sector_brinson$inter_effect)
total_active_brinson <- total_alloc + total_sel + total_inter

cat("Brinson allocation effect: ", round(total_alloc, 4), "\n")
cat("Brinson selection effect:  ", round(total_sel, 4), "\n")
cat("Brinson interaction effect:", round(total_inter, 4), "\n")
cat("Active (Brinson sum):      ", round(total_active_brinson, 4), "\n")

##############################################
# 6. Prepare tables for Excel export
##############################################

# Security-level table (for teaching/demo)
security_table <- securities_ret %>%
  select(AssetClass, Sector, Ticker,
         w_p, w_b, r_sec)

# Sector-level Brinson table
sector_table <- sector_brinson %>%
  select(Sector,
         w_p_sector, w_b_sector,
         r_p_sector, r_b_sector,
         alloc_effect, sel_effect, inter_effect)

# Summary row
summary_table <- tibble(
  Metric = c("Portfolio total return",
             "Benchmark total return",
             "Active (P - B)",
             "Total allocation effect",
             "Total selection effect",
             "Total interaction effect",
             "Active (Brinson sum)"),
  Value  = c(port_total_return,
             bench_total_return,
             active_p_minus_b,
             total_alloc,
             total_sel,
             total_inter,
             total_active_brinson)
)

##############################################
# 7. Write to Excel (multi-sheet workbook)
##############################################

output_list <- list(
  "Securities" = security_table,
  "Sector_Brinson" = sector_table,
  "Summary" = summary_table
)

write_xlsx(output_list, "Brinson_Downloaded_Securities.xlsx")
cat("\nExcel file written to: Brinson_Downloaded_Securities.xlsx\n")
