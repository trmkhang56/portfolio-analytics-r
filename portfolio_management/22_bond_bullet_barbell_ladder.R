# =============================================================================
# BULLET, BARBELL AND LADDER BOND PORTFOLIOS: DURATION, CONVEXITY, RATE SHOCK
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Data: data/BondInformation.csv (Price, Coupon, YTM, Maturity, Frequency).
# Note: all bonds are repriced at one average yield, a simplification.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("dplyr", "lubridate", "ggplot2", "reshape2")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# Load necessary libraries
library(dplyr)
library(lubridate)
library(ggplot2)
library(reshape2)

# Load bond data (save Excel as CSV)
bond_data <- read.csv("data/BondInformation.csv")

# Convert Maturity to Date
bond_data$Maturity <- as.Date(bond_data$Maturity, format = "%m/%d/%Y")

# Today's date
today <- as.Date("2026-05-12")   # valuation date (fixed so results repeat)

# Calculate time to maturity in years
bond_data$YearsToMaturity <- as.numeric(difftime(bond_data$Maturity, today, units = "days")) / 365
bond_data <- bond_data[bond_data$YearsToMaturity > 0.25, ]   # drop matured / near-matured bonds

# Function to calculate duration and convexity
calculate_metrics <- function(price, coupon, ytm, maturity_years, freq = 2) {
  periods <- round(maturity_years * freq)
  ytm_per_period <- ytm / freq
  coupon_payment <- coupon / freq * 100
  times <- 1:periods
  cash_flows <- rep(coupon_payment, periods)
  cash_flows[length(cash_flows)] <- cash_flows[length(cash_flows)] + 100
  
  pv_factors <- 1 / (1 + ytm_per_period) ^ times
  pv_cash_flows <- cash_flows * pv_factors
  
  duration <- sum(times * pv_cash_flows) / sum(pv_cash_flows) / freq   # Macaulay duration (years)
  convexity <- sum(pv_cash_flows * times * (times + 1)) / ((1 + ytm_per_period)^2 * sum(pv_cash_flows)) / freq^2
  
  return(c(Duration = duration, Convexity = convexity))
}

# Apply metrics to all bonds
metrics <- mapply(calculate_metrics,
                  price = bond_data$Price,
                  coupon = bond_data$Coupon,
                  ytm = bond_data$YTM,
                  maturity_years = bond_data$YearsToMaturity,
                  freq = bond_data$Frequency)

bond_data$Duration <- metrics["Duration", ]
bond_data$Convexity <- metrics["Convexity", ]

# ---- Portfolio Construction ----

# Bullet: Bonds close to median maturity
median_maturity <- median(bond_data$YearsToMaturity)
bullet <- bond_data %>% filter(abs(YearsToMaturity - median_maturity) < 2)

# Barbell: Bonds with short and long maturities
barbell <- bond_data %>%
  filter(YearsToMaturity < quantile(YearsToMaturity, 0.3) |
           YearsToMaturity > quantile(YearsToMaturity, 0.7))

# Ladder: Equally spaced maturities
ladder <- bond_data %>% arrange(YearsToMaturity)
ladder <- ladder[round(seq(1, nrow(ladder), length.out = 5)), ]

# Function to compute portfolio stats
portfolio_stats <- function(portfolio) {
  weights <- rep(1 / nrow(portfolio), nrow(portfolio))
  duration <- sum(weights * portfolio$Duration)
  convexity <- sum(weights * portfolio$Convexity)
  return(c(Duration = duration, Convexity = convexity))
}

# Portfolio stats
bullet_stats <- portfolio_stats(bullet)
barbell_stats <- portfolio_stats(barbell)
ladder_stats <- portfolio_stats(ladder)

portfolio_results <- data.frame(
  Portfolio = c("Bullet", "Barbell", "Ladder"),
  Duration = c(bullet_stats["Duration"], barbell_stats["Duration"], ladder_stats["Duration"]),
  Convexity = c(bullet_stats["Convexity"], barbell_stats["Convexity"], ladder_stats["Convexity"])
)

print("Portfolio Statistics:")
print(portfolio_results)

# ---- Price vs. Yield Curve ----

# Function to compute bond price at a new YTM
price_bond <- function(coupon, maturity, ytm, freq = 2) {
  periods <- round(maturity * freq)
  ytm_per_period <- ytm / freq
  coupon_payment <- coupon / freq * 100
  times <- 1:periods
  cash_flows <- rep(coupon_payment, periods)
  cash_flows[length(cash_flows)] <- cash_flows[length(cash_flows)] + 100
  pv_factors <- 1 / (1 + ytm_per_period) ^ times
  price <- sum(cash_flows * pv_factors)
  return(price)
}

# Portfolio pricing at various YTMs
portfolio_price <- function(portfolio, new_ytm) {
  prices <- mapply(price_bond,
                   coupon = portfolio$Coupon,
                   maturity = portfolio$YearsToMaturity,
                   ytm = new_ytm,
                   freq = portfolio$Frequency)
  mean(prices)
}

# Yield range for plotting
ytm_range <- seq(0.01, 0.10, by = 0.0025)

# Calculate portfolio prices across YTM range
price_curve <- data.frame(
  YTM = ytm_range,
  Bullet = sapply(ytm_range, function(y) portfolio_price(bullet, y)),
  Barbell = sapply(ytm_range, function(y) portfolio_price(barbell, y)),
  Ladder = sapply(ytm_range, function(y) portfolio_price(ladder, y))
)

# Melt and plot
price_curve_long <- melt(price_curve, id.vars = "YTM")

ggplot(price_curve_long, aes(x = YTM, y = value, color = variable)) +
  geom_line(linewidth = 1.2) +
  labs(
    title = "Price vs Yield Curve for Bond Portfolios",
    x = "Yield to Maturity (YTM)",
    y = "Average Portfolio Price",
    color = "Portfolio"
  ) +
  theme_minimal() +
  theme(text = element_text(size = 14))









# Compute impact of a 50 bps rise in yields (i.e., YTM + 0.005)
shock_up <- 0.005

# Current average YTM (approximate for simplicity)
current_ytm <- mean(bond_data$YTM)

# Reprice each portfolio at shocked yield
price_bullet_before <- portfolio_price(bullet, current_ytm)
price_bullet_after  <- portfolio_price(bullet, current_ytm + shock_up)

price_barbell_before <- portfolio_price(barbell, current_ytm)
price_barbell_after  <- portfolio_price(barbell, current_ytm + shock_up)

price_ladder_before <- portfolio_price(ladder, current_ytm)
price_ladder_after  <- portfolio_price(ladder, current_ytm + shock_up)

# Compute % change in price
price_impact <- data.frame(
  Portfolio = c("Bullet", "Barbell", "Ladder"),
  Price_Before = c(price_bullet_before, price_barbell_before, price_ladder_before),
  Price_After = c(price_bullet_after, price_barbell_after, price_ladder_after)
)

price_impact$Pct_Change <- 100 * (price_impact$Price_After - price_impact$Price_Before) / price_impact$Price_Before

# Print impact
print("Price Impact from +50bps Yield Shock:")
print(price_impact)

# Plot the % price change due to +50bps yield increase
ggplot(price_impact, aes(x = Portfolio, y = Pct_Change, fill = Portfolio)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = sprintf("%.2f%%", Pct_Change)), vjust = -0.5, size = 5) +
  labs(
    title = "Impact of +50 bps Yield Increase on Bond Portfolios",
    x = "Portfolio Type",
    y = "Percentage Change in Price"
  ) +
  theme_minimal() +
  theme(text = element_text(size = 14)) +
  scale_fill_brewer(palette = "Set2", name = "Portfolio")


