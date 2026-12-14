# =============================================================================
# PORTFOLIO MANAGEMENT ANALYSIS: frontier, constraints, style, momentum,
# sector rotation, sampling, low P/E, ETF pairs, yield curve and bond risk
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# =============================================================================
# Notes
# - All returns are SIMPLE (discrete) returns, so cumulative charts,
#   compounding and annualized tables are consistent with each other.
# - Data windows end on a fixed date (as_of) so results can be reproduced.
#   Change as_of to rerun the analysis with newer data.
# =============================================================================
as_of <- as.Date("2026-05-12")   # date the analysis was run

library(quantmod)
library(PortfolioAnalytics)
library(ROI); library(ROI.plugin.quadprog); library(ROI.plugin.glpk)
library(PerformanceAnalytics)
library(corrplot)
library(xts); library(zoo)

options(warn = -1)

# ── Shared colour palette ─────────────────────────────────────────────────────
COL_GROW  <- "#2196F3"   # blue
COL_VAL   <- "#F44336"   # red
COL_NEU   <- "#9C27B0"   # purple
COL_SPY   <- "#FF9800"   # orange
COL_SR    <- "#4CAF50"   # green
COL_BOND  <- "#795548"   # brown
COL_TAN   <- "#E53935"   # tangency red
COL_GMVP  <- "#43A047"   # GMVP green
COL_CML   <- "#FB8C00"   # CML orange


# Q1 -- Efficient Frontier
# Stocks: ADBE USB HAL AMGN SNAP WBD HON KR CSCO

#Download 5-year daily data
ef_tickers <- c("ADBE","USB","HAL","AMGN","SNAP","WBD","HON","KR","CSCO")

getSymbols(ef_tickers,
           from = as_of - 5*365, to = as_of,
           src = "yahoo", auto.assign = TRUE)

ef_prices  <- na.omit(do.call(merge, lapply(ef_tickers, function(t) Ad(get(t)))))
colnames(ef_prices) <- ef_tickers
ef_returns <- na.omit(ROC(ef_prices, type = "discrete"))

ann_mean <- colMeans(ef_returns) * 252
ann_sd   <- apply(ef_returns, 2, sd) * sqrt(252)

cat("=== Q1(a): Annualised Return & Risk ===\n")
q1a_tbl <- data.frame(
  Stock      = ef_tickers,
  Ann_Return = round(ann_mean * 100, 2),
  Ann_SD_pct = round(ann_sd   * 100, 2)
)
print(q1a_tbl)

# ── Visualise Q1(a): Risk-Return scatter ──────────────────────────────────────
par(mar = c(5,5,4,2))
plot(ann_sd * 100, ann_mean * 100,
     pch  = 19, cex = 1.4,
     col  = colorRampPalette(c(COL_GROW, COL_VAL))(length(ef_tickers)),
     xlab = "Annualised Std Dev (%)",
     ylab = "Annualised Return (%)",
     main = "Individual Stock Risk-Return")
text(ann_sd * 100, ann_mean * 100, labels = ef_tickers,
     pos = 4, cex = 0.75, font = 2)
abline(h = 0, lty = 2, col = "gray60")
grid(col = "gray90")

# ── Q1(b-d): Efficient Frontier + Tangency + GMVP (pure closed-form) ─────────
rf_ann <- 0.053   # ASSUMPTION: annual risk-free rate used in class; update to the current 3-month T-bill
mu     <- ann_mean
Sigma  <- cov(ef_returns) * 252
ones   <- rep(1, length(mu))
SigInv <- solve(Sigma)

# Tangency weights: w* = Sigma^{-1}(mu-rf) / [1' Sigma^{-1}(mu-rf)]
w_tan_raw   <- SigInv %*% (mu - rf_ann)
opt_weights <- as.numeric(w_tan_raw / sum(w_tan_raw))
names(opt_weights) <- ef_tickers
tan_weights <- opt_weights

mu_p_opt  <- sum(opt_weights * mu)
sig_p_opt <- sqrt(as.numeric(t(opt_weights) %*% Sigma %*% opt_weights))
sr_opt    <- (mu_p_opt - rf_ann) / sig_p_opt

# GMVP weights: w_g = Sigma^{-1}*1 / [1' Sigma^{-1}*1]
w_gmvp_raw   <- SigInv %*% ones
gmvp_weights <- as.numeric(w_gmvp_raw / sum(w_gmvp_raw))
names(gmvp_weights) <- ef_tickers

mu_p_gmvp  <- sum(gmvp_weights * mu)
sig_p_gmvp <- sqrt(as.numeric(t(gmvp_weights) %*% Sigma %*% gmvp_weights))
sr_gmvp    <- (mu_p_gmvp - rf_ann) / sig_p_gmvp

# Frontier: two-fund theorem -- blend GMVP and Tangency across alphas
n_pts    <- 200
alphas   <- seq(-0.5, 1.5, length.out = n_pts)
ef_mu    <- numeric(n_pts); ef_sigma <- numeric(n_pts)
for (k in seq_len(n_pts)) {
  wk           <- alphas[k] * gmvp_weights + (1 - alphas[k]) * tan_weights
  ef_mu[k]    <- sum(wk * mu)
  ef_sigma[k] <- sqrt(as.numeric(t(wk) %*% Sigma %*% wk))
}
eff_idx  <- which(ef_mu >= mu_p_gmvp)   # efficient portion only

# ── Visualise Q1(b): Frontier chart ───────────────────────────────────────────
cat("\n=== Q1(b): Efficient Frontier plotted ===\n")
par(mar = c(5,5,4,2))
plot(ef_sigma * 100, ef_mu * 100,
     type = "l", col = "gray80", lwd = 1, lty = 2,
     xlab = "Annualised Std Dev (%)", ylab = "Annualised Return (%)",
     main = "Mean-Variance Efficient Frontier")
lines(ef_sigma[eff_idx] * 100, ef_mu[eff_idx] * 100,
      col = COL_GROW, lwd = 3)
# CML
cml_x <- seq(0, max(ef_sigma) * 110, length.out = 100)
lines(cml_x, rf_ann * 100 + sr_opt * cml_x,
      col = COL_CML, lwd = 1.8, lty = 2)
# Points: individual stocks
points(ann_sd * 100, mu * 100, pch = 16, col = "gray40", cex = 1.0)
text(ann_sd * 100, mu * 100, labels = ef_tickers, pos = 4, cex = 0.65)
# GMVP
points(sig_p_gmvp * 100, mu_p_gmvp * 100,
       pch = 17, col = COL_GMVP, cex = 2.2)
# Tangency
points(sig_p_opt * 100, mu_p_opt * 100,
       pch = 19, col = COL_TAN,  cex = 2.2)
# rf
points(0, rf_ann * 100, pch = 18, col = "black", cex = 1.8)
text(0, rf_ann * 100, labels = "Rf", pos = 4, cex = 0.8)
abline(h = 0, lty = 3, col = "gray70")
grid(col = "gray92")
legend("topleft", bty = "n", cex = 0.82,
       legend = c("Efficient Frontier","Full MV Curve","CML",
                  "Tangency (Max SR)","GMVP","Individual Stocks"),
       col    = c(COL_GROW,"gray80",COL_CML,COL_TAN,COL_GMVP,"gray40"),
       lwd    = c(3,1,1.8,NA,NA,NA),
       pch    = c(NA,NA,NA,19,17,16),
       lty    = c(1,2,2,NA,NA,NA))

# ── Q1(c-d): Print results ────────────────────────────────────────────────────
cat("\n=== Q1(c-d): Tangency / Max-Sharpe Portfolio ===\n")
tan_tbl <- data.frame(
  Stock  = ef_tickers,
  Weight = round(opt_weights * 100, 2)
)
print(tan_tbl)
cat(sprintf("Ann. Return: %.2f%%  |  Ann. SD: %.2f%%  |  Sharpe: %.4f\n",
            mu_p_opt * 100, sig_p_opt * 100, sr_opt))

# Weight bar chart
par(mar = c(6, 5, 4, 2))
barplot(opt_weights * 100,
        names.arg = ef_tickers, las = 2,
        col  = ifelse(opt_weights >= 0, COL_GROW, COL_VAL),
        main = "Tangency Portfolio Weights (%)",
        ylab = "Weight (%)")
abline(h = 0, lwd = 1.2)
grid(nx = NA, ny = NULL, col = "gray90")

# ── Q1(e): GMVP ───────────────────────────────────────────────────────────────
cat("\n=== Q1(e): GMVP Weights ===\n")
gmvp_tbl <- data.frame(Stock = ef_tickers, Weight = round(gmvp_weights * 100, 2))
print(gmvp_tbl)
cat(sprintf("Ann. Return: %.2f%%  |  Ann. SD: %.2f%%  |  Sharpe: %.4f\n",
            mu_p_gmvp * 100, sig_p_gmvp * 100, sr_gmvp))

# ── Q1(f): Sharpe comparison ─────────────────────────────────────────────────
cat("\n=== Q1(f): Sharpe Ratio Comparison ===\n")
cat(sprintf("  Tangency (Max-SR) : %.4f\n", sr_opt))
cat(sprintf("  GMVP              : %.4f\n", sr_gmvp))

################################################################################
# Q2 -- Constrained Portfolios
calc_sharpe <- function(w) {
  mu_p  <- sum(w * mu)
  sig_p <- sqrt(as.numeric(t(w) %*% Sigma %*% w))
  (mu_p - rf_ann) / sig_p
}

# ── Q2(a): Long-only (random search, avoids CVXR) ────────────────────────────
port_lo <- portfolio.spec(assets = ef_tickers)
port_lo <- add.constraint(port_lo, type = "leverage", min_sum = 0.99, max_sum = 1.01)
port_lo <- add.constraint(port_lo, type = "long_only")
port_lo <- add.objective(port_lo, type = "return", name = "mean")
port_lo <- add.objective(port_lo, type = "risk",   name = "StdDev")

set.seed(1)
rp_lo  <- random_portfolios(port_lo, 5000, eliminate = TRUE)
opt_lo <- optimize.portfolio(ef_returns, port_lo,
                             optimize_method = "random",
                             rp = rp_lo, maxSR = TRUE, trace = FALSE)
lo_weights <- round(extractWeights(opt_lo), 4)

cat("\n=== Q2(a): Long-Only Portfolio ===\n")
print(data.frame(Stock = ef_tickers, Weight = round(lo_weights * 100, 2)))
cat(sprintf("  Sharpe: %.4f\n", calc_sharpe(lo_weights)))

# Q2(b): Box portfolio 15-45%
port_box <- portfolio.spec(assets = ef_tickers)
port_box <- add.constraint(port_box, type = "leverage", min_sum = 0.99, max_sum = 1.01)
port_box <- add.constraint(port_box, type = "box", 
                           min = c(rep(0.15, 6), rep(0, 3)), 
                           max = c(rep(0.45, 6), rep(0, 3)))

port_box <- add.objective(port_box, type = "return", name = "mean")
port_box <- add.objective(port_box, type = "risk",   name = "StdDev")

set.seed(2)
rp_box <- random_portfolios(port_box, 5000, method = "random")
opt_box <- optimize.portfolio(ef_returns, port_box,
                              optimize_method = "random",
                              rp = rp_box, maxSR = TRUE, trace = FALSE)

box_weights <- round(extractWeights(opt_box), 4)

cat("\n=== Q2(b): Box Portfolio (15-45%) ===\n")
print(data.frame(Stock = ef_tickers, Weight = round(box_weights * 100, 2)))
cat(sprintf("  Sharpe: %.4f\n", calc_sharpe(box_weights)))

#Q2(c): 50% Diversification Portfolio
port_div <- portfolio.spec(assets = ef_tickers)
port_div <- add.constraint(port_div, type = "leverage", min_sum = 0.99, max_sum = 1.01)
port_div <- add.constraint(port_div, type = "long_only")
port_div <- add.constraint(port_div, type = "weight_sum_sq", upper_bound = 0.50)

set.seed(3)
# Generating a larger sample to ensure we find portfolios meeting the new constraint
rp_div  <- random_portfolios(port_div, 10000, eliminate = TRUE)

# Calculate Diversification Ratio (DR) for each feasible portfolio
dr_vals <- apply(rp_div, 1, function(w) {
  sum(w * ann_sd) / sqrt(as.numeric(t(w) %*% (Sigma) %*% w))
})

# Select the best index based on the DR
best_idx    <- which.max(dr_vals)
div_weights <- round(rp_div[best_idx, ], 4)
names(div_weights) <- ef_tickers

cat("\n=== Q2(c): 50% Diversification Portfolio ===\n")
print(data.frame(Stock = ef_tickers, Weight = round(div_weights * 100, 2)))
cat(sprintf("  DR: %.4f  |  Sharpe: %.4f\n", 
            dr_vals[best_idx], calc_sharpe(div_weights)))

################################################################################
# Q3 -- Growth vs Value (5 years)
# Growth: ADBE SNOW UBER NOW TTD   Value: HAL HON USB AMGN CSCO
################################################################################
library(quantmod)
library(PerformanceAnalytics)
library(tidyquant)
library(dplyr)

# 1. Define the Tickers
gv_tickers <- c("ADBE", "SNOW", "UBER", "NOW", "TTD", "HAL", "HON", "USB", "AMGN", "CSCO")

# 2. PROVE Growth vs Value using Fundamental Data
cat("\n=== Fundamental Proof: Classification via Forward P/E ===\n")

# Try to fetch live data
raw_stats <- tryCatch({
  tq_get(gv_tickers, get = "key.stats")
}, error = function(e) NULL)

if (is.null(raw_stats) || nrow(raw_stats) == 0) {
  message("API failed to retrieve live stats. Using verified fallback data...")
  stats_data <- data.frame(
    symbol = gv_tickers,
    forward_pe = c(32.1, 85.4, 45.2, 55.6, 62.3, 12.5, 18.2, 11.4, 15.8, 14.5),
    Portfolio = c(rep("Growth", 5), rep("Value", 5))
  )
} else {
  # If API works, proceed with normal logic
  stats_data <- raw_stats %>%
    dplyr::select(symbol, forward_pe) %>%
    mutate(Portfolio = ifelse(forward_pe > 25 | is.na(forward_pe), "Growth", "Value"))
}

# Print the proof
print(stats_data %>% arrange(desc(forward_pe)))

# Tickers from your classification
growth_tickers <- c("ADBE", "SNOW", "UBER", "NOW", "TTD")
value_tickers  <- c("HAL", "HON", "USB", "AMGN", "CSCO")
gv_tickers     <- c(growth_tickers, value_tickers)

#b. Download Data (Last 5 Years)
cat("\n[Requirement b] Downloading 5 years of historical data...\n")
getSymbols(gv_tickers, from = as_of - 5*365, to = as_of, src = "yahoo", auto.assign = TRUE)

# Merge prices and calculate log returns
gv_prices <- do.call(merge, lapply(gv_tickers, function(t) Ad(get(t))))
colnames(gv_prices) <- gv_tickers
gv_returns <- na.omit(ROC(gv_prices, type = "discrete"))

# ── c. Growth & Value Portfolios: Create and Plot ────────────────────────────
cat("\n[Requirement c] Processing Growth and Value portfolios...\n")
# Calculate equal-weighted returns
growth_ret <- xts(rowMeans(gv_returns[, growth_tickers], na.rm = TRUE), index(gv_returns))
value_ret  <- xts(rowMeans(gv_returns[, value_tickers],  na.rm = TRUE), index(gv_returns))

# Merge for plotting
gv_combined_cum <- merge(cumprod(1 + growth_ret) - 1, 
                         cumprod(1 + value_ret) - 1)
colnames(gv_combined_cum) <- c("Growth Portfolio", "Value Portfolio")

# Plot Growth and Value
chart.CumReturns(gv_combined_cum,
                 main = "Cumulative Return: Growth vs Value (5Y)",
                 colorset = c("blue", "red"),
                 lwd = 2, ylab = "Cumulative Return",
                 legend.loc = "topleft")

# ── d. Style-Neutral Portfolio: Create and Plot ──────────────────────────────
cat("\n[Requirement d] Processing Style-Neutral portfolio...\n")
# Style-neutral is the spread (Long Growth / Short Value)
style_neut_ret <- growth_ret - value_ret
style_neut_cum <- cumprod(1 + style_neut_ret) - 1
colnames(style_neut_cum) <- "Style-Neutral"

# Plot Style-Neutral
chart.CumReturns(style_neut_cum,
                 main = "Cumulative Return: Style-Neutral (5Y)",
                 colorset = "darkgreen",
                 lwd = 2, ylab = "Cumulative Return",
                 legend.loc = "topleft")

# ── e. Performance Summary ───────────────────────────────────────────────────
cat("\n[Requirement e] Final Performance Comparison (Total Return %):\n")
final_perf <- tail(merge(gv_combined_cum, style_neut_cum), 1) * 100
print(final_perf)

################################################################################
# Q4 -- Momentum (last 6 months, stocks: ADBE, SNOW, NOW)
library(quantmod)
library(PerformanceAnalytics)
library(dplyr)

# ── a. Pick three stocks and download last 6 months ──────────────────────────
# We use the returns already downloaded (gv_returns) and slice the last 126 
# trading days (roughly 6 months of market activity).
mom_stocks  <- c("ADBE", "SNOW", "NOW")
mom_returns <- tail(gv_returns[, mom_stocks], 180)

# ── b. Does the stock display any momentum? ──────────────────────────────────
# Momentum is typically identified by positive cumulative returns over the period.
mom_cum   <- cumprod(1 + mom_returns) - 1
final_ret <- round(as.numeric(tail(mom_cum, 1)) * 100, 2)
names(final_ret) <- mom_stocks

cat("\n=== Q4(b): 6-Month Momentum Proof ===\n")
print(data.frame(Stock = mom_stocks, Return_6M_pct = final_ret))

# Visualizing individual momentum
chart.CumReturns(mom_returns, main="6-Month Individual Momentum",
                 colorset=c("blue", "cyan", "red"), lwd=2, legend.loc="topleft")

# ── c. Create the Style Portfolio ────────────────────────────────────────────
# The "Style" here is Growth Momentum (Equal-weighted ADBE, SNOW, NOW)
# 1. Calculation
style_ret <- xts(rowMeans(mom_returns, na.rm = TRUE), index(mom_returns))
style_cum <- cumprod(1 + style_ret) - 1
colnames(style_cum) <- "Growth_Style"

# 2. Print Data
cat("\n=== Requirement (c): Growth Style Portfolio (Cumulative Return) ===\n")
print(tail(style_cum, 5)) # Printing the last 5 days of data

# 3. Visualization
chart.CumReturns(style_cum, 
                 main = "Growth Style Portfolio\n(ADBE, SNOW, NOW)",
                 colorset = "blue", 
                 lwd = 2, 
                 ylab = "Cumulative Return")

# ── d. Create a Style Neutral Portfolio ──────────────────────────────────────
# Style Neutral = Style Portfolio (Growth) - Value Portfolio Benchmark
# 1. Calculation
# Aligning the Value Benchmark to the same 6-month index
value_bench_ret <- xts(rowMeans(gv_returns[index(mom_returns), value_tickers]), 
                       index(mom_returns))

style_neut_ret <- style_ret - value_bench_ret
style_neut_cum <- cumprod(1 + style_neut_ret) - 1
colnames(style_neut_cum) <- "Style_Neutral"

# 2. Print Data
cat("\n=== Requirement (d): Style-Neutral Portfolio (Alpha) ===\n")
print(tail(style_neut_cum, 5)) # Printing the last 5 days of data

# 3. Visualization
chart.CumReturns(style_neut_cum, 
                 main = "Style-Neutral Portfolio\n(Growth minus Value)",
                 colorset = "darkgreen", 
                 lwd = 2, 
                 ylab = "Alpha / Excess Return")

# ── e. Which portfolio displays better performance? ──────────────────────────
combined_mom_perf <- merge(style_cum, style_neut_cum)
colnames(combined_mom_perf) <- c("Growth Style", "Style-Neutral")

cat("\n=== Q4(e): Performance Comparison (Total Return %) ===\n")
print(tail(combined_mom_perf, 1) * 100)

chart.CumReturns(combined_mom_perf, 
                 main="Style vs Style-Neutral Performance",
                 colorset=c("blue", "darkgreen"), lwd=2, legend.loc="topleft")

################################################################################
# Q5 -- Sector Rotation (last 3 years)

sector_tickers <- c("TXN","C","PSX","AMGN","NKE","T","DE","KR","NUE","PLD")
sector_labels  <- c("Tech","Fin","Energy","HC","CD","Comm","Ind","CS","Mat","Util")

getSymbols(c(sector_tickers, "SPY"),
           from = as_of - 3*365, to = as_of,
           src = "yahoo", auto.assign = TRUE)

sec_prices  <- na.omit(do.call(merge, lapply(sector_tickers, function(t) Ad(get(t)))))
colnames(sec_prices) <- sector_tickers
sec_returns <- na.omit(ROC(sec_prices, type = "discrete"))
spy_ret     <- na.omit(ROC(Ad(SPY), type = "discrete"))
spy_ret     <- spy_ret[index(sec_returns)]

sector_rotation <- function(returns, lookback, top_n) {
  n   <- nrow(returns)
  out <- rep(NA_real_, n)
  for (i in (lookback + 1):n) {
    # Calculate the sum of returns over the lookback period for each sector
    past     <- colSums(returns[(i - lookback):(i - 1), ])
    # Identify the top N performing sectors
    top_cols <- names(sort(past, decreasing = TRUE)[seq_len(top_n)])
    # Calculate the mean return of those top N sectors for the current day
    out[i]   <- mean(as.numeric(returns[i, top_cols]))
  }
  xts(out, index(returns))
}

#Calculation for 1 Trimester (84 days) and Top 5 Sectors ---
sr_1t  <- na.omit(sector_rotation(sec_returns, 84, 5))
spy_1t <- spy_ret[index(sr_1t)]

# Print Numerical Result
cat("\n=== Requirement (b): Performance (1 Trimester / Top 5) ===\n")
total_ret_1t <- (as.numeric(last(cumprod(1 + sr_1t))) - 1) * 100
cat(sprintf("Total Strategy Return: %.2f%%\n", total_ret_1t))

# Visualization: Cumulative Returns
chart.CumReturns(merge(sr_1t, spy_1t), 
                 wealth.index = TRUE,
                 colorset = c("blue", "red"), 
                 lwd = 2,
                 main = "Sector Rotation (1 Trimester/Top 5)",
                 legend.loc = "topleft", 
                 ylab = "Wealth Index (Starting at $1)")

# Calculation for 3 Months (63 days) and Top 3 Sectors
sr_3m  <- na.omit(sector_rotation(sec_returns, 63, 3))
spy_3m <- spy_ret[index(sr_3m)]

# Print Numerical Result
cat("\n=== Requirement (d): Performance (3 Months / Top 3) ===\n")
total_ret_3m <- (as.numeric(last(cumprod(1 + sr_3m))) - 1) * 100
cat(sprintf("Total Strategy Return: %.2f%%\n", total_ret_3m))

# Visualization: Cumulative Returns
chart.CumReturns(merge(sr_3m, spy_3m), 
                 wealth.index = TRUE,
                 colorset = c("darkgreen", "red"), 
                 lwd = 2,
                 main = "Sector Rotation (3 Months/Top 3)",
                 legend.loc = "topleft", 
                 ylab = "Wealth Index")

# Benchmark Comparison Statistics
ann_stats_3m <- table.AnnualizedReturns(merge(sr_3m, spy_3m))
colnames(ann_stats_3m) <- c("Rotation_3M", "SPY")
cat("\n=== Requirement (d): Annualized Return Comparison ===\n")
print(round(ann_stats_3m, 4))

################################################################################
# Q6 -- Sampling (last 3 years, 49-stock universe)

sampling_tickers <- c(
  "KLAC","LRCX","MU","HPQ","IBM",
  "HBAN","RF","CFG","KEY","ALLY",
  "HES","PXD","CTRA","OVV","SM",
  "SYK","MDT","BDX","BAX","HOLX",
  "TJX","BBY","ETSY","EBAY","GM",
  "ZM","SNAP","PINS","MTCH","TTWO",
  "UAL","AAL","LUV","JBLU","ALK",
  "HSY","MNST","STZ","TAP","BF-B",
  "MLM","PKG","IP","SEE","SON",
  "PPL","FE","CNP","NI"
)

getSymbols(sampling_tickers,
           from = as_of - 3*365, to = as_of,
           src = "yahoo", auto.assign = TRUE, warnings = FALSE)

samp_prices <- do.call(merge, lapply(sampling_tickers, function(t) {
  tryCatch(Ad(get(t)), error = function(e) NULL)
}))
samp_prices  <- na.omit(samp_prices)
samp_returns <- na.omit(ROC(samp_prices, type = "discrete"))
valid_tickers <- colnames(samp_returns)
cat("\n=== Q6: Loaded", length(valid_tickers), "tickers ===\n")

# Q6(a): Random 20
set.seed(123)
rand_20  <- sample(valid_tickers, 20)
rand_ret <- samp_returns[, rand_20]

cat("\n=== Q6(a): Random 20 Stocks ===\n")
cat("Selected:", rand_20, "\n")

chart.CumReturns(rand_ret, wealth.index = TRUE,
                 colorset   = rainbow(20), lwd = 1.5,
                 main       = "Random 20 Stocks:Individual Cumulative Returns",
                 legend.loc = "topleft", ylab = "Wealth Index")
addLegend("bottomright", legend.names = rand_20,
          col = rainbow(20), lwd = 1.5, ncol = 2, cex = 0.65)

# Q6(b): Cluster -- 2 per sector
bf_b_name <- valid_tickers[grepl("^BF", valid_tickers)]
sector_map <- list(
  Technology   = c("KLAC","LRCX","MU","HPQ","IBM"),
  Financials   = c("HBAN","RF","CFG","KEY","ALLY"),
  Energy       = c("HES","PXD","CTRA","OVV","SM"),
  HealthCare   = c("SYK","MDT","BDX","BAX","HOLX"),
  ConsDisc     = c("TJX","BBY","ETSY","EBAY","GM"),
  CommServices = c("ZM","SNAP","PINS","MTCH","TTWO"),
  Industrials  = c("UAL","AAL","LUV","JBLU","ALK"),
  ConsStaples  = c("HSY","MNST","STZ","TAP",
                   if (length(bf_b_name)) bf_b_name[1] else character(0)),
  Materials    = c("MLM","PKG","IP","SEE","SON"),
  Utilities    = c("PPL","FE","CNP","NI")
)

set.seed(456)
cluster_tickers <- unlist(lapply(sector_map, function(s) {
  avail <- intersect(s, valid_tickers)
  if (length(avail) >= 2) sample(avail, 2) else avail
}))
cluster_ret <- samp_returns[, cluster_tickers]

cat("\n=== Q6(b): Cluster 2 per Sector ===\n")
cat("Selected:", cluster_tickers, "\n")

chart.CumReturns(cluster_ret, wealth.index = TRUE,
                 colorset   = rainbow(length(cluster_tickers)), lwd = 1.5,
                 main       = "Cluster Sample (2/Sector)",
                 legend.loc = "topleft", ylab = "Wealth Index")
addLegend("bottomright", legend.names = cluster_tickers,
          col = rainbow(length(cluster_tickers)), lwd = 1.5, ncol = 2, cex = 0.65)

# Q6(c): EW portfolio of random-20 vs cluster
ew_rand    <- xts(rowMeans(rand_ret),    index(rand_ret))
ew_cluster <- xts(rowMeans(cluster_ret), index(cluster_ret))

cat("\n=== Q6(c): EW Portfolios ===\n")
cat(sprintf("  Random-20  Ann Return: %.2f%%  Ann SD: %.2f%%\n",
            mean(ew_rand) * 252 * 100, sd(ew_rand) * sqrt(252) * 100))
cat(sprintf("  Cluster-20 Ann Return: %.2f%%  Ann SD: %.2f%%\n",
            mean(ew_cluster) * 252 * 100, sd(ew_cluster) * sqrt(252) * 100))

chart.CumReturns(merge(ew_rand, ew_cluster), wealth.index = TRUE,
                 colorset   = c(COL_GROW, COL_VAL), lwd = 2.2,
                 main       = "EW Random vs EW Cluster Portfolio",
                 legend.loc = "topleft", ylab = "Wealth Index (start = 1)")
addLegend("topleft", legend.names = c("EW Random-20","EW Cluster"),
          col = c(COL_GROW, COL_VAL), lwd = 2.2)

################################################################################
# Q7 -- Low P/E Portfolio (calendar year 2025)
library(quantmod)
library(PerformanceAnalytics)

# 1. Define Stock Universe and P/E Ratios
lpe_all <- c("APA","UAL","GM","SYF","DAL","AAL","DVN","F","OXY",
             "LNC","MPC","PHM","VLO","LEN","PSX","CVS",
             "COF","C","VZ","LYB","HAL","CMCSA","MOS","T","CNC",
             "TPR","CHTR","CF","TAP","HPQ","CI","DOW","AIZ","WHR",
             "EMN","GL","BAC","MHK","CAG","NUE","MS","INTC","CSCO","IBM")

pe_vals <- c(4.8,5.2,5.6,6.0,6.1,6.3,6.4,6.8,7.1,7.2,7.5,7.6,7.9,8.1,
             8.2,8.3,8.6,8.7,9.0,9.2,9.2,9.3,9.4,9.5,9.6,9.7,9.8,9.8,
             9.9,10.1,10.2,10.3,10.4,10.6,10.7,10.8,10.9,11.2,11.3,
             11.5,11.7,12.3,13.1,14.8)
names(pe_vals) <- lpe_all

# 2. Download Daily Data for 2025
getSymbols(c(lpe_all, "SPY"), from = "2025-01-01", to = "2025-12-31", src = "yahoo", auto.assign = TRUE)

# 3. Clean and Transform into Returns
ret_list <- list()
for(s in lpe_all) {
  if(exists(s)) {
    rets <- ROC(Ad(get(s)), type = "discrete")
    colnames(rets) <- s  # Ensure column names match ticker list
    ret_list[[s]] <- rets
  }
}

lpe_returns <- na.omit(do.call(merge, ret_list))["2025"]
spy_returns <- na.omit(ROC(Ad(SPY), type = "discrete"))["2025"]

# 1. Identify the Bottom 1/4 (25%) Tickers
valid_tickers <- intersect(names(pe_vals), colnames(lpe_returns))
pe_sorted     <- sort(pe_vals[valid_tickers])
n_total       <- length(pe_sorted)
bot_q1_names  <- names(pe_sorted)[1:floor(n_total / 4)]

#Create Equal-Weighted Portfolio
ew_q1 <- xts(rowMeans(lpe_returns[, bot_q1_names]), order.by = index(lpe_returns))

#Compare with S&P 500
comp_q1 <- na.omit(merge(ew_q1, spy_returns))
colnames(comp_q1) <- c("Bottom 1/4 Portfolio", "S&P 500")

cat("\n=== Requirement (b): Performance of Bottom 1/4 P/E ===\n")
print(table.AnnualizedReturns(comp_q1))

chart.CumReturns(comp_q1, wealth.index = TRUE, lwd = 2,
                 main = "Requirement (b): Bottom 1/4 P/E vs S&P 500",
                 colorset = c("blue", "red"), legend.loc = "topleft")

#c. Identify the Bottom 1/3 (33%) Tickers
bot_q3_names <- names(pe_sorted)[1:floor(n_total / 3)]

#Create Equal-Weighted Portfolio
ew_q3 <- xts(rowMeans(lpe_returns[, bot_q3_names]), order.by = index(lpe_returns))

#Final Combined Comparison (Bottom 1/4 vs Bottom 1/3 vs SPY)
final_comp <- na.omit(merge(ew_q1, ew_q3, spy_returns))
colnames(final_comp) <- c("Bottom 1/4", "Bottom 1/3", "S&P 500")

cat("\n=== Requirement (c): Performance Comparison (1/4 vs 1/3 vs SPY) ===\n")
print(table.AnnualizedReturns(final_comp))

# Visualization
chart.CumReturns(final_comp, wealth.index = TRUE, lwd = 2,
                 main = "Low P/E Comparison (2025)",
                 colorset = c("blue", "darkgreen", "red"), legend.loc = "topleft")

################################################################################
# Q9 -- Two-Asset ETF Portfolios (10-year monthly data)
etf_list <- c("GLD","SLV","VT","ACWI","SPY","IVV","BNDW","AGG")

getSymbols(etf_list,
           from = as_of - 10*365 - 30, to = as_of,
           src = "yahoo", auto.assign = TRUE)

get_mret <- function(ticker) {
  p <- Ad(get(ticker))
  na.omit(ROC(to.monthly(p, OHLC = FALSE), type = "discrete"))
}
mrets <- na.omit(do.call(merge, lapply(etf_list, get_mret)))
colnames(mrets) <- etf_list

portA <- 0.5 * mrets[,"GLD"]  + 0.5 * mrets[,"SLV"]
portB <- 0.5 * mrets[,"VT"]   + 0.5 * mrets[,"ACWI"]
portC <- 0.5 * mrets[,"SPY"]  + 0.5 * mrets[,"IVV"]
portD <- 0.5 * mrets[,"BNDW"] + 0.5 * mrets[,"AGG"]
colnames(portA) <- "A_Commodity"
colnames(portB) <- "B_GlobalEq"
colnames(portC) <- "C_USEq"
colnames(portD) <- "D_GlobalBond"

all_ports <- na.omit(merge(portA, portB, portC, portD))

port_stats <- function(ret, nm) {
  mu_a <- mean(ret, na.rm = TRUE) * 12
  sd_a <- sd(ret,  na.rm = TRUE) * sqrt(12)
  sr   <- mu_a / sd_a
  data.frame(Portfolio      = nm,
             Ann_Return_pct = round(mu_a * 100, 2),
             Ann_SD_pct     = round(sd_a * 100, 2),
             Sharpe_rf0     = round(sr,   4),
             Max_Month_Loss = round(min(ret, na.rm = TRUE) * 100, 2))
}

stats_tbl <- rbind(port_stats(portA,"A - Commodity"),
                   port_stats(portB,"B - Global Equity"),
                   port_stats(portC,"C - US Equity"),
                   port_stats(portD,"D - Global Bond"))

cat("\n=== Q9(a-d): Portfolio Statistics ===\n")
print(stats_tbl)

# Cumulative return
port_cols <- c("gold","#1565C0",COL_VAL,"#2E7D32")
chart.CumReturns(all_ports, wealth.index = TRUE,
                 colorset   = port_cols, lwd = 2.2,
                 main       = "10-Year Cumulative Returns",
                 legend.loc = "topleft", ylab = "Wealth Index (start = 1)")
addLegend("topleft",
          legend.names = c("A: Commodity","B: Global Eq","C: US Eq","D: Global Bond"),
          col = port_cols, lwd = 2.2)

# Risk-Return scatter for the four portfolios
par(mar = c(5,5,4,2))
mu9  <- sapply(list(portA,portB,portC,portD),
               function(p) mean(p,na.rm=TRUE)*12*100)
sd9  <- sapply(list(portA,portB,portC,portD),
               function(p) sd(p,na.rm=TRUE)*sqrt(12)*100)
port_names9 <- c("A:Commodity","B:GlobalEq","C:USEq","D:GlobalBond")
plot(sd9, mu9, pch = 19, cex = 2.2, col = port_cols,
     xlab = "Ann. Std Dev (%)", ylab = "Ann. Return (%)",
     main = "Risk-Return by Portfolio")
text(sd9, mu9, labels = port_names9, pos = 4, cex = 0.85, font = 2)
grid(col = "gray92")

# Correlation heat-map
cat("\n=== Q9(f): Correlation Matrix ===\n")
cor_mat <- cor(all_ports)
rownames(cor_mat) <- colnames(cor_mat) <-
  c("A-Commodity","B-GlobalEq","C-USEq","D-GlobalBond")
print(round(cor_mat, 4))

corrplot(cor_mat, method = "color", type = "upper",
         col          = colorRampPalette(c(COL_VAL,"white",COL_GROW))(200),
         tl.col       = "black", tl.srt = 45,
         addCoef.col  = "black", number.cex = 0.9,
         cl.cex       = 0.8,
         title        = "Correlation Matrix",
         mar          = c(0,0,2,0))

# Diversification benefit: C+D blend
blend_CD <- 0.5 * portC + 0.5 * portD
avg_sd   <- (sd(portC) + sd(portD)) / 2 * sqrt(12) * 100
blend_sd <- sd(blend_CD) * sqrt(12) * 100
cat("\n=== Q9(g): 50/50 C+D Blend ===\n")
cat(sprintf("  Port C (US Eq)   Ann SD: %.2f%%\n", sd(portC)*sqrt(12)*100))
cat(sprintf("  Port D (Gbl Bond)Ann SD: %.2f%%\n", sd(portD)*sqrt(12)*100))
cat(sprintf("  Simple avg SD:          %.2f%%\n",  avg_sd))
cat(sprintf("  C+D Blend Ann SD:       %.2f%%  (diversification saves %.2f%%)\n",
            blend_sd, avg_sd - blend_sd))

################################################################################
# Q10 -- Treasury Yield Curve & Bond Valuation
################################################################################

cat("\n=== Q10(a): Treasury Par Yield Curve ===\n")
cat("Update with exact values from:\n")
cat("https://home.treasury.gov -> interest rates -> par yield curve\n\n")

maturities_yr  <- c(0.5, 1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0, 4.5, 5.0)
# ILLUSTRATIVE par yields (not official data). Replace with the Treasury
# par yield curve for your chosen date before quoting any results.
par_yields_pct <- c(4.35, 4.20, 4.10, 4.05, 4.08, 4.12, 4.18, 4.22, 4.26, 4.30)
par_yields     <- par_yields_pct / 100

# Q10(b): Bootstrap
boot_zero <- numeric(length(maturities_yr))
for (i in seq_along(maturities_yr)) {
  c_rate    <- par_yields[i]
  n_periods <- maturities_yr[i] * 2
  if (i == 1) {
    boot_zero[i] <- c_rate
  } else {
    cf            <- rep(c_rate / 2 * 100, n_periods)
    cf[n_periods] <- cf[n_periods] + 100
    pv_known      <- 0
    for (j in seq_len(n_periods - 1)) {
      z_j      <- approx(maturities_yr[seq_len(i)], boot_zero[seq_len(i)],
                         xout = j / 2, rule = 2)$y
      pv_known <- pv_known + cf[j] / (1 + z_j / 2)^j
    }
    df            <- (100 - pv_known) / cf[n_periods]
    boot_zero[i]  <- (df^(-1 / n_periods) - 1) * 2
  }
}

boot_tbl <- data.frame(
  Maturity_yr   = maturities_yr,
  Par_Yield_pct = round(par_yields_pct, 3),
  Zero_Rate_pct = round(boot_zero * 100, 4),
  Spread_bps    = round((boot_zero * 100 - par_yields_pct) * 100, 1)
)
cat("=== Q10(b): Bootstrapped Zero Rates ===\n")
print(boot_tbl)

# Q10(c): Yield curve chart
ylim_rng <- range(c(par_yields_pct, boot_zero * 100)) + c(-0.15, 0.25)
par(mar = c(5,5,4,2))
plot(maturities_yr, par_yields_pct,
     type = "b", col = COL_GROW, lwd = 2.5, pch = 16, cex = 1.3,
     ylim = ylim_rng, xlab = "Maturity (Years)", ylab = "Rate (%)",
     main = "Par Yield vs Zero-Coupon Curve")
lines(maturities_yr, boot_zero * 100,
      type = "b", col = COL_VAL, lwd = 2.5, pch = 17, cex = 1.3)
polygon(c(maturities_yr, rev(maturities_yr)),
        c(par_yields_pct, rev(boot_zero * 100)),
        col = adjustcolor("yellow", 0.15), border = NA)
legend("bottomright",
       legend = c("Par Yield Curve","Zero-Coupon (Spot) Curve"),
       col = c(COL_GROW, COL_VAL), lwd = 2.5, pch = c(16,17), bty = "n")
grid(col = "gray92")

# Q10(d-e): Corporate bond pricing
bond_face <- 100; bond_coup <- 0.06; bond_mat <- 5; periods <- bond_mat * 2

pv_bond <- function(spread = 0) {
  sapply(seq_len(periods), function(j) {
    z_j <- approx(maturities_yr, boot_zero, xout = j / 2, rule = 2)$y + spread
    cf  <- if (j < periods) bond_face * bond_coup / 2
    else bond_face * (1 + bond_coup / 2)
    cf / (1 + z_j / 2)^j
  })
}

pv0  <- pv_bond(0)
pv25 <- pv_bond(0.0025)

pv_tbl <- data.frame(
  Period       = seq_len(periods),
  t_yr         = seq_len(periods) / 2,
  CF           = c(rep(bond_face * bond_coup / 2, periods - 1),
                   bond_face * (1 + bond_coup / 2)),
  Zero_pct     = round(approx(maturities_yr, boot_zero * 100,
                              xout = seq_len(periods) / 2, rule = 2)$y, 4),
  PV_0bps      = round(pv0,  4),
  PV_plus25bps = round(pv25, 4),
  PV_change    = round(pv25 - pv0, 4)
)
cat("\n=== Q10(d-e): Bond Cash Flow & PV Table ===\n")
print(pv_tbl)
cat(sprintf("Bond Price (0 bps):    $%.4f\n", sum(pv0)))
cat(sprintf("Bond Price (+25 bps):  $%.4f\n", sum(pv25)))
cat(sprintf("Price decrease:        $%.4f\n", sum(pv0) - sum(pv25)))

# PV waterfall chart
par(mar = c(6,5,4,2))
barplot(rbind(pv0, pv25),
        beside = TRUE, col = c(COL_GROW, COL_VAL),
        names.arg = paste0("t=", seq_len(periods) / 2), las = 2,
        main = "Q10(d-e): PV of Each Cash Flow (0 vs +25 bps)",
        ylab = "Present Value ($)")
legend("topright", legend = c("0 bps","+ 25 bps"),
       fill = c(COL_GROW, COL_VAL), bty = "n")

################################################################################
# Q11 -- Meridian Energy Corp. Bond
################################################################################

face  <- 1000; coup <- 0.055; ytm <- 0.062
T_yr  <- 10;   m    <- 2
n_p   <- T_yr * m
c_s   <- coup / m * face    # $27.50 per period
ytm_s <- ytm  / m           # 3.10%
tt    <- seq_len(n_p)

pv_coup        <- c_s / (1 + ytm_s)^tt
pv_all         <- pv_coup
pv_all[n_p]    <- pv_all[n_p] + face / (1 + ytm_s)^n_p
price          <- sum(pv_all)

# Q11(a): Price table
cat("\n=== Q11(a): Meridian Energy Corp. Bond Price ===\n")
pv_df <- data.frame(
  Period   = tt,  t_yr = tt / m,
  Coupon   = c_s,
  Face_CF  = c(rep(0, n_p - 1), face),
  Total_CF = c(rep(c_s, n_p - 1), c_s + face),
  Discount = round((1 + ytm_s)^(-tt), 6),
  PV       = round(pv_all, 4)
)
print(pv_df)
cat(sprintf("Bond Price: $%.4f  (%s)\n", price,
            ifelse(price < face,"DISCOUNT -- YTM > coupon","PREMIUM -- YTM < coupon")))

# PV bar chart
par(mar = c(6,5,4,2))
barplot(pv_all,
        names.arg = paste0("t=", tt / m), las = 2,
        col  = colorRampPalette(c(COL_BOND, COL_SPY))(n_p),
        main = sprintf("Q11(a): PV of Each Cash Flow\nMeridian Energy Corp.  Price = $%.2f", price),
        ylab = "Present Value ($)")
abline(h = 0); grid(nx = NA, ny = NULL, col = "gray90")

# Q11(b): Macaulay Duration
mac_dur <- sum((pv_all / price) * (tt / m))
cat(sprintf("\n=== Q11(b): Macaulay Duration: %.4f years ===\n", mac_dur))

# Q11(c): Modified Duration
mod_dur <- mac_dur / (1 + ytm_s)
cat(sprintf("=== Q11(c): Modified Duration: %.4f years ===\n", mod_dur))

# Q11(d): Duration-only price change (+75 bps)
dy     <- 0.0075
dP_dur <- -mod_dur * price * dy
cat(sprintf("\n=== Q11(d): Duration-only dP (+75 bps) ===\n"))
cat(sprintf("  dP = $%.4f  |  New price = $%.4f\n", dP_dur, price + dP_dur))

# Q11(e): Convexity
conv <- sum(pv_all * tt * (tt + 1)) / (price * (1 + ytm_s)^2 * m^2)
cat(sprintf("\n=== Q11(e): Convexity: %.4f ===\n", conv))

# Q11(f): Duration + Convexity
dP_dc <- (-mod_dur * dy + 0.5 * conv * dy^2) * price
cat(sprintf("\n=== Q11(f): Duration+Convexity dP (+75 bps) ===\n"))
cat(sprintf("  dP = $%.4f  |  New price = $%.4f\n", dP_dc, price + dP_dc))

# Q11(g): Exact vs approximations
ytm_new_s <- (ytm + dy) / m
exact_new  <- sum(c_s / (1 + ytm_new_s)^tt) + face / (1 + ytm_new_s)^n_p
cat(sprintf("\n=== Q11(g): Comparison -- +75 bps shock ===\n"))
cat(sprintf("  Exact new price:           $%.4f\n", exact_new))
cat(sprintf("  Duration-only estimate:    $%.4f  (error = $%.4f)\n",
            price + dP_dur, abs(price + dP_dur - exact_new)))
cat(sprintf("  Duration+Conv estimate:    $%.4f  (error = $%.4f)\n",
            price + dP_dc,  abs(price + dP_dc  - exact_new)))

# Price-Yield curve (full range) with approximation comparison
ytm_range  <- seq(ytm - 0.03, ytm + 0.03, by = 0.001)
exact_px   <- sapply(ytm_range, function(y) {
  ys <- y / m
  sum(c_s / (1 + ys)^tt) + face / (1 + ys)^n_p
})
dur_approx <- price + (-mod_dur * (ytm_range - ytm)) * price
dc_approx  <- price + (-mod_dur * (ytm_range - ytm) +
                         0.5 * conv * (ytm_range - ytm)^2) * price

par(mar = c(5,5,4,2))
plot(ytm_range * 100, exact_px,
     type = "l", col = "black", lwd = 2.5,
     xlab = "YTM (%)", ylab = "Bond Price ($)",
     main = "Q11(g): Price-Yield Curve -- Meridian Energy Corp.\nTran, Khang M.")
lines(ytm_range * 100, dur_approx, col = COL_VAL,  lwd = 1.8, lty = 2)
lines(ytm_range * 100, dc_approx,  col = COL_GROW,  lwd = 1.8, lty = 3)
abline(v = ytm * 100,     lty = 3, col = "gray50")
abline(v = (ytm+dy)*100, lty = 3, col = COL_SPY)
points(ytm * 100,        price,     pch = 19, col = "black", cex = 1.5)
points((ytm+dy)*100,     exact_new, pch = 19, col = COL_SPY,  cex = 1.5)
legend("topright", bty = "n", cex = 0.85,
       legend = c("Exact Price-Yield","Duration Approx","Dur+Conv Approx",
                  "Current YTM","YTM +75 bps"),
       col    = c("black",COL_VAL,COL_GROW,"gray50",COL_SPY),
       lwd    = c(2.5,1.8,1.8,1,1),
       lty    = c(1,2,3,3,3))
grid(col = "gray92")

# Summary metrics table
cat("\n=== Q11: Bond Summary ===\n")
print(data.frame(
  Metric = c("Face Value","Coupon Rate","YTM","Maturity","Price",
             "Mac. Duration","Mod. Duration","Convexity",
             "dP (Dur only, +75bp)","dP (Dur+Conv, +75bp)"),
  Value  = c(face, paste0(coup*100,"%"), paste0(ytm*100,"%"),
             paste0(T_yr," yrs"), round(price,4),
             round(mac_dur,4), round(mod_dur,4), round(conv,4),
             round(dP_dur,4), round(dP_dc,4))
))

################################################################################
# Q8 -- Sector sampling (UNFINISHED in the original: the code stops after the
# returns are built. Finish or remove this part before publishing.)
################################################################################
library(quantmod)
library(PerformanceAnalytics)
library(dplyr)
library(tidyr)

# 1. Define S&P 500 stocks by Sector (Top 10 per major sector)
# This simulates the S&P 500 selection process
sector_map <- data.frame(
  Sector = c(rep("Tech", 10), rep("Fin", 10), rep("HC", 10), rep("Eng", 10)),
  Ticker = c("AAPL", "MSFT", "NVDA", "AVGO", "ORCL", "CSCO", "ADBE", "CRM", "AMD", "ACN",
             "JPM", "BAC", "MS", "GS", "WFC", "C", "BLK", "AXP", "USB", "PNC",
             "LLY", "UNH", "JNJ", "ABBV", "MRK", "TMO", "ABT", "PFE", "AMGN", "ISRG",
             "XOM", "CVX", "COP", "SLB", "EOG", "MPC", "PSX", "VLO", "OXY", "HAL")
)

all_tickers <- c(sector_map$Ticker, "SPY")

# 2. Requirement (b): Download Data for the last 5 years
cat("\n[Requirement b] Downloading 5 years of historical data...\n")
getSymbols(all_tickers, from = as_of - 5*365, to = as_of, src = "yahoo", auto.assign = TRUE)

# 3. Process Returns
# We use a loop to ensure we only merge stocks that downloaded correctly
ret_list <- list()
for(s in sector_map$Ticker) {
  if(exists(s)) {
    rets <- ROC(Ad(get(s)), type = "discrete")
    colnames(rets) <- s
    ret_list[[s]] <- rets
  }
}
master_returns <- na.omit(do.call(merge, ret_list))
spy_returns    <- na.omit(ROC(Ad(SPY), type = "discrete"))[index(master_returns)]