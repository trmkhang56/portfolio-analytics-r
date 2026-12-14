# =============================================================================
# ACTIVE RETURN AND TRACKING ERROR AT FOUR FREQUENCIES (ROYAL BANK OF CANADA vs SPY)
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# =============================================================================
# Active return = stock log return - SPY log return.
# Tracking error = standard deviation of the active return.
# Royal Bank of Canada trades in New York as RY.
# =============================================================================
library(quantmod)
library(dplyr)
library(PerformanceAnalytics)
library(moments)
library(ggplot2)
library(xts)

start <- "2016-01-01"
end   <- "2025-12-31"

getSymbols("RY", from = start, to = end, src = "yahoo")
getSymbols("SPY", from = start, to = end, src = "yahoo")

rbc <- Ad(RY)
spy <- Ad(SPY)

rbc_ret <- dailyReturn(rbc, type = "log")
spy_ret <- dailyReturn(spy, type = "log")

te_daily <- rbc_ret - spy_ret
avg_te_daily <- mean(te_daily, na.rm = TRUE)
var_te_daily <- var(te_daily, na.rm = TRUE)

rbc_weekly <- apply.weekly(rbc, last) %>% dailyReturn(type = "log")
spy_weekly <- apply.weekly(spy, last) %>% dailyReturn(type = "log")
te_weekly <- rbc_weekly - spy_weekly
avg_te_weekly <- mean(te_weekly, na.rm = TRUE)
var_te_weekly <- var(te_weekly, na.rm = TRUE)

rbc_monthly <- apply.monthly(rbc, last) %>% dailyReturn(type = "log")
spy_monthly <- apply.monthly(spy, last) %>% dailyReturn(type = "log")
te_monthly <- rbc_monthly - spy_monthly
avg_te_monthly <- mean(te_monthly, na.rm = TRUE)
var_te_monthly <- var(te_monthly, na.rm = TRUE)

rbc_annual <- apply.yearly(rbc, last) %>% dailyReturn(type = "log")
spy_annual <- apply.yearly(spy, last) %>% dailyReturn(type = "log")
te_annual <- rbc_annual - spy_annual
avg_te_annual <- mean(te_annual, na.rm = TRUE)
var_te_annual <- var(te_annual, na.rm = TRUE)

# Tracking error (SD of active return) at each frequency
te_table <- data.frame(
  Frequency      = c("Daily", "Weekly", "Monthly", "Annual"),
  Mean_Active    = c(avg_te_daily, avg_te_weekly, avg_te_monthly, avg_te_annual),
  Tracking_Error = sqrt(c(var_te_daily, var_te_weekly, var_te_monthly, var_te_annual))
)
print(te_table)

# Fit a Student-t distribution to daily active returns
library(MASS)
ret_numeric <- as.numeric(na.omit(te_daily))
fit_t <- fitdistr(ret_numeric, "t")
print(fit_t)
hist(ret_numeric,
     breaks = 50,
     freq = FALSE,   # density scale, so the curves below line up
     main = "Distribution of Daily Active Returns (RY - SPY)",
     xlab = "Daily active log return",
     col = "lightblue",
     border = "white")

lines(density(ret_numeric), col = "red", lwd = 2)

mu <- mean(ret_numeric)
sigma <- sd(ret_numeric)

curve(dnorm(x, mean = mu, sd = sigma),
      col = "darkgreen",
      lwd = 2,
      add = TRUE)

te_mean <- mean(te_daily, na.rm = TRUE)
te_sd <- sd(te_daily, na.rm = TRUE)
te_skew <- skewness(te_daily, na.rm = TRUE)
te_kurt <- kurtosis(te_daily, na.rm = TRUE) - 3  # excess kurtosis (Normal = 0)

stats <- list(
  Mean = te_mean,
  SD = te_sd,
  Skewness = te_skew,
  Kurtosis = te_kurt
)

stats


