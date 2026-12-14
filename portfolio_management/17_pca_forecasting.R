# =============================================================================
# PCA-BASED FORECAST OF AAPL DAILY RETURNS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: PCA is fit on training data only, and the model uses lagged
# components, so the 2023 test is a true out-of-sample forecast.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PerformanceAnalytics")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# ----------------------------------------------------------
# PCA-Based Forecasting of AAPL Returns
# ----------------------------------------------------------

# Install & load packages
library(quantmod)
library(PerformanceAnalytics)

# ----------------------------------------------------------
# 1. Get Data
# ----------------------------------------------------------
symbols <- c("AAPL", "MSFT", "GOOG", "AMZN", "META", "^GSPC")

getSymbols(symbols, from = "2015-01-01", to = "2024-01-01")

# Merge daily log returns
returns <- na.omit(merge(
  dailyReturn(Ad(AAPL), type="log"),
  dailyReturn(Ad(MSFT), type="log"),
  dailyReturn(Ad(GOOG), type="log"),
  dailyReturn(Ad(AMZN), type="log"),
  dailyReturn(Ad(META), type="log"),
  dailyReturn(Ad(GSPC), type="log")
))

colnames(returns) <- c("AAPL","MSFT","GOOG","AMZN","META","SP500")

# ----------------------------------------------------------
# 2. Apply PCA to Predictors (excluding AAPL)
# ----------------------------------------------------------
# keeps all the columns except the first one
predictor_returns <- returns[, -1]  # exclude AAPL

# Fit PCA on the TRAINING period only (2015-2022), then apply it to 2023.
# Fitting on all years would let the model "see" the test data.
pca_model <- prcomp(na.omit(predictor_returns["2015/2022"]), center = TRUE, scale. = TRUE)

# Keep scores (PC1-PC3), align with predictor_returns index
all_scores <- predict(pca_model, newdata = coredata(na.omit(predictor_returns)))[, 1:3]
pc_scores  <- xts(all_scores, order.by = index(na.omit(predictor_returns)))
# Use YESTERDAY's components to forecast TODAY's AAPL return (a true forecast).
# Same-day components would only explain the return after the fact.
pc_scores  <- lag.xts(pc_scores, k = 1)
colnames(pc_scores) <- c("PC1","PC2","PC3")

# Align AAPL with PCs (drop NAs properly)
model_data <- na.omit(merge(AAPL = returns$AAPL, pc_scores))


# ----------------------------------------------------------
# 3. Train-Test Split
# ----------------------------------------------------------
train <- model_data["2015/2022"]
test  <- model_data["2023/"]

# ----------------------------------------------------------
# 4. Regression Model (using PCs to forecast AAPL)
# ----------------------------------------------------------
train_model <- lm(AAPL ~ PC1 + PC2 + PC3, data = train)
summary(train_model)

# Predict on test data
predictions <- predict(train_model, newdata = test)

pred_xts <- xts(predictions, order.by = index(test))

# ----------------------------------------------------------
# 5. Visualization & Evaluation
# ----------------------------------------------------------

# Plot actual vs forecast
plot(test$AAPL, type="l", col="blue", main="AAPL Returns: Actual vs Forecast",
     ylab="Return", xlab="Date")
lines(pred_xts, col="red")
legend("topright", legend=c("Actual","Forecast"), col=c("blue","red"), lty=1)


# Compute error metrics
mse <- mean((test$AAPL - predictions)^2)
rmse <- sqrt(mse)
cat("RMSE of PCA-based forecast:", round(rmse,6), "\n")
# Benchmark: a naive forecast of 0% every day. The model adds value only if
# its RMSE is lower than this.
rmse_naive <- sqrt(mean(test$AAPL^2))
cat("RMSE of naive zero forecast:", round(rmse_naive,6), "\n")
