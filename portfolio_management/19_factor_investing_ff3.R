# =============================================================================
# FAMA-FRENCH 3-FACTOR LOADINGS AND VALUE VS GROWTH PORTFOLIOS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Data: Kenneth French Data Library (daily 3 factors) and Yahoo Finance.
# =============================================================================

# =========================================================
# FACTOR INVESTING CODE
# - No setwd()
# - No tempfile()
# - More robust Ken French download/parsing
# - Safer alignment of returns and factors
# =========================================================

# -------------------------
# 1. Install/load packages
# -------------------------
required_packages <- c("xts", "quantmod", "ggplot2", "reshape2")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    library(pkg, character.only = TRUE)
  }
}

# -------------------------
# 2. Set dates and stocks
# -------------------------
begin_date <- "2013-01-01"
end_date   <- "2023-12-31"

stock_namelist <- c("AAPL", "AMD", "ADI", "ABBV", "JNJ", "A", "APD", "AA", "CF")

# -------------------------
# 3. Download stock prices
# -------------------------
data_list <- list()

for (ticker in stock_namelist) {
  cat("Downloading stock data for:", ticker, "\n")
  
  stock_data <- tryCatch({
    Ad(getSymbols(
      Symbols = ticker,
      from = begin_date,
      to = end_date,
      auto.assign = FALSE,
      src = "yahoo"
    ))
  }, error = function(e) {
    message("Could not download data for ", ticker)
    return(NULL)
  })
  
  if (!is.null(stock_data)) {
    colnames(stock_data) <- ticker
    data_list[[ticker]] <- stock_data
  }
}

if (length(data_list) == 0) {
  stop("No stock price data could be downloaded.")
}

data_set <- do.call(merge, data_list)
data_set <- na.omit(data_set)
tclass(data_set) <- "Date"

# -------------------------
# 4. Download Ken French factors
# -------------------------
ff_folder <- "ff_factors"

if (!dir.exists(ff_folder)) {
  dir.create(ff_folder)
}

zip_path <- file.path(ff_folder, "F-F_Research_Data_Factors_daily_CSV.zip")

ff_url <- paste0(
  "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/",
  "F-F_Research_Data_Factors_daily_CSV.zip"
)

cat("Downloading Fama-French factors...\n")

download_success <- tryCatch({
  download.file(ff_url, destfile = zip_path, mode = "wb")
  TRUE
}, error = function(e) {
  message("Error downloading Ken French data: ", e$message)
  FALSE
})

if (!download_success || !file.exists(zip_path)) {
  stop("Fama-French factor ZIP file could not be downloaded.")
}

# -------------------------
# 5. Unzip factor file
# -------------------------
unzip(zip_path, exdir = ff_folder)

csv_files <- list.files(ff_folder, pattern = "\\.CSV$|\\.csv$", full.names = TRUE)

if (length(csv_files) == 0) {
  stop("No CSV file found after unzipping Ken French data.")
}

ff_csv <- csv_files[1]
cat("Using factor file:", ff_csv, "\n")

# -------------------------
# 6. Read and clean factor file
# -------------------------
ff_lines <- readLines(ff_csv, warn = FALSE)

# Keep only lines that begin with an 8-digit date followed by a comma
daily_lines <- grep("^\\d{8},", ff_lines, value = TRUE)

if (length(daily_lines) == 0) {
  stop("No daily factor rows were found in the Ken French CSV file.")
}

# Build a clean CSV text block
ff_text <- paste(
  c("Date,Mkt_RF,SMB,HML,RF", daily_lines),
  collapse = "\n"
)

ff_data <- read.csv(text = ff_text, stringsAsFactors = FALSE)

# Convert columns
ff_data$Date   <- as.Date(as.character(ff_data$Date), format = "%Y%m%d")
ff_data$Mkt_RF <- as.numeric(ff_data$Mkt_RF) / 100
ff_data$SMB    <- as.numeric(ff_data$SMB) / 100
ff_data$HML    <- as.numeric(ff_data$HML) / 100
ff_data$RF     <- as.numeric(ff_data$RF) / 100

ff_data <- na.omit(ff_data)

fama_lib <- xts(
  ff_data[, c("Mkt_RF", "SMB", "HML", "RF")],
  order.by = ff_data$Date
)

# -------------------------
# 7. Compute stock log returns
# -------------------------
X <- diff(log(data_set), na.pad = FALSE)
X <- na.omit(X)

# -------------------------
# 8. Align factors and returns safely
# -------------------------
merged_data <- merge(
  X,
  fama_lib[, c("Mkt_RF", "SMB", "HML", "RF")],
  join = "inner"
)

if (nrow(merged_data) == 0) {
  stop("No overlapping dates between stock returns and Fama-French factors.")
}

X_aligned  <- merged_data[, colnames(X)]
F_aligned  <- merged_data[, c("Mkt_RF", "SMB", "HML")]
RF_aligned <- merged_data[, "RF"]

# Excess returns = stock return - risk-free rate
X_excess <- sweep(X_aligned, 1, coredata(RF_aligned[, 1]), FUN = "-")
X_excess <- xts(X_excess, order.by = index(X_aligned))
colnames(X_excess) <- colnames(X_aligned)

# -------------------------
# 9. Estimate factor model
# -------------------------
F_matrix <- coredata(F_aligned)
X_matrix <- coredata(X_excess)

F_ <- cbind(Intercept = 1, F_matrix)

Gamma <- t(solve(t(F_) %*% F_) %*% t(F_) %*% X_matrix)

colnames(Gamma) <- c("alpha", "MKT", "SMB", "HML")
rownames(Gamma) <- colnames(X_excess)

cat("\nEstimated factor loadings:\n")
print(round(Gamma, 4))

# -------------------------
# 10. Create data frame of loadings
# -------------------------
Gamma_df <- data.frame(
  Stock = rownames(Gamma),
  Alpha = Gamma[, "alpha"],
  MKT   = Gamma[, "MKT"],
  SMB   = Gamma[, "SMB"],
  HML   = Gamma[, "HML"],
  row.names = NULL
)

print(Gamma_df)

# -------------------------
# 11. Plot factor betas
# -------------------------
Gamma_melt <- reshape2::melt(Gamma_df, id.vars = "Stock")

ggplot(Gamma_melt[Gamma_melt$variable != "Alpha", ],
       aes(x = Stock, y = value, fill = variable)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Factor Loadings by Stock",
    x = "Stock",
    y = "Factor Beta"
  ) +
  theme_minimal()

# -------------------------
# 12. Sort by HML loading
# -------------------------
Gamma_df <- Gamma_df[order(Gamma_df$HML, decreasing = TRUE), ]

high_value <- head(Gamma_df$Stock, 3)
low_value  <- tail(Gamma_df$Stock, 3)

cat("\nHigh HML (value tilt):", paste(high_value, collapse = ", "), "\n")
cat("Low HML (growth tilt):", paste(low_value, collapse = ", "), "\n")

# -------------------------
# 13. Build equal-weighted portfolios
# -------------------------
# Use SIMPLE returns for portfolios: cumprod(1 + r) only works with simple returns
R_simple  <- exp(X_aligned) - 1
high_port <- xts(
  rowMeans(R_simple[, high_value], na.rm = TRUE),
  order.by = index(X_aligned)
)

low_port <- xts(
  rowMeans(R_simple[, low_value], na.rm = TRUE),
  order.by = index(X_aligned)
)

# -------------------------
# 14. Plot portfolio performance
# -------------------------
plot(cumprod(1 + high_port),
     type = "l",
     col = "blue",
     lwd = 2,
     main = "High vs Low HML Portfolio Performance",
     ylab = "Cumulative Return",
     xlab = "Date")

lines(cumprod(1 + low_port), col = "red", lwd = 2)

legend("topleft",
       legend = c("High HML (Value)", "Low HML (Growth)"),
       col = c("blue", "red"),
       lwd = 2)

# -------------------------
# 15. Synthetic factor-mimicking portfolio
# -------------------------
replicate_return <- as.numeric(
  F_matrix %*% colMeans(Gamma[, c("MKT", "SMB", "HML")])
)

plot(cumprod(1 + replicate_return),
     type = "l",
     col = "darkgreen",
     lwd = 2,
     main = "Factor-Replicated Excess Return (average betas x daily factors)",
     ylab = "Growth of $1 (excess of T-bill)",
     xlab = "Time")