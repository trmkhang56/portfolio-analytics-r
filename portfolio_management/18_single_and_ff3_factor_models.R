# =============================================================================
# SINGLE-INDEX AND FAMA-FRENCH 3-FACTOR MODELS
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: Daniel P. Palomar, HKUST MAFS6010R lecture notes (https://palomar.home.ece.ust.hk/MAFS6010R_lectures/Rsession_factor_models.html), used in MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Note: stock log returns are regressed on simple factor returns, as in the source.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("xts", "quantmod")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

library(xts)
library(quantmod)
begin_date <- "2016-01-01"
end_date <- "2023-12-31"
stock_namelist <- c("AAPL", "AMD", "ADI",  "ABBV", "JNJ", "A",  "APD", "AA","CF")
sector_namelist <- c(rep("Information Technology", 3), rep("Health Care", 3), rep("Materials", 3))
data_set <- xts()
for (stock_index in 1:length(stock_namelist))
  data_set <- cbind(data_set, Ad(getSymbols(stock_namelist[stock_index], 
                                            from = begin_date, to = end_date, auto.assign = FALSE)))
colnames(data_set) <- stock_namelist
tclass(data_set) <- "Date"
str(data_set)

SP500_index <- Ad(getSymbols("^GSPC", from = begin_date, to = end_date, auto.assign = FALSE))
colnames(SP500_index) <- "index"

X <- diff(log(data_set), na.pad = FALSE)
N <- ncol(X)        # number of stocks
n_days <- nrow(X)   # number of days (renamed from T, which is R's TRUE)
f <- diff(log(SP500_index), na.pad = FALSE)

str(X)
str(f)

beta <- cov(X,f)/as.numeric(var(f))
alpha <- colMeans(X) - beta*colMeans(f)
sigma2 <- rep(NA, N)
for (i in 1:N) {
  eps_i <- X[, i] - alpha[i] - beta[i]*f
  sigma2[i] <- (1/(n_days-2)) * t(eps_i) %*% eps_i
}
Psi <- diag(sigma2)
Sigma <- as.numeric(var(f)) * beta %*% t(beta) + Psi
print(alpha)
print(beta)

F_ <- cbind(ones = 1, f)
Gamma <- t(X) %*% F_ %*% solve(t(F_) %*% F_)  # better: Gamma <- t(solve(t(F_) %*% F_, t(F_) %*% X))
colnames(Gamma) <- c("alpha", "beta")
alpha <- Gamma[, 1]  # or alpha <- Gamma[, "alpha"]
beta <- Gamma[, 2]   # or beta <- Gamma[, "beta"]
print(Gamma)




#Fama French 3 Factor Model
library(xts)
library(quantmod)
# set begin-end date and stock namelist
begin_date <- "2013-01-01"
end_date <- "2023-12-31"
stock_namelist <- c("AAPL", "AMD", "ADI",  "ABBV", "JNJ", "A",  "APD", "AA","CF")
# download data from YahooFinance
data_set <- xts()
for (stock_index in 1:length(stock_namelist))
   data_set <- cbind(data_set, Ad(getSymbols(stock_namelist[stock_index],
  from = begin_date, to = end_date, auto.assign = FALSE)))
colnames(data_set) <- stock_namelist
tclass(data_set) <- "Date"
# download Fama-French factors from website
url <- "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Research_Data_Factors_daily_CSV.zip"
temp <- tempfile()
download.file(url, temp, method = "libcurl", mode = "wb")
unzip(temp, "F-F_Research_Data_Factors_daily.CSV")

mydata <- read.csv("F-F_Research_Data_Factors_daily.CSV", skip = 4)
mydata <- mydata[grepl("^[0-9]{8}$", trimws(mydata[, 1])), ]  # keep daily rows only (drops footer text)
fama_lib <- xts(x = mydata[, c(2,3,4)], order.by = as.Date(paste(mydata[, 1]), "%Y%m%d"))
str(fama_lib)
X <- diff(log(data_set), na.pad = FALSE)
fama_lib <- fama_lib / 100   # percent -> decimal
# Keep only dates found in BOTH series so rows line up
both <- merge(X, fama_lib, join = "inner")
X_ff <- both[, colnames(X)]
F_ff <- both[, colnames(fama_lib)]

F_ <- cbind(ones = 1, F_ff)
Gamma <- t(solve(t(F_) %*% F_, t(F_) %*% X_ff))
colnames(Gamma) <- c("alpha", "b1", "b2", "b3")
alpha <- Gamma[, 1]
B <- Gamma[, 2:4]
print(Gamma)
