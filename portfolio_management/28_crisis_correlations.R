# =============================================================================
# ROLLING CORRELATIONS IN CRISES: STOCKS, BONDS, PRIVATE EQUITY ETFS, COMMODITIES
# Khang Tran | MGMT 479/579 Portfolio Management, University of New Mexico
# Source: MGMT 479/579 class materials, University of New Mexico
# Used with the instructor's permission. Adapted and documented by Khang Tran.
# Method: simple (discrete) returns, as Return.portfolio and cumprod(1 + r) require.
# =============================================================================

# Install any missing packages, then load them
pkgs <- c("quantmod", "PerformanceAnalytics", "ggplot2", "scales", "xts", "zoo", "gridExtra")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

# ── Install & Load ─────────────────────────────────────────────────────────────

library(quantmod)
library(PerformanceAnalytics)
library(ggplot2)
library(scales)
library(xts)
library(zoo)
library(gridExtra)

# ── Data ───────────────────────────────────────────────────────────────────────
US.tickers    <- c("SPY", "DIA", "QQQ", "MDY", "IJR", "IWC")
Bonds.tickers <- c("TLT", "BND", "TIP", "PHB", "BWX")
PE.tickers    <- c("PSP", "PEX")
Comm.tickers  <- c("DJP", "GSG", "PDBC")
# DJP  = iPath Bloomberg Commodity Index
# GSG  = iShares S&P GSCI Commodity ETF
# PDBC = Invesco Optimum Yield Diversified Commodity ETF

getSymbols(c(US.tickers, Bonds.tickers, PE.tickers, Comm.tickers),
           from = "2014-01-01", periodicity = "daily")

# ── Build portfolios ───────────────────────────────────────────────────────────
make_port <- function(prices_xts, name) {
  r <- Return.calculate(prices_xts, method = "discrete")[-1]
  w <- rep(1 / ncol(r), ncol(r))
  p <- Return.portfolio(r, weights = w, rebalance_on = "years")
  colnames(p) <- name
  p
}

US.Port   <- make_port(merge(Ad(SPY),Ad(DIA),Ad(QQQ),Ad(MDY),Ad(IJR),Ad(IWC)), "US.Equities")
Bond.Port <- make_port(merge(Ad(TLT),Ad(BND),Ad(TIP),Ad(PHB),Ad(BWX)),          "Bonds")
PE.Port   <- make_port(merge(Ad(PSP),Ad(PEX)),                                  "PE.ETFs")
Comm.Port <- make_port(merge(Ad(DJP),Ad(GSG),Ad(PDBC)),                         "Commodities")

# ── Merge all portfolios ───────────────────────────────────────────────────────
all.ports <- merge(US.Port, Bond.Port, PE.Port, Comm.Port, join = "inner")
all.ports <- na.omit(all.ports)

# ── Crisis period shading helper ───────────────────────────────────────────────
crisis_bands <- data.frame(
  xmin  = as.Date(c("2020-02-01", "2022-01-01")),
  xmax  = as.Date(c("2020-06-01", "2022-12-31")),
  label = c("COVID Crash", "2022 Rate Hike"),
  color = c("steelblue",  "orange")
)

add_crisis_bands <- function(p) {
  p +
    annotate("rect",
             xmin  = crisis_bands$xmin[1], xmax = crisis_bands$xmax[1],
             ymin  = -Inf, ymax = Inf, alpha = 0.10, fill = "steelblue") +
    annotate("rect",
             xmin  = crisis_bands$xmin[2], xmax = crisis_bands$xmax[2],
             ymin  = -Inf, ymax = Inf, alpha = 0.12, fill = "orange") +
    annotate("text", x = as.Date("2020-04-01"), y =  0.92,
             label = "COVID\nCrash",     size = 3, color = "steelblue4") +
    annotate("text", x = as.Date("2022-07-01"), y =  0.92,
             label = "2022 Rate\nHike",  size = 3, color = "darkorange")
}

# ── Plot 1: Rolling 60-day correlation - US Equities vs. Bonds ─────────────────
# KEY TEST: In 2022 both fell together → correlation flipped positive
# This breaks the classic 60/40 diversification assumption

roll_cor <- function(port1, port2, width = 60) {
  combined <- merge(port1, port2, join = "inner")
  rc <- rollapply(combined,
                  width     = width,
                  FUN       = function(x) cor(x[, 1], x[, 2]),
                  by.column = FALSE,
                  align     = "right")
  data.frame(date = index(rc), correlation = as.numeric(rc))
}

df_eq_bond <- roll_cor(US.Port, Bond.Port)
df_eq_pe   <- roll_cor(US.Port, PE.Port)
df_eq_comm <- roll_cor(US.Port, Comm.Port)

p1 <- add_crisis_bands(
  ggplot(df_eq_bond, aes(x = date, y = correlation)) +
    geom_line(color = "steelblue", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(title    = "US Equities vs. Bonds",
         subtitle = "Positive correlation = stocks and bonds moved together",
         x = NULL, y = "Rolling 60-Day Correlation") +
    theme_classic()
)

p2 <- add_crisis_bands(
  ggplot(df_eq_pe, aes(x = date, y = correlation)) +
    geom_line(color = "darkgreen", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(title    = "US Equities vs. PE ETFs",
         subtitle = "Did PE ETFs diversify during 2022?",
         x = NULL, y = "Rolling 60-Day Correlation") +
    theme_classic()
)

p3 <- add_crisis_bands(
  ggplot(df_eq_comm, aes(x = date, y = correlation)) +
    geom_line(color = "tomato", linewidth = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(title    = "US Equities vs. Commodities",
         subtitle = "Negative correlation = commodities moved against stocks",
         x = "Date", y = "Rolling 60-Day Correlation") +
    theme_classic()
)

grid.arrange(p1, p2, p3, ncol = 1,
             top = "Rolling Correlations: Crisis Regimes vs. Normal Periods")

# ── Plot 2: Cumulative returns during 2022 only ────────────────────────────────
# Isolate 2022 to show divergence in asset behavior clearly

crisis_2022 <- window(all.ports,
                      start = as.Date("2022-01-01"),
                      end   = as.Date("2022-12-31"))

cum_2022 <- as.data.frame(
  do.call(merge, lapply(1:ncol(crisis_2022), function(i) {
    cumprod(1 + crisis_2022[, i]) - 1
  }))
)
colnames(cum_2022) <- colnames(crisis_2022)
cum_2022$date      <- index(crisis_2022)

cum_long <- reshape(cum_2022,
                    varying   = colnames(crisis_2022),
                    v.names   = "cum_ret",
                    timevar   = "Asset",
                    times     = colnames(crisis_2022),
                    direction = "long")

ggplot(cum_long, aes(x = date, y = cum_ret, color = Asset)) +
  geom_line(linewidth = 0.9) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_y_continuous(labels = percent) +
  scale_color_manual(values = c(
    "US.Equities"  = "steelblue",
    "Bonds"        = "tomato",
    "PE.ETFs"      = "darkgreen",
    "Commodities"  = "orange"
  )) +
  labs(title    = "2022 Crisis: Cumulative Returns by Asset Class",
       subtitle = "Cumulative return of each asset group during 2022",
       x = "Date", y = "Cumulative Return", color = "",
       caption  = "Data Source: Yahoo Finance") +
  theme_classic() +
  theme(legend.position = "bottom")

# ── Plot 3: Correlation heatmap - pre-2022 vs. during 2022 ────────────────────
# Side-by-side correlation matrices to quantify the regime shift

pre_2022  <- window(all.ports,
                    start = as.Date("2014-01-01"),
                    end   = as.Date("2021-12-31"))
dur_2022  <- window(all.ports,
                    start = as.Date("2022-01-01"),
                    end   = as.Date("2022-12-31"))

cor_to_df <- function(cor_mat, period_label) {
  df        <- as.data.frame(as.table(cor_mat))
  df$Period <- period_label
  colnames(df)[1:3] <- c("Asset1", "Asset2", "Correlation")
  df
}

cor_pre  <- cor_to_df(cor(pre_2022,  use = "complete.obs"), "Pre-2022 (2014-2021)")
cor_2022 <- cor_to_df(cor(dur_2022,  use = "complete.obs"), "During 2022")
cor_all  <- rbind(cor_pre, cor_2022)

ggplot(cor_all, aes(x = Asset1, y = Asset2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Correlation, 2)), size = 3.5) +
  scale_fill_gradient2(low  = "steelblue", mid = "white", high = "tomato",
                       midpoint = 0, limits = c(-1, 1)) +
  facet_wrap(~ Period) +
  labs(title    = "Correlation Heatmap: Pre-2022 vs. During 2022",
       subtitle = "Red = high positive correlation = diversification benefit lost",
       x = NULL, y = NULL,
       caption  = "Data Source: Yahoo Finance") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")