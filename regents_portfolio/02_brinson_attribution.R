# =============================================================================
# REGENTS PORTFOLIO - BRINSON-HOOD-BEEBOWER PERFORMANCE ATTRIBUTION
# UNM Investment Advisory Council | MGMT 479/579 Portfolio Management
# As of April 20, 2026
# =============================================================================
# Brinson Attribution decomposes active return into three effects:
#
#   Allocation Effect  = (wp_i - wb_i) × (Rb_i - Rb)
#     Did overweighting/underweighting the right asset classes add value?
#
#   Selection Effect   = wb_i × (Rp_i - Rb_i)
#     Did security selection within each asset class add value?
#
#   Interaction Effect = (wp_i - wb_i) × (Rp_i - Rb_i)
#     Joint effect of tilting toward segments where selection was best.
#
#   Active Return      = Sum of all three effects = Rp - Rb
#
# IPS POLICY WEIGHTS (per IPS effective May 3, 2022) and benchmark proxies:
#   US Large Cap      45%   →  IVV  (S&P 500; tracks the same index as VOO)
#   US Mid Cap        10%   →  IJH
#   US Small Cap       5%   →  IJR
#   Intl Developed    15%   →  IEFA (MSCI EAFE; similar to VEA)
#   Emerging Markets   5%   →  VWO
#   Fixed Income      10%   →  BND
#   REITs              5%   →  VNQ
#   Cash               5%   →  BIL
#   Infrastructure     0%   →  IGF   (off-benchmark holding)
# =============================================================================

# ── 0. Packages ---------------------------------------------------------------
pkgs <- c("quantmod", "PerformanceAnalytics", "tidyverse", "xts", "scales")
invisible(lapply(pkgs, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}))

# ── 1. Portfolio Holdings & Asset-Class Mapping --------------------------------
# Each holding: ticker, asset class, portfolio weight (from PortfolioAllocation
# 04/20/2026), and the benchmark proxy for its class.
#
# Note on weights: weights include the cash line (SPAXX + FCASH = 1.87%),
# so all holdings together sum to 1.00 (0.9999 after rounding).

holdings <- list(
  # Fixed Income
  list(ticker = "IUSB",  class = "Fixed Income",     port_weight = 0.0823, bm = "BND"),

  # Emerging Markets
  list(ticker = "EMXF",  class = "Emerging Markets", port_weight = 0.0338, bm = "VWO"),

  # Infrastructure (off-benchmark - IPS allocates 0%)
  list(ticker = "IGF",   class = "Infrastructure",   port_weight = 0.0437, bm = "IGF"),

  # Intl Developed
  list(ticker = "IEFA",  class = "Intl Developed",   port_weight = 0.0699, bm = "IEFA"),
  list(ticker = "VWICX", class = "Intl Developed",   port_weight = 0.1138, bm = "IEFA"),

  # US Large Cap
  list(ticker = "AMAT",  class = "US Large Cap",     port_weight = 0.0200, bm = "IVV"),
  list(ticker = "BIAWX", class = "US Large Cap",     port_weight = 0.0971, bm = "IVV"),
  list(ticker = "COST",  class = "US Large Cap",     port_weight = 0.0192, bm = "IVV"),
  list(ticker = "IVV",   class = "US Large Cap",     port_weight = 0.0586, bm = "IVV"),
  list(ticker = "JNJ",   class = "US Large Cap",     port_weight = 0.0200, bm = "IVV"),
  list(ticker = "LUV",   class = "US Large Cap",     port_weight = 0.0183, bm = "IVV"),
  list(ticker = "SUSL",  class = "US Large Cap",     port_weight = 0.1125, bm = "IVV"),
  list(ticker = "VFQY",  class = "US Large Cap",     port_weight = 0.1166, bm = "IVV"),
  list(ticker = "XOM",   class = "US Large Cap",     port_weight = 0.0231, bm = "IVV"),

  # US Mid Cap
  list(ticker = "BROS",  class = "US Mid Cap",       port_weight = 0.0063, bm = "IJH"),
  list(ticker = "XMHQ",  class = "US Mid Cap",       port_weight = 0.0903, bm = "IJH"),

  # US Small Cap
  list(ticker = "VB",    class = "US Small Cap",     port_weight = 0.0557, bm = "IJR"),

  # Cash (SPAXX + FCASH) - actual holding, underweight vs. 5% policy
  list(ticker = "CASH",  class = "Cash",             port_weight = 0.0187, bm = "BIL"),

  # REITs - zero holding, full 5% underweight vs. policy
  list(ticker = "REITS", class = "REITs",            port_weight = 0.0000, bm = "VNQ")
)

# IPS policy (benchmark) weights by asset class - must sum to 1.00
ips_policy <- c(
  "US Large Cap"     = 0.45,
  "US Mid Cap"       = 0.10,
  "US Small Cap"     = 0.05,
  "Intl Developed"   = 0.15,
  "Emerging Markets" = 0.05,
  "Fixed Income"     = 0.10,
  "REITs"            = 0.05,
  "Cash"             = 0.05,
  "Infrastructure"   = 0.00   # off-benchmark
)
stopifnot(abs(sum(ips_policy) - 1) < 1e-8)

# Identify real (priceable) tickers vs. synthetic placeholders for return fetch.
# CASH and REITS are class placeholders with no underlying security price; we
# proxy their *portfolio* return with the class benchmark (BIL / VNQ).
synthetic <- c("CASH", "REITS")
tickers_port <- sapply(holdings, `[[`, "ticker")
tickers_real <- setdiff(tickers_port, synthetic)
tickers_bm   <- unique(sapply(holdings, `[[`, "bm"))
all_tickers  <- unique(c(tickers_real, tickers_bm))

# ── 2. Fetch Cumulative Returns (Full Period) ---------------------------------
# Holdings are as of 04/20/2026; prices run through 04/27/2026.
start_date <- as.Date("2025-12-15")
end_date   <- as.Date("2026-04-27")

fetch_cum_ret <- function(ticker, from, to) {
  tryCatch({
    p <- Ad(getSymbols(ticker, from = from, to = to, auto.assign = FALSE))
    p <- na.omit(p)
    if (nrow(p) < 2) {
      warning(paste("Not enough data for:", ticker))
      return(NA_real_)
    }
    cum_ret <- as.numeric(last(p) / first(p)) - 1
    cat(sprintf("  %-8s  %+.4f%%\n", ticker, cum_ret * 100))
    return(cum_ret)
  }, error = function(e) {
    warning(paste("Failed:", ticker, "-", conditionMessage(e)))
    return(NA_real_)
  })
}

cat("Fetching price data...\n")
cum_returns <- sapply(all_tickers, fetch_cum_ret, from = start_date, to = end_date)
cat("\nFetch complete.\n")

# For synthetic tickers (CASH, REITS), set their "portfolio" return equal to
# the corresponding benchmark return so they contribute zero selection effect.
synth_bm <- sapply(holdings[match(synthetic, tickers_port)], `[[`, "bm")
synth_returns <- cum_returns[synth_bm]
names(synth_returns) <- synthetic
cum_returns <- c(cum_returns, synth_returns)

# Diagnostics
missing_port <- tickers_real[!tickers_real %in% names(cum_returns)]
missing_bm   <- tickers_bm[!tickers_bm %in% names(cum_returns)]
if (length(missing_port) > 0)
  warning("Missing portfolio tickers: ", paste(missing_port, collapse = ", "))
if (length(missing_bm) > 0)
  warning("Missing benchmark tickers: ", paste(missing_bm, collapse = ", "))

# ── 3. Build Attribution Data Frame -------------------------------------------
bm_tickers_per_holding <- sapply(holdings, `[[`, "bm")

attr_df <- data.frame(
  Ticker     = tickers_port,
  AssetClass = sapply(holdings, `[[`, "class"),
  BM_Proxy   = bm_tickers_per_holding,
  Port_Wt    = sapply(holdings, `[[`, "port_weight"),
  Port_Ret   = cum_returns[tickers_port],
  BM_Ret     = cum_returns[bm_tickers_per_holding],
  stringsAsFactors = FALSE,
  row.names  = NULL
)

cat("\nattr_df preview:\n")
print(attr_df)

na_rows <- attr_df[is.na(attr_df$Port_Ret) | is.na(attr_df$BM_Ret), "Ticker"]
if (length(na_rows) > 0) {
  cat("\nWARNING: Missing return data for:", paste(na_rows, collapse = ", "), "\n")
}

# ── 4. Asset-Class Aggregation ------------------------------------------------
# Port_Wt_Class = sum of holding weights in that class (actual)
# BM_Wt_Class   = IPS policy weight for that class
# Port_Ret_Class = weight-weighted return of holdings in that class
#                  (re-normalized within class so weights sum to 1)
# BM_Ret_Class   = return of the class benchmark proxy

class_summary <- attr_df %>%
  group_by(AssetClass, BM_Proxy) %>%
  summarise(
    Port_Wt_Class  = sum(Port_Wt, na.rm = TRUE),
    Port_Ret_Class = ifelse(
      sum(Port_Wt, na.rm = TRUE) > 0,
      weighted.mean(Port_Ret, Port_Wt, na.rm = TRUE),
      NA_real_
    ),
    BM_Ret_Class   = first(BM_Ret),
    .groups = "drop"
  ) %>%
  mutate(BM_Wt_Class = ips_policy[AssetClass])

# For zero-holding classes (REITs), Port_Ret_Class is NA - set equal to
# benchmark return so allocation effect is the only contribution.
class_summary$Port_Ret_Class[is.na(class_summary$Port_Ret_Class)] <-
  class_summary$BM_Ret_Class[is.na(class_summary$Port_Ret_Class)]

# Sanity check: weights
cat(sprintf("\nSum Port_Wt_Class = %.4f   Sum BM_Wt_Class = %.4f\n",
            sum(class_summary$Port_Wt_Class), sum(class_summary$BM_Wt_Class)))

# Total portfolio and benchmark cumulative returns.
# Port_Wt_Class sums to 1.00 (cash included), so no renormalizing is needed.
Rp_total      <- sum(class_summary$Port_Wt_Class * class_summary$Port_Ret_Class, na.rm = TRUE)
Rb_total      <- sum(class_summary$BM_Wt_Class   * class_summary$BM_Ret_Class,   na.rm = TRUE)
Active_Return <- Rp_total - Rb_total

# ── 5. Brinson Effects at Asset-Class Level -----------------------------------
class_summary <- class_summary %>%
  mutate(
    Allocation_Effect  = (Port_Wt_Class - BM_Wt_Class) * (BM_Ret_Class - Rb_total),
    Selection_Effect   = BM_Wt_Class * (Port_Ret_Class - BM_Ret_Class),
    Interaction_Effect = (Port_Wt_Class - BM_Wt_Class) * (Port_Ret_Class - BM_Ret_Class),
    Total_Active       = Allocation_Effect + Selection_Effect + Interaction_Effect
  )

# ── 6. Security-Level Brinson (within each class) -----------------------------
# Within-class neutral weight = equal-weight across holdings in that class,
# scaled by the class's portfolio weight. It asks: "vs. an equal-weighted
# basket of the holdings I chose, did my weighting decisions add value?"
# Because this neutral weight differs from the IPS weight, the security-level
# totals will not equal the asset-class totals above. Read them separately.
#
# Note: we apply this only to classes with actual holdings (excludes REITs).

attr_df <- attr_df %>%
  left_join(
    class_summary %>% select(AssetClass, BM_Ret_Class, Port_Wt_Class),
    by = "AssetClass"
  ) %>%
  group_by(AssetClass) %>%
  mutate(
    n_in_class    = n(),
    EqualWt_Class = ifelse(n_in_class > 0, Port_Wt_Class / n_in_class, 0)
  ) %>%
  ungroup() %>%
  mutate(
    Alloc_Sec  = (Port_Wt - EqualWt_Class) * (BM_Ret_Class - Rb_total),
    Select_Sec = EqualWt_Class * (Port_Ret - BM_Ret_Class),
    Inter_Sec  = (Port_Wt - EqualWt_Class) * (Port_Ret - BM_Ret_Class),
    Total_Sec  = Alloc_Sec + Select_Sec + Inter_Sec
  )

# ── 7. Print Results ----------------------------------------------------------
cat("\n", strrep("=", 78), "\n", sep = "")
cat("  BRINSON ATTRIBUTION - ASSET-CLASS LEVEL\n")
cat(strrep("=", 78), "\n\n", sep = "")
cat(sprintf("  Period                      : %s  →  %s\n",
            format(start_date, "%b %d, %Y"), format(end_date, "%b %d, %Y")))
cat(sprintf("  Portfolio Cumulative Return : %s\n", percent(Rp_total, 0.01)))
cat(sprintf("  Benchmark Cumulative Return : %s\n", percent(Rb_total, 0.01)))
cat(sprintf("  Active Return               : %s\n\n", percent(Active_Return, 0.01)))

class_print <- class_summary %>%
  arrange(desc(BM_Wt_Class)) %>%
  transmute(
    AssetClass,
    BM_Proxy,
    Port_Wt  = round(Port_Wt_Class * 100, 2),
    BM_Wt    = round(BM_Wt_Class   * 100, 2),
    Port_Ret = round(Port_Ret_Class * 100, 3),
    BM_Ret   = round(BM_Ret_Class   * 100, 3),
    Alloc    = round(Allocation_Effect  * 100, 4),
    Select   = round(Selection_Effect   * 100, 4),
    Inter    = round(Interaction_Effect * 100, 4),
    Total    = round(Total_Active       * 100, 4)
  )

print(as.data.frame(class_print), row.names = FALSE)

cat(strrep("-", 78), "\n", sep = "")
totals_class <- colSums(
  class_summary[, c("Allocation_Effect","Selection_Effect","Interaction_Effect","Total_Active")],
  na.rm = TRUE
)
cat(sprintf("  TOTAL  Allocation Effect    : %+.4f%%\n", totals_class["Allocation_Effect"]  * 100))
cat(sprintf("  TOTAL  Selection Effect     : %+.4f%%\n", totals_class["Selection_Effect"]   * 100))
cat(sprintf("  TOTAL  Interaction Effect   : %+.4f%%\n", totals_class["Interaction_Effect"] * 100))
cat(sprintf("  TOTAL  Active Return        : %+.4f%%\n", totals_class["Total_Active"]       * 100))
cat(strrep("=", 78), "\n\n", sep = "")

cat(strrep("=", 78), "\n", sep = "")
cat("  BRINSON ATTRIBUTION - SECURITY LEVEL  (excl. synthetic class proxies)\n")
cat(strrep("=", 78), "\n\n", sep = "")

sec_print <- attr_df %>%
  filter(!Ticker %in% synthetic) %>%
  arrange(desc(Total_Sec)) %>%
  transmute(
    Ticker, AssetClass, BM_Proxy,
    Port_Wt  = round(Port_Wt   * 100, 2),
    Port_Ret = round(Port_Ret  * 100, 3),
    BM_Ret   = round(BM_Ret_Class * 100, 3),
    Alloc    = round(Alloc_Sec  * 100, 4),
    Select   = round(Select_Sec * 100, 4),
    Inter    = round(Inter_Sec  * 100, 4),
    Total    = round(Total_Sec  * 100, 4)
  )

print(as.data.frame(sec_print), row.names = FALSE)

cat(strrep("-", 78), "\n", sep = "")
sec_for_totals <- attr_df %>% filter(!Ticker %in% synthetic)
totals_sec <- colSums(
  sec_for_totals[, c("Alloc_Sec","Select_Sec","Inter_Sec","Total_Sec")],
  na.rm = TRUE
)
cat(sprintf("  TOTAL  Allocation Effect    : %+.4f%%\n", totals_sec["Alloc_Sec"]  * 100))
cat(sprintf("  TOTAL  Selection Effect     : %+.4f%%\n", totals_sec["Select_Sec"] * 100))
cat(sprintf("  TOTAL  Interaction Effect   : %+.4f%%\n", totals_sec["Inter_Sec"]  * 100))
cat(sprintf("  TOTAL  Active (Sec-Level)   : %+.4f%%\n", totals_sec["Total_Sec"]  * 100))
cat(strrep("=", 78), "\n\n", sep = "")

# ── 8. Visualizations --------------------------------------------------------

# Custom UNM color palette
unm_colors <- list(
  cherry = "#BA0C2F",
  silver = "#A7A8AA",
  navy   = "#13294B",
  gold   = "#D6A461"
)

# 8a. Stacked bar: attribution by asset class
plot_data <- class_summary %>%
  select(AssetClass, Allocation_Effect, Selection_Effect, Interaction_Effect) %>%
  pivot_longer(cols = -AssetClass, names_to = "Effect", values_to = "Value") %>%
  mutate(
    Value  = Value * 100,
    Effect = factor(
      Effect,
      levels = c("Allocation_Effect","Selection_Effect","Interaction_Effect"),
      labels = c("Allocation","Selection","Interaction")
    )
  )

p1 <- ggplot(plot_data,
             aes(x = reorder(AssetClass, -abs(Value)), y = Value, fill = Effect)) +
  geom_col(position = "stack", color = "white", linewidth = 0.3) +
  geom_hline(yintercept = 0, linewidth = 0.7) +
  scale_fill_manual(values = c(
    "Allocation"  = unm_colors$navy,
    "Selection"   = unm_colors$cherry,
    "Interaction" = unm_colors$gold
  )) +
  scale_y_continuous(labels = function(x) paste0(round(x, 2), "%")) +
  labs(
    title    = "Brinson Attribution by Asset Class - Regents Portfolio",
    subtitle = paste0("Period Ending ", format(end_date, "%B %d, %Y")),
    x = "Asset Class", y = "Contribution to Active Return (%)",
    fill = "Effect",
    caption = "Benchmark: IPS policy weights (BND/VWO/IEFA/IVV/IJH/IJR/VNQ/BIL); IGF off-benchmark"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x     = element_text(angle = 30, hjust = 1),
    plot.title      = element_text(face = "bold"),
    legend.position = "bottom"
  )
print(p1)

# 8b. Security-level total active contribution (lollipop) - exclude synthetics
p2 <- ggplot(
  attr_df %>%
    filter(!Ticker %in% synthetic) %>%
    mutate(Total_Sec_pct = Total_Sec * 100),
  aes(x = reorder(Ticker, Total_Sec_pct), y = Total_Sec_pct, color = AssetClass)
) +
  geom_segment(aes(xend = Ticker, yend = 0), linewidth = 1) +
  geom_point(size = 4) +
  geom_hline(yintercept = 0, linewidth = 0.5, linetype = "dashed") +
  coord_flip() +
  scale_color_brewer(palette = "Dark2") +
  scale_y_continuous(labels = function(x) paste0(round(x, 3), "%")) +
  labs(
    title    = "Security-Level Active Return Contribution",
    subtitle = "Regents Portfolio - Brinson Total Effect per Security",
    x = NULL, y = "Active Return Contribution (%)",
    color = "Asset Class"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")
print(p2)

# 8c. Waterfall: total attribution decomposition
waterfall_df <- data.frame(
  Component = factor(
    c("Allocation", "Selection", "Interaction", "Active Return"),
    levels = c("Allocation", "Selection", "Interaction", "Active Return")
  ),
  Value = c(
    totals_class["Allocation_Effect"],
    totals_class["Selection_Effect"],
    totals_class["Interaction_Effect"],
    totals_class["Total_Active"]
  ) * 100
)
waterfall_df$color <- ifelse(waterfall_df$Value >= 0, unm_colors$navy, unm_colors$cherry)

p3 <- ggplot(waterfall_df, aes(x = Component, y = Value, fill = color)) +
  geom_col(width = 0.5) +
  geom_text(aes(
    label = paste0(ifelse(Value >= 0, "+", ""), round(Value, 3), "%"),
    vjust = ifelse(Value >= 0, -0.4, 1.4)
  ), size = 4.5) +
  scale_fill_identity() +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  labs(
    title    = "Active Return Waterfall - Brinson Decomposition",
    subtitle = "Total portfolio-level attribution effects (%)",
    x = NULL, y = "Active Return (%)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold")) +
  expand_limits(y = c(min(waterfall_df$Value) * 1.4, max(waterfall_df$Value) * 1.3))
print(p3)

cat("Attribution analysis complete. Charts rendered.\n")
