# =============================================================================
# REGENTS PORTFOLIO - SCENARIO STRESS TESTING
# UNM Investment Advisory Council | MGMT 479/579 Portfolio Management
# As of April 20, 2026
# =============================================================================
#
# THREE STRESS SCENARIOS
# ─────────────────────
# 1. GDP DECLINE / BROAD MARKET RECESSION
#    Modeled on 2022 bear market / 2008-style downturn.
#    Benchmark (S&P 500) shock: -30% to -40%.
#    Sector tilts: defensives outperform, cyclicals hit hardest.
#
# 2. IRAN WAR ESCALATION / MIDDLE EAST CONFLICT
#    Oil supply shock, risk-off flight, elevated volatility.
#    Energy stocks surge; airlines, consumer discretionary fall.
#    Equity markets broadly -15% to -25%; oil +30-50%.
#
# 3. TECHNOLOGY SECTOR COLLAPSE
#    AI bubble burst, regulatory crackdown, or rate shock.
#    Tech (-40%), Growth equity (-30%), broad market (-20%).
#    Defensives, energy, and bonds outperform.
#
# METHOD: Each scenario applies asset-specific shocks derived from:
#   (a) Historical analogs (regression-based betas to risk factors)
#   (b) Qualitative overlays for scenario-specific asset sensitivities
#   Portfolio loss = Σ (weight_i × shock_i × portfolio_value)
# =============================================================================

# ── 0. Packages ---------------------------------------------------------------
pkgs <- c("quantmod", "PerformanceAnalytics", "tidyverse",
          "xts", "scales", "gridExtra")
invisible(lapply(pkgs, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}))

# ── 1. Portfolio Definition ---------------------------------------------------
portfolio_value <- 6169861.37  # Total AUM as of 04/20/2026

holdings <- data.frame(
  Ticker     = c("IUSB","EMXF","IGF","IEFA","VWICX","AMAT","BIAWX",
                 "COST","IVV","JNJ","LUV","SUSL","VFQY","XOM",
                 "BROS","XMHQ","VB"),
  Name       = c("iShares Core Agg Bond","iShares EM ESG",
                 "iShares Global Infrastructure","iShares Core MSCI EAFE",
                 "Vanguard Intl Core Stock","Applied Materials",
                 "Brown Advisory Sustain. Growth","Costco",
                 "iShares S&P 500","Johnson & Johnson","Southwest Airlines",
                 "iShares ESG Leaders","Vanguard US Quality Factor","Exxon Mobil",
                 "Dutch Bros","Invesco S&P 400 Quality","Vanguard Small-Cap Index"),
  AssetClass = c("Fixed Income","Intl Emerging","Infrastructure",
                 "Intl Developed","Intl Developed","US Large Cap",
                 "US Large Cap","US Large Cap","US Large Cap",
                 "US Large Cap","US Large Cap","US Large Cap",
                 "US Large Cap","US Large Cap","US Mid Cap",
                 "US Mid Cap","US Small Cap"),
  Type       = c("Bond ETF","Equity ETF","Infra ETF","Equity ETF",
                 "Equity Fund","Semiconductor","Growth Fund","Consumer Stpl",
                 "Index ETF","Healthcare","Airline","ESG ETF",
                 "Quality Factor","Energy","Restaurant","Quality Mid-Cap",
                 "Small Cap ETF"),
  Weight     = c(0.083893,0.034490,0.044487,0.071259,0.116001,
                 0.020358,0.098977,0.019535,0.059712,0.020349,
                 0.018693,0.114685,0.118780,0.023589,0.006377,
                 0.092027,0.056788),
  stringsAsFactors = FALSE
)

# ── 2. Fetch Historical Returns for Beta Estimation --------------------------
start_date <- as.Date("2022-01-01")   # includes 2022 bear + 2023 recovery
end_date   <- as.Date("2026-04-20")

cat("Fetching historical data for beta estimation...\n")
fetch_ret_monthly <- function(ticker) {
  tryCatch({
    p <- Ad(getSymbols(ticker, from = start_date, to = end_date, auto.assign = FALSE))
    r <- na.omit(monthlyReturn(p, type = "arithmetic"))
    colnames(r) <- ticker
    r
  }, error = function(e) { warning(paste("Failed:", ticker)); NULL })
}

# Fetch portfolio assets
asset_rets <- lapply(holdings$Ticker, fetch_ret_monthly)
names(asset_rets) <- holdings$Ticker

# Risk factors for regression
sp500  <- fetch_ret_monthly("^GSPC")   # Market factor
xlk    <- fetch_ret_monthly("XLK")     # Tech sector
xle    <- fetch_ret_monthly("XLE")     # Energy sector
# Tech spread = XLK return minus S&P 500 return. This is the part of tech's
# move that is NOT explained by the overall market, so it does not double count
# the market shock in Scenario 3.
tech_spread <- merge(xlk, sp500, join = "inner")
tech_spread <- tech_spread[, 1] - tech_spread[, 2]
colnames(tech_spread) <- "Tech_Spread"

# ── 3. Estimate Asset Betas via OLS ------------------------------------------
estimate_betas <- function(asset_ret, market_ret, factor_name = "Market") {
  combined <- merge(asset_ret, market_ret, join = "inner")
  combined <- na.omit(combined)
  if (nrow(combined) < 12) return(list(beta = NA, alpha = NA, r2 = NA))
  lm_fit <- lm(combined[, 1] ~ combined[, 2])
  list(
    beta  = coef(lm_fit)[2],
    alpha = coef(lm_fit)[1] * 12,   # annualised
    r2    = summary(lm_fit)$r.squared
  )
}

# Two-factor model: asset = a + b_mkt * market + b_tech * tech spread
estimate_2f <- function(asset_ret) {
  d <- na.omit(merge(merge(asset_ret, sp500, join = "inner"), tech_spread, join = "inner"))
  if (nrow(d) < 12) return(c(mkt = NA, tech = NA))
  fit <- lm(d[, 1] ~ d[, 2] + d[, 3])
  c(mkt = unname(coef(fit)[2]), tech = unname(coef(fit)[3]))
}

cat("Estimating market betas...\n")
beta_results <- lapply(holdings$Ticker, function(tk) {
  ret <- asset_rets[[tk]]
  if (is.null(ret)) return(data.frame(Ticker=tk, Market_Beta=1, Mkt_Beta_2F=1,
                                      Tech_Beta=0, Alpha=0, R2=0))
  mkt <- estimate_betas(ret, sp500)
  two <- estimate_2f(ret)
  data.frame(
    Ticker      = tk,
    Market_Beta = ifelse(is.na(mkt$beta), 1, mkt$beta),
    Mkt_Beta_2F = ifelse(is.na(two["mkt"]),  1, two["mkt"]),
    Tech_Beta   = ifelse(is.na(two["tech"]), 0, two["tech"]),
    Alpha       = ifelse(is.na(mkt$alpha), 0,   mkt$alpha),
    R2          = ifelse(is.na(mkt$r2),    0,   mkt$r2)
  )
})
betas <- do.call(rbind, beta_results)
holdings <- merge(holdings, betas, by = "Ticker")

# ── 4. Define Scenario Shocks ------------------------------------------------
# Shocks are expected returns under each scenario for each asset.
# Formula: E[Ri | scenario] = beta_i * E[Rm | scenario] + overlay_i
# Alpha is left out on purpose: past alpha should not be counted on in a crisis.
# Scenario 3 adds a tech term: b_tech * (tech shock - market shock).

# --- Scenario 1: GDP Decline / Broad Market Recession ------------------------
# Analog: 2022 (-19.4%), 2008 (-38.5%). Using moderate (-30%) broad equity shock.
S1_mkt_shock <- -0.30   # S&P 500 broad decline

# Qualitative overlays: delta vs. pure beta estimate (percentage points)
# Bonds benefit from flight-to-quality; infrastructure partially defensive
S1_overlay <- c(
  IUSB  = +0.06,  # bonds rally in recession (flight to quality)
  EMXF  = -0.05,  # EM hit harder (dollar strength, risk-off)
  IGF   = +0.03,  # infra partially defensive (regulated revenues)
  IEFA  = -0.03,  # intl dev - moderate additional hit
  VWICX = -0.03,
  AMAT  = -0.08,  # semiconductors: cyclical capex cuts
  BIAWX = -0.02,  # growth tilt, but ESG quality buffer
  COST  = +0.04,  # consumer staples/defensive retailer
  IVV   =  0.00,  # pure index, no overlay
  JNJ   = +0.05,  # healthcare defensive
  LUV   = -0.08,  # airlines devastated in recession
  SUSL  = +0.01,  # ESG large-cap, slight quality tilt
  VFQY  = +0.02,  # quality factor - mild defensive
  XOM   = -0.03,  # energy falls with demand contraction
  BROS  = -0.06,  # small discretionary restaurant chain
  XMHQ  = -0.02,  # mid-cap quality - modest buffer
  VB    = -0.04   # small cap hit harder in recessions
)

# --- Scenario 2: Iran War Escalation / Middle East Conflict ------------------
# Oil supply shock (+40% crude), risk-off, geopolitical premium.
# Equities broadly -20%; energy outperforms significantly.
S2_mkt_shock <- -0.20

S2_overlay <- c(
  IUSB  = +0.02,  # bonds rally modestly (flight to quality)
  EMXF  = -0.08,  # EM: risk-off, Middle East exposure
  IGF   = -0.02,  # infra: mixed (some energy-linked, some rate-sensitive)
  IEFA  = -0.05,  # Europe hit by energy cost spike
  VWICX = -0.05,
  AMAT  = -0.05,  # semi equipment: supply chain concern
  BIAWX = -0.04,  # growth: mild risk-off pressure
  COST  = +0.01,  # consumer staples - partial hedge
  IVV   =  0.00,
  JNJ   = +0.03,  # healthcare: defensive
  LUV   = -0.12,  # airlines: jet fuel spike is devastating
  SUSL  = -0.02,  # ESG large-cap
  VFQY  = +0.01,  # quality factor mild outperformance
  XOM   = +0.18,  # energy: direct beneficiary of oil spike
  BROS  = -0.04,  # restaurant: input cost pressure
  XMHQ  = -0.02,
  VB    = -0.04   # small caps - risk-off
)

# --- Scenario 3: Technology Sector Collapse -----------------------------------
# AI bubble burst, antitrust, or rate shock crushes tech.
# Tech ETF (XLK) -40%, broad market -20%, high-beta growth -30%.
S3_mkt_shock <- -0.20
S3_tech_shock <- -0.40  # Total XLK move; the model uses -40% - (-20%) = -20% spread

S3_overlay <- c(
  IUSB  = +0.05,  # bonds rally (rate cuts triggered)
  EMXF  = -0.06,  # EM: tech-heavy indices affected
  IGF   = +0.03,  # infra: rotation into real assets
  IEFA  = -0.04,  # intl: tech exposure
  VWICX = -0.03,
  AMAT  = -0.20,  # semiconductors: direct tech exposure, capex cuts
  BIAWX = -0.10,  # growth-oriented → heavy tech exposure
  COST  = +0.04,  # consumer staples: beneficiary of rotation
  IVV   = -0.05,  # S&P 500 heavily tech-weighted
  JNJ   = +0.06,  # healthcare: value rotation beneficiary
  LUV   = -0.02,  # airlines: modest tech selloff impact
  SUSL  = -0.06,  # ESG leaders include tech
  VFQY  = +0.02,  # quality value: partial rotation beneficiary
  XOM   = +0.04,  # energy: value rotation
  BROS  = -0.02,  # minimal tech linkage
  XMHQ  = -0.04,  # some tech mid-caps
  VB    = -0.03   # small caps: secondary contagion
)

# ── 5. Compute Expected Returns Under Each Scenario --------------------------
apply_scenario <- function(holdings_df, mkt_shock, overlay_vec,
                           tech_shock = NULL, tech_beta_col = NULL) {
  holdings_df <- holdings_df %>%
    mutate(
      # With a tech shock, use the two-factor betas so the market move is
      # counted only once; otherwise use the one-factor market beta.
      Beta_Component  = if (!is.null(tech_shock)) Mkt_Beta_2F * mkt_shock
                        else Market_Beta * mkt_shock,
      Tech_Component  = if (!is.null(tech_shock) && !is.null(tech_beta_col))
                          Tech_Beta * (tech_shock - mkt_shock) else 0,
      Overlay         = overlay_vec[Ticker],
      Expected_Return = Beta_Component + Tech_Component + Overlay,
      Dollar_PnL      = Weight * Expected_Return * portfolio_value,
      # Current value per holding
      Current_Value   = Weight * portfolio_value
    )
  holdings_df
}

s1 <- apply_scenario(holdings, S1_mkt_shock, S1_overlay)
s2 <- apply_scenario(holdings, S2_mkt_shock, S2_overlay)
s3 <- apply_scenario(holdings, S3_mkt_shock, S3_overlay,
                     tech_shock = S3_tech_shock, tech_beta_col = "Tech_Beta")

# ── 6. Portfolio-Level Scenario Results ---------------------------------------
summarise_scenario <- function(scenario_df, label) {
  port_ret  <- sum(scenario_df$Weight * scenario_df$Expected_Return)
  dollar_pl <- sum(scenario_df$Dollar_PnL)
  new_val   <- portfolio_value + dollar_pl
  data.frame(
    Scenario         = label,
    Portfolio_Return = round(port_ret * 100, 2),
    Dollar_PnL       = round(dollar_pl, 0),
    New_Portfolio_Val = round(new_val, 0),
    Pct_Loss_of_AUM  = round(dollar_pl / portfolio_value * 100, 2)
  )
}

scenario_summary <- rbind(
  summarise_scenario(s1, "Scenario 1: GDP Decline / Recession"),
  summarise_scenario(s2, "Scenario 2: Iran War Escalation"),
  summarise_scenario(s3, "Scenario 3: Technology Collapse")
)

# ── 7. Print Results ----------------------------------------------------------
cat("\n", strrep("=", 70), "\n")
cat("  REGENTS PORTFOLIO - STRESS TEST RESULTS\n")
cat("  Portfolio AUM: $", format(portfolio_value, big.mark=","), "\n")
cat(strrep("=", 70), "\n\n")

for (i in seq_len(nrow(scenario_summary))) {
  r <- scenario_summary[i, ]
  cat(sprintf("  %s\n", r$Scenario))
  cat(strrep("-", 60), "\n")
  cat(sprintf("  Expected Portfolio Return  : %+.2f%%\n",   r$Portfolio_Return))
  cat(sprintf("  Estimated Dollar P&L       : $%s\n",
              format(round(r$Dollar_PnL), big.mark=",")))
  cat(sprintf("  New Portfolio Value        : $%s\n",
              format(round(r$New_Portfolio_Val), big.mark=",")))
  cat(sprintf("  Impact as %% of AUM        : %+.2f%%\n\n", r$Pct_Loss_of_AUM))
}

# Per-holding detail for each scenario
print_holding_detail <- function(s_df, scenario_name) {
  cat(strrep("=", 90), "\n")
  cat(sprintf("  HOLDING-LEVEL DETAIL: %s\n", scenario_name))
  cat(strrep("=", 90), "\n")
  detail <- s_df %>%
    select(Ticker, AssetClass, Type, Weight,
           Market_Beta, Expected_Return, Dollar_PnL) %>%
    arrange(Expected_Return) %>%
    mutate(
      Weight          = percent(Weight, 0.01),
      Market_Beta     = round(Market_Beta, 3),
      Expected_Return = paste0(round(Expected_Return * 100, 2), "%"),
      Dollar_PnL      = paste0("$", format(round(Dollar_PnL), big.mark=","))
    )
  print(as.data.frame(detail), row.names = FALSE)
  cat("\n")
}

print_holding_detail(s1, "Scenario 1: GDP Decline / Recession")
print_holding_detail(s2, "Scenario 2: Iran War Escalation")
print_holding_detail(s3, "Scenario 3: Technology Collapse")

# ── 8. Reverse Stress Test: Break-Even Analysis ------------------------------
cat(strrep("=", 70), "\n")
cat("  REVERSE STRESS TEST\n")
cat("  What market decline causes a 10%, 20%, 30% portfolio loss?\n")
cat(strrep("=", 70), "\n\n")

# Portfolio weighted average beta (vs S&P 500)
port_beta <- sum(holdings$Weight * holdings$Market_Beta)

break_even <- function(target_port_loss, port_beta) {
  # Pure systematic loss: E[Rp] = beta * E[Rm]  ->  E[Rm] = E[Rp] / beta
  # (Same rule as the reverse stress curve in 9d, so the two agree.)
  target_port_loss / port_beta
}

cat(sprintf("  Portfolio Weighted Avg Beta (vs S&P 500): %.3f\n\n", port_beta))
for (loss in c(-0.10, -0.20, -0.30, -0.40, -0.50)) {
  mkt_needed <- break_even(loss, port_beta) * 100
  cat(sprintf("  For a %+.0f%% portfolio loss → S&P 500 must fall %+.1f%%\n",
              loss * 100, mkt_needed))
}
cat("\n")

# ── 9. Visualizations ---------------------------------------------------------

# 9a. Grouped bar: scenario returns by holding
scenario_bar <- bind_rows(
  s1 %>% mutate(Scenario = "GDP Decline"),
  s2 %>% mutate(Scenario = "Iran War"),
  s3 %>% mutate(Scenario = "Tech Collapse")
) %>%
  select(Ticker, AssetClass, Scenario, Expected_Return) %>%
  mutate(Expected_Return_pct = Expected_Return * 100)

ggplot(scenario_bar, aes(x = reorder(Ticker, Expected_Return_pct),
                         y = Expected_Return_pct, fill = Scenario)) +
  geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  coord_flip() +
  scale_fill_manual(values = c("GDP Decline"   = "#8B0000",
                               "Iran War"      = "#FF8C00",
                               "Tech Collapse" = "#003366")) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title    = "Stress Test: Expected Return per Holding by Scenario",
       subtitle  = "Regents Portfolio - UNM IAC",
       x = NULL, y = "Expected Return (%)", fill = "Stress Scenario",
       caption = paste0("Portfolio AUM: $",
                        format(round(portfolio_value), big.mark=","))) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom")

# 9b. Portfolio-level summary bar
port_scenario_bar <- scenario_summary %>%
  mutate(
    label    = paste0(Portfolio_Return, "%\n$",
                      format(round(Dollar_PnL/1e6, 2), nsmall=2), "M"),
    fill_col = ifelse(Dollar_PnL < 0, "#8B0000", "#006400")
  )

ggplot(port_scenario_bar,
       aes(x = Scenario, y = Portfolio_Return, fill = fill_col)) +
  geom_col(width = 0.5, color = "white") +
  geom_text(aes(label = label,
                vjust = ifelse(Portfolio_Return < 0, 1.3, -0.3)),
            size = 4, fontface = "bold") +
  scale_fill_identity() +
  geom_hline(yintercept = 0, linewidth = 0.7) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title   = "Portfolio Impact by Stress Scenario",
       subtitle = paste0("Regents Portfolio AUM: $",
                         format(round(portfolio_value), big.mark=",")),
       x = NULL, y = "Expected Portfolio Return (%)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 15, hjust = 1))

# 9c. Dollar P&L waterfall per asset class (Scenario 1)
class_pnl <- s1 %>%
  group_by(AssetClass) %>%
  summarise(Dollar_PnL = sum(Dollar_PnL), .groups = "drop") %>%
  arrange(Dollar_PnL)

ggplot(class_pnl, aes(x = reorder(AssetClass, Dollar_PnL),
                       y = Dollar_PnL / 1e3,
                       fill = ifelse(Dollar_PnL < 0, "#8B0000", "#006400"))) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  coord_flip() +
  scale_fill_identity() +
  scale_y_continuous(labels = function(x) paste0("$", round(x), "K")) +
  labs(title    = "Estimated Dollar Loss by Asset Class - GDP Decline Scenario",
       subtitle  = "S&P 500 shock: -30% | Regents Portfolio",
       x = NULL, y = "Estimated P&L ($000s)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

# 9d. Reverse stress test curve
mkt_shocks <- seq(-0.50, 0.00, by = 0.01)
port_impacts <- sapply(mkt_shocks, function(s) {
  # approximate: weighted beta * shock (no overlays, pure systematic)
  sum(holdings$Weight * holdings$Market_Beta * s) * 100
})

revstress <- data.frame(Market_Shock = mkt_shocks * 100, Portfolio_Impact = port_impacts)

ggplot(revstress, aes(x = Market_Shock, y = Portfolio_Impact)) +
  geom_line(color = "#003366", linewidth = 1.5) +
  geom_hline(yintercept = c(-10, -20, -30), linetype = "dashed",
             color = c("#FF8C00","#CC0000","#8B0000"), linewidth = 0.8) +
  annotate("text", x = -48, y = -9,  label = "-10% loss", color = "#FF8C00", size = 3.5)  +
  annotate("text", x = -48, y = -19, label = "-20% loss", color = "#CC0000", size = 3.5)  +
  annotate("text", x = -48, y = -29, label = "-30% loss", color = "#8B0000", size = 3.5)  +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title    = "Reverse Stress Test - Break-Even Market Decline Curve",
       subtitle  = paste0("Portfolio Beta: ", round(port_beta, 3),
                          " | What S&P 500 decline drives each loss level?"),
       x = "S&P 500 Decline (%)", y = "Estimated Portfolio Return (%)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

cat("\nStress testing complete. All charts rendered.\n")
