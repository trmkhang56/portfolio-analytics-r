# Portfolio Analytics in R

**Khang Tran** · M.S. Finance and MBA candidate, Portland State University · B.B.A. Finance and MIS, University of New Mexico

R scripts for portfolio construction, risk measurement and performance attribution. I wrote and adapted them in MGMT 479/579 Applied Investment Management at the University of New Mexico. In that class, students manage part of the UNM Regents' endowment, and I worked as a performance attribution analyst.

## What is in this repository

| Folder | What it holds |
|---|---|
| `regents_portfolio/` | Performance evaluation, Brinson attribution and stress tests for the UNM Regents portfolio (as of April 20, 2026) |
| `portfolio_management/` | 27 scripts on portfolio theory, risk, factor models, attribution, bonds and alternatives |
| `data/` | Input files the scripts read (S&P 500 list, bond data, low P/E screen, Shiller data) |

### Regents portfolio (team work, UNM Investment Advisory Council)

| Script | What it does |
|---|---|
| `01_performance_evaluation.R` | Compares the portfolio with an asset-class blended benchmark: returns, risk, Sharpe and drawdown |
| `02_brinson_attribution.R` | Splits active return into allocation, selection and interaction effects (Brinson-Hood-Beebower) |
| `03_stress_testing.R` | Runs three market stress scenarios on the portfolio |

### Portfolio management scripts

| Topic | Scripts |
|---|---|
| Portfolio construction | `04` strategies overview · `09` equal-sector weights · `10` efficient frontier, minimum variance and tangency portfolios · `11` global asset class ETF portfolios · `27` strategic vs. tactical allocation, constrained optimization and backtest |
| Risk | `05` active return and tracking error · `13` return distributions · `14` volatility, beta, VaR, expected shortfall, drawdown · `28` correlations in crises |
| Return estimation and factors | `15` James-Stein shrinkage · `16`-`17` PCA and PCA forecasting · `18` single-index and Fama-French 3-factor models · `19` value vs. growth with FF3 · `20` S&P 500 returns vs. CAPE, rates and GDP |
| Stock selection | `06` performance basics · `07` random sampling · `08` cluster sampling screener · `21` low P/E portfolio vs. S&P 500 |
| Attribution and evaluation | `23` sector Brinson attribution · `24` Brinson attribution of the 2024-25 class portfolio · `25` risk and return of four holdings · `26` factor betas and stress test |
| Fixed income and alternatives | `22` bullet, barbell and ladder bond portfolios · `12` rolling correlation of a global fund · `29`-`30` private equity ETFs |

## How to run

1. Install R (4.3 or later) and RStudio.
2. Open the project folder and set it as the working directory, so paths like `data/snp500list.csv` work.
3. Run any script. Each one installs the packages it needs (mainly `quantmod`, `PerformanceAnalytics`, `PortfolioAnalytics`, `fPortfolio`, `tidyverse`).
4. Most scripts download prices from Yahoo Finance, so results move with the download date unless a script fixes the dates.

## Notes

- Every script starts with a header that says what it does, its data and its method choices.
- Many scripts start from class materials by Dr. Subramanian R. Iyer or from public tutorials. Each one credits its source in the header and is shared with the instructor's permission. I fixed, tested and documented every script.
- Returns are simple (discrete) unless a header says otherwise, so compounding and annualized figures are consistent.

## Related work

- [Financial statement analysis](https://github.com/trmkhang56/financial-statement-analysis) · [Valuation and M&A models](https://github.com/trmkhang56/valuation-and-ma-models) · [Derivatives and risk models](https://github.com/trmkhang56/derivatives-and-risk-models)
