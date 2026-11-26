# CAPM vs Fama-French: Factor Models for U.S. Equities 2010-2019

Do four large U.S.-listed stocks earn returns beyond what their systematic risk explains? This project estimates the **CAPM**, the **Fama-French three-factor (FF3)** and the **Fama-French five-factor (FF5)** models on monthly data from January 2010 to December 2019, tests the regression assumptions, checks robustness across sub-periods, and turns the results into investment recommendations by investor risk profile.

| Ticker | Company | Sector |
| --- | --- | --- |
| MKTX | MarketAxess Holdings | Financial services |
| FCX | Freeport-McMoRan | Materials and mining |
| TSM | Taiwan Semiconductor Manufacturing (ADR) | Technology |
| JNJ | Johnson & Johnson | Healthcare |

The S&P 500 (^GSPC) is used as a reference series.

## Key findings

| | MKTX | FCX | TSM | JNJ |
| --- | --- | --- | --- | --- |
| CAPM alpha (% / month) | **2.34** (p = 0.001) | **-3.17** (p = 0.014) | 0.71 (p = 0.16) | 0.27 (p = 0.42) |
| CAPM beta | 0.45 | 2.27 | 0.89 | 0.57 |
| Adj. R²: CAPM / FF3 / FF5 | 0.04 / 0.05 / 0.03 | 0.29 / 0.29 / 0.31 | 0.29 / 0.35 / 0.35 | 0.27 / 0.32 / 0.34 |
| Preferred model (AIC) | CAPM | FF5 | FF3 | FF5 |

- **MarketAxess** earns a large, significant alpha in all three models with a low, defensive beta. Standard factors explain very little of its returns.
- **Freeport-McMoRan** is a high-beta (≈2.2) cyclical stock with a significantly negative alpha in every specification.
- **TSMC** and **Johnson & Johnson** show no abnormal returns. Both load negatively on SMB (large-cap behaviour), and the multifactor models add explanatory power over the CAPM.
- CAPM betas are stable across 2010-2014 and 2015-2019 for FCX, TSM and JNJ. MKTX's beta becomes insignificant in the second half.

The full write-up, with methodology, diagnostics and appendices, is in [`report/capm_fama_french_report.docx`](report/capm_fama_french_report.docx).

## Method

1. **Data:** monthly adjusted close prices from Yahoo Finance, and the Fama-French five factors plus the risk-free rate from the Kenneth R. French Data Library.
2. **Returns:** log returns in percent, `r_t = 100 * ln(P_t / P_{t-1})`, and excess returns `r_t - RF_t`.
3. **Stationarity:** Augmented Dickey-Fuller tests on price levels (non-stationary) and returns (stationary).
4. **Models**, estimated by OLS:
   - CAPM: `r_exc = α + β·(Mkt-RF) + ε`
   - FF3: adds size (SMB) and value (HML)
   - FF5: adds profitability (RMW) and investment (CMA)
5. **Inference:** classical and White (HC0) heteroskedasticity-robust p-values.
6. **Diagnostics:** residual mean t-test, Goldfeld-Quandt, Ljung-Box, Jarque-Bera, and variance inflation factors.
7. **Model selection:** adjusted R², AIC and BIC.
8. **Robustness:** CAPM re-estimated on 2010-2014 and 2015-2019.

## Repository structure

```
.
├── R/
│   ├── 01_build_dataset.R        # download prices + factors -> data/prices_factors.csv
│   ├── 02_factor_models.R        # returns, ADF, CAPM/FF3/FF5, diagnostics, sub-periods, plots
│   └── extensions/
│       └── momentum_long_short.R # 12-1 momentum long-short backtest with FF5 attribution
├── data/                         # created locally, not committed (see data/README.md)
├── figures/                      # return and factor charts
├── output/                       # regression, diagnostic and model-fit tables (CSV)
└── report/
    └── capm_fama_french_report.docx
```

## How to run

Requires R 4.x with these packages:

```r
install.packages(c("quantmod", "lmtest", "sandwich", "tseries"))
```

From the repository root:

```bash
Rscript R/01_build_dataset.R
```

```bash
Rscript R/02_factor_models.R
```

The first script downloads the data. The second writes the tables to `output/` and the price and excess-return charts to `figures/`. Yahoo Finance revises adjusted prices over time, so a fresh download can move estimates slightly (in the third decimal place for most coefficients).

## Extension: momentum long-short backtest

`R/extensions/momentum_long_short.R` builds a dollar-neutral 12-1 momentum strategy on a 45-stock large-cap universe (2010-2023), reports annualised return, volatility, Sharpe ratio, maximum drawdown and hit rate, and regresses the strategy on the FF5 factors to test for alpha. It ignores transaction costs, borrow constraints and survivorship bias.

## Data sources

- Prices: Yahoo Finance, via the `quantmod` R package.
- Factors: [Kenneth R. French Data Library](https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html).

Raw data files are not redistributed in this repository.

## Notes

Originally completed as a team project. This repository contains a cleaned, reproducible version of the analysis. It is for educational purposes only and is not investment advice.
