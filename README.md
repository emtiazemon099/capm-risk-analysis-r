# CAPM and Risk Analysis in R (TSLA vs S&P 500)

An R workflow that estimates the Capital Asset Pricing Model (CAPM) for Tesla against the S&P 500 using daily data from 2022 to 2023, then measures risk-adjusted performance, Value at Risk and how market sensitivity changes over time.

## What it does

1. **Data:** downloads adjusted prices for TSLA and the S&P 500 (`^GSPC`) from Yahoo Finance with `quantmod`, and aligns the dates.
2. **Returns:** daily simple returns and excess returns over a 2% annual risk-free rate.
3. **CAPM regression:** `Ri − Rf = α + β(Rm − Rf) + ε` with coefficient and fit tables.
4. **Performance:** annualised excess return, volatility, Sharpe and Sortino ratios for the stock and the market.
5. **Charts:** Security Characteristic Line (scatter plus fitted line) and a 90-day rolling beta.
6. **Risk:** 95% daily Value at Risk and Expected Shortfall (Gaussian method, `PerformanceAnalytics`).

## Results (daily data, 500 observations)

| Measure | TSLA | S&P 500 |
|---|---|---|
| Beta | 1.865 (t = 16.9, p < 0.001) | n/a |
| Alpha (daily) | −0.00028 (p = 0.835, not significant) | n/a |
| R² | 0.365 | n/a |
| Annualised excess return | −7.78% | −0.37% |
| Annualised volatility | 60.17% | 19.49% |
| Sharpe ratio (excess) | −0.129 | −0.019 |
| Sortino ratio | −0.178 | −0.026 |

95% daily VaR for TSLA is −6.25% and Expected Shortfall is −7.83%.

**Interpretation**
- TSLA is a high-beta stock: its excess returns move about 1.9 times the market's.
- Alpha is statistically indistinguishable from zero, so there is no evidence of abnormal performance after adjusting for market risk.
- The market explains about 36% of TSLA's daily return variance. The rest is company-specific.
- With a 5% annual market risk premium, the CAPM implies an expected excess return of about 9.3% a year. That differs a lot from the realised −7.8% in this window, which shows how noisy short samples are.

## Limitations

- **Gaussian VaR/ES** understates tail risk for fat-tailed stocks like TSLA. Historical or Student-t methods would be more cautious.
- **One factor:** CAPM ignores size, value and momentum. A Fama-French extension would be a natural next step.
- **Unstable beta:** the rolling beta chart shows market sensitivity changes over time, so one full-sample beta is only an average.
- **Heteroskedasticity:** daily returns have changing variance, so robust (Newey-West) standard errors would be better for inference.

## How to run

Install R, then from the project folder:

```bash
Rscript capm_analysis.R
```

The script installs missing packages (`quantmod`, `PerformanceAnalytics`, `ggplot2`, `tidyverse`) on first run and writes tables and charts to `outputs/`.

## Files

| File | Purpose |
|---|---|
| `capm_analysis.R` | Full CAPM and risk analysis |

## Author

Emtiaz Emon, MSc Fintech and Trading (Merit), University of Sunderland in London. https://www.linkedin.com/in/emtiaz-emon-131a5233a
