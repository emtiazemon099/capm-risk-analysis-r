# CAPM and risk analysis in R: TSLA vs S&P 500, 2022-2024
#
# Steps: download prices -> daily and excess returns -> CAPM regression ->
# Sharpe/Sortino -> Security Characteristic Line -> VaR/ES -> rolling beta.
# Outputs (CSV and PNG) are written to ./outputs.
#
# Run with:  Rscript capm_analysis.R


# ---- 1. Packages -------------------------------------------------
req <- c("quantmod", "PerformanceAnalytics", "ggplot2", "tidyverse")
need <- req[!req %in% installed.packages()[, "Package"]]
if (length(need)) install.packages(need, quiet = TRUE)

library(quantmod)
library(PerformanceAnalytics)
library(ggplot2)
library(tidyverse)
library(zoo)
library(xts)

# (Optional) quick check:
# sessionInfo()

# ---- 2. Parameters -----------------------------------------------
start_date   <- "2022-01-01"
end_date     <- "2024-01-01"
TRADING_DAYS <- 252

# Risk-free (annual → daily) for excess returns
RF_ANNUAL <- 0.02
RF_DAILY  <- (1 + RF_ANNUAL)^(1/TRADING_DAYS) - 1

# Output folder
OUTDIR <- "outputs"
if (!dir.exists(OUTDIR)) dir.create(OUTDIR)

# ---- 2. Parameters (assets) --------------------------------------
stock_ticker  <- "TSLA"   # change if needed
market_ticker <- "^GSPC"  # S&P 500 (Yahoo)
c(stock_ticker, market_ticker)

# ---- 2. Data download (Yahoo Finance via quantmod) ---------------
get_adj <- function(tk){
  x <- suppressWarnings(getSymbols(tk, src = "yahoo",
                                   from = start_date, to = end_date,
                                   auto.assign = FALSE))
  a <- Ad(x)
  colnames(a) <- gsub("\\^","", tk)
  a
}

px_stock  <- get_adj(stock_ticker)
px_market <- get_adj(market_ticker)

PX <- na.omit(merge(px_stock, px_market, join = "inner"))
colnames(PX) <- c("STOCK","MKT")

# Save audit trail
write.zoo(PX, file.path(OUTDIR, "prices_stock_market.csv"), sep = ",")
head(PX)

# ---- 3. Daily returns --------------------------------------------
ret <- na.omit(ROC(PX, type = "discrete"))
colnames(ret) <- c("r_stock","r_mkt")
summary(ret)

# ---- 3. Excess returns -------------------------------------------
ret$rx_stock <- ret$r_stock - RF_DAILY
ret$rx_mkt   <- ret$r_mkt   - RF_DAILY

write.zoo(ret, file.path(OUTDIR, "returns_excess.csv"), sep = ",")
summary(ret[, c("rx_stock","rx_mkt")])

# ---- 4. CAPM regression ------------------------------------------
capm_fit <- lm(rx_stock ~ rx_mkt, data = ret)

# Tidy coefficient table and fit stats (for report tables)
coef_tbl <- tibble::tibble(
  term      = rownames(summary(capm_fit)$coefficients),
  estimate  = summary(capm_fit)$coefficients[, "Estimate"],
  std_error = summary(capm_fit)$coefficients[, "Std. Error"],
  t_value   = summary(capm_fit)$coefficients[, "t value"],
  p_value   = summary(capm_fit)$coefficients[, "Pr(>|t|)"]
)
fit_stats <- tibble::tibble(
  r_squared     = summary(capm_fit)$r.squared,
  adj_r_squared = summary(capm_fit)$adj.r.squared,
  n_obs         = nrow(ret)
)

# ---- 4. CAPM results ---------------------------------------------
print(summary(capm_fit))
readr::write_csv(coef_tbl,  file.path(OUTDIR, "capm_coefficients.csv"))
readr::write_csv(fit_stats, file.path(OUTDIR, "capm_fitstats.csv"))

# Quick single-row summary for the report
alpha <- coef_tbl$estimate[coef_tbl$term == "(Intercept)"]
beta  <- coef_tbl$estimate[coef_tbl$term == "rx_mkt"]
capm_summary <- tibble::tibble(
  asset = "TSLA", window = paste(start_date, end_date, sep = " to "),
  rf_annual = RF_ANNUAL, alpha = alpha, beta = beta,
  r_squared = fit_stats$r_squared
)
readr::write_csv(capm_summary, file.path(OUTDIR, "capm_summary_row.csv"))
capm_summary

# ---- 5. Risk-adjusted performance --------------------------------
rx_xts <- ret[, c("rx_stock","rx_mkt")]  # xts
colnames(rx_xts) <- c("Stock","Market")

ann_mean <- apply(rx_xts, 2, function(x) TRADING_DAYS * mean(x, na.rm=TRUE))
ann_sd   <- apply(rx_xts, 2, function(x) sqrt(TRADING_DAYS) * sd(x, na.rm=TRUE))
sharpe   <- ann_mean / ann_sd  # Sharpe of excess (since mean is excess)

# (Optional) Sortino using downside deviation (daily)
downside <- function(x) sqrt(TRADING_DAYS) * DownsideDeviation(x)
sortino  <- ann_mean / sapply(rx_xts, downside)

metrics_list <- list(ann_mean = ann_mean, ann_sd = ann_sd,
                     sharpe = sharpe, sortino = sortino)
metrics_list

# ---- 5. Performance table ----------------------------------------
perf_tbl <- tibble::tibble(
  metric = c("Annualised mean (excess)","Annualised volatility",
             "Sharpe (excess)","Sortino (optional)"),
  Stock  = c(ann_mean["Stock"], ann_sd["Stock"], sharpe["Stock"], sortino["Stock"]),
  Market = c(ann_mean["Market"], ann_sd["Market"], sharpe["Market"], sortino["Market"])
)
readr::write_csv(perf_tbl, file.path(OUTDIR, "performance_summary.csv"))
perf_tbl

# ---- 6. Security Characteristic Line -----------------------------
scl <- ggplot(as.data.frame(ret), aes(rx_mkt, rx_stock)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Security Characteristic Line (TSLA vs S&P 500)",
       subtitle = paste0(start_date, " to ", end_date, " | rf = ", scales::percent(RF_ANNUAL)),
       x = "Market excess return (daily)",
       y = "Stock excess return (daily)") +
  theme_minimal()

ggsave(file.path(OUTDIR, "fig_SCL_scatter.png"), scl, width = 7, height = 5, dpi = 220)
scl

# ---- 7. Value at Risk and Expected Shortfall (Gaussian, 95%) -----
alpha_level <- 0.95

VaR_95 <- PerformanceAnalytics::VaR(ret[,"r_stock"], p = alpha_level, method = "gaussian")
ES_95  <- PerformanceAnalytics::ES(ret[,"r_stock"],  p = alpha_level, method = "gaussian")

risk_tbl <- tibble::tibble(
  measure = c("VaR 95% (daily)","ES 95% (daily)"),
  value   = c(as.numeric(VaR_95), as.numeric(ES_95))
)
readr::write_csv(risk_tbl, file.path(OUTDIR, "risk_var_es.csv"))
risk_tbl

# ---- 7. Rolling 90-day beta --------------------------------------
roll_win <- 90

roll_beta <- zoo::rollapply(
  data = as.zoo(ret[, c("rx_mkt", "rx_stock")]),
  width = roll_win, by = 1, align = "right",
  FUN = function(z) {
    # Directly use lm on the zoo object 'z'
    fit <- try(lm(rx_stock ~ rx_mkt, data = z), silent = TRUE)
    if (inherits(fit, "try-error")) return(NA_real_)
    unname(coef(fit)["rx_mkt"])
  },
  by.column = FALSE # Process the data window as a whole
)
roll_beta_xts <- xts::xts(roll_beta, order.by = zoo::index(roll_beta))
colnames(roll_beta_xts) <- "beta_90d"
if (!exists("OUTDIR")) OUTDIR <- "outputs"
if (!dir.exists(OUTDIR)) dir.create(OUTDIR)
zoo::write.zoo(roll_beta_xts, file.path(OUTDIR, "rolling_beta_90d.csv"), sep = ",")

long_run_beta <- coef(lm(rx_stock ~ rx_mkt, data = ret))["rx_mkt"]

p_roll <- ggplot(fortify.zoo(roll_beta_xts), aes(Index, beta_90d)) +
  geom_line() +
  geom_hline(yintercept = long_run_beta, linetype = "dashed") +
  labs(
    title = "Rolling Beta (90-day OLS) — Stock vs Market",
    subtitle = paste0("Window: ", roll_win, " trading days"),
    x = "Date", y = "Beta"
  ) +
  theme_minimal()

ggsave(file.path(OUTDIR, "fig_rolling_beta_90d.png"),
       p_roll, width = 7, height = 4.5, dpi = 220)

p_roll

# ---- 8. Summary text ---------------------------------------------
alpha_val <- round(capm_summary$alpha, 6)
beta_val  <- round(capm_summary$beta, 3)
r2_val    <- round(capm_summary$r_squared, 3)

exec_summary <- paste0(
  "CAPM was estimated for TSLA against the S&P 500 from ", start_date, " to ", end_date,
  ". The estimated beta is ", beta_val,
  ", indicating TSLA’s systematic sensitivity relative to the market. ",
  "Alpha is ", alpha_val,
  " (Jensen’s alpha, daily), and R-squared is ", r2_val,
  ", which is typical for daily equity returns. ",
  "Performance metrics show annualised excess mean and volatility for both stock and market; ",
  "Sharpe ratios summarise risk-adjusted performance. Daily 95% VaR and ES provide downside risk ",
  "estimates. A 90-day rolling beta plot illustrates how market sensitivity varies over time."
)
writeLines(exec_summary)
writeLines(exec_summary, con = file.path(OUTDIR, "executive_summary.txt"))
