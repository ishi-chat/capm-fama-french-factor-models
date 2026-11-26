# =============================================================================
# 02_factor_models.R
# CAPM, Fama-French 3-factor and Fama-French 5-factor time-series regressions
# for four U.S.-listed equities, monthly data 2010-2019.
#
#   1. Load prices + factors, build log returns (in %) and excess returns
#   2. Stationarity: ADF tests on price levels vs returns
#   3. Estimate CAPM / FF3 / FF5 by OLS (classical and White HC0 p-values)
#   4. Residual diagnostics: mean-zero t-test, Goldfeld-Quandt, Ljung-Box,
#      Jarque-Bera, VIF
#   5. Model selection: adjusted R^2, AIC, BIC
#   6. Robustness: CAPM re-estimated on 2010-2014 and 2015-2019
#   7. Figures: price levels and excess returns
#
# Run from the repository root:  Rscript R/02_factor_models.R
# Input:   data/prices_factors.csv   (create with R/01_build_dataset.R)
# Outputs: output/*.csv, figures/price_*.png, figures/excess_returns_*.png
# =============================================================================

suppressPackageStartupMessages({
  library(lmtest)    # coeftest, gqtest
  library(sandwich)  # vcovHC
  library(tseries)   # adf.test, jarque.bera.test
})

assets <- c(MKTX = "MarketAxess Holdings",
            FCX  = "Freeport-McMoRan",
            TSM  = "Taiwan Semiconductor Manufacturing",
            JNJ  = "Johnson & Johnson")
factors <- c("Mkt-RF", "SMB", "HML", "RMW", "CMA")
models  <- list(CAPM = factors[1], FF3 = factors[1:3], FF5 = factors[1:5])

dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# ---- 1. Data -----------------------------------------------------------------
data  <- read.csv("data/prices_factors.csv", check.names = FALSE)
dates <- as.Date(data$Date)

prices <- as.matrix(data[, names(assets)])
# Log returns in percent, to match the units of the Fama-French factors.
# Differencing drops the first month, so the factors are aligned from month 2.
returns <- diff(log(prices)) * 100
ff      <- as.matrix(data[-1, c(factors, "RF")])
rdates  <- dates[-1]
excess  <- returns - ff[, "RF"]

# ---- 2. Stationarity -----------------------------------------------------------
adf <- do.call(rbind, lapply(names(assets), function(a) {
  p <- suppressWarnings(adf.test(prices[, a]))
  r <- suppressWarnings(adf.test(returns[, a]))
  data.frame(asset = a,
             adf_price_stat  = unname(p$statistic), adf_price_p  = p$p.value,
             adf_return_stat = unname(r$statistic), adf_return_p = r$p.value)
}))
write.csv(adf, "output/adf_tests.csv", row.names = FALSE)

# ---- 3. Regressions ------------------------------------------------------------
fit_model <- function(y, x_names, rows = seq_along(y)) {
  df <- data.frame(y = y[rows], ff[rows, x_names, drop = FALSE],
                   check.names = FALSE)
  colnames(df) <- make.names(colnames(df))
  lm(y ~ ., data = df)
}

coef_rows <- list(); fit_rows <- list(); diag_rows <- list(); fits <- list()

for (a in names(assets)) {
  for (m in names(models)) {
    fit <- fit_model(excess[, a], models[[m]])
    fits[[a]][[m]] <- fit
    ols <- coeftest(fit)
    hc0 <- coeftest(fit, vcov = vcovHC(fit, type = "HC0"))
    coef_rows[[length(coef_rows) + 1]] <- data.frame(
      asset = a, model = m,
      term = c("alpha", models[[m]]),
      estimate = ols[, 1], p_ols = ols[, 4], p_hc0 = hc0[, 4],
      row.names = NULL)
    fit_rows[[length(fit_rows) + 1]] <- data.frame(
      asset = a, model = m, n = nobs(fit),
      adj_r2 = summary(fit)$adj.r.squared,
      aic = AIC(fit), bic = BIC(fit))
  }
}
coefs <- do.call(rbind, coef_rows)
fit_stats <- do.call(rbind, fit_rows)
write.csv(coefs, "output/regression_coefficients.csv", row.names = FALSE)
write.csv(fit_stats, "output/model_fit.csv", row.names = FALSE)

# ---- 4. Residual diagnostics (FF5 specification) ------------------------------
vif <- function(fit) {
  X <- model.matrix(fit)[, -1, drop = FALSE]
  sapply(seq_len(ncol(X)), function(j)
    1 / (1 - summary(lm(X[, j] ~ X[, -j]))$r.squared))
}

for (a in names(assets)) {
  fit <- fits[[a]][["FF5"]]
  u <- residuals(fit)
  gq <- sapply(c(1/3, 1/2, 2/3), function(s) gqtest(fit, point = s)$p.value)
  v <- vif(fit)
  diag_rows[[a]] <- data.frame(
    asset = a,
    resid_mean = mean(u), resid_mean_p = t.test(u)$p.value,
    gq_p_split33 = gq[1], gq_p_split50 = gq[2], gq_p_split67 = gq[3],
    ljung_box_p = Box.test(u, lag = 1, type = "Ljung-Box")$p.value,
    jarque_bera_p = jarque.bera.test(u)$p.value,
    vif_min = min(v), vif_max = max(v))
}
write.csv(do.call(rbind, diag_rows), "output/diagnostics_ff5.csv",
          row.names = FALSE)

# ---- 5/6. Robustness: CAPM by sub-period --------------------------------------
periods <- list("2010-2014" = format(rdates, "%Y") <= "2014",
                "2015-2019" = format(rdates, "%Y") >= "2015")
sub_rows <- list()
for (a in names(assets)) for (per in names(periods)) {
  fit <- fit_model(excess[, a], "Mkt-RF", which(periods[[per]]))
  ct <- coeftest(fit)
  sub_rows[[length(sub_rows) + 1]] <- data.frame(
    asset = a, period = per,
    alpha = ct[1, 1], alpha_p = ct[1, 4],
    beta = ct[2, 1], beta_p = ct[2, 4],
    adj_r2 = summary(fit)$adj.r.squared)
}
write.csv(do.call(rbind, sub_rows), "output/capm_subperiods.csv",
          row.names = FALSE)

# ---- 7. Figures ------------------------------------------------------------------
for (a in names(assets)) {
  png(sprintf("figures/price_%s.png", tolower(a)), width = 1600, height = 800,
      res = 200)
  plot(dates, prices[, a], type = "l", lwd = 1.5,
       main = sprintf("%s adjusted price (2010-2019)", a),
       xlab = "", ylab = "Price (USD)")
  grid()
  dev.off()

  png(sprintf("figures/excess_returns_%s.png", tolower(a)), width = 1600,
      height = 800, res = 200)
  plot(rdates, excess[, a], type = "l", lwd = 1.5, col = "steelblue",
       main = sprintf("%s monthly excess log return (%%)", a),
       xlab = "", ylab = "Excess return (%)")
  abline(h = 0, col = "grey50", lty = 2)
  grid()
  dev.off()
}

# ---- Console summary ----------------------------------------------------------------
fmt <- function(x) formatC(x, format = "f", digits = 3)
cat("\nAlpha (% per month) by model, classical OLS p-values in brackets\n")
for (a in names(assets)) {
  s <- subset(coefs, asset == a & term == "alpha")
  cat(sprintf("  %-5s %s\n", a,
              paste(sprintf("%s %s [%s]", s$model, fmt(s$estimate), fmt(s$p_ols)),
                    collapse = "   ")))
}
cat("\nAdjusted R^2 / AIC\n")
print(transform(fit_stats, adj_r2 = round(adj_r2, 3), aic = round(aic, 1),
                bic = round(bic, 1)), row.names = FALSE)
cat("\nTables written to output/, figures to figures/\n")
