# =============================================================================
# Momentum Long-Short Strategy: build, backtest, and evaluate
# -----------------------------------------------------------------------------
# Workflow:
#   1. Download monthly prices for a universe of stocks
#   2. Compute the 12-1 month momentum signal (skip most recent month)
#   3. Each month: long top quantile, short bottom quantile (dollar-neutral)
#   4. Build the strategy return series (out-of-sample by construction)
#   5. Evaluate: annualised return/vol, Sharpe, max drawdown, hit rate
#   6. Regress strategy returns on Fama-French factors to test for alpha
#   7. Plot cumulative performance vs. the benchmark
#
# NOTE: This is a research backtest. It ignores transaction costs,
#       short-borrow availability, and survivorship bias unless you add them.
# =============================================================================

# ---- 0. Setup ---------------------------------------------------------------
# install.packages(c("quantmod", "PerformanceAnalytics", "xts", "zoo"))
library(quantmod)
library(xts)
library(zoo)

set.seed(1)

# ---- 1. Parameters (edit these) ---------------------------------------------
# Universe: needs breadth so quantile sorts are meaningful (aim for 30+).
# Replace with a larger list (e.g. S&P 500 constituents) for a serious study.
tickers <- c(
  "AAPL","MSFT","AMZN","GOOGL","META","NVDA","TSLA","JPM","JNJ","V",
  "PG","HD","MA","BAC","DIS","ADBE","CRM","NFLX","KO","PEP",
  "CSCO","INTC","XOM","CVX","WMT","MCD","NKE","WFC","T","VZ",
  "ABT","ORCL","COST","TXN","QCOM","IBM","GE","CAT","BA","MMM",
  "GS","CVS","UNH","PFE","MRK"
)
benchmark_ticker <- "^GSPC"      # S&P 500 as benchmark / market proxy

start_date  <- "2010-01-01"
end_date    <- "2023-12-31"

formation   <- 12   # months in the momentum lookback window
skip        <- 1    # months to skip just before holding (avoid 1m reversal)
quantile_p  <- 0.20 # top/bottom 20% form the long/short legs
ann_factor  <- 12   # monthly data -> annualise with 12

# Ken French 5-factor CSV, saved by R/01_build_dataset.R.
ff_file     <- "data/F-F_Research_Data_5_Factors_2x3.csv"

# ---- 2. Download prices and compute monthly returns -------------------------
get_monthly_returns <- function(symbols, from, to) {
  rets <- list()
  for (sym in symbols) {
    px <- tryCatch(
      getSymbols(sym, from = from, to = to,
                 periodicity = "monthly", auto.assign = FALSE),
      error = function(e) { message("skip ", sym, ": ", conditionMessage(e)); NULL }
    )
    if (is.null(px)) next
    adj <- Ad(px)                       # adjusted close
    r   <- diff(log(adj))               # log returns
    colnames(r) <- sym
    rets[[sym]] <- r
  }
  do.call(merge, rets)
}

message("Downloading universe ...")
ret <- get_monthly_returns(tickers, start_date, end_date)
ret <- ret[-1, ]                        # drop first NA row from diff()

message("Downloading benchmark ...")
bench_px  <- getSymbols(benchmark_ticker, from = start_date, to = end_date,
                        periodicity = "monthly", auto.assign = FALSE)
bench_ret <- diff(log(Ad(bench_px)))[-1, ]
colnames(bench_ret) <- "BENCH"

# ---- 3. Momentum signal: cumulative return over formation window, skipping
#         the most recent `skip` month(s). Computed only from PAST data. -------
# Simple-return version of cumulative momentum (more standard than log here).
simple_ret <- exp(ret) - 1
n          <- nrow(ret)

momentum <- xts(matrix(NA, nrow = n, ncol = ncol(ret)),
                order.by = index(ret))
colnames(momentum) <- colnames(ret)

for (t in (formation + skip + 1):n) {
  window_start <- t - formation - skip + 1   # e.g. t-12 (with skip=0)
  window_end   <- t - skip - 1               # skip most recent month(s)
  block <- simple_ret[window_start:window_end, ]
  # cumulative return over the window for each asset
  momentum[t, ] <- apply(block, 2, function(x) prod(1 + x, na.rm = FALSE) - 1)
}

# ---- 4. Form portfolio and compute strategy returns -------------------------
# At end of month t we observe momentum[t]; we HOLD during month t+1.
strat_ret <- xts(rep(NA, n), order.by = index(ret)); colnames(strat_ret) <- "LS"
n_long_avg <- n_short_avg <- 0; periods <- 0

for (t in (formation + skip + 1):(n - 1)) {
  sig <- momentum[t, ]
  sig <- sig[, !is.na(sig)]
  if (ncol(sig) < 5) next                      # need enough names to sort

  scores <- as.numeric(sig); names(scores) <- colnames(sig)
  hi <- quantile(scores, 1 - quantile_p, na.rm = TRUE)
  lo <- quantile(scores, quantile_p,     na.rm = TRUE)

  longs  <- names(scores)[scores >= hi]
  shorts <- names(scores)[scores <= lo]
  if (length(longs) == 0 || length(shorts) == 0) next

  # next-month returns (the held period) -> no look-ahead
  fwd <- simple_ret[t + 1, ]
  long_r  <- mean(as.numeric(fwd[, longs]),  na.rm = TRUE)
  short_r <- mean(as.numeric(fwd[, shorts]), na.rm = TRUE)

  # dollar-neutral: equal weight long minus equal weight short
  strat_ret[t + 1] <- long_r - short_r
  n_long_avg  <- n_long_avg  + length(longs)
  n_short_avg <- n_short_avg + length(shorts)
  periods     <- periods + 1
}

strat_ret <- strat_ret[!is.na(strat_ret)]
cat(sprintf("Backtest periods: %d | avg longs: %.1f | avg shorts: %.1f\n",
            periods, n_long_avg / periods, n_short_avg / periods))

# ---- 5. Performance statistics ----------------------------------------------
perf_stats <- function(r, rf = 0, af = 12) {
  r  <- as.numeric(r)
  mu <- mean(r); sd <- sd(r)
  ann_ret <- mu * af
  ann_vol <- sd * sqrt(af)
  sharpe  <- (mu - rf) / sd * sqrt(af)
  cum     <- cumprod(1 + r)
  dd      <- cum / cummax(cum) - 1
  list(ann_return = ann_ret, ann_vol = ann_vol, sharpe = sharpe,
       max_drawdown = min(dd), hit_rate = mean(r > 0))
}

st <- perf_stats(strat_ret, af = ann_factor)
cat("\n--- Long-Short Momentum performance ---\n")
cat(sprintf("Annualised return : %6.2f%%\n", 100 * st$ann_return))
cat(sprintf("Annualised vol    : %6.2f%%\n", 100 * st$ann_vol))
cat(sprintf("Sharpe ratio      : %6.2f\n",   st$sharpe))
cat(sprintf("Max drawdown      : %6.2f%%\n", 100 * st$max_drawdown))
cat(sprintf("Hit rate          : %6.2f%%\n", 100 * st$hit_rate))

# ---- 6. Factor attribution: does the strategy earn alpha vs FF5? ------------
# The Ken French CSV has metadata/annual blocks. We locate the monthly section.
read_ff5_monthly <- function(path) {
  raw <- readLines(path)
  # monthly rows look like: 196307, <numbers>  (YYYYMM at line start)
  data_lines <- grep("^[[:space:]]*[0-9]{6},", raw)
  hdr_line   <- min(data_lines) - 1
  hdr <- strsplit(trimws(raw[hdr_line]), ",")[[1]]
  hdr <- hdr[hdr != ""]
  df  <- read.csv(text = raw[data_lines], header = FALSE,
                  stringsAsFactors = FALSE)
  colnames(df) <- c("date", hdr)
  df$date <- as.Date(paste0(df$date, "01"), format = "%Y%m%d")
  # FF factors are in percent -> convert to decimals
  df[ , -1] <- df[ , -1] / 100
  df
}

if (file.exists(ff_file)) {
  ff <- read_ff5_monthly(ff_file)
  ff_xts <- xts(ff[ , -1], order.by = ff$date)
  # align month-ends: match by year-month
  ym  <- format(index(strat_ret), "%Y-%m")
  ffm <- format(index(ff_xts),    "%Y-%m")
  idx <- match(ym, ffm)
  reg_df <- data.frame(
    LS  = as.numeric(strat_ret),
    Mkt = as.numeric(ff_xts$`Mkt-RF`)[idx],
    SMB = as.numeric(ff_xts$SMB)[idx],
    HML = as.numeric(ff_xts$HML)[idx],
    RMW = as.numeric(ff_xts$RMW)[idx],
    CMA = as.numeric(ff_xts$CMA)[idx]
  )
  reg_df <- reg_df[complete.cases(reg_df), ]
  ff_fit <- lm(LS ~ Mkt + SMB + HML + RMW + CMA, data = reg_df)
  cat("\n--- FF5 factor regression of strategy returns ---\n")
  print(summary(ff_fit))
  cat(sprintf("Annualised alpha  : %6.2f%% (monthly intercept x 12)\n",
              100 * coef(ff_fit)[["(Intercept)"]] * ann_factor))
} else {
  message("FF file not found: ", ff_file, " -- skipping factor regression.")
}

# ---- 7. Plot cumulative performance vs benchmark ----------------------------
common <- index(strat_ret)
bench_aligned <- bench_ret[common]
bench_simple  <- exp(bench_aligned) - 1

cum_strat <- cumprod(1 + as.numeric(strat_ret))
cum_bench <- cumprod(1 + as.numeric(bench_simple))

plot(common, cum_strat, type = "l", lwd = 2, col = "steelblue",
     main = "Cumulative Growth of $1: Momentum L/S vs S&P 500",
     xlab = "Date", ylab = "Growth of $1",
     ylim = range(c(cum_strat, cum_bench), na.rm = TRUE))
lines(common, cum_bench, lwd = 2, col = "firebrick")
legend("topleft", legend = c("Momentum L/S", "S&P 500"),
       col = c("steelblue", "firebrick"), lwd = 2, bty = "n")

# ---- 8. Next steps to make it PM-grade --------------------------------------
#   * Expand universe to full index constituents (handle survivorship bias)
#   * Add transaction costs: cost * turnover each rebalance
#   * Use out-of-sample / rolling windows for any parameter tuning
#   * Try other signals (value, quality, low-vol) and combine them
#   * Report rolling Sharpe and drawdown, not just full-sample numbers
# =============================================================================
