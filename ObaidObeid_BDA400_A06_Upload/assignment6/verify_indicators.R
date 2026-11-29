# Base-R verification without package loading or Yahoo Finance access.
# Run from the assignment6 folder: source("verify_indicators.R")
expressions <- parse("app.R")
test_env <- new.env(parent = baseenv())
helpers <- c("aligned_sma", "dashboard_ema", "dashboard_rsi", "ma_crossing_signals")
for (expression in expressions) {
  if (is.call(expression) && identical(expression[[1]], as.name("<-")) &&
      is.symbol(expression[[2]]) && as.character(expression[[2]]) %in% helpers) {
    eval(expression, envir = test_env)
  }
}
stopifnot(all(vapply(helpers, exists, logical(1), envir = test_env, inherits = FALSE)))
log <- capture.output(with(test_env, {
  stopifnot(isTRUE(all.equal(aligned_sma(c(2, 4, 6), 2), c(NA_real_, 3, 5))))
  stopifnot(all(is.na(aligned_sma(c(2, 4), 3))))
  cat("SMA alignment and short-history checks passed.\n")
  stopifnot(isTRUE(all.equal(dashboard_ema(c(2, 4, 6), 3), c(2, 3, 4.5))))
  cat("EMA known-result check passed.\n")
  stopifnot(all(is.na(dashboard_rsi(1:10, 14))))
  stopifnot(all(dashboard_rsi(1:6, 3)[4:6] == 100))
  stopifnot(all(dashboard_rsi(6:1, 3)[4:6] == 0))
  stopifnot(all(dashboard_rsi(rep(5, 6), 3)[4:6] == 50))
  cat("RSI warm-up, rising, falling, and flat-series checks passed.\n")
  m <- dashboard_ema(c(100, 105, 110), 3) - dashboard_ema(c(100, 105, 110), 5)
  sig <- dashboard_ema(m, 2)
  stopifnot(isTRUE(all.equal(m, c(0, 5/6, 65/36))))
  stopifnot(isTRUE(all.equal(sig, c(0, 5/9, 25/18))))
  stopifnot(isTRUE(all.equal(m - sig, c(0, 5/18, 5/12))))
  cat("MACD, signal, and histogram known-result checks passed.\n")
  stopifnot(identical(
    ma_crossing_signals(c(NA, 1, 3, 1, 3), c(NA, 2, 2, 2, 2)),
    c("Unavailable", "Hold", "Buy", "Sell", "Buy")))
  stopifnot(identical(ma_crossing_signals(c(3, 3), c(2, 2)), c("Hold", "Hold")))
  stopifnot(identical(ma_crossing_signals(c(2, 3, 2, 1), rep(2, 4)),
                      c("Hold", "Buy", "Hold", "Sell")))
  stopifnot(identical(ma_crossing_signals(numeric(0), numeric(0)), character(0)))
  cat("Crossing direction, equality, initial-state, and empty-series checks passed.\n")
  values <- c(2, 4, 3, 6, 5, 8, 4, 9)
  for (n in 4:length(values)) {
    short_all <- aligned_sma(values, 2)
    long_all <- aligned_sma(values, 3)
    prefix <- values[seq_len(n)]
    stopifnot(identical(
      ma_crossing_signals(short_all, long_all)[seq_len(n)],
      ma_crossing_signals(aligned_sma(prefix, 2), aligned_sma(prefix, 3))))
  }
  cat("Signals do not depend on future observations: prefix checks passed.\n")
  cat("All verification groups passed.\n")
}))
cat(log, sep = "\n")
writeLines(log, "verification_results.txt")
