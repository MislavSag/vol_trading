library(data.table)
library(finutils)
library(ggplot2)


# Import ATM optoins
options = fread("data/atm_options.csv")

# Import data
tickers = options[, tolower(unique(ticker))]
tickers = c(tickers, paste0(tickers, ".1"))
tickers = c(tickers, paste0(tickers, ".2"))
prices = qc_daily_parquet(
  file_path = file.path("C:/Users/Mislav/qc_snp/data", "all_stocks_daily"),
  symbols = tickers,
  etfs = FALSE,
  # etf_cons = "spy",
  min_obs = 252,
  price_threshold = 1e-008,
  duplicates = "fast",
  add_dv_rank = FALSE 
)

# Be aware the key is set
key(prices)

# Fix symbol column
prices[, opt_symbol := gsub("\\..*", "", toupper(symbol))]
max_dates = prices[, .(max_date = max(date)), by = .(opt_symbol, symbol)]
one_symbol_per_ajd = max_dates[ , .SD[which.max(max_date)], by = opt_symbol]
prices = prices[one_symbol_per_ajd, on = .(opt_symbol, symbol), nomatch = 0]
prices[, symbol := gsub("\\..*", "", toupper(symbol))]
prices[, opt_symbol := NULL]
ggplot(prices[symbol == "AAPL", .(symbol, date, close)], aes(x = date, y = close, color = symbol)) +
  geom_line()

# Check duplicates in prices
anyDuplicated(prices, by = c("symbol", "date"))

# Calculate returns
setorder(prices, symbol, date)
prices[, returns := close / shift(close) - 1, by = symbol]
prices[, logret  := log(close) - log(shift(close)), by = symbol]

# Rolling realized volatility (annualized; uses RMS of daily log-returns)
# Map calendar days-to-expiry to ~trading-day windows (252 trading days / year, 365 calendar).
td = function(d) as.integer(round(d * 252 / 365))
prices[, RV21D  := sqrt(252 * frollmean(logret^2, n = 21,      na.rm = TRUE)), by = symbol] # ~1 trading month
prices[, RV30D  := sqrt(252 * frollmean(logret^2, n = td(30),  na.rm = TRUE)), by = symbol] # matches IV30D tenor
prices[, RV180D := sqrt(252 * frollmean(logret^2, n = td(180), na.rm = TRUE)), by = symbol] # matches IV180D tenor
prices[, RV252D := sqrt(252 * frollmean(logret^2, n = 252,     na.rm = TRUE)), by = symbol] # ~1 trading year

# Backwards-compatible name (was 252d realized vol)
prices[, RVLT := RV252D]

# Inspect realized volatiltiy
prices[, hist(RVLT)]
prices[, summary(RVLT)]

# Create rank by volume for every date
prices[, dollar_vol_rank := frankv(close_raw * volume, order = -1L), by = date]
prices[date == sample(prices[, unique(date)], 1)][order(dollar_vol_rank)][1:20]

# Merge realized volatility
options_dt = merge(
  options,
  prices[, .(symbol, date, RVLT, RV21D, RV30D, RV180D, RV252D, close, open, dollar_vol_rank)],
  by.x = c("ticker", "trade_date"),
  by.y = c("symbol", "date"),
  all.x = TRUE,
  all.y = FALSE
)

# Save for downstream scripts (e.g., trade_slope.R)
fwrite(options_dt, "data/atm_options_wth_rv.csv")
