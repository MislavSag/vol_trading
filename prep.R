library(data.table)
library(finutils)
library(arrow)


# Get all paths for 2022 and 2023
paths = paste0("F:/data/option/", 2022:2024)
files = unlist(lapply(paths, list.files, full.names = TRUE))

# Filtering process in the paper:
# For both implied volatility measures we use ATM straddle implied volatilities
# computed as the average volatility of the put and call options closest to
# at-the-money which survive the following filters:
# (1) The underlying equity has a closing price of at least $10;
# (2) The option price must not violate arbitrage conditions;
# (3) The option must have a non-zero bid;
# (4) The absolute value of the delta must be between 0.35 and 0.65; and
# (5) The implied volatility must be between 3% and 200%.
filter_options = function(dt) {
  # apply filter 1
  dt = dt[stkPx > 10]
  # apply filter 2
  dt = dt[abs(cBidPx - cAskPx) > 0]
  dt = dt[abs(pBidPx - pAskPx) > 0]
  # apply filter 3
  dt = dt[cBidPx > 0]
  dt = dt[pBidPx > 0]
  # apply filter 4
  dt = dt[abs(delta) > 0.35 & abs(delta) < 0.65]
  # apply filter 5
  dt = dt[cBidIv > 0.03 & cBidIv < 2] # IMPORTANT: IT WAS 0.3 before - BUG
  dt = dt[pBidIv > 0.03 & pBidIv < 2] # IMPORTANT: IT WAS 0.3 before - BUG

  return(dt)
}

# Read sample
dt = lapply(files, function(x) {
  print(x)
  x = fread(x, na.strings="NaN", fill=TRUE, sep=",")
  x[, delta := as.numeric(delta)]
  filter_options(x)
})
dt = rbindlist(dt)

# Order
setorder(dt, ticker, trade_date)

# Data types
dt[, let(
  expirDate = as.IDate(as.Date(expirDate, format = "%m/%d/%Y")),
  trade_date = as.IDate(as.Date(trade_date, format = "%m/%d/%Y"))
)]

# Save 
fwrite(dt, "data/options.csv")
