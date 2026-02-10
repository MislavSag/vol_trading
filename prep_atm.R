library(data.table)

# Import options
atm_options = fread("data/options.csv")

# Identify ATM Options
atm_options[, atm_diff := abs(strike - stkPx)]
setorder(atm_options, ticker, trade_date, expirDate, atm_diff)
atm_options = atm_options[, first(.SD), by = .(ticker, trade_date, expirDate)]

# Calculate ATM Straddle Implied Volatility
atm_options[, atm_iv := (cMidIv + pMidIv) / 2]

# Calculate days to expiration
atm_options[, days_to_expiry := yte * 365]

# Keep data ordered for faster within-group lookups
setkey(atm_options, ticker, trade_date, days_to_expiry)

# My Way to calculate Constant maturity IV term structure
dte   = c(21, 30, 60, 90, 120, 180, 270, 365)
cols = paste0("IV", dte, "D")
# test = options[1:1000]
atm_options[, (cols) := {
  # Your 1/distance weighting between the nearest maturities simplifies to
  # standard linear interpolation between (near, far).
  x = days_to_expiry
  y = atm_iv
  ok = is.finite(x) & is.finite(y)
  if (!any(ok)) {
    as.list(rep(NA_real_, length(dte)))
  } else {
    xok = x[ok]
    yok = y[ok]
    # approx() needs at least 2 unique x values; if we only have one, just clamp to it
    if (length(unique(xok)) < 2L) {
      as.list(rep(yok[1], length(dte)))
    } else {
      as.list(approx(x = xok, y = yok, xout = dte, rule = 2, ties = mean)$y)
    }
  }
}, by = .(ticker, trade_date)]

# Save 
fwrite(atm_options, "data/atm_options.csv")
