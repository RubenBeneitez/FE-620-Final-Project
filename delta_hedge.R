source("main.R")

df <- read.csv("data/SPY.csv")
df$Dates <- as.Date(df$Dates, format = "%m/%d/%Y")
SPY_prices <- xts(df$PX_LAST, order.by = df$Dates)
SPY_prices <- SPY_prices["2026-11-16/2026-12-04"]

# Get initial stock price from data
S_0 <- as.numeric(SPY_prices[1])

# Calculate initial option price and delta
option_calcs <- american_bin_tree(T = 13/252,
                                  n = 100,
                                  S_0 = S_0,
                                  K = c(740),
                                  r = 0.03994175,
                                  q_div = 0.0104,
                                  sigma = 22.96610,
                                  get_vega = T,
                                  d_sigma = 0.01)

delta_hedge_table <- data.frame()

num_days <- min(14, nrow(SPY_prices))

for (i in seq_len(num_days)) {
  current_date <- index(SPY_prices)[i]
  current_price <- as.numeric(SPY_prices[i])

  days_till_maturity <- 13 - (i - 1)
  T_remaining <- days_till_maturity / 252
  if (days_till_maturity == 0) {
    current_put_price <- max(740 - current_price, 0)
    current_delta <- if (current_price < 740) -1 else 0
  } else {
    option_greeks <- american_bin_tree(T = T_remaining,
                                       n = 100,
                                       S_0 = current_price,
                                       K = c(740),
                                       r = 0.03994175,
                                       q_div = 0.0104,
                                       sigma = 22.96610,
                                       get_vega = FALSE,
                                       d_sigma = 0.01)

    current_delta <- option_greeks$put$Delta
    current_put_price <- option_greeks$put$Put
  }

  # 1 put option = 100 shares contract, so delta is per share
  shares_held <- -current_delta
  # Convert to actual shares (1 option = 100 shares)
  shares_held_total <- shares_held * 100

  # Cost of shares purchased/held
  shares_cost <- shares_held_total * current_price

  delta_hedge_table <- rbind(delta_hedge_table, data.frame(
    Day = i,
    Date = as.character(current_date),
    Days_Till_Maturity = days_till_maturity,
    Stock_Price = round(current_price, 2),
    Put_Price = round(current_put_price, 4),
    Delta = round(current_delta, 6),
    Shares_to_Hold = round(shares_held_total, 2),
    Cost_of_Shares = round(shares_cost, 2)
  ))
}

cat("\n\nDelta Hedge Table:\n")
print(delta_hedge_table)
