library(ggplot2)
library(xts)

source("american_trees.R")

df <- read.csv("data/SPY.csv")
df$Dates <- as.Date(df$Dates, format = "%m/%d/%Y")
SPY_prices <- xts(df$PX_LAST, order.by = df$Dates)
SPY_prices <- SPY_prices["2026-11-16/2026-12-04"]
maturity_date <- as.Date("2026-12-04")

# Get initial stock price from data
S_0 <- as.numeric(SPY_prices[1])

delta_hedge_table <- data.frame()

num_days <- min(14, nrow(SPY_prices))
option_prices <- numeric(num_days)
stock_prices <- numeric(num_days)
hedge_shares <- numeric(num_days)

for (i in seq_len(num_days)) {
  current_date <- index(SPY_prices)[i]
  current_price <- as.numeric(SPY_prices[i])

  days_till_maturity <- num_days - i
  T_remaining <- as.integer(maturity_date - current_date) / 365
  if (days_till_maturity == 0) {
    current_put_price <- max(740 - current_price, 0)
    current_delta <- if (current_price < 740) -1 else 0
  } else {
    option_greeks <- american_bin_tree(T = T_remaining,
                                       n = 100,
                                       S_0 = current_price,
                                       K = c(740),
                                       r = 0.03994175,
                                       q_div = 0,
                                       sigma = 0.2203486,
                                       get_vega = FALSE,
                                       d_sigma = 0.01)

    current_delta <- option_greeks$put$Delta
    current_put_price <- option_greeks$put$Put
  }

  # 1 put option = 100 shares contract, so delta is per share
  # Expiration delta is pre-settlement; no stock position remains afterward.
  shares_held <- if (days_till_maturity == 0) 0 else -current_delta
  # Convert to actual shares (1 option = 100 shares)
  shares_held_total <- shares_held * 100
  # Cost of shares purchased/held
  shares_cost <- shares_held_total * current_price
  shares_closed <- if (days_till_maturity == 0 && i > 1) hedge_shares[i - 1] else 0
  close_trade_cash_flow <- shares_closed * current_price
  option_prices[i] <- current_put_price
  stock_prices[i] <- current_price
  hedge_shares[i] <- shares_held_total

  delta_hedge_table <- rbind(delta_hedge_table, data.frame(
    Day = i,
    Date = as.character(current_date),
    Days_Till_Maturity = days_till_maturity,
    Stock_Price = round(current_price, 2),
    Put_Price = round(current_put_price, 4),
    Delta = round(current_delta, 6),
    Shares_to_Hold = round(shares_held_total, 2),
    Cost_of_Shares = round(shares_cost, 2),
    Shares_Closed = round(shares_closed, 2),
    Close_Trade_Cash_Flow = round(close_trade_cash_flow, 2)
  ))
}

daily_hedged_pnl <- rep(NA_real_, num_days)
if (num_days > 1) {
  daily_hedged_pnl[2:num_days] <-
    100 * diff(option_prices) +
    hedge_shares[1:(num_days - 1)] * diff(stock_prices)
}
cumulative_hedged_pnl <- c(0, cumsum(daily_hedged_pnl[-1]))
unhedged_pnl <- 100 * max(740 - stock_prices[num_days], 0) -
  100 * option_prices[1]

delta_hedge_table$Daily_Hedged_PnL <- round(daily_hedged_pnl, 2)
delta_hedge_table$Cumulative_Hedged_PnL <- round(cumulative_hedged_pnl, 2)

cat("\n\nDelta Hedge Table:\n")
print(delta_hedge_table)
cat("\nUnhedged long put P&L at maturity: $", round(unhedged_pnl, 2), "\n", sep = "")
cat("Cumulative delta-hedged P&L at maturity: $",
    round(cumulative_hedged_pnl[num_days], 2), "\n", sep = "")





# Calculate daily hedge adjustments
plot_data <- delta_hedge_table

plot_data$Date <- as.Date(plot_data$Date)

# Shares purchased (+) or sold (-)
plot_data$Shares_Traded <- c(
  plot_data$Shares_to_Hold[1],
  diff(plot_data$Shares_to_Hold)
)

# Daily hedge adjustment bar chart
hedge_adjustment_plot <- ggplot(
  plot_data,
  aes(x = factor(Date, levels = sort(unique(Date))),
      y = Shares_Traded,
      fill = Shares_Traded >= 0)
) +

  geom_col(width = 0.7) +

  geom_hline(
    yintercept = 0,
    color = "black",
    linewidth = 0.5
  ) +

  scale_fill_manual(
    values = c(
      "TRUE" = "#287D69",
      "FALSE" = "#C76D65"
    ),
    labels = c(
      "TRUE" = "Shares Purchased",
      "FALSE" = "Shares Sold"
    ),
    name = "Hedge Adjustment"
  ) +

  scale_x_discrete(
    labels = function(dates) format(as.Date(dates), "%b %d")
  ) +

  labs(
    title = "Daily Delta Hedge Adjustments",
    x = "Trading Date",
    y = "Number of SPY Shares Traded"
  ) +

  theme_minimal(base_size = 12) +

  theme(
    plot.title = element_text(
      face = "bold",
      hjust = 0.5
    ),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(hedge_adjustment_plot)

# Export
ggsave(
  "daily_hedge_adjustments.png",
  hedge_adjustment_plot,
  width = 10,
  height = 5.5,
  dpi = 300
)
