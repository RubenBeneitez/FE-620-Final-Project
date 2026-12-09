library(quantmod)

df <- read.csv("data/SPY.csv")
df$Dates <- as.Date(df$Dates, format = "%m/%d/%Y")
prices <- xts(df$PX_LAST, order.by = df$Dates)
prices <- prices["/2026-11-13"]   #this date b/c 11/16 is monday

u <- diff(log(prices))


u12 <- u["2025-11-13/2026-11-13"]
u6 <- u["2026-05-18/2026-11-13"]
u3 <- u["2026-08-18/2026-11-13"]
u1 <- u["2026-10-16/2026-11-13"]
u.5 <- u["2026-11-02/2026-11-13"]

trading_days <- c(length(u12), length(u6), length(u3), length(u1), length(u.5))
window_start_dates <- as.Date(c(
  "2025-11-13", "2026-05-18", "2026-08-18", "2026-10-16", "2026-11-02"
))
calendar_days <- as.numeric(as.Date("2026-11-13") - window_start_dates)
sigma_252 <- c(sd(u12), sd(u6), sd(u3), sd(u1), sd(u.5)) * sqrt(252) * 100

vol_table <- data.frame(
  Window = c("12m", "6m", "3m", "1m", "0.5m"),
  Days = trading_days,
  Sigma = sigma_252,
  Calendar_Days = calendar_days,
  Sigma_Cal_365 = sigma_252 * sqrt(
    (trading_days / 252) / (calendar_days / 365)
  )
)
vol_table$Error <- vol_table$Sigma / sqrt(2 * vol_table$Days)
vol_table

