library(quantmod) 

df <- read.csv("data/SPY.csv")
df$Dates <- as.Date(df$Dates, format = "%m/%d/%Y")
prices <- xts(df$PX_CLOSE_1D, order.by = df$Dates)         # make a time series
prices <- prices["/2026-11-16"]

u <- na.omit(diff(log(prices)))

u12 <- u["2025-11-14/2026-11-16"]
u6 <- u["2026-05-19/2026-11-16"]
u3 <- u["2026-08-19/2026-11-16"]
u1 <- u["2026-10-19/2026-11-16"]
u.5 <- u["2026-11-03/2026-11-16"]

vol_table <- data.frame(
  Window = c("12m", "6m", "3m", "1m", "0.5m"),
  Days   = c(length(u12), length(u6), length(u3), length(u1), length(u.5)),
  Sigma  = c(sd(u12), sd(u6), sd(u3), sd(u1), sd(u.5)) * sqrt(252) * 100
)
vol_table$Error <- vol_table$Sigma / sqrt(2 * vol_table$Days)
vol_table
