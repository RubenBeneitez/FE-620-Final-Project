library(quantmod) 

df <- read.csv(file.choose())            
df$Date <- as.Date(df$Date)                         
prices <- xts(df$Close, order.by = df$Date)         # make a time series
prices <- prices["/2026-11-13"]                     # up to Nov 13

u <- na.omit(diff(log(prices)))                     

u6 <- u["2026-05-14/2026-11-13"]
u3 <- u["2026-08-14/2026-11-13"]
u1 <- u["2026-10-14/2026-11-13"]

vol_table <- data.frame(
  Window = c("6m", "3m", "1m"),
  Days   = c(length(u6), length(u3), length(u1)),
  Sigma  = c(sd(u6), sd(u3), sd(u1)) * sqrt(252) * 100
)
vol_table$Error <- vol_table$Sigma / sqrt(2 * vol_table$Days)
vol_table
