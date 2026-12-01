library(quantmod)
getSymbols("SPY", from = "2026-05-01", to = "2026-11-14" )
head(SPY)
prices <- Ad(SPY)
prices <- prices["/2026-11-13"]
tail(SPY)


#LOG RETURNS
u <- na.omit(diff(log(prices)))
head(u)

#Volatility for 3 months

u3 <- u["2026-08-14/2026-11-13"]
s <- sd(u3)
sigma <- s*sqrt(252)
n <- length(u3)
error <- sigma / sqrt(2 * n)
c(days = n, sigma = sigma, error = error)

#all three windows

# 6 months
u6 <- u["2026-05-14/2026-11-13"]
sigma6 <- sd(u6) * sqrt(252)
err6 <- sigma6 / sqrt(2 * length(u6))

# 3 months
u3 <- u["2026-08-14/2026-11-13"]
sigma3 <- sd(u3) * sqrt(252)
err3 <- sigma3 / sqrt(2 * length(u3))

# 1 month
u1 <- u["2026-10-14/2026-11-13"]
sigma1 <- sd(u1) * sqrt(252)
err1 <- sigma1 / sqrt(2 * length(u1))

# Table
vol_table <- data.frame(
  Window = c("6m", "3m", "1m"),
  Days   = c(length(u6), length(u3), length(u1)),
  Sigma  = c(sigma6, sigma3, sigma1) * 100,
  Error  = c(err6, err3, err1) * 100
)
vol_table
