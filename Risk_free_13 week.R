library(quantmod)
getSymbols("^IRX", from = "2026-10-16", to = "2026-11-17")

IRX$IRX.Close                              # 1 month of daily rates
r_pct <- as.numeric(Cl(IRX)["2026-11-16"]) # value on valuation date
r <- r_pct / 100                          
r

plot(Cl(IRX), main = "13-week T-bill rate, Oct 16 - Nov 16, 2026")  

r_pct
r
