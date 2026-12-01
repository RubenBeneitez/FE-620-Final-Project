divs <- getDividends("SPY", from = "2025-11-16", to = "2026-11-15")
divs                                   # dividend and its date
total <- sum(divs)                     # total over 12 months

S0 <- as.numeric(Cl(SPY)["2026-11-13"])  # SPY close on Nov 13

q <- total / S0
c(total = total, S0 = S0, q = q)
