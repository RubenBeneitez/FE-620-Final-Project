library(xts)

tb <- read.csv("tbill_4week.csv", skip = 5)
head(tb)

tb$Date <- as.Date(tb$Date, format = "%m/%d/%Y")   # "12/2/2026" -> date
rate <- xts(tb$PX_LAST, order.by = tb$Date)

val_date <- as.Date("2026-11-16")
r_pct  <- as.numeric(rate[val_date])               # value on Nov 16
r      <- r_pct / 100
r_cont <- log(1 + r)
c(r_pct = r_pct, r = r, r_cont = r_cont) * 100

plot(rate[paste0(val_date - 31, "/", val_date)],
     main = "1-month T-bill yield (Bloomberg USGG1M)")

