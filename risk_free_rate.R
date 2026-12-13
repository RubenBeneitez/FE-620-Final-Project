library(xts)

tb <- read.csv("data/tbill_4week.csv")
head(tb)

tb$Date <- as.Date(tb$Date, format = "%m/%d/%Y")
rate <- xts(tb$PX_LAST, order.by = tb$Date)

val_date <- as.Date("2026-11-16")
y_bey <- as.numeric(rate[val_date]) / 100
r_cc <- (365 / 28) * log(1 + y_bey * (28 / 365))
c(y_bey_pct = y_bey * 100, r_cc_pct = r_cc * 100)

plot_start <- val_date - 15
plot_end <- val_date + 15
rate_month <- rate[paste0(plot_start, "/", plot_end)]

png("tbill_4week.png", width = 1200, height = 800, res = 150)

plot(rate_month,
     main = "4-Week T-bill yield (Bloomberg USGG1M)",
     xlab = "Date",
     ylab = "Yield (%)")
dev.off()
