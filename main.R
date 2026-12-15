
source("trees.R")

a = american_bin_tree(T = 8/252,
                    n = 100,
                    S_0 = 739.95,
                    K = c(730,735,740,745,750),
                    r = 0.03994175,
                    q_div = 0,
                    sigma = 0.2203486,
                    get_vega = T,
                    d_sigma = 0.01)

a$call
a$put


b = american_tri_tree(T = 8/252,
                      n = 100,
                      S_0 = 739.95,
                      K = c(730,735,740,745,750),
                      r = 0.03994175,
                      q_div = 0,
                      sigma = 0.2203486,
                      get_vega = T,
                      d_sigma = 0.01)

b$call
b$put


c = american_tri_tree(T = 13/252,
                      n = 100,
                      S_0 = 739.95,
                      K = c(600,650,675,700,710,720,730,740,750,760,770,780,790,800,850,900),
                      r = 0.03994175,
                      q_div = 0,
                      sigma = 0.2203486,
                      get_vega = T,
                      d_sigma = 0.01)

c$call
c$put


## Computation of greeks
## Delta
plot(c$call$Strike,c$call$Delta, type = "o", main = "Delta vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Delta ($)")
plot(c$put$Strike,c$put$Delta, type = "o", main = "Delta vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Delta ($)")

## Gamma
plot(c$call$Strike,c$call$Gamma, type = "o", main = "Gamma vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Gamma ($)")
plot(c$put$Strike,c$put$Gamma, type = "o", main = "Gamma vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Gamma ($)")

## Theta
plot(c$call$Strike,c$call$Theta, type = "o", main = "Theta vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Theta ($)")
plot(c$put$Strike,c$put$Theta, type = "o", main = "Theta vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Theta ($)")

## Vega
plot(c$call$Strike,c$call$Vega, type = "o", main = "Vega vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Vega ($)")
plot(c$put$Strike,c$put$Vega, type = "o", main = "Vega vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Vega ($)")


## Pricing at the chosen dates
## 20 nov
call_exact = c(14.28499985,10.75999975,7.675000191,5.135000229,3.170000553)
put_exact = c(3.840000153,5.309999943,7.245000362,9.739999771,12.81500006)

call_df = list(a$call$Strike, call_exact, a$call$Call, abs(call_exact-a$call$Call)/a$call$Call*100, b$call$Call, abs(call_exact-b$call$Call)/b$call$Call*100)
call_df = as.data.frame(call_df)
write.csv(call_df, "call_table.csv")

put_df = list(a$put$Strike, put_exact, a$put$Put, abs(put_exact-a$put$Put)/a$put$Put*100, b$put$Put, abs(put_exact-b$put$Put)/b$put$Put*100)
put_df = as.data.frame(put_df)
write.csv(put_df, "put_table.csv")


## 27 nov
call_exact = c(17.2950058,13.73000002,10.51999998,7.720000267,5.36000061)
put_exact = c(6.230000019,7.715000153,9.550000191,11.79500008,14.5)

call_df = list(a$call$Strike, call_exact, a$call$Call, abs(call_exact-a$call$Call)/a$call$Call*100, b$call$Call, abs(call_exact-b$call$Call)/b$call$Call*100)
call_df = as.data.frame(call_df)
write.csv(call_df, "results/call_table.csv")

put_df = list(a$put$Strike, put_exact, a$put$Put, abs(put_exact-a$put$Put)/a$put$Put*100, b$put$Put, abs(put_exact-b$put$Put)/b$put$Put*100)
put_df = as.data.frame(put_df)
write.csv(put_df, "results/put_table.csv")


## 4 dec
call_exact = c(20.01499176,16.5,13.23500013,10.30499983,7.730000019)
put_exact = c(8.429999828,9.925000191,11.69499969,13.80000019,16.26500702)

call_df = list(a$call$Strike, call_exact, a$call$Call, abs(call_exact-a$call$Call)/a$call$Call*100, b$call$Call, abs(call_exact-b$call$Call)/b$call$Call*100)
call_df = as.data.frame(call_df)
write.csv(call_df, "call_table.csv")

put_df = list(a$put$Strike, put_exact, a$put$Put, abs(put_exact-a$put$Put)/a$put$Put*100, b$put$Put, abs(put_exact-b$put$Put)/b$put$Put*100)
put_df = as.data.frame(put_df)
write.csv(put_df, "put_table.csv")



