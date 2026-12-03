source("main.R")

a = american_bin_tree(T = 13/252,
                    n = 100,
                    S_0 = 739.95,
                    K = c(740),
                    r = 0.05,
                    q_div = 0.0104,
                    sigma = 0.20,
                    get_vega = T,
                    d_sigma = 0.01)

a$put
