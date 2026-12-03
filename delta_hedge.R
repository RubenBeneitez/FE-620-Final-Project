source("main.R")

a = american_bin_tree(T = 13/252,
                    n = 100,
                    S_0 = 739.95,
                    K = c(735,736,737,738,739,740,741,742,743,744,745),
                    r = 0.05,
                    q_div = 0.0104,
                    sigma = 0.20,
                    get_vega = T,
                    d_sigma = 0.01)

a$put

b = american_tri_tree(T = 13/252,
                      n = 100,
                      S_0 = 739.95,
                      K = c(735,736,737,738,739,740,741,742,743,744,745),
                      r = 0.05,
                      q_div = 0.0104,
                      sigma = 0.20,
                      get_vega = T,
                      d_sigma = 0.01)

b$put


