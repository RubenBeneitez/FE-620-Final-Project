

# Function to calculate call and put American prices with a binomial tree for multiple strike prices.

american_bin_tree = function(T, n, S_0, K, r, q_div, sigma, get_vega, d_sigma){
  
  # Create asset price tree.
  dt = T/n
  u = exp(sigma*sqrt(dt))
  d = exp(-sigma*sqrt(dt))
  asset_tree = array(NA, dim = c(2*n + 1, n + 1))
  asset_tree[n+1, 1] = S_0
  for (j in 2:(n+1)){
    for (i in seq(n+1-(j-1), n+1+(j-1)-2, by = 2)){
      asset_tree[i,j] = u*asset_tree[i+1, j-1]
    }
    asset_tree[n+1+(j-1), j] = d*asset_tree[n+1+(j-1)-1, j-1]
  }
  
  # Create asset price tree with modified volatility for Vega.
  if(get_vega){
    u_vega = exp((sigma+d_sigma)*sqrt(dt))
    d_vega = exp(-(sigma+d_sigma)*sqrt(dt))
    asset_tree_vega = array(NA, dim = c(2*n + 1, n + 1))
    asset_tree_vega[n+1, 1] = S_0
    for (j in 2:(n+1)){
      for (i in seq(n+1-(j-1), n+1+(j-1)-2, by = 2)){
        asset_tree_vega[i,j] = u_vega*asset_tree_vega[i+1, j-1]
      }
      asset_tree_vega[n+1+(j-1), j] = d_vega*asset_tree_vega[n+1+(j-1)-1, j-1]
    }
  }
  
  # Initialize and preallocate variables before calculations.
  p = (exp((r-q_div)*dt)-d)/(u-d)
  q = 1-p
  call_tree = array(NA, dim = c(2*n + 1, n + 1, length(K)))
  put_tree = array(NA, dim = c(2*n + 1, n + 1, length(K)))
  
  if (get_vega) {
    p_vega = (exp((r-q_div)*dt)-d_vega)/(u_vega-d_vega)
    q_vega = 1-p_vega
    call_tree_vega = array(NA, dim = c(2*n + 1, n + 1, length(K)))
    put_tree_vega = array(NA, dim = c(2*n + 1, n + 1, length(K)))
    summary_call = data.frame(Strike = numeric(), Call = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric(), Vega = numeric())
    summary_put = data.frame(Strike = numeric(), Put = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric(), Vega = numeric())
  } else {
    summary_call = data.frame(Strike = numeric(), Call = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric())
    summary_put = data.frame(Strike = numeric(), Put = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric())
  }
  
  # Calculate payoff at maturity, for both normal and modified-volatility tree.
  for (k in (1:length(K))){
    call_tree[1,1,k] = K[k]
    call_tree[,dim(call_tree)[2],k] = pmax(asset_tree[,dim(asset_tree)[2]]-K[k],0)
    put_tree[1,1,k] = K[k]
    put_tree[,dim(put_tree)[2],k] = pmax(K[k]-asset_tree[,dim(asset_tree)[2]],0)
    
    if (get_vega) {
      call_tree_vega[1,1,k] = K[k]
      call_tree_vega[,dim(call_tree_vega)[2],k] = pmax(asset_tree_vega[,dim(asset_tree_vega)[2]]-K[k],0)
      put_tree_vega[1,1,k] = K[k]
      put_tree_vega[,dim(put_tree_vega)[2],k] = pmax(K[k]-asset_tree_vega[,dim(asset_tree_vega)[2]],0)
    }
    
    # Calculate option values by taking the maximum between the exercise value and the discounted expected value.
    for (j in seq(n,1,by=-1)){
      for (i in seq(n+1-(j-1), n+1+(j-1), by = 2)){
        call_tree[i,j,k] = pmax(asset_tree[i,j]-K[k], exp(-r*dt)*(p*call_tree[i-1,j+1,k]+q*call_tree[i+1,j+1,k]))
        put_tree[i,j,k] = pmax(K[k]-asset_tree[i,j], exp(-r*dt)*(p*put_tree[i-1,j+1,k]+q*put_tree[i+1,j+1,k]))
        
        if (get_vega) {
          call_tree_vega[i,j,k] = pmax(asset_tree_vega[i,j]-K[k], exp(-r*dt)*(p_vega*call_tree_vega[i-1,j+1,k]+q_vega*call_tree_vega[i+1,j+1,k]))
          put_tree_vega[i,j,k] = pmax(K[k]-asset_tree_vega[i,j], exp(-r*dt)*(p_vega*put_tree_vega[i-1,j+1,k]+q_vega*put_tree_vega[i+1,j+1,k]))
        }
      }
    }
    
    # Calculate Greeks and output summary dataframes for call and put options.
    if (get_vega) {
      summary_call[k,] = list(K[k], call_tree[n+1,1,k], (call_tree[n,2,k]-call_tree[n+2,2,k])/(S_0*(u-d)), (call_tree[n-1,3,k]-2*call_tree[n+1,3,k]+call_tree[n+3,3,k])/((S_0*(u-d))^2), (call_tree[n+1,3,k]-call_tree[n+1,1,k])/(2*dt), (call_tree_vega[n+1,1,k]-call_tree[n+1,1,k])/d_sigma)
      summary_put[k,] = list(K[k], put_tree[n+1,1,k], (put_tree[n,2,k]-put_tree[n+2,2,k])/(S_0*(u-d)), (put_tree[n-1,3,k]-2*put_tree[n+1,3,k]+put_tree[n+3,3,k])/((S_0*(u-d))^2), (put_tree[n+1,3,k]-put_tree[n+1,1,k])/(2*dt), (put_tree_vega[n+1,1,k]-put_tree[n+1,1,k])/d_sigma)
    } else {
      summary_call[k,] = list(K[k], call_tree[n+1,1,k], (call_tree[n,2,k]-call_tree[n+2,2,k])/(S_0*(u-d)), (call_tree[n-1,3,k]-2*call_tree[n+1,3,k]+call_tree[n+3,3,k])/((S_0*(u-d))^2), (call_tree[n+1,3,k]-call_tree[n+1,1,k])/(2*dt))
      summary_put[k,] = list(K[k], put_tree[n+1,1,k], (put_tree[n,2,k]-put_tree[n+2,2,k])/(S_0*(u-d)), (put_tree[n-1,3,k]-2*put_tree[n+1,3,k]+put_tree[n+3,3,k])/((S_0*(u-d))^2), (put_tree[n+1,3,k]-put_tree[n+1,1,k])/(2*dt))
    }
  }
  return(list("call" = summary_call, "put" = summary_put, "asset"=asset_tree, "call_tree"=call_tree, "put_tree" = put_tree))
}








# Function to calculate call and put American prices with a trinomial tree for multiple strike prices.

american_tri_tree = function(T, n, S_0, K, r, q_div, sigma, get_vega, d_sigma){
  
  # Create asset price tree.
  dt = T/n
  u = exp(sigma*sqrt(3*dt))
  d = exp(-sigma*sqrt(3*dt))
  asset_tree = array(NA, dim = c(2*n + 1, n + 1))
  asset_tree[n+1, 1] = S_0
  for (j in 2:(n+1)){
    for (i in seq(n+1-(j-1), n+1+(j-1)-2, by = 1)){
      asset_tree[i,j] = u*asset_tree[i+1, j-1]
    }
    asset_tree[n+1+(j-1)-1, j] = asset_tree[n+1+(j-1)-1, j-1]
    asset_tree[n+1+(j-1), j] = d*asset_tree[n+1+(j-1)-1, j-1]
  }
  
  # Create asset price tree with modified volatility for Vega.
  if(get_vega){
    u_vega = exp((sigma+d_sigma)*sqrt(3*dt))
    d_vega = exp(-(sigma+d_sigma)*sqrt(3*dt))
    asset_tree_vega = array(NA, dim = c(2*n + 1, n + 1))
    asset_tree_vega[n+1, 1] = S_0
    for (j in 2:(n+1)){
      for (i in seq(n+1-(j-1), n+1+(j-1)-2, by = 1)){
        asset_tree_vega[i,j] = u_vega*asset_tree_vega[i+1, j-1]
      }
      asset_tree_vega[n+1+(j-1)-1, j] = asset_tree_vega[n+1+(j-1)-1, j-1]
      asset_tree_vega[n+1+(j-1), j] = d_vega*asset_tree_vega[n+1+(j-1)-1, j-1]
    }
  }
  
  # Initialize and preallocate variables before calculations.
  p = sqrt(dt/(12*sigma^2))*(r-q_div-sigma^2/2) + 1/6
  mp = 2/3
  q = -sqrt(dt/(12*sigma^2))*(r-q_div-sigma^2/2) + 1/6
  call_tree = array(NA, dim = c(2*n + 1, n + 1, length(K)))
  put_tree = array(NA, dim = c(2*n + 1, n + 1, length(K)))
  
  if (get_vega) {
    p_vega = sqrt(dt/(12*(sigma+d_sigma)^2))*(r-q_div-(sigma+d_sigma)^2/2) + 1/6
    mp_vega = 2/3
    q_vega = -sqrt(dt/(12*(sigma+d_sigma)^2))*(r-q_div-(sigma+d_sigma)^2/2) + 1/6
    call_tree_vega = array(NA, dim = c(2*n + 1, n + 1, length(K)))
    put_tree_vega = array(NA, dim = c(2*n + 1, n + 1, length(K)))
    summary_call = data.frame(Strike = numeric(), Call = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric(), Vega = numeric())
    summary_put = data.frame(Strike = numeric(), Put = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric(), Vega = numeric())
  } else {
    summary_call = data.frame(Strike = numeric(), Call = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric())
    summary_put = data.frame(Strike = numeric(), Put = numeric(), Delta = numeric(), Gamma = numeric(), Theta = numeric())
  }
  
  # Calculate payoff at maturity, for both normal and modified-volatility tree.
  for (k in (1:length(K))){
    call_tree[1,1,k] = K[k]
    call_tree[,dim(call_tree)[2],k] = pmax(asset_tree[,dim(asset_tree)[2]]-K[k],0)
    put_tree[1,1,k] = K[k]
    put_tree[,dim(put_tree)[2],k] = pmax(K[k]-asset_tree[,dim(asset_tree)[2]],0)
    
    if (get_vega) {
      call_tree_vega[1,1,k] = K[k]
      call_tree_vega[,dim(call_tree_vega)[2],k] = pmax(asset_tree_vega[,dim(asset_tree_vega)[2]]-K[k],0)
      put_tree_vega[1,1,k] = K[k]
      put_tree_vega[,dim(put_tree_vega)[2],k] = pmax(K[k]-asset_tree_vega[,dim(asset_tree_vega)[2]],0)
    }
    
    # Calculate option values by taking the maximum between the exercise value and the discounted expected value.
    for (j in seq(n,1,by=-1)){
      for (i in seq(n+1-(j-1), n+1+(j-1), by = 1)){
        call_tree[i,j,k] = pmax(asset_tree[i,j]-K[k], exp(-r*dt)*(p*call_tree[i-1,j+1,k]+mp*call_tree[i,j+1,k]+q*call_tree[i+1,j+1,k]))
        put_tree[i,j,k] = pmax(K[k]-asset_tree[i,j], exp(-r*dt)*(p*put_tree[i-1,j+1,k]+mp*put_tree[i,j+1,k]+q*put_tree[i+1,j+1,k]))
        
        if (get_vega) {
          call_tree_vega[i,j,k] = pmax(asset_tree_vega[i,j]-K[k], exp(-r*dt)*(p_vega*call_tree_vega[i-1,j+1,k]+mp_vega*call_tree_vega[i,j+1,k]+q_vega*call_tree_vega[i+1,j+1,k]))
          put_tree_vega[i,j,k] = pmax(K[k]-asset_tree_vega[i,j], exp(-r*dt)*(p_vega*put_tree_vega[i-1,j+1,k]+mp_vega*put_tree_vega[i,j+1,k]+q_vega*put_tree_vega[i+1,j+1,k]))
        }
      }
    }
    
    # Calculate Greeks and output summary dataframes for call and put options.
    if (get_vega) {
      summary_call[k,] = list(K[k], call_tree[n+1,1,k], (call_tree[n,2,k]-call_tree[n+2,2,k])/(S_0*(u-d)), (call_tree[n,2,k]-2*call_tree[n+1,2,k]+call_tree[n+2,2,k])/((S_0*(u-d)/2)^2), (call_tree[n+1,2,k]-call_tree[n+1,1,k])/(dt), (call_tree_vega[n+1,1,k]-call_tree[n+1,1,k])/d_sigma)
      summary_put[k,] = list(K[k], put_tree[n+1,1,k], (put_tree[n,2,k]-put_tree[n+2,2,k])/(S_0*(u-d)), (put_tree[n,2,k]-2*put_tree[n+1,2,k]+put_tree[n+2,2,k])/((S_0*(u-d)/2)^2), (put_tree[n+1,2,k]-put_tree[n+1,1,k])/(dt), (put_tree_vega[n+1,1,k]-put_tree[n+1,1,k])/d_sigma)
    } else {
      summary_call[k,] = list(K[k], call_tree[n+1,1,k], (call_tree[n,2,k]-call_tree[n+2,2,k])/(S_0*(u-d)), (call_tree[n,2,k]-2*call_tree[n+1,2,k]+call_tree[n+2,2,k])/((S_0*(u-d)/2)^2), (call_tree[n+1,2,k]-call_tree[n+1,1,k])/(dt))
      summary_put[k,] = list(K[k], put_tree[n+1,1,k], (put_tree[n,2,k]-put_tree[n+2,2,k])/(S_0*(u-d)), (put_tree[n,2,k]-2*put_tree[n+1,2,k]+put_tree[n+2,2,k])/((S_0*(u-d)/2)^2), (put_tree[n+1,2,k]-put_tree[n+1,1,k])/(dt))
    }
  }
  return(list("call" = summary_call, "put" = summary_put, "asset"=asset_tree, "call_tree"=call_tree, "put_tree" = put_tree))
}



# american_monte_carlo = function(T, n, n_sim, S_0, K, r, q_div, sigma, get_vega, d_sigma){
#   dt = T/n
#   sims = array(data = NA, dim = c(n_sim, n+1))
#   sims[,1] = S_0
#   for (i in 1:n_sim) {
#     for (j in 2:(n+1)) {
#       sims[i,j] = sims[i,j-1]*exp(sigma*sqrt(dt)*rnorm(1,0,1) + (r-q_div-sigma^2/2)*dt)
#     }
#   }
#   value_call = array(data = NA, dim = c(n_sim, n+1, length(K)))
#   value_put = array(data = NA, dim = c(n_sim, n+1, length(K)))
#   for (k in 1:length(K)) {
#     value_call[,n+1,k] = pmax(sims[,n+1]-K[k], 0)
#     value_put[,n+1,k] = pmax(K[k]-sims[,n+1], 0)
#     
#     for (j in seq(n, 1, by=-1)) {
#       points = data.frame(S = sims[,j], C = exp(-r*dt)*value_call[,j+1,k], P = exp(-r*dt)*value_put[,j+1,k])
#       call = points[points$S > K[k],]
#       put = points[points$S < K[k],]
#       
#       call_model = lm(C~poly(S,2,raw = TRUE), data = call)
#       put_model = lm(P~poly(S,2,raw = TRUE), data = put)
#       
#       for (i in 1:n_sim) {
#         if (sims[i,j] >= K[k]) {
#           if (length(call)>=3) {
#             value_call[i,j,k] = pmax(sims[i,j]-K[k], as.numeric(predict(call_model, newdata = data.frame(S = sims[i,j]))))
#             value_put[i,j,k] = exp(-r*dt)*value_put[i,j+1,k]
#           } else {
#             value_call[i,j,k] = exp(-r*dt)*value_call[i,j+1,k]
#             value_put[i,j,k] = exp(-r*dt)*value_put[i,j+1,k]
#           }
#         } else if (length(put)>=3) {
#           value_put[i,j,k] = pmax(K[k]-sims[i,j], as.numeric(predict(put_model, newdata = data.frame(S = sims[i,j]))))
#           value_call[i,j,k] = exp(-r*dt)*value_call[i,j+1,k]
#           } else {
#             value_put[i,j,k] = exp(-r*dt)*value_put[i,j+1,k]
#             value_call[i,j,k] = exp(-r*dt)*value_call[i,j+1,k]
#           }
#         }
#       }
#     }
#   return(list(call=value_call,put=value_put))
# }
# 
# 
# 
# d = american_monte_carlo(T = 8/252,
#                       n = 100,
#                       n_sim = 1e2,
#                       S_0 = 739.95,
#                       K = c(741),#,736,737,738,739,740,741,742,743,744,745),
#                       r = 0.05,
#                       q_div = 0.0104,
#                       sigma = 0.20,
#                       get_vega = T,
#                       d_sigma = 0.01)






a = american_bin_tree(T = 8/252,
                    n = 1000,
                    S_0 = 739.95,
                    K = c(735,736,737,738,739,740,741,742,743,744,745),
                    r = 0.05,
                    q_div = 0.0104,
                    sigma = 0.20,
                    get_vega = T,
                    d_sigma = 0.01)

a$call
a$put



b = american_tri_tree(T = 8/252,
                      n = 1000,
                      S_0 = 739.95,
                      K = c(735,736,737,738,739,740,741,742,743,744,745),
                      r = 0.05,
                      q_div = 0.0104,
                      sigma = 0.20,
                      get_vega = T,
                      d_sigma = 0.01)

b$call
b$put








library(quantmod)

historic = getSymbols("SPY", from = "2025-01-01")


