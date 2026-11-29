


am_opt_bin_tree = function(T, n, S_0, K, r, q_div, sigma, get_vega, d_sigma){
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
    if (get_vega) {
      summary_call[k,] = list(K[k], call_tree[n+1,1,k], (call_tree[n,2,k]-call_tree[n+2,2,k])/(S_0*(u-d)), (call_tree[n-1,3,k]-2*call_tree[n+1,3,k]+call_tree[n+3,3,k])/(S_0*(u-d)), (call_tree[n+1,3,k]-call_tree[n+1,1,k])/(2*dt), (call_tree_vega[n+1,1,k]-call_tree[n+1,1,k])/d_sigma)
      summary_put[k,] = list(K[k], put_tree[n+1,1,k], (put_tree[n,2,k]-put_tree[n+2,2,k])/(S_0*(u-d)), (put_tree[n-1,3,k]-2*put_tree[n+1,3,k]+put_tree[n+3,3,k])/(S_0*(u-d)), (put_tree[n+1,3,k]-put_tree[n+1,1,k])/(2*dt), (put_tree_vega[n+1,1,k]-put_tree[n+1,1,k])/d_sigma)
    } else {
      summary_call[k,] = list(K[k], call_tree[n+1,1,k], (call_tree[n,2,k]-call_tree[n+2,2,k])/(S_0*(u-d)), (call_tree[n-1,3,k]-2*call_tree[n+1,3,k]+call_tree[n+3,3,k])/(S_0*(u-d)), (call_tree[n+1,3,k]-call_tree[n+1,1,k])/(2*dt))
      summary_put[k,] = list(K[k], put_tree[n+1,1,k], (put_tree[n,2,k]-put_call[n+2,2,k])/(S_0*(u-d)), (put_tree[n-1,3,k]-2*put_tree[n+1,3,k]+put_tree[n+3,3,k])/(S_0*(u-d)), (put_tree[n+1,3,k]-put_tree[n+1,1,k])/(2*dt))
    }
  }
  
  
  
  return(list("call" = summary_call, "put" = summary_put, "asset"=asset_tree, "call_tree"=call_tree, "put_tree" = put_tree))
}

a = am_opt_bin_tree(T = 3/252,
                    n = 100,
                    S_0 = 739.95,
                    K = c(735,736,737,738,739,740,741,742,743,744,745),
                    r = 0.05,
                    q_div = 0.0104,
                    sigma = 0.20,
                    get_vega = TRUE,
                    d_sigma = 1)

a$call
a$put





library(quantmod)

historic = getSymbols("SPY", from = "2025-01-01")


