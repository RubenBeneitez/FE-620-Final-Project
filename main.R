


am_opt_bin_tree = function(T, n, S_0, K, r, q_div, sigma){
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
  
  p = (exp((r-q_div)*dt)-d)/(u-d)
  q = 1-p
  call_tree = array(NA, dim = c(2*n + 1, n + 1, length(K)))
  put_tree = array(NA, dim = c(2*n + 1, n + 1, length(K)))
  summary = data.frame(Strike = numeric(), Call = numeric(), Put = numeric())

  for (k in (1:length(K))){
    call_tree[1,1,k] = K[k]
    call_tree[,dim(call_tree)[2],k] = pmax(asset_tree[,dim(asset_tree)[2]]-K[k],0)
    put_tree[1,1,k] = K[k]
    put_tree[,dim(put_tree)[2],k] = pmax(K[k]-asset_tree[,dim(asset_tree)[2]],0)
    
    for (j in seq(n,1,by=-1)){
      for (i in seq(n+1-(j-1), n+1+(j-1), by = 2)){
        call_tree[i,j,k] = pmax(asset_tree[i,j]-K[k], 1/(1+r)*(p*call_tree[i-1,j+1,k]+q*call_tree[i+1,j+1,k]))
        put_tree[i,j,k] = pmax(K[k]-asset_tree[i,j], 1/(1+r)*(p*put_tree[i-1,j+1,k]+q*put_tree[i+1,j+1,k]))
      }
    }
    summary[k,] = list(K[k], call_tree[n+1,1,k], put_tree[n+1,1,k])
  }
  
  
  
  return(list("asset"=asset_tree, "call"=call_tree, "put" = put_tree, "summary" = summary))
}

a = am_opt_bin_tree(T = 3/252,
                    n = 3,
                    S_0 = 739.95,
                    K = c(735,736,737,738,739,740,741,742,743,744,745),
                    r = 0.043,
                    q_div = 0,
                    sigma = 0.21)

a$summary
call = a$call[,,4]




library(quantmod)

historic = getSymbols("SPY", from = "2025-01-01")


