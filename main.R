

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



a = american_bin_tree(T = 8/252,
                    n = 100,
                    S_0 = 739.95,
                    K = c(730,735,740,745,750),
                    r = 0.03994175,
                    q_div = 0,
                    sigma = 0.2203486,
                    get_vega = T,
                    d_sigma = 0.01)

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


b = american_tri_tree(T = 13/252,
                      n = 100,
                      S_0 = 739.95,
                      K = c(600,650,675,700,710,720,730,740,750,760,770,780,790,800,850,900),
                      r = 0.03994175,
                      q_div = 0,
                      sigma = 0.2203486,
                      get_vega = T,
                      d_sigma = 0.01)

b$call
b$put

plot(b$call$Strike,b$call$Delta, type = "o", main = "Delta vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Delta ($)")
plot(b$put$Strike,b$put$Delta, type = "o", main = "Delta vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Delta ($)")


plot(b$call$Strike,b$call$Gamma, type = "o", main = "Gamma vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Gamma ($)")
plot(b$put$Strike,b$put$Gamma, type = "o", main = "Gamma vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Gamma ($)")

plot(b$call$Strike,b$call$Theta, type = "o", main = "Theta vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Theta ($)")
plot(b$put$Strike,b$put$Theta, type = "o", main = "Theta vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Theta ($)")

plot(b$call$Strike,b$call$Vega, type = "o", main = "Vega vs Strike Price for Call Options", xlab = "Strike Price ($)", ylab = "Vega ($)")
plot(b$put$Strike,b$put$Vega, type = "o", main = "Vega vs Strike Price for Put Options", xlab = "Strike Price ($)", ylab = "Vega ($)")


## 4 dec
call_exact = c(20.01499176,16.5,13.23500013,10.30499983,7.730000019)
put_exact = c(8.429999828,9.925000191,11.69499969,13.80000019,16.26500702)

call_df = list(a$call$Strike, call_exact, a$call$Call, abs(call_exact-a$call$Call)/a$call$Call*100, b$call$Call, abs(call_exact-b$call$Call)/b$call$Call*100)
call_df = as.data.frame(call_df)
write.csv(call_df, "call_table.csv")

put_df = list(a$put$Strike, put_exact, a$put$Put, abs(put_exact-a$put$Put)/a$put$Put*100, b$put$Put, abs(put_exact-b$put$Put)/b$put$Put*100)
put_df = as.data.frame(put_df)
write.csv(put_df, "put_table.csv")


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
write.csv(call_df, "call_table.csv")

put_df = list(a$put$Strike, put_exact, a$put$Put, abs(put_exact-a$put$Put)/a$put$Put*100, b$put$Put, abs(put_exact-b$put$Put)/b$put$Put*100)
put_df = as.data.frame(put_df)
write.csv(put_df, "put_table.csv")
