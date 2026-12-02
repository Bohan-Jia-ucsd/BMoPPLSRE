library(R2jags)
library(mvtnorm)
library(matrixStats)
loglike_2hard_1class<-list()
for (i in 1:100) {
  load(paste0("2class_hard",i,".rdata"))
  load(paste0("2hard_1class_jags",i,".rdata"))
  X<-as.matrix(dat[,5:72])
  y<-dat$y
  X_gate<-cbind(1,dat$x_gate)
  S<-2000
  K<-1
  Q<-67
  W<-jags.m$BUGSoutput$sims.list$W
  C<-jags.m$BUGSoutput$sims.list$C
  C0<-jags.m$BUGSoutput$sims.list$intercept
  sigma_x<-jags.m$BUGSoutput$sims.list$Sigma
  sigma_y<-jags.m$BUGSoutput$sims.list$Phi
  
  N <- nrow(X)
  P <- ncol(X)
  S_start<-0 
  log_lik <- matrix(NA, nrow = S-S_start, ncol = N)
  
  for (s in (S_start+1):S) {
    
    W_s <- W[s,,]              
    sigmax2_s <- sigma_x[s]^2
    
    for (n in 1:N) {
      C_sk <- C[s,]       
      C0_sk <- C0[s]
      sigmay2_sk <- sigma_y[s]^2
      
      mu_k <- c(rep(0, P), C0_sk)
      
      Sigma_xx <- W_s %*% t(W_s) + sigmax2_s * diag(P)
      Sigma_xy <- W_s %*% matrix(C_sk, ncol = 1)
      Sigma_yy <- as.numeric(crossprod(C_sk)) + sigmay2_sk
      
      Sigma_k <- rbind(
        cbind(Sigma_xx, Sigma_xy),
        cbind(t(Sigma_xy), Sigma_yy)
      )
      
      obs_n <- c(X[n,], y[n])
      
      log_lik[s-S_start,n] <- dmvnorm(obs_n, mean = mu_k, sigma = Sigma_k, log = TRUE)
    }
  }
  loglike_2hard_1class[[i]]<-log_lik
}
save(loglike_2hard_1class, file = paste0("loglike_2hard_1class.rdata"))
