library(R2jags)
library(mvtnorm)
library(matrixStats)
#function
softmax <- function(eta) {
  eta <- eta - max(eta)
  exp_eta <- exp(eta)
  exp_eta / sum(exp_eta)
}
loglike_4easy_5class<-list()
for (i in 1:100) {
  load(paste0("4class_easy",i,".rdata"))
  load(paste0("4easy_5class_jags",i,".rdata"))
  X<-as.matrix(dat[,5:72])
  y<-dat$y
  X_gate<-cbind(1,dat$x_gate)
  S<-2000
  K<-5
  Q<-67
  W<-jags.m$BUGSoutput$sims.list$W
  C<-jags.m$BUGSoutput$sims.list$C
  C0<-jags.m$BUGSoutput$sims.list$intercept
  sigma_x<-jags.m$BUGSoutput$sims.list$Sigma
  sigma_y<-jags.m$BUGSoutput$sims.list$Phi
  xi<-array(0,dim = c(S,K,2))
  xi[,1,]<-cbind(rep(0,2000),rep(0,2000))
  xi[,2,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,1],jags.m$BUGSoutput$sims.list$gate_1[,1])
  xi[,3,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,2],jags.m$BUGSoutput$sims.list$gate_1[,2])
  xi[,4,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,3],jags.m$BUGSoutput$sims.list$gate_1[,3])
  xi[,5,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,4],jags.m$BUGSoutput$sims.list$gate_1[,4])
  
  
  N <- nrow(X)
  P <- ncol(X)
  S_start<-0
  log_lik <- matrix(NA, nrow = S-S_start, ncol = N)
  
  for (s in (S_start+1):S) {
    
    W_s <- W[s,,]              
    sigmax2_s <- sigma_x[s]^2
    
    for (n in 1:N) {
      
      log_comp <- rep(NA, K)
      
      eta <- xi[s,,] %*% X_gate[n,]
      omega <- softmax(as.vector(eta))
      
      for (k in 1:K) {
        
        C_sk <- C[s,k,]       
        C0_sk <- C0[s,k]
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
        
        log_comp[k] <- log(omega[k]) +
          dmvnorm(obs_n, mean = mu_k, sigma = Sigma_k, log = TRUE)
      }
      
      log_lik[s-S_start,n] <- logSumExp(log_comp)
    }
  }
  loglike_4easy_5class[[i]]<-log_lik
}
save(loglike_4easy_5class, file = paste0("loglike_4easy_5class.rdata"))
