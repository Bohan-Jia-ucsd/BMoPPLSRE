library(R2jags)
library(mvtnorm)
library(matrixStats)
library(tidyverse)
#function
softmax <- function(eta) {
  eta <- eta - max(eta)
  exp_eta <- exp(eta)
  exp_eta / sum(exp_eta)
}

dat<-readRDS("data_for_bohan_25-06-18.rds")
dat<-dat%>%
  select("ab_g_stc__cohort_sex","ab_g_dyn__visit_age",
         "mr_y_smri__area__dsk__bstmps__lh_sum","mr_y_smri__area__dsk__cac__lh_sum",
         "mr_y_smri__area__dsk__cmfrt__lh_sum","mr_y_smri__area__dsk__cn__lh_sum",        
         "mr_y_smri__area__dsk__er__lh_sum","mr_y_smri__area__dsk__ff__lh_sum",
         "mr_y_smri__area__dsk__ic__lh_sum",        
         "mr_y_smri__area__dsk__ins__lh_sum","mr_y_smri__area__dsk__iprt__lh_sum",
         "mr_y_smri__area__dsk__itmp__lh_sum",      
         "mr_y_smri__area__dsk__lg__lh_sum","mr_y_smri__area__dsk__lobfrt__lh_sum",
         "mr_y_smri__area__dsk__locc__lh_sum",      
         "mr_y_smri__area__dsk__mobfrt__lh_sum","mr_y_smri__area__dsk__mtmp__lh_sum",
         "mr_y_smri__area__dsk__pactr__lh_sum",    
         "mr_y_smri__area__dsk__pcc__lh_sum","mr_y_smri__area__dsk__pcg__lh_sum",
         "mr_y_smri__area__dsk__pfrt__lh_sum",     
         "mr_y_smri__area__dsk__ph__lh_sum","mr_y_smri__area__dsk__pob__lh_sum",
         "mr_y_smri__area__dsk__poctr__lh_sum",    
         "mr_y_smri__area__dsk__pop__lh_sum","mr_y_smri__area__dsk__prcn__lh_sum",
         "mr_y_smri__area__dsk__prctr__lh_sum",    
         "mr_y_smri__area__dsk__ptg__lh_sum","mr_y_smri__area__dsk__ptmp__lh_sum",
         "mr_y_smri__area__dsk__rac__lh_sum",      
         "mr_y_smri__area__dsk__rmfrt__lh_sum","mr_y_smri__area__dsk__sfrt__lh_sum",
         "mr_y_smri__area__dsk__sm__lh_sum",        
         "mr_y_smri__area__dsk__sprt__lh_sum","mr_y_smri__area__dsk__stmp__lh_sum",
         "mr_y_smri__area__dsk__ttmp__lh_sum",      
         "mr_y_smri__area__dsk__bstmps__rh_sum","mr_y_smri__area__dsk__cac__rh_sum",  
         "mr_y_smri__area__dsk__cmfrt__rh_sum",    
         "mr_y_smri__area__dsk__cn__rh_sum",    
         "mr_y_smri__area__dsk__er__rh_sum",    
         "mr_y_smri__area__dsk__ff__rh_sum",   
         "mr_y_smri__area__dsk__ic__rh_sum", 
         "mr_y_smri__area__dsk__ins__rh_sum",
         "mr_y_smri__area__dsk__iprt__rh_sum", 
         "mr_y_smri__area__dsk__itmp__rh_sum",
         "mr_y_smri__area__dsk__lg__rh_sum", 
         "mr_y_smri__area__dsk__lobfrt__rh_sum", 
         "mr_y_smri__area__dsk__locc__rh_sum",  
         "mr_y_smri__area__dsk__mobfrt__rh_sum",
         "mr_y_smri__area__dsk__mtmp__rh_sum", 
         "mr_y_smri__area__dsk__pactr__rh_sum", 
         "mr_y_smri__area__dsk__pcc__rh_sum",
         "mr_y_smri__area__dsk__pcg__rh_sum", 
         "mr_y_smri__area__dsk__pfrt__rh_sum",  
         "mr_y_smri__area__dsk__ph__rh_sum",
         "mr_y_smri__area__dsk__pob__rh_sum", 
         "mr_y_smri__area__dsk__poctr__rh_sum",
         "mr_y_smri__area__dsk__pop__rh_sum",
         "mr_y_smri__area__dsk__prcn__rh_sum", 
         "mr_y_smri__area__dsk__prctr__rh_sum", 
         "mr_y_smri__area__dsk__ptg__rh_sum",
         "mr_y_smri__area__dsk__ptmp__rh_sum", 
         "mr_y_smri__area__dsk__rac__rh_sum",
         "mr_y_smri__area__dsk__rmfrt__rh_sum", 
         "mr_y_smri__area__dsk__sfrt__rh_sum", 
         "mr_y_smri__area__dsk__sm__rh_sum", 
         "mr_y_smri__area__dsk__sprt__rh_sum", 
         "mr_y_smri__area__dsk__stmp__rh_sum", 
         "mr_y_smri__area__dsk__ttmp__rh_sum",
         "nc_y_nihtb__comp__cryst__fullcorr_tscore")%>%
  mutate(y=nc_y_nihtb__comp__cryst__fullcorr_tscore)%>%
  select(-"nc_y_nihtb__comp__cryst__fullcorr_tscore")
dat<-dat%>%
  drop_na()
dat<-data.frame(dat)
X<-dat[,c(-1,-2,-71)]
for (i in 1:68) {
  X[,i]<-(X[,i]-mean(X[,i]))/sd(X[,i]) 
}
X<-as.matrix(X)
X_gate<-dat[,1:2]
X_gate[,1]<-as.numeric(X_gate[,1])
X_gate[,2]<-as.numeric(X_gate[,2])
X_gate[,2]<-(X_gate[,2]-mean(X_gate[,2]))/sd(X_gate[,2])
Y<-(dat$y-mean(dat$y))/sd(dat$y)
###
X<-X
y<-Y
X_gate<-cbind(1,X_gate[,1]-1,X_gate[,2])
X_gate[,1]<-X_gate[,1]-X_gate[,2]
loglike_real_4class<-list()
for (i in 1:5) {
  load(paste0("completedata_4class_jags",i,".rdata"))
  S<-2000
  K<-4
  Q<-67
  W<-jags.m$BUGSoutput$sims.list$W
  C<-jags.m$BUGSoutput$sims.list$C
  C0<-jags.m$BUGSoutput$sims.list$intercept
  sigma_x<-jags.m$BUGSoutput$sims.list$Sigma
  sigma_y<-jags.m$BUGSoutput$sims.list$Phi
  xi<-array(0,dim = c(S,K,3))
  xi[,1,]<-cbind(rep(0,S),rep(0,S),rep(0,S))
  xi[,2,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,1,1],
                 jags.m$BUGSoutput$sims.list$gate_0[,2,1],
                 jags.m$BUGSoutput$sims.list$gate_1[,1])
  
  xi[,3,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,1,2],
                 jags.m$BUGSoutput$sims.list$gate_0[,2,2],
                 jags.m$BUGSoutput$sims.list$gate_1[,2])
  
  xi[,4,]<-cbind(jags.m$BUGSoutput$sims.list$gate_0[,1,3],
                 jags.m$BUGSoutput$sims.list$gate_0[,2,3],
                 jags.m$BUGSoutput$sims.list$gate_1[,3])
  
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
  loglike_real_4class[[i]]<-log_lik
  rm(jags.m)
}
save(loglike_real_4class, file = paste0("loglike_real_4class.rdata"))
