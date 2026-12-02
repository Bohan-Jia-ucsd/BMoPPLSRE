SEED.START = as.integer(Sys.getenv("SLURM_ARRAY_TASK_ID"))
library(tidyverse)
library(R2jags)
# 1:100 1class model
# 101:200 2class model
# 201:300 3class model
# 301:400 4class model
# 401:500 5class model

# model 1 class
cat("model{

 for (i in 1:n){
###pls
for (q in 1:Q){z[q,i] ~ dnorm(0,1)}

for (p in 1:P){
mu_x[p,i]<-W[p,1:Q] %*% z[1:Q,i]
x[p,i] ~ dnorm(mu_x[p,i],tau_S)}

mu_y[i]<-C[1:Q]%*%z[1:Q,i]+intercept
###shared variance in sim
y[i] ~ dnorm(mu_y[i],tau_P)
}
 
tau_S ~ dgamma(0.1,0.01)
Sigma<-1/sqrt(tau_S)
tau_P ~ dgamma(0.1,0.01)
Phi<-1/sqrt(tau_P)

for (q in 1:Q){
alpha[q]~dgamma(0.1,0.0001)
for (p in 1:P){W[p,q] ~ dnorm(0,alpha[q])}
inv_eta[q]~dexp(lambda_square/2)
eta[q]<-1/inv_eta[q]
C[q] ~ dnorm(0,eta[q]*alpha[q])
indicator_c[q]<-eta[q]*alpha[q]
}

lambda ~ dgamma(1,1)
lambda_square<-lambda*lambda
intercept ~ dnorm(0,1)

}",file="PLS1.txt")

# model 2 class
cat("model{

 for (i in 1:n){
 ###gate
 class_2[i]<-gate_0+gate_1*X_gate[i]
 pi[i,1]<-1/(1+exp(class_2[i]))
 pi[i,2]<-exp(class_2[i])/(1+exp(class_2[i]))
 zeta[i] ~ dcat(pi[i,])
###pls
for (q in 1:Q){z[q,i] ~ dnorm(0,1)}

for (p in 1:P){
mu_x[p,i]<-W[p,1:Q] %*% z[1:Q,i]
x[p,i] ~ dnorm(mu_x[p,i],tau_S)}

mu_y[i]<-C[zeta[i],1:Q]%*%z[1:Q,i]+intercept[zeta[i]]
###shared variance in sim
y[i] ~ dnorm(mu_y[i],tau_P)
}
 
tau_S ~ dgamma(0.1,0.01)
Sigma<-1/sqrt(tau_S)
tau_P ~ dgamma(0.1,0.01)
Phi<-1/sqrt(tau_P)

for (q in 1:Q){
alpha[q]~dgamma(0.1,0.0001)
for (p in 1:P){W[p,q] ~ dnorm(0,alpha[q])}
for (c in 1:2){
inv_eta[c,q]~dexp(lambda_square/2)
eta[c,q]<-1/inv_eta[c,q]
C[c,q] ~ dnorm(0,eta[c,q]*alpha[q])
indicator_c[c,q]<-eta[c,q]*alpha[q]}
}

lambda ~ dgamma(1,1)
lambda_square<-lambda*lambda
gate_1 ~ dnorm(0,1)
gate_0 ~ dnorm(0,1)
intercept[1] ~ dnorm(0,1)
intercept[2] ~ dnorm(0,1)

}",file="PLS2.txt")


# model 3 class
cat("model{

 for (i in 1:n){
 ###gate
 class_2[i]<-gate_0[1]+gate_1[1]*X_gate[i]
 class_3[i]<-gate_0[2]+gate_1[2]*X_gate[i]
 pi[i,1]<-1/(1+exp(class_2[i])+exp(class_3[i]))
 pi[i,2]<-exp(class_2[i])/(1+exp(class_2[i])+exp(class_3[i]))
 pi[i,3]<-exp(class_3[i])/(1+exp(class_2[i])+exp(class_3[i]))
 zeta[i] ~ dcat(pi[i,])
###pls
for (q in 1:Q){z[q,i] ~ dnorm(0,1)}

for (p in 1:P){
mu_x[p,i]<-W[p,1:Q] %*% z[1:Q,i]
x[p,i] ~ dnorm(mu_x[p,i],tau_S)}

mu_y[i]<-C[zeta[i],1:Q]%*%z[1:Q,i]+intercept[zeta[i]]
###shared variance in sim
y[i] ~ dnorm(mu_y[i],tau_P)
}
 
tau_S ~ dgamma(0.1,0.01)
Sigma<-1/sqrt(tau_S)
tau_P ~ dgamma(0.1,0.01)
Phi<-1/sqrt(tau_P)

for (q in 1:Q){
alpha[q]~dgamma(0.1,0.0001)
for (p in 1:P){W[p,q] ~ dnorm(0,alpha[q])}
for (c in 1:3){
inv_eta[c,q]~dexp(lambda_square/2)
eta[c,q]<-1/inv_eta[c,q]
C[c,q] ~ dnorm(0,eta[c,q]*alpha[q])
indicator_c[c,q]<-eta[c,q]*alpha[q]}
}

lambda ~ dgamma(1,1)
lambda_square<-lambda*lambda
gate_1[1] ~ dnorm(0,1)
gate_1[2] ~ dnorm(0,1)
gate_0[1] ~ dnorm(0,1)
gate_0[2] ~ dnorm(0,1)
intercept[1] ~ dnorm(0,1)
intercept[2] ~ dnorm(0,1)
intercept[3] ~ dnorm(0,1)

}",file="PLS3.txt")

# model 4 class
cat("model{

 for (i in 1:n){
 ###gate
 class_2[i]<-gate_0[1]+gate_1[1]*X_gate[i]
 class_3[i]<-gate_0[2]+gate_1[2]*X_gate[i]
 class_4[i]<-gate_0[3]+gate_1[3]*X_gate[i]
 pi[i,1]<-1/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i]))
 pi[i,2]<-exp(class_2[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i]))
 pi[i,3]<-exp(class_3[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i]))
 pi[i,4]<-exp(class_4[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i]))
 zeta[i] ~ dcat(pi[i,])
###pls
for (q in 1:Q){z[q,i] ~ dnorm(0,1)}

for (p in 1:P){
mu_x[p,i]<-W[p,1:Q] %*% z[1:Q,i]
x[p,i] ~ dnorm(mu_x[p,i],tau_S)}

mu_y[i]<-C[zeta[i],1:Q]%*%z[1:Q,i]+intercept[zeta[i]]
###shared variance in sim
y[i] ~ dnorm(mu_y[i],tau_P)
}
 
tau_S ~ dgamma(0.1,0.01)
Sigma<-1/sqrt(tau_S)
tau_P ~ dgamma(0.1,0.01)
Phi<-1/sqrt(tau_P)

for (q in 1:Q){
alpha[q]~dgamma(0.1,0.0001)
for (p in 1:P){W[p,q] ~ dnorm(0,alpha[q])}
for (c in 1:4){
inv_eta[c,q]~dexp(lambda_square/2)
eta[c,q]<-1/inv_eta[c,q]
C[c,q] ~ dnorm(0,eta[c,q]*alpha[q])
indicator_c[c,q]<-eta[c,q]*alpha[q]}
}

lambda ~ dgamma(1,1)
lambda_square<-lambda*lambda
gate_1[1] ~ dnorm(0,1)
gate_1[2] ~ dnorm(0,1)
gate_1[3] ~ dnorm(0,1)
gate_0[1] ~ dnorm(0,1)
gate_0[2] ~ dnorm(0,1)
gate_0[3] ~ dnorm(0,1)
intercept[1] ~ dnorm(0,1)
intercept[2] ~ dnorm(0,1)
intercept[3] ~ dnorm(0,1)
intercept[4] ~ dnorm(0,1)

}",file="PLS4.txt")

# model 5 class
cat("model{

 for (i in 1:n){
 ###gate
 class_2[i]<-gate_0[1]+gate_1[1]*X_gate[i]
 class_3[i]<-gate_0[2]+gate_1[2]*X_gate[i]
 class_4[i]<-gate_0[3]+gate_1[3]*X_gate[i]
 class_5[i]<-gate_0[4]+gate_1[4]*X_gate[i]
 pi[i,1]<-1/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i])+exp(class_5[i]))
 pi[i,2]<-exp(class_2[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i])+exp(class_5[i]))
 pi[i,3]<-exp(class_3[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i])+exp(class_5[i]))
 pi[i,4]<-exp(class_4[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i])+exp(class_5[i]))
 pi[i,5]<-exp(class_5[i])/(1+exp(class_2[i])+exp(class_3[i])+exp(class_4[i])+exp(class_5[i]))
 zeta[i] ~ dcat(pi[i,])
###pls
for (q in 1:Q){z[q,i] ~ dnorm(0,1)}

for (p in 1:P){
mu_x[p,i]<-W[p,1:Q] %*% z[1:Q,i]
x[p,i] ~ dnorm(mu_x[p,i],tau_S)}

mu_y[i]<-C[zeta[i],1:Q]%*%z[1:Q,i]+intercept[zeta[i]]
###shared variance in sim
y[i] ~ dnorm(mu_y[i],tau_P)
}
 
tau_S ~ dgamma(0.1,0.01)
Sigma<-1/sqrt(tau_S)
tau_P ~ dgamma(0.1,0.01)
Phi<-1/sqrt(tau_P)

for (q in 1:Q){
alpha[q]~dgamma(0.1,0.0001)
for (p in 1:P){W[p,q] ~ dnorm(0,alpha[q])}
for (c in 1:5){
inv_eta[c,q]~dexp(lambda_square/2)
eta[c,q]<-1/inv_eta[c,q]
C[c,q] ~ dnorm(0,eta[c,q]*alpha[q])
indicator_c[c,q]<-eta[c,q]*alpha[q]}
}

lambda ~ dgamma(1,1)
lambda_square<-lambda*lambda
gate_1[1] ~ dnorm(0,1)
gate_1[2] ~ dnorm(0,1)
gate_1[3] ~ dnorm(0,1)
gate_1[4] ~ dnorm(0,1)
gate_0[1] ~ dnorm(0,1)
gate_0[2] ~ dnorm(0,1)
gate_0[3] ~ dnorm(0,1)
gate_0[4] ~ dnorm(0,1)
intercept[1] ~ dnorm(0,1)
intercept[2] ~ dnorm(0,1)
intercept[3] ~ dnorm(0,1)
intercept[4] ~ dnorm(0,1)
intercept[5] ~ dnorm(0,1)

}",file="PLS5.txt")

if(SEED.START %in% c(1:100)){
  load( paste0("3class_hard",SEED.START,".rdata"))
  X<-as.matrix(dat[,5:72])
  Y<-dat$y
  P=ncol(X)
  P=P
  Q=P-1
  n=length(Y)
  data_combine<-list(
    n=n,
    P=P,
    x=t(X),
    y=Y,
    Q=Q
  )
  
  set.seed(SEED.START*100+SEED.START)
  
  jags.m <- jags( model.file= "PLS1.txt", 
                  data=data_combine, 
                  inits=list(list(C=as.vector(rnorm(Q,0,10)),
                                  W=matrix(rnorm(P*Q,0,10),ncol=Q),
                                  alpha=rep(1,Q),
                                  lambda=1,
                                  intercept=rnorm(1,0,0.5),
                                  tau_P=0.5,
                                  tau_S=0.5
                                  
                  )),
                  n.chains=1, 
                  n.iter = 6000,
                  n.burnin = 4000,
                  n.thin=1,
                  parameters.to.save=c("C","W","Sigma","Phi",
                                       "alpha","eta","indicator_c",
                                       "intercept")
  )
  save(jags.m, file = paste0("3hard_1class_jags",SEED.START,".rdata"))
}else if(SEED.START %in% c(101:200)){
    load( paste0("3class_hard",SEED.START-100,".rdata"))
    X<-as.matrix(dat[,5:72])
    Y<-dat$y
    X_gate<-dat$x_gate
    P=ncol(X)
    P=P
    Q=P-1
    n=length(Y)
    data_combine<-list(
      n=n,
      P=P,
      x=t(X),
      X_gate=X_gate,
      y=Y,
      Q=Q
    )
    
    set.seed(SEED.START*100+SEED.START)
    
    jags.m <- jags( model.file= "PLS2.txt", 
                    data=data_combine, 
                    inits=list(list(C=matrix(rnorm(2*Q,0,10),ncol=Q),
                                    W=matrix(rnorm(P*Q,0,10),ncol=Q),
                                    alpha=rep(1,Q),
                                    lambda=1,
                                    intercept=rnorm(2,0,0.5),
                                    gate_1=rnorm(1),
                                    gate_0=rnorm(1),
                                    tau_P=0.5,
                                    tau_S=0.5
                                    
                    )),
                    n.chains=1, 
                    n.iter = 6000,
                    n.burnin = 4000,
                    n.thin=1,
                    parameters.to.save=c("C","W","Sigma","gate_1","gate_0","Phi",
                                         "alpha","eta","indicator_c",
                                         "intercept","zeta")
    )
    save(jags.m, file = paste0("3hard_2class_jags",SEED.START-100,".rdata"))
    
    
  }else if(SEED.START %in% c(201:300)){
      load( paste0("3class_hard",SEED.START-200,".rdata"))
      X<-as.matrix(dat[,5:72])
      Y<-dat$y
      X_gate<-dat$x_gate
      P=ncol(X)
      P=P
      Q=P-1
      n=length(Y)
      data_combine<-list(
        n=n,
        P=P,
        x=t(X),
        X_gate=X_gate,
        y=Y,
        Q=Q
      )
      
      
      jags.m <- jags( model.file= "PLS3.txt", 
                      data=data_combine, 
                      inits=list(list(C=matrix(rnorm(3*Q,0,10),ncol=Q),
                                      W=matrix(rnorm(P*Q,0,10),ncol=Q),
                                      alpha=rep(1,Q),
                                      lambda=1,
                                      intercept=rnorm(3,0,0.5),
                                      gate_1=rnorm(2),
                                      gate_0=rnorm(2),
                                      tau_P=0.5,
                                      tau_S=0.5
                                      
                      )),
                      n.chains=1, 
                      n.iter = 6000,
                      n.burnin = 4000,
                      n.thin=1,
                      parameters.to.save=c("C","W","Sigma","gate_1","gate_0","Phi",
                                           "alpha","eta","indicator_c",
                                           "intercept","zeta")
      )
      save(jags.m, file = paste0("3hard_3class_jags",SEED.START-200,".rdata"))
      
    }else if(SEED.START %in% c(301:400)){
        load( paste0("3class_hard",SEED.START-300,".rdata"))
        X<-as.matrix(dat[,5:72])
        Y<-dat$y
        X_gate<-dat$x_gate
        P=ncol(X)
        P=P
        Q=P-1
        n=length(Y)
        data_combine<-list(
          n=n,
          P=P,
          x=t(X),
          X_gate=X_gate,
          y=Y,
          Q=Q
        )
        
        
        jags.m <- jags( model.file= "PLS4.txt", 
                        data=data_combine, 
                        inits=list(list(C=matrix(rnorm(4*Q,0,10),ncol=Q),
                                        W=matrix(rnorm(P*Q,0,10),ncol=Q),
                                        alpha=rep(1,Q),
                                        lambda=1,
                                        intercept=rnorm(4,0,0.5),
                                        gate_1=rnorm(3),
                                        gate_0=rnorm(3),
                                        tau_P=0.5,
                                        tau_S=0.5
                                        
                        )),
                        n.chains=1, 
                        n.iter = 6000,
                        n.burnin = 4000,
                        n.thin=1,
                        parameters.to.save=c("C","W","Sigma","gate_1","gate_0","Phi",
                                             "alpha","eta","indicator_c",
                                             "intercept","zeta")
        )
        save(jags.m, file = paste0("3hard_4class_jags",SEED.START-300,".rdata"))
        
      }else {
        load( paste0("3class_hard",SEED.START-400,".rdata"))
        X<-as.matrix(dat[,5:72])
        Y<-dat$y
        X_gate<-dat$x_gate
        P=ncol(X)
        P=P
        Q=P-1
        n=length(Y)
        data_combine<-list(
          n=n,
          P=P,
          x=t(X),
          X_gate=X_gate,
          y=Y,
          Q=Q
        )
        
        
        jags.m <- jags( model.file= "PLS5.txt", 
                        data=data_combine, 
                        inits=list(list(C=matrix(rnorm(5*Q,0,10),ncol=Q),
                                        W=matrix(rnorm(P*Q,0,10),ncol=Q),
                                        alpha=rep(1,Q),
                                        lambda=1,
                                        intercept=rnorm(5,0,0.5),
                                        gate_1=rnorm(4),
                                        gate_0=rnorm(4),
                                        tau_P=0.5,
                                        tau_S=0.5
                                        
                        )),
                        n.chains=1, 
                        n.iter = 6000,
                        n.burnin = 4000,
                        n.thin=1,
                        parameters.to.save=c("C","W","Sigma","gate_1","gate_0","Phi",
                                             "alpha","eta","indicator_c",
                                             "intercept","zeta")
        )
        save(jags.m, file = paste0("3hard_5class_jags",SEED.START-400,".rdata"))
      }
