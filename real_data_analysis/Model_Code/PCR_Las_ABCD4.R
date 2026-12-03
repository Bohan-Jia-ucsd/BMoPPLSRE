library(tidyverse)
library(R2jags)
SEED.START = as.integer(Sys.getenv("SLURM_ARRAY_TASK_ID"))
set.seed(SEED.START^3+SEED.START*1161)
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
# model 4 class
cat("model{

 for (i in 1:n){
 ###gate
class_2[i] <- gate_0[X_gate[i,1],1] + gate_1[1]*X_gate[i,2]
              
class_3[i] <- gate_0[X_gate[i,1],2] + gate_1[2]*X_gate[i,2]

class_4[i] <- gate_0[X_gate[i,1],3] + gate_1[3]*X_gate[i,2]

m12[i]  <- max(0, class_2[i])
m123[i] <- max(m12[i], class_3[i])
m[i]    <- max(m123[i], class_4[i])

e1[i] <- exp(-m[i])
e2[i] <- exp(class_2[i] - m[i])
e3[i] <- exp(class_3[i] - m[i])
e4[i] <- exp(class_4[i] - m[i])

den[i] <- e1[i] + e2[i] + e3[i] + e4[i]

pi[i,1] <- e1[i] / den[i]
pi[i,2] <- e2[i] / den[i]
pi[i,3] <- e3[i] / den[i]
pi[i,4] <- e4[i] / den[i]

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
inv_eta[c,q]~dexp(lambda_square/2) T(0.000001, 10)
eta[c,q]<-1/inv_eta[c,q]
C_raw[c,q] ~ dnorm(0,1)
C[c,q] <- C_raw[c,q] * sqrt(inv_eta[c,q] / alpha[q])
indicator_c[c,q]<-eta[c,q]*alpha[q]}
}

lambda ~ dgamma(1,1)
lambda_square<-lambda*lambda
gate_1[1] ~ dnorm(0,1)
gate_1[2] ~ dnorm(0,1)
gate_1[3] ~ dnorm(0,1)
gate_0[1,1] ~ dnorm(0,1)
gate_0[1,2] ~ dnorm(0,1)
gate_0[1,3] ~ dnorm(0,1)
gate_0[2,1] ~ dnorm(0,1)
gate_0[2,2] ~ dnorm(0,1)
gate_0[2,3] ~ dnorm(0,1)
intercept[1] ~ dnorm(0,1)
intercept[2] ~ dnorm(0,1)
intercept[3] ~ dnorm(0,1)
intercept[4] ~ dnorm(0,1)

}",file="PLS4.txt")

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
                inits=list(list(C_raw=matrix(rnorm(4*Q,0,0.02),ncol=Q),
                                W=matrix(rnorm(P*Q,0,0.02),ncol=Q),
                                inv_eta=matrix(rep(0.01,4*Q),ncol=Q),
                                alpha=rep(1,Q),
                                lambda=1,
                                intercept=rep(0,4),
                                gate_1=rnorm(3,0,0.01),
                                gate_0=matrix(rep(0,6),ncol=3),
                                tau_P=1,
                                tau_S=1
                )),
                n.chains=1, 
                n.iter = 6000,
                n.burnin = 4000,
                n.thin=1,
                parameters.to.save=c("C","W","Sigma","gate_1","gate_0","Phi",
                                     "alpha","eta","indicator_c",
                                     "intercept","zeta")
)
save(jags.m, file = paste0("completedata_4class_jags",SEED.START,".rdata"))

