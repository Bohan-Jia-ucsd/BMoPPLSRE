# we mimic the true data set in
# 1) using 68 dimension
# 2) using the parameters of the PCA part, W and error term variance
# we use the first two dimensions of Z to generate X
# we use only the first dimension of Z to generate Y
library(tidyverse)
library(R2jags)
load("800sample_2class_jags.rdata")
W1<-jags.m$BUGSoutput$mean$W[,50]
W2<-jags.m$BUGSoutput$mean$W[,3]
n=800
n_sim=100
W<-as.matrix(cbind(W1,W2))
sigma_x<-jags.m$BUGSoutput$mean$Sigma

for (j in 1:n_sim) {
  set.seed(n_sim*100+n_sim^2)
  z1<-rnorm(n,0,1)
  z2<-rnorm(n,0,1)
  z<-as.matrix(rbind(z1,z2))
  mu_x<-W%*%z
  P<-68
  X <- mu_x + matrix(rnorm(P*n,0,sigma_x), nrow=P, ncol=n)
  error1<-rnorm(n,0,0.8)
  error2<-rnorm(n,0,0.8)
  error3<-rnorm(n,0,0.8)
  y1<- -4-2*z1+error1
  y2<- -0.8+0.3*z1+error2
  y3<- 4+2*z1+error3
  id<-c(1:n)
  x_gate<-rbinom(n = n, size = 1, prob = 0.5)
  xi_1<-c(0)
  xi_2<-c(0.25)
  xi_3<-c(0.1)
  prob<-cbind(exp(0+x_gate*xi_1),exp(-0.1+x_gate*xi_2),exp(0.15+x_gate*xi_3))
  prob<-prob/rowSums(prob)
  prob<-data.frame(prob)
  Class<-rep(NA,n)
  for (i in 1:n) {
    Class[i]<-sample(c(1,2,3),1,prob = prob[i,])
  }
  prob<-prob%>%
    mutate(class=Class)
  dat<-prob%>%
    mutate(id=id,x_gate=x_gate,
           y=case_when(class==1 ~ y1,
                       class==2 ~ y2,
                       class==3 ~ y3))
  dat<-data.frame(cbind(dat[,c(-1,-2,-3)],t(X)))
  save(dat,file = paste0("3class_easy",j,".rdata"))
}


