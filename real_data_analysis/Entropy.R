library(R2jags)
library(tidyverse)

zeta<-data.frame()
for (i in 1:10648) {
  zeta[i,1]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==1)
  zeta[i,2]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==2)
}
prob<-zeta/(zeta[,1]+zeta[,2])
entropy<-0
for (i in 1:10648) {
  for (k in 1:ncol(prob)) {
    entropy<-entropy-(log2(prob[i,k]^(prob[i,k])))
  }
}
entropy
entropy/10648

zeta<-data.frame()
for (i in 1:10648) {
  zeta[i,1]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==1)
  zeta[i,2]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==2)
  zeta[i,3]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==3)
}
prob<-zeta/(zeta[,1]+zeta[,2]+zeta[,3])
entropy<-0
for (i in 1:10648) {
  for (k in 1:ncol(prob)) {
    entropy<-entropy-(log2(prob[i,k]^(prob[i,k])))
  }
}
entropy 
entropy/10648

zeta<-data.frame()
for (i in 1:10648) {
  zeta[i,1]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==1)
  zeta[i,2]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==2)
  zeta[i,3]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==3)
  zeta[i,4]<-sum(jags.m$BUGSoutput$sims.list$zeta[1:2000,i]==4)
}
prob<-zeta/(zeta[,1]+zeta[,2]+zeta[,3]+zeta[,4])
entropy<-0
for (i in 1:10648) {
  for (k in 1:ncol(prob)) {
    entropy<-entropy-(log2(prob[i,k]^(prob[i,k])))
  }
}
entropy
entropy/10648 
