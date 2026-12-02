library(tidyverse)
library(ggplot2)
library(R2jags)
data_alpha<-data.frame()
data_c_indicator_1<-data.frame()
data_c_indicator_2<-data.frame()
data_c_indicator_3<-data.frame()
data_c_indicator_4<-data.frame()
for (i in 1:100) {
  load(paste0("4easy_4class_jags",i,".rdata"))
  x<-(1:67)
  alpha<-sort(jags.m$BUGSoutput$mean$alpha)
  c_indicator_1<-sort(jags.m$BUGSoutput$mean$indicator_c[1,])
  c_indicator_2<-sort(jags.m$BUGSoutput$mean$indicator_c[2,])
  c_indicator_3<-sort(jags.m$BUGSoutput$mean$indicator_c[3,])
  c_indicator_4<-sort(jags.m$BUGSoutput$mean$indicator_c[4,])
  data_alpha<-rbind(data_alpha,
                    cbind(x=x,alpha=alpha,
                          sim=rep(i,67)))
  data_c_indicator_1<-rbind(data_c_indicator_1,
                                cbind(x=x,c_indicator_1=c_indicator_1,
                                      sim=rep(i,67)))
  data_c_indicator_2<-rbind(data_c_indicator_2,
                                cbind(x=x,c_indicator_2=c_indicator_2,
                                      sim=rep(i,67)))
  data_c_indicator_3<-rbind(data_c_indicator_3,
                                cbind(x=x,c_indicator_3=c_indicator_3,
                                      sim=rep(i,67)))
  data_c_indicator_4<-rbind(data_c_indicator_4,
                                cbind(x=x,c_indicator_4=c_indicator_4,
                                      sim=rep(i,67)))
}

data_VSelect<-list(data_alpha,data_c_indicator_1,data_c_indicator_2,
                   data_c_indicator_3,data_c_indicator_4)
save(data_VSelect,file ="data_VSelect_4class_easy.rdata")
