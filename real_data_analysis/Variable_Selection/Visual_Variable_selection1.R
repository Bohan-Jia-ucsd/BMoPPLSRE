library(tidyverse)
library(ggplot2)
library(R2jags)

load("completedata_1class_jags1.rdata")
dat_alpha<-as.data.frame(cbind(dim=1:67,
t(jags.m$BUGSoutput$sims.list$alpha)))
colnames(dat_alpha)<-c("dim",as.character(1:2000))
dat_alpha <- dat_alpha%>%
  pivot_longer( !dim, names_to = "sample", values_to = "value"
  )

dat_alpha$dim<-as.factor(dat_alpha$dim)

p_alpha1<-ggplot(dat_alpha, aes(x = reorder(dim, value, FUN = mean), 
                      y = value)) +
  geom_jitter(width = 0.2, alpha = 0.05, size = 0.3) +
  labs(
    x = "Dimension"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1)
  )+ stat_summary(fun = mean,geom = "point",color = "red",size = 0.3
  )+
  stat_summary(aes(group = 1),fun = mean,geom = "line",color = "red",linewidth = 0.3
  )+ggtitle(expression(alpha)) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16)
  )+ geom_vline(xintercept = 11, linetype = "dashed",
                color = "blue", linewidth = 0.5)+
  ggtitle(expression("1-Class Model: " * alpha))

#######CI1

dat_CI1<-as.data.frame(cbind(dim=1:67,
                               t(jags.m$BUGSoutput$sims.list$indicator_c[,])))
colnames(dat_CI1)<-c("dim",as.character(1:2000))
dat_CI1 <- dat_CI1%>%
  pivot_longer( !dim, names_to = "sample", values_to = "value"
  )

dat_CI1$dim<-as.factor(dat_CI1$dim)

top_dims<-dat_CI1%>%group_by(dim) %>%
  summarise(mean_value = mean(value), .groups = "drop") %>%
  arrange(mean_value) %>%
  slice(1:9) %>%
  pull(dim)

p1<-dat_CI1%>%filter(dim %in% top_dims)%>%group_by(dim) %>%
  summarise(mean_value = mean(value)) %>%
  ggplot(aes(x = reorder(dim, mean_value), 
             y = mean_value)) +
  geom_point(alpha = 0.5,size=1) +
  labs(
    x = "Dimension",
    y = ""
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1)
  )+ggtitle(expression("1 Class Model: " *tau[q] %*% alpha[q])) +
  theme(axis.title.x = element_text(size = 6),
    plot.title = element_text(hjust = 0.5, size = 16)
  )+geom_text(aes(label = round(mean_value, 2)), vjust = -0.35,hjust=0.8,size = 2,fontface = "bold")+
  geom_line(aes(group = F),alpha = 1,linewidth  =0.2)+ 
  geom_vline(xintercept = 6, linetype = "dashed",color = "blue", linewidth = 0.5)

