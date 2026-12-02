library(tidyverse)
library(ggplot2)
load("data_VSelect_4class_easy.rdata")
#standardized alpha first
dat_alpha<-data_VSelect[[1]]%>%group_by(sim)%>%
  mutate(alpha_standardized=alpha/min(alpha))
result<-dat_alpha%>%group_by(x)%>%
  summarize(mean(alpha_standardized),
            sd(alpha_standardized),
            range(alpha_standardized)[1],
            range(alpha_standardized)[2])
write.csv(result, "4hard_alpha.csv", row.names = TRUE)

dat_alpha%>%
ggplot(aes(x = x,y = alpha,group = sim)) + geom_line(alpha = 0.10, linewidth = 0.25) +
  stat_summary(aes(group = 1),fun = mean,geom = "line",linewidth = 1.1) +
  labs(x = expression("Dimension " * q),y = expression(alpha[q])) +
  theme_bw()+
  geom_vline(
    xintercept = 2,
    linetype = "dashed",
    linewidth = 0.6,
    color="red"
  )+scale_x_continuous(breaks = c(1, 2, 3,4,10, 20, 30, 40, 50, 60, 67))

#######CI1
dat_CI<-data_VSelect[[2]]%>%group_by(sim)%>%
  mutate(CI_standardized=c_indicator_1/min(c_indicator_1))

p1<-dat_CI%>%
  filter(x<=5)%>%
  ggplot(aes(x = x,y = CI_standardized,group = sim)) + geom_line(alpha = 0.10, linewidth = 0.25) +
  stat_summary(aes(group = 1),fun = mean,geom = "line",linewidth = 1.1) +
  labs(
    x = expression("Dimension " * q),
    y = expression(tau[1*q] %*% alpha[q])
  ) +
  theme_bw()+scale_x_continuous(breaks = c(1, 2, 3,4,5))
result<-dat_CI%>%group_by(x)%>%
  summarize(mean(CI_standardized),
            sd(CI_standardized),
            range(CI_standardized)[1],
            range(CI_standardized)[2])
write.csv(result, "4easy_CI1.csv", row.names = TRUE)
write.csv(result, "4hard_CI1.csv", row.names = TRUE)
#######CI2
dat_CI<-data_VSelect[[3]]%>%group_by(sim)%>%
  mutate(CI_standardized=c_indicator_2/min(c_indicator_2))

p2<-dat_CI%>%
  filter(x<=5)%>%
  ggplot(aes(x = x,y = CI_standardized,group = sim)) + geom_line(alpha = 0.10, linewidth = 0.25) +
  stat_summary(aes(group = 1),fun = mean,geom = "line",linewidth = 1.1) +
  labs(
    x = expression("Dimension " * q),
    y = expression(tau[2*q] %*% alpha[q])
  ) +
  theme_bw()+scale_x_continuous(breaks = c(1, 2, 3,4,5))
result<-dat_CI%>%group_by(x)%>%
  summarize(mean(CI_standardized),
            sd(CI_standardized),
            range(CI_standardized)[1],
            range(CI_standardized)[2])
write.csv(result, "4easy_CI2.csv", row.names = TRUE)
write.csv(result, "4hard_CI2.csv", row.names = TRUE)
#######CI3
dat_CI<-data_VSelect[[4]]%>%group_by(sim)%>%
  mutate(CI_standardized=c_indicator_3/min(c_indicator_3))

p3<-dat_CI%>%
  filter(x<=5)%>%
  ggplot(aes(x = x,y = CI_standardized,group = sim)) + geom_line(alpha = 0.10, linewidth = 0.25) +
  stat_summary(aes(group = 1),fun = mean,geom = "line",linewidth = 1.1) +
  labs(
    x = expression("Dimension " * q),
    y = expression(tau[3*q] %*% alpha[q])
  ) +
  theme_bw()+scale_x_continuous(breaks = c(1, 2, 3,4,5))
result<-dat_CI%>%group_by(x)%>%
  summarize(mean(CI_standardized),
            sd(CI_standardized),
            range(CI_standardized)[1],
            range(CI_standardized)[2])
write.csv(result, "4easy_CI3.csv", row.names = TRUE)
write.csv(result, "4hard_CI3.csv", row.names = TRUE)
#######CI4
dat_CI<-data_VSelect[[5]]%>%group_by(sim)%>%
  mutate(CI_standardized=c_indicator_4/min(c_indicator_4))

p4<-dat_CI%>%
  filter(x<=5)%>%
  ggplot(aes(x = x,y = CI_standardized,group = sim)) + geom_line(alpha = 0.10, linewidth = 0.25) +
  stat_summary(aes(group = 1),fun = mean,geom = "line",linewidth = 1.1) +
  labs(
    x = expression("Dimension " * q),
    y = expression(tau[4*q] %*% alpha[q])
  ) +
  theme_bw()+scale_x_continuous(breaks = c(1, 2, 3,4,5))
result<-dat_CI%>%group_by(x)%>%
  summarize(mean(CI_standardized),
            sd(CI_standardized),
            range(CI_standardized)[1],
            range(CI_standardized)[2])
write.csv(result, "4easy_CI4.csv", row.names = TRUE)
write.csv(result, "4hard_CI4.csv", row.names = TRUE)

ggpubr::ggarrange(p1,p2,p3,p4,
                  #p_outcome,
                  common.legend = TRUE,
                  ncol = 2, nrow = 2,legend = "bottom"
)
