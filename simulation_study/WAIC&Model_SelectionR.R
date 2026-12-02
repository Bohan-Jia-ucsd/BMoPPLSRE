library(loo)
load("loglike_2easy_1class.rdata")
load("loglike_2easy_2class.rdata")
load("loglike_2easy_3class.rdata")
load("loglike_2easy_4class.rdata")
load("loglike_2easy_5class.rdata")
waic_100<-matrix(0,nrow = 100,ncol = 5)
waic_se_100<-matrix(0,nrow = 100,ncol = 5)
looic_100<-matrix(0,nrow = 100,ncol = 5)
looic_se_100<-matrix(0,nrow = 100,ncol = 5)
for (i in 1:100) {
  waic_fit1 <- waic(loglike_2easy_1class[[i]])
  loo_fit1  <- loo(loglike_2easy_1class[[i]])
  waic_fit2 <- waic(loglike_2easy_2class[[i]])
  loo_fit2  <- loo(loglike_2easy_2class[[i]])
  waic_fit3 <- waic(loglike_2easy_3class[[i]])
  loo_fit3  <- loo(loglike_2easy_3class[[i]])
  waic_fit4 <- waic(loglike_2easy_4class[[i]])
  loo_fit4  <- loo(loglike_2easy_4class[[i]])
  waic_fit5 <- waic(loglike_2easy_5class[[i]])
  loo_fit5  <- loo(loglike_2easy_5class[[i]])
  
  waic_100[i,1]<-waic_fit1$estimates["waic", "Estimate"]
  waic_se_100[i,1]<-waic_fit1$estimates["waic", "SE"]
  looic_100[i,1]<-loo_fit1$estimates["looic", "Estimate"]
  looic_se_100[i,1]<-loo_fit1$estimates["looic", "SE"]
  
  waic_100[i,2]<-waic_fit2$estimates["waic", "Estimate"]
  waic_se_100[i,2]<-waic_fit2$estimates["waic", "SE"]
  looic_100[i,2]<-loo_fit2$estimates["looic", "Estimate"]
  looic_se_100[i,2]<-loo_fit2$estimates["looic", "SE"]
  
  waic_100[i,3]<-waic_fit3$estimates["waic", "Estimate"]
  waic_se_100[i,3]<-waic_fit3$estimates["waic", "SE"]
  looic_100[i,3]<-loo_fit3$estimates["looic", "Estimate"]
  looic_se_100[i,3]<-loo_fit3$estimates["looic", "SE"]
  
  waic_100[i,4]<-waic_fit4$estimates["waic", "Estimate"]
  waic_se_100[i,4]<-waic_fit4$estimates["waic", "SE"]
  looic_100[i,4]<-loo_fit4$estimates["looic", "Estimate"]
  looic_se_100[i,4]<-loo_fit4$estimates["looic", "SE"]
  
  waic_100[i,5]<-waic_fit5$estimates["waic", "Estimate"]
  waic_se_100[i,5]<-waic_fit5$estimates["waic", "SE"]
  looic_100[i,5]<-loo_fit5$estimates["looic", "Estimate"]
  looic_se_100[i,5]<-loo_fit5$estimates["looic", "SE"]
}

colMeans(waic_100)
colMeans(waic_se_100)
selected <- apply(waic_100, 1, which.min)
accuracy <- mean(selected == 2)
accuracy
wilcox.test(waic_100[,2], waic_100[,1], paired = TRUE)
wilcox.test(waic_100[,2], waic_100[,3], paired = TRUE)
wilcox.test(waic_100[,2], waic_100[,4], paired = TRUE)
wilcox.test(waic_100[,2], waic_100[,5], paired = TRUE)


colMeans(looic_100)
colMeans(looic_se_100)
selected <- apply(looic_100, 1, which.min)
accuracy <- mean(selected == 2)
accuracy
wilcox.test(looic_100[,2], looic_100[,1], paired = TRUE)
wilcox.test(looic_100[,2], looic_100[,3], paired = TRUE)
wilcox.test(looic_100[,2], looic_100[,4], paired = TRUE)
wilcox.test(looic_100[,2], looic_100[,5], paired = TRUE)


load("loglike_2hard_1class.rdata")
load("loglike_2hard_2class.rdata")
load("loglike_2hard_3class.rdata")
load("loglike_2hard_4class.rdata")
load("loglike_2hard_5class.rdata")
waic_100<-matrix(0,nrow = 100,ncol = 5)
waic_se_100<-matrix(0,nrow = 100,ncol = 5)
looic_100<-matrix(0,nrow = 100,ncol = 5)
looic_se_100<-matrix(0,nrow = 100,ncol = 5)
for (i in 1:100) {
  waic_fit1 <- waic(loglike_2hard_1class[[i]])
  loo_fit1  <- loo(loglike_2hard_1class[[i]])
  waic_fit2 <- waic(loglike_2hard_2class[[i]])
  loo_fit2  <- loo(loglike_2hard_2class[[i]])
  waic_fit3 <- waic(loglike_2hard_3class[[i]])
  loo_fit3  <- loo(loglike_2hard_3class[[i]])
  waic_fit4 <- waic(loglike_2hard_4class[[i]])
  loo_fit4  <- loo(loglike_2hard_4class[[i]])
  waic_fit5 <- waic(loglike_2hard_5class[[i]])
  loo_fit5  <- loo(loglike_2hard_5class[[i]])
  
  waic_100[i,1]<-waic_fit1$estimates["waic", "Estimate"]
  waic_se_100[i,1]<-waic_fit1$estimates["waic", "SE"]
  looic_100[i,1]<-loo_fit1$estimates["looic", "Estimate"]
  looic_se_100[i,1]<-loo_fit1$estimates["looic", "SE"]
  
  waic_100[i,2]<-waic_fit2$estimates["waic", "Estimate"]
  waic_se_100[i,2]<-waic_fit2$estimates["waic", "SE"]
  looic_100[i,2]<-loo_fit2$estimates["looic", "Estimate"]
  looic_se_100[i,2]<-loo_fit2$estimates["looic", "SE"]
  
  waic_100[i,3]<-waic_fit3$estimates["waic", "Estimate"]
  waic_se_100[i,3]<-waic_fit3$estimates["waic", "SE"]
  looic_100[i,3]<-loo_fit3$estimates["looic", "Estimate"]
  looic_se_100[i,3]<-loo_fit3$estimates["looic", "SE"]
  
  waic_100[i,4]<-waic_fit4$estimates["waic", "Estimate"]
  waic_se_100[i,4]<-waic_fit4$estimates["waic", "SE"]
  looic_100[i,4]<-loo_fit4$estimates["looic", "Estimate"]
  looic_se_100[i,4]<-loo_fit4$estimates["looic", "SE"]
  
  waic_100[i,5]<-waic_fit5$estimates["waic", "Estimate"]
  waic_se_100[i,5]<-waic_fit5$estimates["waic", "SE"]
  looic_100[i,5]<-loo_fit5$estimates["looic", "Estimate"]
  looic_se_100[i,5]<-loo_fit5$estimates["looic", "SE"]
}

colMeans(waic_100)
colMeans(waic_se_100)
selected <- apply(waic_100, 1, which.min)
accuracy <- mean(selected == 2)
accuracy
wilcox.test(waic_100[,2], waic_100[,1], paired = TRUE)
wilcox.test(waic_100[,2], waic_100[,3], paired = TRUE)
wilcox.test(waic_100[,2], waic_100[,4], paired = TRUE)
wilcox.test(waic_100[,2], waic_100[,5], paired = TRUE)


colMeans(looic_100)
colMeans(looic_se_100)
selected <- apply(looic_100, 1, which.min)
accuracy <- mean(selected == 2)
accuracy
wilcox.test(looic_100[,2], looic_100[,1], paired = TRUE)
wilcox.test(looic_100[,2], looic_100[,3], paired = TRUE)
wilcox.test(looic_100[,2], looic_100[,4], paired = TRUE)
wilcox.test(looic_100[,2], looic_100[,5], paired = TRUE)


load("loglike_3easy_1class.rdata")
load("loglike_3easy_2class.rdata")
load("loglike_3easy_3class.rdata")
load("loglike_3easy_4class.rdata")
load("loglike_3easy_5class.rdata")
waic_100<-matrix(0,nrow = 100,ncol = 5)
waic_se_100<-matrix(0,nrow = 100,ncol = 5)
looic_100<-matrix(0,nrow = 100,ncol = 5)
looic_se_100<-matrix(0,nrow = 100,ncol = 5)
for (i in 1:100) {
  waic_fit1 <- waic(loglike_3easy_1class[[i]])
  loo_fit1  <- loo(loglike_3easy_1class[[i]])
  waic_fit2 <- waic(loglike_3easy_2class[[i]])
  loo_fit2  <- loo(loglike_3easy_2class[[i]])
  waic_fit3 <- waic(loglike_3easy_3class[[i]])
  loo_fit3  <- loo(loglike_3easy_3class[[i]])
  waic_fit4 <- waic(loglike_3easy_4class[[i]])
  loo_fit4  <- loo(loglike_3easy_4class[[i]])
  waic_fit5 <- waic(loglike_3easy_5class[[i]])
  loo_fit5  <- loo(loglike_3easy_5class[[i]])
  
  waic_100[i,1]<-waic_fit1$estimates["waic", "Estimate"]
  waic_se_100[i,1]<-waic_fit1$estimates["waic", "SE"]
  looic_100[i,1]<-loo_fit1$estimates["looic", "Estimate"]
  looic_se_100[i,1]<-loo_fit1$estimates["looic", "SE"]
  
  waic_100[i,2]<-waic_fit2$estimates["waic", "Estimate"]
  waic_se_100[i,2]<-waic_fit2$estimates["waic", "SE"]
  looic_100[i,2]<-loo_fit2$estimates["looic", "Estimate"]
  looic_se_100[i,2]<-loo_fit2$estimates["looic", "SE"]
  
  waic_100[i,3]<-waic_fit3$estimates["waic", "Estimate"]
  waic_se_100[i,3]<-waic_fit3$estimates["waic", "SE"]
  looic_100[i,3]<-loo_fit3$estimates["looic", "Estimate"]
  looic_se_100[i,3]<-loo_fit3$estimates["looic", "SE"]
  
  waic_100[i,4]<-waic_fit4$estimates["waic", "Estimate"]
  waic_se_100[i,4]<-waic_fit4$estimates["waic", "SE"]
  looic_100[i,4]<-loo_fit4$estimates["looic", "Estimate"]
  looic_se_100[i,4]<-loo_fit4$estimates["looic", "SE"]
  
  waic_100[i,5]<-waic_fit5$estimates["waic", "Estimate"]
  waic_se_100[i,5]<-waic_fit5$estimates["waic", "SE"]
  looic_100[i,5]<-loo_fit5$estimates["looic", "Estimate"]
  looic_se_100[i,5]<-loo_fit5$estimates["looic", "SE"]
}

colMeans(waic_100)
colMeans(waic_se_100)
selected <- apply(waic_100, 1, which.min)
accuracy <- mean(selected == 3)
accuracy
wilcox.test(waic_100[,3], waic_100[,1], paired = TRUE)
wilcox.test(waic_100[,3], waic_100[,2], paired = TRUE)
wilcox.test(waic_100[,3], waic_100[,4], paired = TRUE)
wilcox.test(waic_100[,3], waic_100[,5], paired = TRUE)


colMeans(looic_100)
colMeans(looic_se_100)
selected <- apply(looic_100, 1, which.min)
accuracy <- mean(selected == 3)
accuracy
wilcox.test(looic_100[,3], looic_100[,1], paired = TRUE)
wilcox.test(looic_100[,3], looic_100[,2], paired = TRUE)
wilcox.test(looic_100[,3], looic_100[,4], paired = TRUE)
wilcox.test(looic_100[,3], looic_100[,5], paired = TRUE)

load("loglike_3hard_1class.rdata")
load("loglike_3hard_2class.rdata")
load("loglike_3hard_3class.rdata")
load("loglike_3hard_4class.rdata")
load("loglike_3hard_5class.rdata")
waic_100<-matrix(0,nrow = 100,ncol = 5)
waic_se_100<-matrix(0,nrow = 100,ncol = 5)
looic_100<-matrix(0,nrow = 100,ncol = 5)
looic_se_100<-matrix(0,nrow = 100,ncol = 5)
for (i in 1:100) {
  waic_fit1 <- waic(loglike_3hard_1class[[i]])
  loo_fit1  <- loo(loglike_3hard_1class[[i]])
  waic_fit2 <- waic(loglike_3hard_2class[[i]])
  loo_fit2  <- loo(loglike_3hard_2class[[i]])
  waic_fit3 <- waic(loglike_3hard_3class[[i]])
  loo_fit3  <- loo(loglike_3hard_3class[[i]])
  waic_fit4 <- waic(loglike_3hard_4class[[i]])
  loo_fit4  <- loo(loglike_3hard_4class[[i]])
  waic_fit5 <- waic(loglike_3hard_5class[[i]])
  loo_fit5  <- loo(loglike_3hard_5class[[i]])
  
  waic_100[i,1]<-waic_fit1$estimates["waic", "Estimate"]
  waic_se_100[i,1]<-waic_fit1$estimates["waic", "SE"]
  looic_100[i,1]<-loo_fit1$estimates["looic", "Estimate"]
  looic_se_100[i,1]<-loo_fit1$estimates["looic", "SE"]
  
  waic_100[i,2]<-waic_fit2$estimates["waic", "Estimate"]
  waic_se_100[i,2]<-waic_fit2$estimates["waic", "SE"]
  looic_100[i,2]<-loo_fit2$estimates["looic", "Estimate"]
  looic_se_100[i,2]<-loo_fit2$estimates["looic", "SE"]
  
  waic_100[i,3]<-waic_fit3$estimates["waic", "Estimate"]
  waic_se_100[i,3]<-waic_fit3$estimates["waic", "SE"]
  looic_100[i,3]<-loo_fit3$estimates["looic", "Estimate"]
  looic_se_100[i,3]<-loo_fit3$estimates["looic", "SE"]
  
  waic_100[i,4]<-waic_fit4$estimates["waic", "Estimate"]
  waic_se_100[i,4]<-waic_fit4$estimates["waic", "SE"]
  looic_100[i,4]<-loo_fit4$estimates["looic", "Estimate"]
  looic_se_100[i,4]<-loo_fit4$estimates["looic", "SE"]
  
  waic_100[i,5]<-waic_fit5$estimates["waic", "Estimate"]
  waic_se_100[i,5]<-waic_fit5$estimates["waic", "SE"]
  looic_100[i,5]<-loo_fit5$estimates["looic", "Estimate"]
  looic_se_100[i,5]<-loo_fit5$estimates["looic", "SE"]
}

colMeans(waic_100)
colMeans(waic_se_100)
selected <- apply(waic_100, 1, which.min)
accuracy <- mean(selected == 3)
accuracy
wilcox.test(waic_100[,3], waic_100[,1], paired = TRUE)
wilcox.test(waic_100[,3], waic_100[,2], paired = TRUE)
wilcox.test(waic_100[,3], waic_100[,4], paired = TRUE)
wilcox.test(waic_100[,3], waic_100[,5], paired = TRUE)


colMeans(looic_100)
colMeans(looic_se_100)
selected <- apply(looic_100, 1, which.min)
accuracy <- mean(selected == 3)
accuracy
wilcox.test(looic_100[,3], looic_100[,1], paired = TRUE)
wilcox.test(looic_100[,3], looic_100[,2], paired = TRUE)
wilcox.test(looic_100[,3], looic_100[,4], paired = TRUE)
wilcox.test(looic_100[,3], looic_100[,5], paired = TRUE)


load("loglike_4easy_1class.rdata")
load("loglike_4easy_2class.rdata")
load("loglike_4easy_3class.rdata")
load("loglike_4easy_4class.rdata")
load("loglike_4easy_5class.rdata")
waic_100<-matrix(0,nrow = 100,ncol = 5)
waic_se_100<-matrix(0,nrow = 100,ncol = 5)
looic_100<-matrix(0,nrow = 100,ncol = 5)
looic_se_100<-matrix(0,nrow = 100,ncol = 5)
for (i in 1:100) {
  waic_fit1 <- waic(loglike_4easy_1class[[i]])
  loo_fit1  <- loo(loglike_4easy_1class[[i]])
  waic_fit2 <- waic(loglike_4easy_2class[[i]])
  loo_fit2  <- loo(loglike_4easy_2class[[i]])
  waic_fit3 <- waic(loglike_4easy_3class[[i]])
  loo_fit3  <- loo(loglike_4easy_3class[[i]])
  waic_fit4 <- waic(loglike_4easy_4class[[i]])
  loo_fit4  <- loo(loglike_4easy_4class[[i]])
  waic_fit5 <- waic(loglike_4easy_5class[[i]])
  loo_fit5  <- loo(loglike_4easy_5class[[i]])
  
  waic_100[i,1]<-waic_fit1$estimates["waic", "Estimate"]
  waic_se_100[i,1]<-waic_fit1$estimates["waic", "SE"]
  looic_100[i,1]<-loo_fit1$estimates["looic", "Estimate"]
  looic_se_100[i,1]<-loo_fit1$estimates["looic", "SE"]
  
  waic_100[i,2]<-waic_fit2$estimates["waic", "Estimate"]
  waic_se_100[i,2]<-waic_fit2$estimates["waic", "SE"]
  looic_100[i,2]<-loo_fit2$estimates["looic", "Estimate"]
  looic_se_100[i,2]<-loo_fit2$estimates["looic", "SE"]
  
  waic_100[i,3]<-waic_fit3$estimates["waic", "Estimate"]
  waic_se_100[i,3]<-waic_fit3$estimates["waic", "SE"]
  looic_100[i,3]<-loo_fit3$estimates["looic", "Estimate"]
  looic_se_100[i,3]<-loo_fit3$estimates["looic", "SE"]
  
  waic_100[i,4]<-waic_fit4$estimates["waic", "Estimate"]
  waic_se_100[i,4]<-waic_fit4$estimates["waic", "SE"]
  looic_100[i,4]<-loo_fit4$estimates["looic", "Estimate"]
  looic_se_100[i,4]<-loo_fit4$estimates["looic", "SE"]
  
  waic_100[i,5]<-waic_fit5$estimates["waic", "Estimate"]
  waic_se_100[i,5]<-waic_fit5$estimates["waic", "SE"]
  looic_100[i,5]<-loo_fit5$estimates["looic", "Estimate"]
  looic_se_100[i,5]<-loo_fit5$estimates["looic", "SE"]
}
plot(x=1:1000,y=loglike_4easy_5class[[100]][,766],type = "l")
colMeans(waic_100)
colMeans(waic_se_100)
selected <- apply(waic_100, 1, which.min)
accuracy <- mean(selected == 4)
accuracy
wilcox.test(waic_100[,4], waic_100[,1], paired = TRUE)
wilcox.test(waic_100[,4], waic_100[,2], paired = TRUE)
wilcox.test(waic_100[,4], waic_100[,3], paired = TRUE)
wilcox.test(waic_100[,4], waic_100[,5], paired = TRUE)

colMeans(looic_100)
colMeans(looic_se_100)
selected <- apply(looic_100, 1, which.min)
accuracy <- mean(selected == 4)
accuracy
wilcox.test(looic_100[,4], looic_100[,1], paired = TRUE)
wilcox.test(looic_100[,4], looic_100[,2], paired = TRUE)
wilcox.test(looic_100[,4], looic_100[,3], paired = TRUE)
wilcox.test(looic_100[,4], looic_100[,5], paired = TRUE)



load("loglike_4hard_1class.rdata")
load("loglike_4hard_2class.rdata")
load("loglike_4hard_3class.rdata")
load("loglike_4hard_4class.rdata")
load("loglike_4hard_5class.rdata")
waic_100<-matrix(0,nrow = 100,ncol = 5)
waic_se_100<-matrix(0,nrow = 100,ncol = 5)
looic_100<-matrix(0,nrow = 100,ncol = 5)
looic_se_100<-matrix(0,nrow = 100,ncol = 5)
for (i in 1:100) {
  waic_fit1 <- waic(loglike_4hard_1class[[i]])
  loo_fit1  <- loo(loglike_4hard_1class[[i]])
  waic_fit2 <- waic(loglike_4hard_2class[[i]])
  loo_fit2  <- loo(loglike_4hard_2class[[i]])
  waic_fit3 <- waic(loglike_4hard_3class[[i]])
  loo_fit3  <- loo(loglike_4hard_3class[[i]])
  waic_fit4 <- waic(loglike_4hard_4class[[i]])
  loo_fit4  <- loo(loglike_4hard_4class[[i]])
  waic_fit5 <- waic(loglike_4hard_5class[[i]])
  loo_fit5  <- loo(loglike_4hard_5class[[i]])
  
  waic_100[i,1]<-waic_fit1$estimates["waic", "Estimate"]
  waic_se_100[i,1]<-waic_fit1$estimates["waic", "SE"]
  looic_100[i,1]<-loo_fit1$estimates["looic", "Estimate"]
  looic_se_100[i,1]<-loo_fit1$estimates["looic", "SE"]
  
  waic_100[i,2]<-waic_fit2$estimates["waic", "Estimate"]
  waic_se_100[i,2]<-waic_fit2$estimates["waic", "SE"]
  looic_100[i,2]<-loo_fit2$estimates["looic", "Estimate"]
  looic_se_100[i,2]<-loo_fit2$estimates["looic", "SE"]
  
  waic_100[i,3]<-waic_fit3$estimates["waic", "Estimate"]
  waic_se_100[i,3]<-waic_fit3$estimates["waic", "SE"]
  looic_100[i,3]<-loo_fit3$estimates["looic", "Estimate"]
  looic_se_100[i,3]<-loo_fit3$estimates["looic", "SE"]
  
  waic_100[i,4]<-waic_fit4$estimates["waic", "Estimate"]
  waic_se_100[i,4]<-waic_fit4$estimates["waic", "SE"]
  looic_100[i,4]<-loo_fit4$estimates["looic", "Estimate"]
  looic_se_100[i,4]<-loo_fit4$estimates["looic", "SE"]
  
  waic_100[i,5]<-waic_fit5$estimates["waic", "Estimate"]
  waic_se_100[i,5]<-waic_fit5$estimates["waic", "SE"]
  looic_100[i,5]<-loo_fit5$estimates["looic", "Estimate"]
  looic_se_100[i,5]<-loo_fit5$estimates["looic", "SE"]
}

colMeans(waic_100)
colMeans(waic_se_100)
selected <- apply(waic_100, 1, which.min)
accuracy <- mean(selected == 4)
accuracy
wilcox.test(waic_100[,4], waic_100[,1], paired = TRUE)
wilcox.test(waic_100[,4], waic_100[,2], paired = TRUE)
wilcox.test(waic_100[,4], waic_100[,3], paired = TRUE)
wilcox.test(waic_100[,4], waic_100[,5], paired = TRUE)


colMeans(looic_100)
colMeans(looic_se_100)
selected <- apply(looic_100, 1, which.min)
accuracy <- mean(selected == 4)
accuracy
wilcox.test(looic_100[,4], looic_100[,1], paired = TRUE)
wilcox.test(looic_100[,4], looic_100[,2], paired = TRUE)
wilcox.test(looic_100[,4], looic_100[,3], paired = TRUE)
wilcox.test(looic_100[,4], looic_100[,5], paired = TRUE)

