library(R2jags)
library(tidyverse)

load("completedata_4class_jags1.rdata")
W_draws<-jags.m$BUGSoutput$sims.list$W
C_draws<-jags.m$BUGSoutput$sims.list$C
S <- dim(W_draws)[1]
P <- dim(W_draws)[2]
K <- dim(C_draws)[2]
sigma_x_draws<-jags.m$BUGSoutput$sims.list$Sigma
sigma_y_draws<-jags.m$BUGSoutput$sims.list$Phi
rho_draws <- array(NA_real_, dim = c(S, P, K))

for (s in 1:S) {
  
  W_s <- W_draws[s, , ]
  C_s <- C_draws[s, , ]
  var_x <- rowSums(W_s^2) + sigma_x_draws[s]^2
  var_y <- rowSums(C_s^2) + sigma_y_draws[s]^2
  cov_xy <- W_s %*% t(C_s)
  rho_draws[s, , ] <-sweep(sweep(cov_xy, 1, sqrt(var_x), "/"),2, sqrt(var_y), "/")
}

rho_mean <- apply(rho_draws, c(2, 3), mean)
rho_low  <- apply(rho_draws, c(2, 3), quantile, probs = 0.025)
rho_high <- apply(rho_draws, c(2, 3), quantile, probs = 0.975)

plot_df <- expand.grid(dim = 1:P,class = 1:K)%>%
  mutate(
    mean_value = as.vector(rho_mean),
    q025 = as.vector(rho_low),
    q975 = as.vector(rho_high)
  )


plot_df <- plot_df %>%
  mutate(
    dim = factor(dim, levels = 1:68),
    class = factor(class, labels = paste("Class", 1:K))
  )

C4 <- ggplot(plot_df,aes(x = dim, y = class, fill = mean_value)) +
  geom_tile(color = "white", linewidth = 0.1) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Correlation"
  ) +
  labs(
    x = "Observed Dimension",
    y = NULL,
    title = "Class-Specific Correlations Between X and Y"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(
      angle = 90, hjust = 1,
      color = "black", size = 7
    ),
    axis.text.y = element_text(color = "black"),
    plot.title = element_text(hjust = 0.5)
  )


