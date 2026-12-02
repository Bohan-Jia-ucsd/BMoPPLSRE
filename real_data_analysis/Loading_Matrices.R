library(R2jags)
library(tidyverse)

load("completedata_4class_jags1.rdata")
data_alpha_mean<-data.frame(cbind(Dimension=1:67,
                                  Mean=jags.m$BUGSoutput$mean$alpha))
W_draws<-jags.m$BUGSoutput$sims.list$W
W_abs_mean <- apply(abs(W_draws), c(2, 3), mean)
alpha_order <- data_alpha_mean %>%
  arrange(Mean) %>%
  pull(Dimension) %>%
  as.character()


heat_df <- expand.grid(row_dim = 1:68,component = 1:67)
heat_df$value <- as.vector(W_abs_mean)

heat_df$component <- factor(as.character(heat_df$component),levels = alpha_order)

W4<-ggplot(heat_df, aes(x = component, y = row_dim, fill = value)) +
  geom_tile() +
  scale_fill_gradient(
    low = "white",
    high = "darkblue"
  ) +
  scale_y_reverse() +
  labs(
    x = expression(paste("Latent Dimension (Ordered by ", alpha, ")")),
    y = "Observed Dimension",
    fill = "Mean |W|",
    title = expression("4-Class Model: Absolute Loadings " * "|" * W * "|")
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 7),
    plot.title = element_text(hjust = 0.5)
  )

#C###########################
C_draws<-jags.m$BUGSoutput$sims.list$C
c_indict_Draws<-jags.m$BUGSoutput$sims.list$indicator_c
plot_df <- expand.grid(class = 1:4,dim = 1:67) %>%
  mutate(
    mean_value = mapply(function(k, q)
      mean(C_draws[, k, q]), class, dim),
    q025 = mapply(function(k, q)
      quantile(C_draws[, k, q], 0.025), class, dim),
    q975 = mapply(function(k, q)
      quantile(C_draws[, k, q], 0.975), class, dim),
    c_indict = mapply(function(k, q)
      mean(c_indict_Draws[, k, q]), class, dim)
  )
plot_df <- plot_df %>%
  group_by(class) %>%
  arrange(c_indict, .by_group = TRUE) %>%
  mutate(ordered_dim = row_number()) %>%
  ungroup()

C4<-ggplot(plot_df, aes(x = ordered_dim, y = mean_value)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(ymin = q025, ymax = q975),
    width = 0.2,
    linewidth = 0.3,
    alpha = 0.6
  ) +
  geom_point(
    color = "red",
    size = 0.8,
    alpha = 0.7
  ) +
  facet_wrap(~ class, ncol = 2) +
  labs(
    x = expression(paste("Latent Dimension (Ordered by ",tau[k*q] %*% alpha[q], ")")),
    y = expression(C[kq]),
    title = "4-Class Model: Class-Specific Loadings"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold")
  )

