library(R2jags)
library(tidyverse)

load("completedata_4class_jags1.rdata")
z_draws<-jags.m$BUGSoutput$sims.list$zeta
S <- nrow(z_draws)
N <- ncol(z_draws)
K <- 4
p_mat <- sapply(1:K, function(k) {
  colMeans(z_draws == k)
})
colnames(p_mat) <- paste0("Class", 1:K)
prob_df <- data.frame(
  item = 1:N,
  p_mat)

prob_df <- prob_df %>%
  rowwise() %>%
  mutate(
    map_class = which.max(c_across(starts_with("Class"))),
    max_prob = max(c_across(starts_with("Class")))) %>%
  ungroup() %>%
  arrange(map_class, desc(max_prob)) %>%
  mutate(item_order = row_number())
prob_long <- prob_df %>%
  pivot_longer(
    cols = starts_with("Class"),
    names_to = "class",
    values_to = "prob"
  )
p1<-ggplot(prob_long, aes(x = item_order, y = prob, fill = class)) +
  geom_col(width = 1) +
  labs(
    x = "Items",
    y = "Posterior class probability"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

count_df <- prob_df %>%
  count(map_class) %>%
  complete(map_class = 1:K, fill = list(n = 0)) %>%
  mutate(class = paste0("Class ", map_class))

p2 <- ggplot(count_df, aes(x = class, y = n, fill = class)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = n),
    vjust = -0.4,
    size = 3.5,
    fontface = "bold"
  ) +
  labs(
    x = "Class",
    y = "Number of Items"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  theme_bw() +
  theme(
    legend.position = "none"
  )

################
gate_0_draws<-jags.m$BUGSoutput$sims.list$gate_0
gate_1_draws<-jags.m$BUGSoutput$sims.list$gate_1
S <- dim(gate_0_draws)[1]
K <- 4

age_grid <- seq(-2.614934,2.132245,length.out = 100)

newdata <- expand.grid(
  age = age_grid,
  sex = c(1, 2)
)

G <- nrow(newdata)
omega_draws <- array(NA_real_, dim = c(S, G, K))

for (s in 1:S) {
  eta <- matrix(0, nrow = G, ncol = K)
  for (k in 2:K) {
    eta[, k] <-gate_0_draws[s, newdata$sex, k - 1]+gate_1_draws[s, k - 1] * newdata$age
  }
  
  eta <- sweep(eta, 1, apply(eta, 1, max), "-")
  exp_eta <- exp(eta)
  omega_draws[s, , ] <- exp_eta / rowSums(exp_eta)
}
omega_mean <- apply(omega_draws, c(2, 3), mean)
omega_low  <- apply(omega_draws, c(2, 3), quantile, 0.025)
omega_high <- apply(omega_draws, c(2, 3), quantile, 0.975)

gate_df <- data.frame(
  age = rep(newdata$age, K),
  sex = factor(
    rep(newdata$sex, K),
    levels = c(1, 2),
    labels = c("Sex 1", "Sex 2")
  ),
  class = factor(
    rep(1:K, each = G),
    labels = paste("Class", 1:K)
  ),
  mean_value = as.vector(omega_mean),
  q025 = as.vector(omega_low),
  q975 = as.vector(omega_high)
)
p_gate4 <- ggplot(gate_df,
  aes(
    x = age,
    y = mean_value,
    color = class,
    fill = class)) +
  geom_ribbon(
    aes(ymin = q025, ymax = q975),
    alpha = 0.15,
    color = NA) +
  geom_line(
    linewidth = 0.8) +
  facet_wrap(~ sex, ncol = 2) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    x = "Age",
    y = "Posterior Gating Probability",
    color = "Class",
    fill = "Class",
    title = "Class-Specific Gating Probabilities"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      size = 16),
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom")

