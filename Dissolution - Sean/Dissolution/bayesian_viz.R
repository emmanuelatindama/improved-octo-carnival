library(ggplot2)

# Settings
mu_prior <- 95
sigma_prior <- 5

set.seed(123)
n_batch <- 15
n_stage <- 3
n_sample <- 1000

# Priors for random effect SDs AND measurement error SDs
tau_prior     <- rexp(1, rate=1/3) # batch SD prior
gamma_prior   <- rexp(1, rate=1)   # stage SD prior
sigma_prior_v <- rexp(1, rate=1)   # measurement error SD prior

# Contrasting color vectors for batch and stage overlays (not for prior vs posterior)
batch_colors <- rep("grey70", n_batch) # fill all batches with muted color for clarity
stage_colors <- rep("grey60", n_stage)

# Visualize global mean prior
global_mean_prior <- rnorm(n_sample, mu_prior, sigma_prior)

ggplot(data.frame(x=global_mean_prior), aes(x=x)) +
  geom_density(color="black", fill="lightskyblue", alpha=0.6) +
  labs(title="Prior: Global Mean", x="Global mean", y="Density") +
  theme_minimal(base_family="Segoe UI", base_size=12)

# Visualize batch effect prior
batch_sds <- sample(tau_prior, 1, replace=TRUE)
batch_effects <- sapply(batch_sds, function(sd) rnorm(n_sample, 0, sd))
batch_effects_long <- data.frame(value = as.vector(batch_effects),
                                 batch = rep(1:n_batch, each=n_sample))
ggplot(batch_effects_long, aes(x=value, group=factor(batch), fill=factor(batch), color=factor(batch))) +
  geom_density(alpha=0.18, size=1) +
  scale_fill_manual(values=batch_colors) +
  scale_color_manual(values=batch_colors) +
  labs(title="Prior: Batch Effect (Global SD from Exp with mean = 3)", x="Batch effect value", y="Density") +
  theme_minimal(base_family="Segoe UI", base_size=12) +
  theme(legend.position="none")

# Visualize stage effect prior
stage_sds <- sample(gamma_prior, 1, replace=TRUE)
stage_effects <- sapply(stage_sds, function(sd) rnorm(n_sample, 0, sd))
stage_effects_long <- data.frame(value = as.vector(stage_effects),
                                 stage = rep(1:n_stage, each=n_sample))
ggplot(stage_effects_long, aes(x=value, group=factor(stage), fill=factor(stage), color=factor(stage))) +
  geom_density(alpha=0.25, size=1) +
  scale_fill_manual(values=stage_colors) +
  scale_color_manual(values=stage_colors) +
  labs(title="Prior: Stage Effects (Global SD from Exp with mean = 1)", x="Stage effect value", y="Density") +
  theme_minimal(base_family="Segoe UI", base_size=12) +
  theme(legend.position="none")

#### model fitting/posterior ############################################################

# After fitting, e.g. posterior global mean narrows
global_mean_post <- rnorm(n_sample, 96, 2)

ggplot(data.frame(x=global_mean_post), aes(x=x)) +
  geom_density(color="black", fill="dodgerblue", alpha=0.6) +
  labs(title="Posterior: Global Mean", x="Global mean", y="Density") +
  theme_minimal(base_family="Segoe UI", base_size=12)

# Posterior batch effect SDs (simulated from exponential!)
batch_sds_post <- rexp(1, rate=1/3)
batch_effects_post <- sapply(batch_sds_post, function(sd) rnorm(n_sample, rnorm(1,0,0.5), sd))
batch_effects_post_long <- data.frame(value = as.vector(batch_effects_post),
                                      batch = rep(1:n_batch, each=n_sample))
ggplot(batch_effects_post_long, aes(x=value, group=factor(batch), fill=factor(batch), color=factor(batch))) +
  geom_density(alpha=0.18, size=1) +
  scale_fill_manual(values=batch_colors) +
  scale_color_manual(values=batch_colors) +
  labs(title="Posterior: Batch Effects (across batches)", x="Batch effect value", y="Density") +
  theme_minimal(base_family="Segoe UI", base_size=12) +
  theme(legend.position="none")

# Posterior stage effect SDs (simulated from exponential!)
stage_sds_post <- rexp(1, rate=1)
stage_effects_post <- sapply(stage_sds_post, function(sd) rnorm(n_sample, rnorm(1,0,0.2), sd))
stage_effects_post_long <- data.frame(value = as.vector(stage_effects_post),
                                      stage = rep(1:n_stage, each=n_sample))
ggplot(stage_effects_post_long, aes(x=value, group=factor(stage), fill=factor(stage), color=factor(stage))) +
  geom_density(alpha=0.25, size=1) +
  scale_fill_manual(values=stage_colors) +
  scale_color_manual(values=stage_colors) +
  labs(title="Posterior: Stage Effects (across stages)", x="Stage effect value", y="Density") +
  theme_minimal(base_family="Segoe UI", base_size=12) +
  theme(legend.position="none")

# Prior vs posterior global mean (high-contrast kernel overlay)
df_mu <- data.frame(
  value = c(global_mean_prior, global_mean_post),
  source = rep(c("Prior", "Posterior"), each = n_sample)
)
ggplot(df_mu, aes(x = value, fill = source, color = source)) +
  geom_density(alpha = 0.4, size=1.1) +
  labs(title = "Global Mean: Prior vs Posterior",
       x = "Global Mean Value", y = "Density") +
  scale_fill_manual(values = c("Prior" = "#0072B2", "Posterior" = "#D55E00")) +      # Blue/orange
  scale_color_manual(values = c("Prior" = "#0072B2", "Posterior" = "#D55E00")) +    # Blue/orange
  theme_minimal(base_family = "Segoe UI", base_size = 12) +
  theme(legend.position="top")

# Prior vs posterior batch effect (batch 1) (high-contrast green/purple)
df_batch <- data.frame(
  value = c(batch_effects[,1], batch_effects_post[,1]),
  source = rep(c("Prior", "Posterior"), each = n_sample)
)
ggplot(df_batch, aes(x = value, fill = source, color = source)) +
  geom_density(alpha = 0.4, size=1.1) +
  labs(title = "Batch Effect (Batch 1): Prior vs Posterior",
       x = "Batch Effect Value", y = "Density") +
  scale_fill_manual(values = c("Prior" = "#009E73", "Posterior" = "#CC79A7")) +      # Green/purple
  scale_color_manual(values = c("Prior" = "#009E73", "Posterior" = "#CC79A7")) +
  theme_minimal(base_family = "Segoe UI", base_size = 12) +
  theme(legend.position="top")

# Stage effect prior vs posterior (stage 1) (high-contrast red/black)
df_stage <- data.frame(
  value = c(stage_effects[,1], stage_effects_post[,1]),
  source = rep(c("Prior", "Posterior"), each = n_sample)
)
ggplot(df_stage, aes(x = value, fill = source, color = source)) +
  geom_density(alpha = 0.4, size=1.1) +
  labs(title = "Stage Effect (Stage 1): Prior vs Posterior",
       x = "Stage Effect Value", y = "Density") +
  scale_fill_manual(values = c("Prior" = "#E41A1C", "Posterior" = "#222222")) +      # Red/black
  scale_color_manual(values = c("Prior" = "#E41A1C", "Posterior" = "#222222")) +
  theme_minimal(base_family = "Segoe UI", base_size = 12) +
  theme(legend.position="top")

##### Visualising the simulated y observations ########################################

# Posterior sigma: simulated from exponential
sigma_post <- rexp(n_sample, rate=1)

# Simulate y for batch 1, stage 1
sim_y_1_1 <- global_mean_post +
  batch_effects_post[,1] +
  stage_effects_post[,1] +
  rnorm(n_sample, mean = 0, sd = sigma_post)

df_y_1_1 <- data.frame(value = sim_y_1_1)
ggplot(df_y_1_1, aes(x = value)) +
  geom_density(fill = "plum", alpha = 0.6, color="purple", size=1) +
  labs(title = "Simulated y for Batch 1, Stage 1",
       x = "Simulated Observation", y = "Density") +
  theme_minimal(base_family = "Segoe UI", base_size = 12)

