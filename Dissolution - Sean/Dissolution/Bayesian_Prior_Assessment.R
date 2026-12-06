## Load data #####
needed_cols <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
df <- load_and_prepare_data("/mnt/Bottle_&amp;_Blister_Dissolution_SO (2).xlsx", needed_cols)

df_sub = df %>% filter(Packaging == "Bottle" & Condition == "40C75RH")

# Estimate reasonable prior means/scales
mu <- mean(df_sub$Dissolution, na.rm = TRUE)
sigma <- sd(df_sub$Dissolution, na.rm = TRUE)
batch_sd <- sd(tapply(df_sub$Dissolution, df$Batch, mean)) # batch mean SD

priors <- c(
  set_prior(paste0("normal(", round(mu,4), ", ", round(sigma,4), ")"), class = "Intercept"),
  set_prior("normal(0, 2)", class = "b", coef = "Time"), # Replace 2 with scale matched to df
  set_prior(paste0("student_t(3, 0, ", round(batch_sd,4), ")"), class = "sd", group = "Batch"),
  set_prior("lognormal(0,1)", class = "shape")
)

# Fit with priors:
data_informed_bayesian <- brm(
  Dissolution ~ Time + (1 | Batch),
  data = df_sub,
  family = weibull(),
  prior = priors,
  chains = 4, iter = 2400, warmup = 500, cores = 6, seed = 123
)

# fit with default priors:
uninformed_bayesian = data_informed_bayesian <- brm(
  Dissolution ~ Time + (1 | Batch),
  data = df_sub,
  family = weibull(),
  chains = 4, iter = 2400, warmup = 500, cores = 5, seed = 123
)


# For a data-informed prior model
pp1 <- bayesplot::pp_check(uninformed_bayesian)
pp2 <- bayesplot::pp_check(data_informed_bayesian)


par(mfrow=c(1,2))

pp2 + ggtitle("Data Informed Priors") +
  scale_color_manual(values = c("yrep" = "red", "y" = "black")) +   # yrep density in red, observed in black
  ylab("P(x)") + 
  theme(plot.title = element_text(family = "Segoe UI", size = 12, face = "plain"))

pp1 + ggtitle("Uninformative Priors") +
  scale_color_manual(values = c("yrep" = "red", "y" = "black")) +   # yrep density in red, observed in black
  ylab("P(x)") + 
  theme(plot.title = element_text(family = "Segoe UI", size = 12, face = "plain"))




uninformed_bayesian$data$Dissolution
data_informed_bayesian$data$Dissolution

# Actual observed data
y <- uninformed_bayesian$data[[as.character(uninformed_bayesian$formula$formula[[2]])]]       # For bay
y2 <- data_informed_bayesian$data[[as.character(data_informed_bayesian$formula$formula[[2]])]] # For bayesien_mod
# Or, if response name is known, e.g., "y": y <- bay$data$y

# Posterior predictive samples
yrep_uninform <- posterior_predict(uninformed_bayesian)[1:50, ]
yrep_inform <- posterior_predict(data_informed_bayesian)[1:50, ]

# Combine for ggplot
make_long_df <- function(y, yrep, model_label) {
  # yrep: 50 x nObs matrix
  yrep_long <- data.frame(
    Value = as.vector(yrep),
    Type = "Simulated",
    Model = model_label
  )
  y_obs <- data.frame(
    Value = y,
    Type = "Observed",
    Model = model_label
  )
  rbind(y_obs, yrep_long)
}

df_inform <- make_long_df(y, yrep_inform, "Data-Informed Priors")
df_uninform <- make_long_df(y2, yrep_uninform, "Uninformative Priors")
df_all <- rbind(df_inform, df_uninform)

ggplot(df_all, aes(x = interaction(Type, Model), y = Value, fill = Type)) +
  geom_violin(alpha = 0.7, width = 0.9, scale = "width", trim = FALSE) +
  scale_fill_manual(values = c("Observed" = "black", "Simulated" = "red")) +
  scale_x_discrete(labels = c("Observed.Data-Informed Priors" = "Obs\nData-Informed",
                              "Simulated.Data-Informed Priors" = "Sim\nData-Informed",
                              "Observed.Uninformative Priors" = "Obs\nUninformative",
                              "Simulated.Uninformative Priors" = "Sim\nUninformative")) +
  ylab("P(x)") +
  ggtitle("Overlay: Actual vs 50 Posterior Predictive Simulations\n(Data-Informed vs Uninformative Priors)") +
  theme_minimal(base_family = "Segoe UI") +
  theme(axis.text.x = element_text(size = 11),
        plot.title = element_text(size = 14, face = "plain"))



library(brms)
library(ggplot2)
library(tidyr)
library(dplyr)
library(patchwork)   # For side-by-side plots

#install.packages('patchwork')

# Actual observed data
y <- uninformed_bayesian$data[[as.character(uninformed_bayesian$formula$formula[[2]])]]       # For bay
y2 <- data_informed_bayesian$data[[as.character(data_informed_bayesian$formula$formula[[2]])]] # For bayesien_mod
# Or, if response name is known, e.g., "y": y <- bay$data$y

# Posterior predictive samples
yrep_uninform <- posterior_predict(uninformed_bayesian)[1:50, ]
yrep_inform <- posterior_predict(data_informed_bayesian)[1:50, ]

# Stack all 50 simulated draws into one long vector
yrep_inform_long <- as.vector(yrep_inform)
yrep_uninform_long <- as.vector(yrep_uninform)


# Data-Informed Priors Plot
p1 <- ggplot() +
  geom_density(aes(x = yrep_inform_long), color = "red", fill = "red", alpha = 0.35, size = 1.3) +
  geom_density(aes(x = y_actual), color = "black", fill = "black", alpha = 0.35, size = 1.3) +
  ggtitle("Data-Informed Priors") +
  ylab("P(x)") + xlab("Value") +
  theme_bw(base_family = "Segoe UI") +
  theme(axis.text.x = element_text(size = 11),
        plot.title = element_text(size = 14, face = "plain"))

# Uninformative Priors Plot
p2 <- ggplot() +
  geom_density(aes(x = yrep_uninform_long), color = "red", fill = "red", alpha = 0.35, size = 1.3) +
  geom_density(aes(x = y_actual2), color = "black", fill = "black", alpha = 0.35, size = 1.3) +
  ggtitle("Uninformative Priors") +
  ylab("P(x)") + xlab("Value") +
  theme_bw(base_family = "Segoe UI") +
  theme(axis.text.x = element_text(size = 11),
        plot.title = element_text(size = 14, face = "plain"))

# Combine side by side
p1 + p2


# Load libraries
library(brms)
library(ggplot2)
library(patchwork)

# --- Data Extraction ---
get_response <- function(model) {
  model$data[[as.character(model$formula$formula[[2]])]]
}
y_actual <- get_response(data_informed_baysian)
y_actual2 <- get_response(uninformed_baysian)

# Use 'y_actual' (assuming both are the same, but check identical)
stopifnot(identical(y_actual, y_actual2)) # will error if not identical

data_informed_bayesian

# --- Posterior Predictive Samples (first 50 draws) ---
yrep_inform <- posterior_predict(data_informed_bayesian)[1:50, ] # Matrix: 50 sims x n_obs
yrep_uninform <- posterior_predict(uninformed_bayesian)[1:50, ]

# --- 1. Posterior Predictive Density Overlays ---
yrep_inform_long <- as.vector(yrep_inform)
yrep_uninform_long <- as.vector(yrep_uninform)

p1 <- ggplot() +
  geom_density(aes(x = yrep_inform_long), color = "red", fill = "red", alpha = 0.35) +
  geom_density(aes(x = y_actual), color = "black", fill = "black", alpha = 0.35) +
  ggtitle("Data-Informed Priors") +
  xlab("Value") + ylab("Density") +
  theme_minimal(base_family = "Segoe UI")

p2 <- ggplot() +
  geom_density(aes(x = yrep_uninform_long), color = "red", fill = "red", alpha = 0.35) +
  geom_density(aes(x = y_actual), color = "black", fill = "black", alpha = 0.35) +
  ggtitle("Uninformative Priors") +
  xlab("Value") + ylab("Density") +
  theme_minimal(base_family = "Segoe UI")

(p1 + p2) # side by side

# --- 2. QQ Plots ---
quantiles <- seq(0, 1, length.out = 100)
qq_df_inform <- data.frame(
  sim_quantile = quantile(yrep_inform_long, probs = quantiles),
  obs_quantile = quantile(y_actual, probs = quantiles),
  Model = "Data-Informed"
)
qq_df_uninform <- data.frame(
  sim_quantile = quantile(yrep_uninform_long, probs = quantiles),
  obs_quantile = quantile(y_actual, probs = quantiles),
  Model = "Uninformative"
)

p_qq <- ggplot(rbind(qq_df_inform, qq_df_uninform),
               aes(x = sim_quantile, y = obs_quantile, color = Model)) +
  geom_point(size = 1.1, alpha = 0.7) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "QQ Plots: Posterior Predictive vs Actual", x = "Simulated Quantile", y = "Observed Quantile") +
  theme_bw(base_family = "Segoe UI")
print(p_qq)

# --- 3. Interval Coverage ---
predictive_interval_coverage <- function(yrep, y_true, prob = 0.9) {
  low <- (1 - prob) / 2
  high <- 1 - low
  PI_low <- apply(yrep, 2, quantile, probs = low)
  PI_high <- apply(yrep, 2, quantile, probs = high)
  covered <- y_true >= PI_low & y_true <= PI_high
  coverage <- mean(covered)
  cat(sprintf("Empirical %.1f%% coverage: %.2f\n", prob*100, coverage))
  return(coverage)
}

coverage_data_informed <- predictive_interval_coverage(yrep_inform, y_actual, prob = 0.9)
coverage_uninformed <- predictive_interval_coverage(yrep_uninform, y_actual, prob = 0.9)

# --- 4. RMSE and MAE ---
mean_pred_inform <- colMeans(yrep_inform)
mean_pred_uninform <- colMeans(yrep_uninform)

rmse <- function(pred, actual) sqrt(mean((pred - actual)^2))
mae <- function(pred, actual) mean(abs(pred - actual))

rmse_inform <- rmse(mean_pred_inform, y_actual)
rmse_uninform <- rmse(mean_pred_uninform, y_actual)
mae_inform <- mae(mean_pred_inform, y_actual)
mae_uninform <- mae(mean_pred_uninform, y_actual)

cat("Data-Informed RMSE:", rmse_inform, "\n")
cat("Uninformed RMSE:", rmse_uninform, "\n")

cat("Data-Informed MAE:", mae_inform, "\n")
cat("Uninformed MAE:", mae_uninform, "\n")

# --- 5. Posterior Predictive p-values ---
pp_pvalue <- function(fn_stat, yrep, y_true) {
  stat_sim <- apply(yrep, 1, fn_stat)
  stat_obs <- fn_stat(y_true)
  mean(stat_sim > stat_obs)
}

mean_pvalue_inform <- pp_pvalue(mean, yrep_inform, y_actual)
var_pvalue_inform <- pp_pvalue(var, yrep_inform, y_actual)

mean_pvalue_uninform <- pp_pvalue(mean, yrep_uninform, y_actual)
var_pvalue_uninform <- pp_pvalue(var, yrep_uninform, y_actual)

cat("Posterior predictive p-values:\n")
cat(" Data-Informed Mean:", mean_pvalue_inform, " Variance:", var_pvalue_inform, "\n")
cat(" Uninformed Mean:", mean_pvalue_uninform, " Variance:", var_pvalue_uninform, "\n")




