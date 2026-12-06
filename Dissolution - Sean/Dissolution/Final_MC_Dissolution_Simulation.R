library(ggplot2)
library(dplyr)
library(tidyr)
library(lme4)
library(MuMIn)
library(readxl)


# ---- FILTER DATA ----

df = read_xlsx("/mnt/Bottle_and_Blister_KC.xlsx")

df_sub <- subset(df, Packaging == "Bottle")

colnames(df_sub) <- c("Analysis", "Vessel","Batch","Strength", "Condition", "Time", "Dissolution", "Packaging")

# ---- MODEL FITTING ----
mod_fe <- lm(Dissolution ~ Time * Batch, data = df_sub)
mod_mixed_intercept <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
mod_mixed_slope <- NULL
aic_mixed_slope <- NA
try({
  mod_mixed_slope <- lmer(Dissolution ~ Time + (Time | Batch), data = df_sub)
  aic_mixed_slope <- AIC(mod_mixed_slope)
}, silent = TRUE)

compare_models <- data.frame(
  Model = c("Fixed Effects: lm(Time * Batch)", "Mixed Effects: lmer(Time + (1|Batch))", "Mixed Effects: lmer(Time + (Time|Batch))"),
  AIC = c(
    AIC(mod_fe),
    AIC(mod_mixed_intercept),
    if (!is.null(mod_mixed_slope)) aic_mixed_slope else NA
  ),
  R_squared = c(
    summary(mod_fe)$r.squared,
    r.squaredGLMM(mod_mixed_intercept)[1],
    if (!is.null(mod_mixed_slope)) r.squaredGLMM(mod_mixed_slope)[1] else NA
  ),
  Residual_SD = c(
    summary(mod_fe)$sigma,
    sigma(mod_mixed_intercept),
    if (!is.null(mod_mixed_slope)) sigma(mod_mixed_slope) else NA
  ),
  stringsAsFactors = FALSE
)

print(compare_models, digits=4, row.names=FALSE)

min_aic_idx <- which.min(compare_models$AIC)
best_model_type <- compare_models$Model[min_aic_idx]
cat("\nSelected Model for Simulation:", best_model_type, "\n\n")

if (best_model_type == "Fixed Effects: lm(Time * Batch)") {
  mod <- mod_fe
  model_applied <- "Fixed effects: Dissolution ~ Time * Batch"
} else if (best_model_type == "Mixed Effects: lmer(Time + (1|Batch))") {
  mod <- mod_mixed_intercept
  model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
} else if (best_model_type == "Mixed Effects: lmer(Time + (Time|Batch))") {
  mod <- mod_mixed_slope
  model_applied <- "Random intercept & random slope: Dissolution ~ Time + (Time | Batch)"
} else {
  stop("Unexpected model type in selection.")
}

# ---- SIMULATION OVER MULTIPLE Q VALUES ----
target_time <- 24
Q_vec <- c(85, 80, 75)
N_sim <- 10800
N_units <- 24
batch_ids <- unique(df_sub$Batch)

results_long <- list()
all_simulated_long <- list()


set.seed(123)
for (i in seq_along(batch_ids)) {
  batch <- batch_ids[i]
  # -- Prediction (unchanged) --
  if (best_model_type == "Fixed Effects: lm(Time * Batch)") {
    coef_full <- coef(mod)
    intercept <- coef_full["(Intercept)"]
    batch_term <- paste0("Batch", batch)
    if (batch_term %in% names(coef_full) && !is.na(coef_full[batch_term])) {
      intercept <- intercept + coef_full[batch_term]
    }
    slope <- coef_full["Time"]
    slope_term <- paste0("Time:Batch", batch)
    if (slope_term %in% names(coef_full) && !is.na(coef_full[slope_term])) {
      slope <- slope + coef_full[slope_term]
    }
    sd_res <- summary(mod)$sigma
    
    # --- skip if any become NA ---
    if (is.na(intercept) || is.na(slope) || is.na(sd_res)) {
      warning(paste("Skipping batch", batch, "due to NA in model coefficients"))
      next
    }
  } else if (best_model_type == "Random intercept only: Dissolution ~ Time + (1 | Batch)") {
    intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
    slope <- fixef(mod)['Time']
    sd_res <- sigma(mod)
  } else if (best_model_type == "Random intercept & random slope: Dissolution ~ Time + (Time | Batch)") {
    intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
    slope <- fixef(mod)['Time'] + ranef(mod)$Batch[batch, 'Time']
    sd_res <- sigma(mod)
  }
  pred_mean <- intercept + slope * target_time
  
  # --- Simulate dissolution once ---
  sim_matrix <- matrix(rnorm(N_sim * N_units, mean=pred_mean, sd=sd_res), nrow=N_sim, ncol=N_units)
  sim_df <- data.frame(Simulated_Dissolution = as.vector(sim_matrix), Batch = batch)
  all_simulated_long[[batch]] <- sim_df
  
  # --- Apply all Q thresholds to the same simulation ---
  for (Q in Q_vec) {
    stage1_thresh <- Q + 5
    # Stage 1
    stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
    # Stage 2
    stage2_pass <- apply(sim_matrix[, 1:12, drop=FALSE], 1, function(x)
      avg(x) >= Q & all(x >= Q - 15))
    # Stage 3
    stage3_pass <- apply(sim_matrix, 1, function(x)
      avg(x) >= Q & sum(all(x >= Q - 15)) >= N_units-2 & all(x >= Q - 25))
    stage2_fail_idx <- which(!stage2_pass & !stage1_pass)
    # Results
    res <- data.frame(
      Batch = batch,
      Q = Q,
      Stage1_Pass_Rate_Pct = round(mean(stage1_pass) * 100, 6),
      Stage2_Pass_Rate_Pct = if(mean(!stage1_pass) > 0) {
        round(mean(stage2_pass & !stage1_pass) / mean(!stage1_pass) * 100, 6)
      } else { NA },
      Stage3_Pass_Rate_Pct = if(length(stage2_fail_idx) > 0) {
        round(mean(stage3_pass[stage2_fail_idx]) * 100, 6)
      } else { NA },
      Stage1to2_Prob = if(mean(!stage1_pass) > 0) {
        round(mean(stage2_pass[!stage1_pass]) * 100, 6)
      } else { NA },
      Stage2to3_Prob = if(length(stage2_fail_idx) > 0) {
        round(mean(stage3_pass[stage2_fail_idx]) * 100, 6)
      } else { NA },
      Predicted_Mean_Dissolution = round(pred_mean, 6)
    )
    results_long[[length(results_long) + 1]] <- res
  }
}

results_long_df <- do.call(rbind, results_long)
all_simulated_df <- do.call(rbind, all_simulated_long)

overall_cond_probs <- data.frame(Q=Q_vec,
                                 Stage1_Pass_Rate_Pct=NA,
                                 Stage2_Pass_Rate_Pct=NA,
                                 Stage3_Pass_Rate_Pct=NA,
                                 Stage1to2_Cond_Prob=NA,
                                 Stage2to3_Cond_Prob=NA)

for (j in seq_along(Q_vec)) {
  Q <- Q_vec[j]
  stage1_thresh <- Q + 5
  sim_all <- NULL
  # Collect all simulated matrices for all batches
  for (batch in batch_ids) {
    vals <- subset(all_simulated_df, Batch == batch)$Simulated_Dissolution
    sim_matrix <- matrix(vals, nrow=N_sim, ncol=N_units)
    if(is.null(sim_all)) {
      sim_all <- sim_matrix
    } else {
      sim_all <- rbind(sim_all, sim_matrix)
    }
  }
  total_runs <- nrow(sim_all)
  # Stage 1
  stage1_pass <- apply(sim_all[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
  # Stage 2 (conditional on not Stage 1)
  stage2_candidates <- which(!stage1_pass)
  stage2_pass <- rep(FALSE, total_runs)
  if(length(stage2_candidates) > 0) {
    stage2_pass[stage2_candidates] <- apply(sim_all[stage2_candidates, 1:12, drop=FALSE], 1, function(x)
      sum(x >= Q) >= 12 & all(x >= Q - 15))
  }
  # Stage 3 (conditional on not Stage 1 or Stage 2)
  stage3_candidates <- which(!stage1_pass & !stage2_pass)
  stage3_pass <- rep(FALSE, total_runs)
  if(length(stage3_candidates) > 0) {
    stage3_pass[stage3_candidates] <- apply(sim_all[stage3_candidates, , drop=FALSE], 1, function(x)
      sum(x >= Q) >= 21 & all(x >= Q - 15))
  }
  # Compute rates and conditional probabilities
  stage1_rate <- mean(stage1_pass) * 100
  stage2_rate <- mean(stage2_pass[stage2_candidates]) * 100 # This is conditional
  stage3_rate <- mean(stage3_pass[stage3_candidates]) * 100 # This is conditional
  stage1to2_cond <- if(length(stage2_candidates)>0) mean(stage2_pass[stage2_candidates]) * 100 else NA
  stage2to3_cond <- if(length(stage3_candidates)>0) mean(stage3_pass[stage3_candidates]) * 100 else NA
  overall_cond_probs[j, ] <- round(c(Q, stage1_rate, stage2_rate, stage3_rate, stage1to2_cond, stage2to3_cond), 6)
}

cat("\nOverall (pooled, across all batches) pass rates and conditional probabilities (%):\n")
print(overall_cond_probs, row.names=FALSE)


# ---- SCATTER PLOT ----
set.seed(42)
plot_sample <- all_simulated_df %>% sample_n(10000)
ggplot(plot_sample, aes(x = factor(1), y = Simulated_Dissolution)) +
  geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
  geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
  annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec), 
           hjust = 0, color = c("#0072B2", "#E69F00", "#56B4E9"), family = "Segoe UI", size = 4) +
  labs(x="Simulated Samples", y="Simulated Dissolution (%)") +
  ggtitle("Simulated Dissolution vs Q Thresholds (Dashed Lines)") +
  theme_minimal(base_size=12, base_family="Segoe UI") +
  theme(axis.text.x = element_blank(),
        panel.grid.major.x = element_blank())
ggsave("sim_dissolution_vs_Q.png", width=7, height=4, dpi=300)



### BATCH WISE Violin plot for batches (use a random sample for speed, if needed) ######
plot_sample <- all_simulated_df %>% group_by(Batch) %>% sample_n(size=min(100000, n()), replace=FALSE)

ggplot(plot_sample, aes(x = Batch, y = Simulated_Dissolution)) +
  geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
  geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
  labs(x = "Batch", y = "Simulated Dissolution (%)",
       title = "Simulated Dissolution per Batch\nwith USP <711> Q Thresholds (Violin Plot)") +
  theme_minimal(base_size = 12, base_family = "Segoe UI") +
  theme(panel.grid.major.x = element_blank())
ggsave("violin_dissolution_by_batch_Q.png", width=8, height=4.5, dpi=300)

