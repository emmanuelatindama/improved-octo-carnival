# --- Load required packages ---
library(lme4)
library(dplyr)
library(ggplot2)
library(MASS)
library(lmerTest)


# Filter dataset (e.g., Strength = 10, Condition = 'RT', Time = 12)
df_sub <- subset(df, Packaging == "7-ct Blister" & Condition == "25C60RH")

colnames(df_sub) <- c("Packaging", "Analysis", "Vessel","TestArticle", 
                      "Batch","Strength", "Condition", "Time", "Dissolution")


# 1- Summarize number of timepoints per batch
batch_time_counts <- df_sub %>%
  group_by(Batch) %>%
  summarise(n_timepoints = n_distinct(Time))

min_tp <- min(batch_time_counts$n_timepoints)

model_applied <- NA

# 2 - Try random slope model if all batches have >1 timepoint
if (min_tp > 1) {
  try({
    mod <- lmer(Dissolution ~ Time + (Time | Batch), data = df_sub)
    # Check warnings/errors
    is_singular <- isSingular(mod, tol = 1e-4)
    # Check random slope variance
    rand_var_slope <- as.data.frame(VarCorr(mod)) %>%
      filter(grp == "Batch", var1 == "Time") %>%
      select(vcov) %>%
      as.numeric()
    # If singular fit, zero slope variance, or warning, revert to intercept
    if (is_singular || is.na(rand_var_slope) || rand_var_slope < 1e-5) {
      mod <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
      model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
    } else {
      model_applied <- "Random intercept & random slope: Dissolution ~ Time + (Time | Batch)"
    }
  }, silent = TRUE)
  # If model fit fails entirely, fall back:
  if (is.na(model_applied)) {
    mod <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
    model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
  }
} else {
  mod <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
  model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
}


cat("USP <711> Simulated Batch Pass Rate:", round(pass_rate * 100, 2), "%\n")
cat("Model applied:", model_applied, "\n")







# ---- 4. Monte Carlo Simulation for Future Timepoint ----
target_time <- 24    # Project to 36 months
Q <- 80              # USP Q value
N_sim <- 10000
N_units <- 24

results <- data.frame(Batch = batch_ids,
                      Stage1_Pass_Rate_Pct = NA,
                      Stage2_Pass_Rate_Pct = NA,
                      Stage3_Pass_Rate_Pct = NA,
                      Stage1to2_Prob = NA,
                      Stage2to3_Prob = NA)

sim_results <- list() # Store simulated dissolution values for all units



set.seed(123)
for (i in seq_along(batch_ids)) {
  
  
  intercept <- as.numeric(fixef(mod)['(Intercept)'][1] + ranef(mod)$Batch[batch_ids[i], '(Intercept)'][1])
  slope    <- as.numeric(fixef(mod)['Time'][1] + ranef(mod)$Batch[batch_ids[i], 'Time'][1])
  pred_mean <- intercept + slope * target_time
  sd_res <- as.numeric(sigma(mod))
  
  sim_matrix <- matrix(rnorm(N_sim * N_units, mean = pred_mean, sd = sd_res),
                       nrow = N_sim, ncol = N_units)
  
  
  sim_df <- data.frame(
    Simulated_Dissolution = as.vector(sim_matrix),
    Batch = batch_ids[i]
  )
  sim_results[[i]] <- sim_df
  
  # ---- Stage 1 ----
  stage1_thresh <- Q + 0.05 * Q
  stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
  results$Stage1_Pass_Rate_Pct[i] <- mean(stage1_pass) * 100
  
  # ---- Stage 2 ----
  # At least 6 units ≥ Q and none < Q − 15% (6 more units, units 7-12)
  stage2_pass <- apply(sim_matrix[, 1:12, drop=FALSE], 1, function(x)
    sum(x >= Q) >= 12 & all(x >= Q - 0.15 * Q)
  )
  results$Stage2_Pass_Rate_Pct[i] <- mean(stage2_pass & !stage1_pass) / mean(!stage1_pass) * 100
  
  # ---- Stage 3 ----
  # At least 21/24 units ≥ Q and none < Q − 15% (all units)
  stage3_pass <- apply(sim_matrix, 1, function(x)
    sum(x >= Q) >= 21 & all(x >= Q - 0.15 * Q)
  )
  # Stage 3 is considered only for those failing previous stages
  # Calculate among those failing Stage 2 (and Stage 1)
  stage2_fail_idx <- which(!stage2_pass & !stage1_pass)
  results$Stage3_Pass_Rate_Pct[i] <- if(length(stage2_fail_idx) > 0) {
    mean(stage3_pass[stage2_fail_idx]) * 100
  } else {
    NA
  }
  
  # ---- Conditional Probabilities ----
  results$Stage1to2_Prob[i] <- if(mean(!stage1_pass) > 0) {
    mean(stage2_pass[!stage1_pass]) * 100
  } else {
    NA
  }
  results$Stage2to3_Prob[i] <- if(length(stage2_fail_idx) > 0) {
    mean(stage3_pass[stage2_fail_idx]) * 100
  } else {
    NA
  }
}


# ---- 5. Combine All Simulated Results for Visualization ----
all_simulated <- bind_rows(sim_results)
set.seed(42)
sample_simulated <- all_simulated %>% sample_n(5000)
sample_simulated <- sample_simulated %>%
  mutate(Pass = Simulated_Dissolution >= stage1_thresh)

pass_pct <- mean(sample_simulated$Pass) * 100

ggplot(sample_simulated, aes(x = Simulated_Dissolution, fill = Pass)) +
  geom_density(alpha = 0.7, adjust = 1.2, show.legend = FALSE) +
  geom_vline(xintercept = stage1_thresh, linetype = "dashed", color = "red", size = 1) +
  annotate("text", x = stage1_thresh, y = 0, label = paste("Stage 1 Threshold (", round(stage1_thresh,2), ")"),
           angle = 90, vjust = -0.6, hjust = 1, color = "red", family = "Segoe UI", size = 4) +
  scale_fill_manual(values = c("#0072B2", "#999999")) +
  ggtitle("Distribution of Simulated Dissolution Results\n(Across All Batches, Sampled)") +
  labs(x = "Simulated Dissolution (%)", y = "Density") +
  theme_minimal(base_family = "Segoe UI", base_size=12) +
  theme(panel.grid.major.x = element_blank()) +
  annotate("text", x = min(sample_simulated$Simulated_Dissolution), y = Inf,
           label = paste(round(pass_pct, 2), "% pass (", round(100 - pass_pct, 2), "% fail)"),
           hjust = 0, vjust = 2, color = "#0072B2", size = 5, family = "Segoe UI")
ggsave("sim_dissolution_density.png", width = 7, height = 4, dpi = 300)

# ---- 6. Results Table: All Stage Pass Rates & Cond. Probabilities ----
print(results)

# Optional: Visualize Stage 1 pass rate by batch
ggplot(results, aes(x=Batch, y=Stage1_Pass_Rate_Pct)) +
  geom_bar(stat="identity", fill="#0072B2", width=0.6) +
  geom_text(aes(label = round(Stage1_Pass_Rate_Pct, 1)), vjust = -0.4, family = "Segoe UI", size = 4) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.08))) +
  labs(title = "Simulated Stage 1 Pass Rate by Batch",
       x = "Batch",
       y = "Pass Rate (%)") +
  theme_minimal(base_family = "Segoe UI", base_size = 12) +
  theme(panel.grid.major.x = element_blank())
ggsave("stage1_pass_rate_by_batch.png", width = 7, height = 4, dpi = 300)

# ---- 7. Notes ----
# Replace mock df with your own data.
# You can visualize/facet by batch, or report pass rates for each or pooled.
# Stage 2 and 3 pass rates are conditional on preceding failures, per USP.
