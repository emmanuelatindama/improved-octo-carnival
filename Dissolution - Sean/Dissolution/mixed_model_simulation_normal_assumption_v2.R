# --- Load required packages ---
library(lme4)
library(dplyr)
library(ggplot2)
library(MASS)
library(lmerTest)




# Filter dataset (e.g., Strength = 10, Condition = 'RT', Time = 12)
df_sub <- subset(df, Packaging == "21-ct Bottle")

unique(df_sub$Condition)

colnames(df_sub) <- c("Packaging", "Analysis", "Vessel","TestArticle", 
                      "Batch","Strength", "Condition", "Time", "Dissolution")


# ---- 1. MODEL SELECTION: Choose Most Appropriate Mixed Model ----

# Summarize dataset: count distinct timepoints for each batch.
# Ensures sufficient repeated measures to estimate random slopes per batch.
batch_time_counts <- df_sub %>%
  group_by(Batch) %>%
  summarise(n_timepoints = n_distinct(Time))

min_tp <- min(batch_time_counts$n_timepoints)  # Minimum across batches

model_applied <- NA  # Placeholder to store final model type

# Attempt to fit random-slope (and intercept) model only if batches have repeated timepoints.
if (min_tp > 1) {
  try({
    # Attempt random intercept + random slope (Time | Batch)
    mod <- lmer(Dissolution ~ Time + (Time | Batch), data = df_sub)
    # Check fit diagnostics:
    is_singular <- isSingular(mod, tol = 1e-4)  # Detect singular fit (overfitting, zero variance)
    rand_var_slope <- as.data.frame(VarCorr(mod)) %>%
      filter(grp == "Batch", var1 == "Time") %>%
      select(vcov) %>%
      as.numeric()  # Extract batch-level random slope variance
    # If model is singular, random slope variance null/negligible, or failed fit: fallback to simpler model
    if (is_singular || is.na(rand_var_slope) || rand_var_slope < 1e-5) {
      mod <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
      model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
    } else {
      model_applied <- "Random intercept & random slope: Dissolution ~ Time + (Time | Batch)"
    }
  }, silent = TRUE)
  # If fit failed, ensure fallback occurs
  if (is.na(model_applied)) {
    mod <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
    model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
  }
} else {
  # If any batch has only one timepoint, random slope unreliable/undefined
  mod <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
  model_applied <- "Random intercept only: Dissolution ~ Time + (1 | Batch)"
}

# ---- 2. MONTE CARLO SIMULATION: Project Dissolution at Future Timepoint ----

target_time <- 24    # Month of interest for projection (change as needed)
Q <- 80              # USP <711> Q threshold (change as needed)
N_sim <- 10000       # Number of simulated experiments per batch
N_units <- 24        # Number of units per batch/stage per USP
batch_ids <- unique(df_sub$Batch)   # Batch list

# Prepare results table to store pass rates and conditional probabilities
results <- data.frame(Batch = batch_ids,
                      Stage1_Pass_Rate_Pct = NA,
                      Stage2_Pass_Rate_Pct = NA,
                      Stage3_Pass_Rate_Pct = NA,
                      Stage1to2_Prob = NA,
                      Stage2to3_Prob = NA)

sim_results <- list() # Stores simulated dissolution measurements for plotting/reporting

set.seed(123)         # Ensures reproducibility of simulation
for (i in seq_along(batch_ids)) {
  # Pull batch-level random intercept (and random slope if available)
  intercept <- as.numeric(fixef(mod)['(Intercept)'][1] + ranef(mod)$Batch[batch_ids[i], '(Intercept)'][1])
  slope <- if ('Time' %in% colnames(ranef(mod)$Batch)) {
    as.numeric(fixef(mod)['Time'][1] + ranef(mod)$Batch[batch_ids[i], 'Time'][1])
  } else {
    as.numeric(fixef(mod)['Time'][1])
  }
  # Predicted mean dissolution at the future timepoint
  pred_mean <- intercept + slope * target_time
  # Residual SD from mixed model (used for simulating uncertainty)
  sd_res <- as.numeric(sigma(mod))
  
  # Simulate N_sim dissolution measurements for N_units at projected timepoint
  sim_matrix <- matrix(rnorm(N_sim * N_units, mean = pred_mean, sd = sd_res),
                       nrow = N_sim, ncol = N_units)
  
  # Store full simulated results for later visualization/faceting
  sim_df <- data.frame(
    Simulated_Dissolution = as.vector(sim_matrix),
    Batch = batch_ids[i]
  )
  sim_results[[i]] <- sim_df
  
  # ---- USP <711> STAGE PASS RATES ----
  # ---- Stage 1 ----
  stage1_thresh <- Q + 5
  stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
  results$Stage1_Pass_Rate_Pct[i] <- round(mean(stage1_pass) * 100, 6)
  
  # ---- Stage 2 ----
  stage2_pass <- apply(sim_matrix[, 1:12, drop=FALSE], 1, function(x)
    sum(x >= Q) >= 12 & all(x >= Q - 15)
  )
  results$Stage2_Pass_Rate_Pct[i] <- if(mean(!stage1_pass) > 0) {
    round(mean(stage2_pass & !stage1_pass) / mean(!stage1_pass) * 100, 6)
  } else {
    NA
  }
  
  # ---- Stage 3 ----
  stage3_pass <- apply(sim_matrix, 1, function(x)
    sum(x >= Q) >= 21 & all(x >= Q - 15)
  )
  stage2_fail_idx <- which(!stage2_pass & !stage1_pass)
  results$Stage3_Pass_Rate_Pct[i] <- if(length(stage2_fail_idx) > 0) {
    round(mean(stage3_pass[stage2_fail_idx]) * 100, 6)
  } else {
    NA
  }
  
  # ---- Conditional Probabilities ----
  results$Stage1to2_Prob[i] <- if(mean(!stage1_pass) > 0) {
    round(mean(stage2_pass[!stage1_pass]) * 100, 6)
  } else {
    NA
  }
  results$Stage2to3_Prob[i] <- if(length(stage2_fail_idx) > 0) {
    round(mean(stage3_pass[stage2_fail_idx]) * 100, 6)
  } else {
    NA
  }
}

print(format(results, digits=6, nsmall=6), row.names = FALSE)  



print(results)

# ---- 3. SIMULATION VISUALIZATION ----

# Combine simulated dissolution data across all batches
all_simulated <- bind_rows(sim_results)
set.seed(42)
sample_simulated <- all_simulated %>% sample_n(5000)   # Sample for plotting (performance)
sample_simulated <- sample_simulated %>%
  mutate(Pass = Simulated_Dissolution >= stage1_thresh) # Stage 1 pass indicator

pass_pct <- mean(sample_simulated$Pass) * 100  # Overall Stage 1 pass % (across batches)

# Density plot of simulated dissolution values, colored by pass/fail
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

# ---- 4. TABULAR RESULTS AND MODEL REPORTING ----

results

print(results)   # Show table of pass rates/conditional probabilities by batch

cat("\nModel applied for Monte Carlo simulation was:\n", model_applied, "\n\n")  # Open reporting for SOP/audit tracking

# ---- 5. OPTIONAL: Bar Plot of Stage 1 Pass Rate by Batch ----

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

# --------------------------------------------


count(stage1_pass == TRUE)

# Count TRUE values
pass <- sum(stage1_pass)  # TRUE is treated as 1, FALSE as 0

false_count <- length(vec) - true_count

# Notes:
# - df_sub should be filtered and pre-processed before running this code.
# - Results enable regulatory reporting, trend tracking, and visualization for technical/SOP documentation.
# - Code is modular/procedural for easy conversion to helpers or Shiny modules.
# - For regulatory submissions, retain model_applied and rationale in your technical report.
# - For further robustness, validate input columns, consider outlier handling, and document random seed usage for reproducibility.
