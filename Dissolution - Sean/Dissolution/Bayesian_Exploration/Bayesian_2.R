

# ---- LIBRARIES ----
library(brms)
library(dplyr)
library(ggplot2)
library(tidyr)

# ---- PARAMETERS ----
target_time <- 18
Q_vec <- c(85, 80, 75)      # Q thresholds
N_sim <- 10800              # Posterior draws per batch
N_units <- 24               # Units per run
df_sub <- YOUR_DF_HERE      # <- replace with your filtered data.frame


# ---- FIT ROBUST BAYESIAN MODEL ----
fit_t_robust <- brm(
  Dissolution ~ Time + (Time | Batch),
  data = df_sub,
  family = student(),
  prior = c(
    prior(normal(97, 2), class = "Intercept"),
    prior(normal(0, 2), class = "b"),
    prior(exponential(0.8), class = "sd"),
    prior(exponential(0.8), class = "sigma"),
    prior(gamma(2, 0.1), class = "nu")
  ),
  chains = 4, iter = 3500, cores = 4, seed = 101,
  control = list(adapt_delta = 0.99)
)

# ---- SIMULATION FUNCTION WITH CLIPPING ----
simulate_batch_bayes <- function(batch_id, target_time, Q_vec, fit_bayes, N_sim=10800, N_units=24, min_obs=70, max_obs=103) {
  nd <- data.frame(Time = target_time, Batch = batch_id)
  linpred <- as.numeric(posterior_linpred(fit_bayes, newdata = nd, transform = TRUE)[,1])
  sigma_draws <- as.numeric(as_draws_df(fit_bayes)[["sigma"]])
  nu_draws <- pmax(as.numeric(as_draws_df(fit_bayes)[["nu"]]), 2)
  # Truncate to N_sim length
  linpred <- linpred[seq_len(N_sim)]
  sigma_draws <- sigma_draws[seq_len(N_sim)]
  nu_draws <- nu_draws[seq_len(N_sim)]
  sim_matrix <- matrix(NA, nrow=N_sim, ncol=N_units)
  valid <- !is.na(linpred) & !is.na(sigma_draws) & !is.na(nu_draws)
  
  for(i in which(valid)) {
    sim_vals <- rt(N_units, df = nu_draws[i]) * sigma_draws[i] + linpred[i]
    # --- CLIP values to observed min/max ---
    sim_vals <- pmax(pmin(sim_vals, max_obs), min_obs)
    sim_matrix[i, ] <- sim_vals
  }
  good_sim_idx <- apply(sim_matrix, 1, function(x) all(!is.na(x)))
  sim_matrix <- sim_matrix[good_sim_idx, , drop = FALSE]
  results_long <- list()
  for (Q in Q_vec) {
    stage1_thresh <- Q + 5
    stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
    stage2_pass <- apply(sim_matrix[, 1:12, drop=FALSE], 1, function(x) sum(x >= Q) >= 12 & all(x >= Q - 15))
    stage3_pass <- apply(sim_matrix, 1, function(x) sum(x >= Q) >= 21 & all(x >= Q - 15))
    stage2_fail_idx <- which(!stage2_pass & !stage1_pass)
    res <- data.frame(
      Batch = batch_id,
      Q = Q,
      Stage1_Pass_Rate_Pct = if(length(stage1_pass) > 0) round(mean(stage1_pass) * 100, 4) else NA,
      Stage2_Pass_Rate_Pct = if(length(stage2_pass) > 0 && mean(!stage1_pass) > 0) {
        round(mean(stage2_pass & !stage1_pass) / mean(!stage1_pass) * 100, 4)
      } else { NA },
      Stage3_Pass_Rate_Pct = if(length(stage2_fail_idx) > 0) {
        round(mean(stage3_pass[stage2_fail_idx]) * 100, 4)
      } else { NA },
      Predicted_Mean_Dissolution = round(mean(sim_matrix, na.rm = TRUE), 4)
    )
    results_long[[length(results_long)+1]] <- res
  }
  result <- do.call(rbind, results_long)
  attr(result, "sim_matrix") <- sim_matrix
  return(result)
}

# ---- OVERALL BAYESIAN STAGE SUMMARY ----
summarize_bayes_overall <- function(bayes_sim_results, Q_vec, N_units = 24) {
  sim_vals_list <- lapply(bayes_sim_results, function(res) attr(res, "sim_matrix"))
  sim_matrix_overall <- do.call(rbind, sim_vals_list)
  results_overall <- lapply(Q_vec, function(Q) {
    stage1_thresh <- Q + 5
    n_sim <- nrow(sim_matrix_overall)
    stage1_pass <- apply(sim_matrix_overall[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
    stage2_candidates <- (!stage1_pass)
    stage2_pass <- rep(NA, n_sim)
    if (sum(stage2_candidates) > 0) {
      stage2_pass[stage2_candidates] <- apply(sim_matrix_overall[stage2_candidates, 1:12, drop=FALSE], 1, function(x) sum(x >= Q) >= 12 & all(x >= Q - 15))
    }
    stage3_candidates <- which(stage2_candidates & !stage2_pass)
    stage3_pass <- rep(NA, n_sim)
    if (length(stage3_candidates) > 0) {
      stage3_pass[stage3_candidates] <- apply(sim_matrix_overall[stage3_candidates, , drop=FALSE], 1, function(x) sum(x >= Q) >= 21 & all(x >= Q - 15))
    }
    prob_stage1_uncond <- mean(!stage1_pass)
    prob_stage2_uncond <- mean(stage2_candidates & !stage2_pass, na.rm=TRUE)
    prob_stage3_uncond <- mean(sapply(stage3_candidates, function(i) !stage3_pass[i]), na.rm=TRUE)
    prob_stage2_cond <- if(sum(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates], na.rm=TRUE) else NA
    prob_stage3_cond <- if(length(stage3_candidates) > 0) mean(!stage3_pass[stage3_candidates], na.rm=TRUE) else NA
    data.frame(
      Q = Q,
      Probability_of_Progressing_to_Stage2_Unconditional = round(prob_stage1_uncond * 100, 4),
      Probability_of_Progressing_to_Stage3_Unconditional = round(prob_stage2_uncond * 100, 4),
      Probability_of_Final_Progression_Unconditional     = round(prob_stage3_uncond * 100, 4),
      Probability_of_Progressing_to_Stage3_Conditional  = round(prob_stage2_cond * 100, 4),
      Probability_of_Final_Progression_Conditional      = round(prob_stage3_cond * 100, 4)
    )
  })
  do.call(rbind, results_overall)
}

# ---- RUN BAYESIAN SIMULATION ----
batch_ids <- unique(df_sub$Batch)
bayes_sim_results <- lapply(batch_ids, function(bid) {
  simulate_batch_bayes(
    batch_id = bid,
    target_time = target_time,
    Q_vec = Q_vec,
    fit_bayes = fit_t_robust,
    N_sim = N_sim,
    N_units = N_units,
    min_obs = min_obs,
    max_obs = max_obs
  )
})

bayes_results_df <- do.call(rbind, bayes_sim_results)
overall_bayes_df <- summarize_bayes_overall(bayes_sim_results, Q_vec, N_units)

cat("Per-batch Stage Results\n")
print(bayes_results_df)
cat("\nOverall (pooled) Stage Results\n")
print(overall_bayes_df)

# ---- SIMULATED DISSOLUTION DISTRIBUTION: Violin Plot ----
simulated_long_list <- lapply(seq_along(batch_ids), function(i) {
  sim_matrix <- attr(bayes_sim_results[[i]], "sim_matrix")
  batch <- batch_ids[i]
  sim_vals <- as.vector(sim_matrix)
  sample_n <- min(100000, length(sim_vals))
  sim_sample <- sample(sim_vals, size = sample_n, replace = FALSE)
  data.frame(Batch = batch, Simulated_Dissolution = sim_sample)
})

simulated_long_df <- do.call(rbind, simulated_long_list)

ggplot(simulated_long_df, aes(x = factor(Batch), y = Simulated_Dissolution)) +
  geom_violin(fill = "#A6CEE3", scale = "width", width = 0.8, alpha = 0.7, trim = TRUE) +
  geom_hline(yintercept = Q_vec, linetype = "dashed",
             color = c("#0072B2", "#E69F00", "#56B4E9")) +
  labs(x = "Batch", y = "Simulated Dissolution (%)",
       title = "Bayesian Simulated Dissolution Distribution per Batch (Clipped)") +
  theme_bw(base_size = 12, base_family = "Segoe UI") +
  theme(panel.grid.major.x = element_blank())
