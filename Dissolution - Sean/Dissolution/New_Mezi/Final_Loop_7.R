# Load required libraries for data handling, statistical modeling, and visualization
library(ggplot2)
library(dplyr)
library(tidyr)
library(lme4)
library(MuMIn)
library(readxl)

##### Load and Prepare Data #####
# Read dissolution test result data from Excel files for different container types
df_raw <- read_xlsx("/mnt/Bottle_&_Blister_Dissolution_SO.xlsx")

# Confirm and explicitly select/rename columns!
needed_cols <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
present_cols <- colnames(df_raw)
if(!all(needed_cols %in% present_cols)) {
  stop(paste("Required columns missing! Present:", paste(present_cols, collapse=", ")))
}

df <- df_raw %>%
  # Only keep the right columns in strict order
  select(all_of(needed_cols)) %>%
  # Keep only relevant conditions
  filter(Condition != "Initial" & Condition != "5C")

# If Batch has trailing/leading whitespace or wrong types, fix:
df$Batch <- as.character(trimws(df$Batch))

##### Analysis Parameters #####
strengths    <- unique(df$Strength)
pack_types   <- unique(df$Packaging)
time_targets <- c(6,9,12,18,24,27)
set.seed(123)

##### Main Simulation and Analysis Function #####
run_sim_analysis <- function(df_sub, packaging, condition, strength, target_time, rates_folder, sim_folder) {
  # Defensive column handling
  expected_cols <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
  df_sub <- df_sub[, expected_cols]
  packaging_type <- unique(df_sub$Packaging)
  
  ### -------- Model Fitting -------- ###
  # Fit several statistical models to dissolution:
  mod_fe_int    <- lm(Dissolution ~ Batch + Time, data = df_sub)
  mod_fe_slope  <- lm(Dissolution ~ Time * Batch, data = df_sub)
  mod_mixed_int <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)
  mod_mixed_slope <- NULL; aic_mixed_slope <- NA; r2_mixed_slope <- NA; sd_mixed_slope <- NA
  try({
    mod_mixed_slope <- lmer(Dissolution ~ Time + (Time | Batch), data = df_sub)
    aic_mixed_slope <- AICc(mod_mixed_slope)
    r2_mixed_slope <- r.squaredGLMM(mod_mixed_slope)[1]
    sd_mixed_slope <- sigma(mod_mixed_slope)
  }, silent = TRUE)
  
  # Model fit table for transparency
  compare_models <- data.frame(
    Model = c("Fixed Effects: lm(Batch + Time)", "Fixed Effects: lm(Time * Batch)",
              "Mixed Effects: lmer(Time + (1|Batch))", "Mixed Effects: lmer(Time + (Time|Batch))"),
    AICc = c(AICc(mod_fe_int), AICc(mod_fe_slope), AICc(mod_mixed_int), if (!is.null(mod_mixed_slope)) aic_mixed_slope else NA),
    R_squared = c(summary(mod_fe_int)$r.squared, summary(mod_fe_slope)$r.squared,
                  r.squaredGLMM(mod_mixed_int)[1], if (!is.null(mod_mixed_slope)) r2_mixed_slope else NA),
    Residual_SD = c(summary(mod_fe_int)$sigma, summary(mod_fe_slope)$sigma,
                    sigma(mod_mixed_int), if (!is.null(mod_mixed_slope)) sd_mixed_slope else NA),
    stringsAsFactors = FALSE
  )
  cat("\n--- Running for", packaging, condition, strength, "; Rows =", nrow(df_sub), "Time =", target_time, "\n")
  print(compare_models)
  write.csv(compare_models, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_model_comparison.csv")), row.names = FALSE)
  
  # Model selection: highest R2
  best_model_idx <- which.max(compare_models$R_squared)
  best_model_type <- compare_models$Model[best_model_idx]
  if (best_model_type == "Fixed Effects: lm(Time * Batch)") {
    mod <- mod_fe_slope
  } else if (best_model_type == "Fixed Effects: lm(Batch + Time)"){
    mod <- mod_fe_int
  } else if (best_model_type == "Mixed Effects: lmer(Time + (1|Batch))") {
    mod <- mod_mixed_int
  } else if (best_model_type == "Mixed Effects: lmer(Time + (Time|Batch))") {
    mod <- mod_mixed_slope
  } else { stop("Unexpected model type in selection.") }
  
  ### -------- Simulation Setup -------- ###
  Q_vec  <- c(85, 80, 75)
  N_sim  <- 10800
  N_units<- 24
  
  batch_ids <- unique(df_sub$Batch)
  results_long <- list()
  all_simulated_long <- list()
  set.seed(123)
  
  ### -------- Simulation per Batch -------- ###
  for (batch in batch_ids) {
    coef_full <- NULL; intercept <- NA; slope <- NA; sd_res <- NA
    
    if (best_model_type == "Fixed Effects: lm(Time * Batch)") {
      coef_full <- coef(mod)
      intercept <- coef_full["(Intercept)"]
      batch_term <- paste0("Batch", batch)
      if (batch_term %in% names(coef_full) && !is.na(coef_full[batch_term])) intercept <- intercept + coef_full[batch_term]
      slope <- coef_full["Time"]
      slope_term <- paste0("Time:Batch", batch)
      if (slope_term %in% names(coef_full) && !is.na(coef_full[slope_term])) slope <- slope + coef_full[slope_term]
      sd_res <- summary(mod)$sigma
      if (is.na(intercept) || is.na(slope) || is.na(sd_res)) next
    } else if (best_model_type == "Fixed Effects: lm(Batch + Time)") {
      coef_full <- coef(mod)
      intercept <- coef_full["(Intercept)"]
      batch_term <- paste0("Batch", batch)
      if (batch_term %in% names(coef_full) && !is.na(coef_full[batch_term])) intercept <- intercept + coef_full[batch_term]
      slope <- coef_full["Time"]
      sd_res <- summary(mod)$sigma
      if (is.na(intercept) || is.na(slope) || is.na(sd_res)) next
    } else if (best_model_type == "Mixed Effects: lmer(Time + (1|Batch))") {
      intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
      slope <- fixef(mod)['Time']; sd_res <- sigma(mod)
    } else if (best_model_type == "Mixed Effects: lmer(Time + (Time|Batch))") {
      intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
      slope <- fixef(mod)['Time'] + ranef(mod)$Batch[batch, 'Time']
      sd_res <- sigma(mod)
    }
    pred_mean <- intercept + slope * target_time
    if (is.na(pred_mean) || is.na(sd_res) || is.nan(sd_res) || sd_res <= 0) next
    sim_matrix <- matrix(rnorm(N_sim * N_units, mean=pred_mean, sd=sd_res), nrow=N_sim, ncol=N_units)
    if (any(is.na(sim_matrix))) next
    sim_df <- data.frame(Simulated_Dissolution = as.vector(sim_matrix), Batch = batch)
    all_simulated_long[[batch]] <- sim_df
    for (Q in Q_vec) {
      # Stage logic:
      stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= Q + 5))
      stage2_candidates <- which(!stage1_pass)
      stage2_pass <- rep(FALSE, N_sim)
      if (length(stage2_candidates) > 0) {
        stage2_results <- apply(sim_matrix[stage2_candidates, 1:12, drop=FALSE], 1, function(x) mean(x) >= Q && all(x >= Q - 15))
        stage2_pass[stage2_candidates] <- stage2_results
      }
      stage3_candidates <- which(!stage1_pass & !stage2_pass)
      stage3_pass <- rep(FALSE, N_sim)
      if (length(stage3_candidates) > 0) {
        stage3_results <- apply(sim_matrix[stage3_candidates, 1:24, drop=FALSE], 1, function(x) mean(x) >= Q && sum(x < Q - 15) <= 2 && all(x >= Q - 25))
        stage3_pass[stage3_candidates] <- stage3_results
      }
      
      # Unconditional probabilities
      prob_stage1_uncond <- mean(!stage1_pass) * 100
      prob_stage2_uncond <- mean((!stage1_pass) & (!stage2_pass)) * 100
      prob_stage3_uncond <- mean((!stage1_pass) & (!stage2_pass) & (!stage3_pass)) * 100
      
      # Conditional probabilities (robust calculation)
      prob_stage2_cond <- if(length(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates]) * 100 else NA
      # CORRECT, robust conditional probability for stage3:
      if(length(stage3_candidates) > 0) {
        stage3_cond_status <- stage3_pass[stage3_candidates]
        prob_stage3_cond <- mean(!stage3_cond_status) * 100
      } else {
        prob_stage3_cond <- NA
      }
      
      # Results table
      res <- data.frame(
        Batch = batch, Q = Q,
        Probability_of_Progressing_to_Stage2_Unconditional = round(prob_stage1_uncond, 6),
        Probability_of_Progressing_to_Stage3_Unconditional = round(prob_stage2_uncond, 6),
        Probability_of_Final_Progression_Unconditional     = round(prob_stage3_uncond, 6),
        Probability_of_Progressing_to_Stage3_Conditional   = round(prob_stage2_cond, 6),
        Probability_of_Final_Progression_Conditional       = round(prob_stage3_cond, 6),
        Predicted_Mean_Dissolution = round(pred_mean, 6)
      )
      results_long[[length(results_long) + 1]] <- res
    }
  }
  results_long_df <- do.call(rbind, results_long)
  all_simulated_df <- do.call(rbind, all_simulated_long)
  write.csv(results_long_df, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, ".csv")), row.names = FALSE)
  write.csv(all_simulated_df, file.path(sim_folder, paste0(packaging, "_", condition, "_", strength, "_simulated_long.csv")), row.names = FALSE)
  
  ### -------- Pooled Probability Analysis (all batches jointly) -------- ###
  overall_cond_probs <- data.frame(Q=Q_vec,
                                   Probability_of_Progressing_to_Stage2_Unconditional=NA,
                                   Probability_of_Progressing_to_Stage3_Unconditional=NA,
                                   Probability_of_Final_Progression_Unconditional=NA,
                                   Probability_of_Progressing_to_Stage3_Conditional=NA,
                                   Probability_of_Final_Progression_Conditional=NA)
  # Pool all sim_matrix rows for all batches; rerun qualification logic aggregating all units
  for (j in seq_along(Q_vec)) {
    Q <- Q_vec[j]
    stage1_thresh <- Q + 5
    sim_all <- NULL
    for (batch in batch_ids) {
      vals <- subset(all_simulated_df, Batch == batch)$Simulated_Dissolution
      sim_matrix <- matrix(vals, nrow=N_sim, ncol=N_units)
      if(is.null(sim_all)) { sim_all <- sim_matrix } else { sim_all <- rbind(sim_all, sim_matrix) }
    }
    total_runs <- nrow(sim_all)
    # Stage logic pooled:
    stage1_pass <- apply(sim_all[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
    stage2_candidates <- which(!stage1_pass)
    stage2_pass <- rep(FALSE, total_runs)
    if (length(stage2_candidates) > 0) {
      stage2_results <- apply(sim_all[stage2_candidates, 1:12, drop=FALSE], 1, function(x)
        mean(x) >= Q && all(x >= Q - 15))
      stage2_pass[stage2_candidates] <- stage2_results
    }
    stage3_candidates <- which(!stage1_pass & !stage2_pass)
    stage3_pass <- rep(FALSE, total_runs)
    if (length(stage3_candidates) > 0) {
      stage3_results <- apply(sim_all[stage3_candidates, 1:24, drop=FALSE], 1, function(x)
        mean(x) >= Q && sum(x < Q - 15) <= 2 && all(x >= Q - 25))
      stage3_pass[stage3_candidates] <- stage3_results
    }
    # Unconditional
    prob_stage1_uncond <- mean(!stage1_pass) * 100
    prob_stage2_uncond <- mean((!stage1_pass) & (!stage2_pass)) * 100
    prob_stage3_uncond <- mean((!stage1_pass) & (!stage2_pass) & (!stage3_pass)) * 100
    # Conditional (robust)
    prob_stage2_cond <- if(length(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates]) * 100 else NA
    if(length(stage3_candidates) > 0) {
      stage3_cond_status <- stage3_pass[stage3_candidates]
      prob_stage3_cond <- mean(!stage3_cond_status) * 100
    } else {
      prob_stage3_cond <- NA
    }
    # Output
    overall_cond_probs[j, ] <- round(c(Q, prob_stage1_uncond, prob_stage2_uncond, prob_stage3_uncond, prob_stage2_cond, prob_stage3_cond), 6)
  }
  overall_cond_probs$Packaging <- packaging
  overall_cond_probs$Condition <- condition
  overall_cond_probs$Strength  <- strength
  overall_cond_probs$Time      <- target_time
  overall_cond_probs <- overall_cond_probs[, c("Packaging", "Condition", "Strength", "Time", setdiff(names(overall_cond_probs), c("Packaging", "Condition", "Strength", "Time")))]
  write.csv(overall_cond_probs, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_overall.csv")), row.names = FALSE)
  
  ### -------- Visualization (unchanged): PNG export with ggplot2 -------- ###
  
  plot_prefix <- paste(packaging, condition, strength, paste0("Time", target_time), sep = "_")
  plot_prefix <- gsub("[^A-Za-z0-9_]", "", plot_prefix)
  if (!dir.exists(sim_folder)) dir.create(sim_folder, recursive = TRUE)
  
  plot_sample <- all_simulated_df %>% sample_n(min(100000, nrow(all_simulated_df))) # Take at most 100k points for speed
  p1 <- ggplot(plot_sample, aes(x = factor(1), y = Simulated_Dissolution)) +
    geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
    annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec),
             hjust = 0, color = c("#0072B2", "#E69F00", "#56B4E9"),
             family = "Segoe UI", size = 2.5) +
    labs(
      x = "Simulated Samples",
      y = "Dissolution (%)",
      title = paste0("Simulated Dissolution\nPackaging: ", packaging, " | Condition: ", condition,
                     " | Strength: ", strength, " | Time=", target_time)
    ) +
    theme_bw(base_size = 7, base_family = "Segoe UI") +
    theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())
  # Save plot as PNG, with preferred dimensions and font
  ggsave(filename = file.path(sim_folder, paste0(plot_prefix, "_SampleDist.png")),
         plot = p1, width = 1800, height = 900, dpi = 300, units = "px")
  
  ## Plot 2: Show simulated dissolution value distribution for each batch (violin plot)
  plot_sample_2 <- all_simulated_df %>% group_by(Batch) %>% sample_n(size=min(100000, n()), replace=FALSE)
  batch_levels <- plot_sample_2$Batch %>% unique %>% sort
  p2 <- ggplot(plot_sample_2, aes(x = Batch, y = Simulated_Dissolution)) +
    geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
    annotate("text", x = 1, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
             color = c("#0072B2", "#E69F00", "#56B4E9"), size = 2.5,
             hjust = 0, vjust = -0.3, family = "Segoe UI") +
    labs(
      x = "Batch",
      y = "Dissolution (%)",
      title = paste0("Simulated Dissolution per Batch\nQ Thresholds Shown\nPackaging: ", packaging,
                     " | Condition: ", condition, " | Strength: ", strength, " | Time=", target_time)
    ) +
    theme_bw(base_size = 7, base_family = "Segoe UI") +
    theme(panel.grid.major.x = element_blank())
  ggsave(filename = file.path(sim_folder, paste0(plot_prefix, "_BatchViolin.png")),
         plot = p2, width = 1800, height = 900, dpi = 300, units = "px")
  
  ## Plot 3: Overlay actual measured dissolution points (red jitter) on simulated violin distributions (batch level, target time)
  df_input_time <- df_sub %>% filter(Time == target_time)
  if(nrow(df_input_time) > 0) {
    # Organize batches for proper x-axis order in plot (by strength, then batch)
    batch_order <- df_sub %>%
      group_by(Batch) %>%
      summarize(Strength = unique(Strength)[1]) %>%
      arrange(Strength, Batch) %>%
      pull(Batch)
    strength_labels <- df_sub %>%
      group_by(Batch) %>%
      summarize(Strength = unique(Strength)[1])
    plot_sample_2$Batch <- factor(plot_sample_2$Batch, levels = batch_order)
    df_input_time$Batch <- factor(df_input_time$Batch, levels = batch_order)
    colors <- c("#0072B2", "#E69F00", "#56B4E9")
    p3 <- ggplot(plot_sample_2, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_jitter(
        data = df_input_time,
        aes(x = Batch, y = Dissolution),
        width = 0.07, alpha = 1, size = 1.5, color = "#D55E00", show.legend = FALSE
      ) +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors) +
      annotate("text", x = 0.5, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
               color = colors, size = 2.5, hjust = 0, vjust = -0.3,
               family = "Segoe UI") +
      scale_x_discrete(labels = function(x) {
        lbl <- strength_labels$Strength[match(x, strength_labels$Batch)]
        paste0(x, "\n(", lbl, ")")
      }) +
      labs(
        x = "Batch (Strength)",
        y = "Dissolution (%)",
        title = paste0(
          "Actual vs Simulated Dissolution by Batch\nPackaging: ", packaging,
          " | Condition: ", condition, " | Strength: ", strength, " | Time=", target_time
        )
      ) +
      theme_bw(base_size = 7, base_family = "Segoe UI") +
      theme(panel.grid.major.x = element_blank())
    ggsave(filename = file.path(sim_folder, paste0(plot_prefix, "_BatchVsActual.png")),
           plot = p3, width = 1800, height = 900, dpi = 300, units = "px")
  }
  # Return results
  return(list(model=compare_models, rates=results_long_df, overall=overall_cond_probs, simulated=all_simulated_df))
}

##### Main Analysis Loop! #####
results_list <- list()
overall_results_list <- list()
simulated_runs_list <- list()

for (target_time in time_targets) {
  rates_folder <- file.path("rates", paste0("Time", target_time))
  sim_folder <- file.path("simulated", paste0("Time", target_time))
  if (!dir.exists(rates_folder)) dir.create(rates_folder, recursive=TRUE)
  if (!dir.exists(sim_folder)) dir.create(sim_folder, recursive=TRUE)
  for (packaging in pack_types) {
    df_pack <- df %>% filter(Packaging == packaging)
    cond_vals <- unique(df_pack$Condition)
    for (cond in cond_vals) {
      df_pack_cond <- df_pack %>% filter(Condition == cond)
      if (nrow(df_pack_cond) > 0) {
        out <- run_sim_analysis(df_pack_cond, packaging, cond, "ALL", target_time, rates_folder, sim_folder)
        results_list[[paste0(packaging, "_POOLED_", cond, "_Time", target_time)]] <- out
        overall_results_list[[length(overall_results_list)+1]] <- out$overall
        if(!is.null(out$simulated) && nrow(out$simulated) > 0) {
          simulated_runs_list[[length(simulated_runs_list) + 1]] <- out$simulated
        }
      }
      for (strn in strengths) {
        df_sub <- df_pack_cond %>% filter(Strength == strn)
        if (nrow(df_sub) > 0) {
          out <- run_sim_analysis(df_sub, packaging, cond, strn, target_time, rates_folder, sim_folder)
          results_list[[paste0(packaging, "_", strn, "_", cond, "_Time", target_time)]] <- out
          overall_results_list[[length(overall_results_list)+1]] <- out$overall
          if(!is.null(out$simulated) && nrow(out$simulated) > 0) {
            simulated_runs_list[[length(simulated_runs_list) + 1]] <- out$simulated
          }
        }
      }
    }
  }
}

# Summary output
all_overall_probs_df <- do.call(rbind, overall_results_list)
write.csv(all_overall_probs_df, "all_overall_probability_rates_SO_19_25.csv", row.names = FALSE)
