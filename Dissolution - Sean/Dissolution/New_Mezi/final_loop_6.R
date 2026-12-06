# Load required libraries for data handling, statistical modeling, and visualization
library(ggplot2)   # For advanced plotting
library(dplyr)     # For data frame manipulation (filter, select, arrange)
library(tidyr)     # For data tidying (not used, but included for structure)
library(lme4)      # For linear mixed-effects modeling
library(MuMIn)     # For calculating corrected Akaike Information Criteria (AICc)
library(readxl)    # For reading Excel data files

##### Load and Prepare Data #####
# Read dissolution test result data from Excel files for different container types

df = read_xlsx("/mnt/Bottle_&_Blister_Dissolution_SO.xlsx")

df = df %>% filter(Condition != "Initial" & Condition != "5C")

unique(df$Strength)
unique(df$Packaging)
unique(df$Condition)

##### Analysis Parameters #####
strengths    <- unique(df$Strength)         # Active strengths for loop
pack_types   <-  unique(df$Packaging)      # Both packaging types for loop
time_targets <- c(6, 9, 18, 24, 27)                             # Target times (months)
set.seed(123)     

##### Main Simulation and Analysis Function #####

# Each run produces: model selection, simulated dissolution values, multi-stage qualification probabilities, and PNG plots.
run_sim_analysis <- function(df_sub, packaging, condition, strength, target_time, rates_folder, sim_folder) {
  # Guarantee column names in the working subset (makes downstream code robust)
  colnames(df_sub) <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
  packaging_type <- unique(df_sub$Packaging)
  
  ### -------- Model Fitting -------- ###
  # Fit several statistical models to dissolution:
  # - Two fixed effects models (simple and with batch/time interaction)
  # - Two mixed effects models (random intercept, random slope)
  mod_fe_int    <- lm(Dissolution ~ Batch + Time, data = df_sub)             # Fixed effects: intercept per batch and linear time term
  mod_fe_slope  <- lm(Dissolution ~ Time * Batch, data = df_sub)             # Fixed effects: interaction allowing per-batch slopes
  mod_mixed_int <- lmer(Dissolution ~ Time + (1 | Batch), data = df_sub)     # Mixed effects: batch random intercept
  mod_mixed_slope <- NULL; aic_mixed_slope <- NA; r2_mixed_slope <- NA; sd_mixed_slope <- NA
  try({ # Random slope for batch (sometimes fails if few levels)
    mod_mixed_slope <- lmer(Dissolution ~ Time + (Time | Batch), data = df_sub)
    aic_mixed_slope <- AICc(mod_mixed_slope)
    r2_mixed_slope <- r.squaredGLMM(mod_mixed_slope)[1]
    sd_mixed_slope <- sigma(mod_mixed_slope)
  }, silent = TRUE)
  
  # Compare and log model fit metrics (AICc, R^2, residual SD)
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
  # Save model comparison table for QA and transparency
  write.csv(compare_models, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_model_comparison.csv")), row.names = FALSE)
  
  # Model selection: pick the model with highest R2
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
  
  #best_model_type = "Fixed Effects: lm(Time * Batch)"
  
  ### -------- Simulation Setup -------- ###
  Q_vec  <- c(85, 80, 75) # Dissolution qualification thresholds to model
  N_sim  <- 10800        # Number of simulation draw loops per batch (gives good precision)
  N_units<- 24            # Number of dosage units per simulation (standard regulatory sample)
  
  batch_ids <- unique(df_sub$Batch)   # Get all batch identifiers for looping
  results_long <- list()              # Stores per-batch results for this scenario
  all_simulated_long <- list()        # Stores all simulated dissolution values
  set.seed(123)                       # Set fixed random seed for reproducible Monte Carlo
  
  ### -------- Simulation per Batch -------- ###
  for (batch in batch_ids) {
    # Initialize parameters for regression prediction (intercept, slope, error SD)
    coef_full <- NULL; intercept <- NA; slope <- NA; sd_res <- NA
    
    # Depending on which model won: extract batch-specific prediction parameters
    if (best_model_type == "Fixed Effects: lm(Time*Batch)") {
      # Model includes interaction: adjust intercept and slope for this batch
      coef_full <- coef(mod)
      intercept <- coef_full["(Intercept)"]
      batch_term <- paste0("Batch", batch)
      if (batch_term %in% names(coef_full) && !is.na(coef_full[batch_term])) intercept <- intercept + coef_full[batch_term]
      slope <- coef_full["Time"]
      slope_term <- paste0("Time:Batch", batch)
      if (slope_term %in% names(coef_full) && !is.na(coef_full[slope_term])) slope <- slope + coef_full[slope_term]
      sd_res <- summary(mod)$sigma
      # Skip simulation if any parameters not available (e.g., new batch level not in training)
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
      # Random intercept for batch, global slope
      intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
      slope <- fixef(mod)['Time']
      sd_res <- sigma(mod)
    } else if (best_model_type == "Mixed Effects: lmer(Time + (Time|Batch))") {
      # Random intercept and random slope for batch
      intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
      slope <- fixef(mod)['Time'] + ranef(mod)$Batch[batch, 'Time']
      sd_res <- sigma(mod)
    }
    # Calculate expected mean dissolution at target_time (the projection)
    pred_mean <- intercept + slope * target_time
    # Skip batch if parameters somehow failed or residual SD is not positive
    if (is.na(pred_mean) || is.na(sd_res) || is.nan(sd_res) || sd_res <= 0) next
    
    # Simulate dissolution values: N_sim runs × N_units units per run
    set.seed(123)     
    sim_matrix <- matrix(rnorm(N_sim * N_units, mean=pred_mean, sd=sd_res), nrow=N_sim, ncol=N_units)
    # If any simulation produced NA, skip batch
    if (any(is.na(sim_matrix))) next
    sim_df <- data.frame(Simulated_Dissolution = as.vector(sim_matrix), Batch = batch)
    all_simulated_long[[batch]] <- sim_df     # Store simulated dissolution values per batch
    # For each qualification threshold Q, run stage qualification logic
    for (Q in Q_vec) {
      # --- Stage 1 (S1) ---
      # All 6 units must be >= Q + 5
      stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= Q + 5))
      
      # --- Stage 2 (S2) ---
      # Applied only to runs that failed S1
      # Pass if: mean >= Q, no more than 1 unit < Q-15
      stage2_pass <- rep(FALSE, N_sim)  # initialize
      stage2_candidates <- which(!stage1_pass)
      if (length(stage2_candidates) > 0) {
        stage2_results <- apply(sim_matrix[stage2_candidates, 1:12, drop=FALSE], 1, function(x)
          mean(x) >= Q && all(x >= Q - 15))
        stage2_pass[stage2_candidates] <- stage2_results
      }
      
      # --- Stage 3 (S3) ---
      # Applied only to runs that failed S2 (and S1)
      # Pass if: mean >= Q, no more than 2 units < Q-15, and no units < Q - 25
      stage3_pass <- rep(FALSE, N_sim)
      stage3_candidates <- which(!stage1_pass & !stage2_pass)
      if (length(stage3_candidates) > 0) {
        stage3_results <- apply(sim_matrix[stage3_candidates, 1:24, drop=FALSE], 1, function(x)
          mean(x) >= Q && sum(x < Q - 15) <= 2 && all(x >= Q - 25))
        stage3_pass[stage3_candidates] <- stage3_results
      }
      
      # ----- Collect Result Probabilities -----
      # Probability of progressing to Stage 2 (failed Stage 1)
      prob_stage1_uncond <- mean(!stage1_pass) * 100
      # Probability of progressing to Stage 3 (failed S1 & S2)
      prob_stage2_uncond <- mean((!stage1_pass) & (!stage2_pass)) * 100
      # Probability of failing at Stage 3 (failed S1, S2, and S3)
      prob_stage3_uncond <- mean((!stage1_pass) & (!stage2_pass) & (!stage3_pass)) * 100
      # Conditional probabilities (given progressing to S2 or S3)
      prob_stage2_cond <- if(length(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates]) * 100 else NA
      prob_stage3_cond <- if(length(stage3_candidates) > 0) mean(!stage3_pass[stage3_candidates]) * 100 else NA
      
      # ----- Store per-batch, per-Q results -----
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
  # Combine the stored results and simulated data across all batches for this scenario
  results_long_df <- do.call(rbind, results_long)
  all_simulated_df <- do.call(rbind, all_simulated_long)
  # Write per-batch results and simulated dissolution values to scenario folders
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
    # Row-bind all batch simulation runs together so every row = one simulated run (N_sim per batch)
    for (batch in batch_ids) {
      vals <- subset(all_simulated_df, Batch == batch)$Simulated_Dissolution
      sim_matrix <- matrix(vals, nrow=N_sim, ncol=N_units)
      if(is.null(sim_all)) { sim_all <- sim_matrix } else { sim_all <- rbind(sim_all, sim_matrix) }
    }
    total_runs <- nrow(sim_all)
    # Apply same three-stage regulatory qualification process to the pooled runs
    stage1_pass <- apply(sim_all[, 1:6, drop=FALSE], 1, function(x)  all(x >= Q + 5))
    stage2_candidates <- (!stage1_pass)
    stage2_pass <- rep(NA, total_runs)
    if (sum(stage2_candidates) > 0) {
      temp_stage2 <- apply(sim_all[stage2_candidates, 1:12, drop=FALSE], 1, function(x) mean(x) >= Q && all(x >= Q - 15))
      stage2_pass[stage2_candidates] <- temp_stage2
    }
    stage3_candidates <- which(stage2_candidates & !stage2_pass)
    stage3_pass <- rep(NA, total_runs)
    if (length(stage3_candidates) > 0) {
      temp_stage3 <- apply(sim_all[stage3_candidates, , drop=FALSE], 1, function(x) mean(x) >= Q && sum(x < Q - 15) <= 2 && all(x >= Q - 25))
      stage3_pass[stage3_candidates] <- temp_stage3
    }
    # Calculate pooled unconditional/conditional probabilities and round for reporting
    prob_stage1_uncond <- mean(!stage1_pass) * 100
    prob_stage2_uncond <- mean(stage2_candidates & !stage2_pass, na.rm=TRUE) * 100
    prob_stage3_uncond <- mean(sapply(stage3_candidates, function(i) !stage3_pass[i]), na.rm=TRUE) * 100
    prob_stage2_cond <- if(sum(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates], na.rm=TRUE) * 100 else NA
    prob_stage3_cond <- if(length(stage3_candidates) > 0) mean(!stage3_pass[stage3_candidates], na.rm=TRUE) * 100 else NA
    # Store per-Q pooled results in overall summary
    overall_cond_probs[j, ] <- round(c(Q, prob_stage1_uncond, prob_stage2_uncond, prob_stage3_uncond, prob_stage2_cond, prob_stage3_cond), 6)
  }
  # Add scenario descriptive columns for downstream filtering/summarization
  overall_cond_probs$Packaging <- packaging
  overall_cond_probs$Condition <- condition
  overall_cond_probs$Strength  <- strength
  overall_cond_probs$Time      <- target_time
  # Move scenario columns to the front for easy join/lookup
  overall_cond_probs <- overall_cond_probs[, c("Packaging", "Condition", "Strength", "Time", setdiff(names(overall_cond_probs), c("Packaging", "Condition", "Strength", "Time")))]
  # Save scenario-level overall probabilities as a CSV file
  write.csv(overall_cond_probs, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_overall.csv")), row.names = FALSE)
  
  ### -------- Visualization: PNG export with ggplot2 -------- ###
  plot_prefix <- paste(packaging, condition, strength, paste0("Time", target_time), sep = "_")
  plot_prefix <- gsub("[^A-Za-z0-9_]", "", plot_prefix)      # Remove illegal filename chars
  if (!dir.exists(sim_folder)) dir.create(sim_folder, recursive = TRUE)
  
  ## Plot 1: Show distribution of simulated dissolution points (across all batches)
  set.seed(42)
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
  # Return a list of scenario results for main loop to aggregate
  return(list(model=compare_models, rates=results_long_df, overall=overall_cond_probs))
}

##### Main Analysis Loop! #####
results_list <- list()
overall_results_list <- list()
simulated_runs_list <- list()  # <---- NEW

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
        # Pooled (all strengths)
        out <- run_sim_analysis(df_pack_cond, packaging, cond, "ALL", target_time, rates_folder, sim_folder)
        results_list[[paste0(packaging, "_POOLED_", cond, "_Time", target_time)]] <- out
        overall_results_list[[length(overall_results_list)+1]] <- out$overall
        if(!is.null(out$simulated) && nrow(out$simulated) > 0) {
          simulated_runs_list[[length(simulated_runs_list) + 1]] <- out$simulated
        }
      }
      # By strength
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


# Combine all pooled probability tables across scenarios into one summary CSV for reporting/comparison
all_overall_probs_df <- do.call(rbind, overall_results_list)
write.csv(all_overall_probs_df, "all_overall_probability_rates_SO_21_01_26_Final.csv", row.names = FALSE)


