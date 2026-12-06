library(ggplot2)
library(dplyr)
library(tidyr)
library(lme4)
library(MuMIn)
library(readxl)

##### LOAD AND FORMAT DATA #####
Bottle_21_ct <- read_excel("/mnt/New_Mezi/all_data_combined_21_ct_Bottle_2560.xlsx")
Blister_7_ct <- read_excel("/mnt/New_Mezi/all_data.xlsx")
cols_to_drop <- intersect(c("TestArticle", "Column3", "Column4"), colnames(Bottle_21_ct))
Bottle_21_ct <- Bottle_21_ct %>% select(-all_of(cols_to_drop))
Bottle_21_ct$Packaging <- "21-ct Bottle"
Blister_7_ct$Packaging <- "7-ct Blister"
common_cols <- intersect(colnames(Bottle_21_ct), colnames(Blister_7_ct))
Bottle_21_ct <- Bottle_21_ct[, common_cols]
Blister_7_ct <- Blister_7_ct[, common_cols]
Bottle_and_Blister <- rbind(Bottle_21_ct, Blister_7_ct)
colnames(Bottle_and_Blister) <- c("Analysis", "Tests", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
# Only use 'Dissolution' rows
Bottle_and_Blister <- Bottle_and_Blister[Bottle_and_Blister$Analysis == "Dissolution", ]
colnames(Bottle_and_Blister)[which(colnames(Bottle_and_Blister) == "Tests")] <- "Vessel"
Bottle_and_Blister$Vessel <- sub("30-min-", "", Bottle_and_Blister$Vessel)
# Clean up 'Strength' (e.g. "0.3-mg" only)
Bottle_and_Blister$Strength <- sub("^([0-9\\.]+-mg).*", "\\1", Bottle_and_Blister$Strength)
Bottle_and_Blister <- Bottle_and_Blister %>% filter(Strength %in% c("0.3-mg", "0.6-mg", "1.0-mg"))
df <- Bottle_and_Blister

##### FOLDER CREATION #####
if (!dir.exists("simulated")) dir.create("simulated")
if (!dir.exists("rates")) dir.create("rates")

##### ANALYSIS FUNCTION #####
run_sim_analysis <- function(df_sub, grouping, group_value, out_prefix) {
  colnames(df_sub) <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
  packaging_type <- unique(df_sub$Packaging)
  target_time <- 18
  
  # MODELS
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
  cat("\n--- Running for", grouping, "=", group_value, "; Rows =", nrow(df_sub), "\n")
  print(compare_models)
  
  write.csv(compare_models, file = file.path("rates", paste0(out_prefix, "_model_comparison.csv")), row.names = FALSE)
  best_model_idx <- which.min(compare_models$AICc)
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
  
  # SIMULATE
  Q_vec <- c(85, 80, 75); N_sim <- 10800; N_units <- 24
  batch_ids <- unique(df_sub$Batch)
  results_long <- list(); all_simulated_long <- list()
  set.seed(123)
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
      stage1_thresh <- Q + 5
      # Stage 1
      stage1_pass <- apply(sim_matrix[, 1:6, drop=FALSE], 1, function(x) all(x >= stage1_thresh))
      # Stage 2 (only for those who failed Stage 1)
      stage2_candidates <- (!stage1_pass)
      stage2_pass <- rep(NA, N_sim)
      if (sum(stage2_candidates) > 0) {
        temp_stage2 <- apply(sim_matrix[stage2_candidates, 1:12, drop=FALSE], 1, function(x) sum(x >= Q) >= 12 & all(x >= Q - 15))
        stage2_pass[stage2_candidates] <- temp_stage2
      }
      # Stage 3 (only for those who failed Stage 2 after failing Stage 1)
      stage3_candidates <- which(stage2_candidates & !stage2_pass)
      stage3_pass <- rep(NA, N_sim)
      if (length(stage3_candidates) > 0) {
        temp_stage3 <- apply(sim_matrix[stage3_candidates, , drop=FALSE], 1, function(x) sum(x >= Q) >= 21 & all(x >= Q - 15))
        stage3_pass[stage3_candidates] <- temp_stage3
      }
      # UNCONDITIONAL
      prob_stage1_uncond <- mean(!stage1_pass) * 100
      prob_stage2_uncond <- mean(stage2_candidates & !stage2_pass, na.rm=TRUE) * 100
      prob_stage3_uncond <- mean(sapply(stage3_candidates, function(i) !stage3_pass[i]), na.rm=TRUE) * 100
      # CONDITIONAL
      prob_stage2_cond <- if(sum(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates], na.rm=TRUE) * 100 else NA
      prob_stage3_cond <- if(length(stage3_candidates) > 0) mean(!stage3_pass[stage3_candidates], na.rm=TRUE) * 100 else NA
      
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
  print("Probability of Progressing by batch and Q threshold:")
  print(results_long_df)
  
  write.csv(results_long_df, file.path("rates", paste0(out_prefix, ".csv")), row.names = FALSE)
  write.csv(all_simulated_df, file.path("simulated", paste0(out_prefix, "_simulated_long.csv")), row.names = FALSE)
  
  # OVERALL CONDITIONAL/UNCONDITIONAL RATES
  overall_cond_probs <- data.frame(Q=Q_vec,
                                   Probability_of_Progressing_to_Stage2_Unconditional=NA,
                                   Probability_of_Progressing_to_Stage3_Unconditional=NA,
                                   Probability_of_Final_Progression_Unconditional=NA,
                                   Probability_of_Progressing_to_Stage3_Conditional=NA,
                                   Probability_of_Final_Progression_Conditional=NA
  )
  for (j in seq_along(Q_vec)) {
    Q <- Q_vec[j]
    stage1_thresh <- Q + 5
    sim_all <- NULL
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
    # Stage 2
    stage2_candidates <- (!stage1_pass)
    stage2_pass <- rep(NA, total_runs)
    if (sum(stage2_candidates) > 0) {
      temp_stage2 <- apply(sim_all[stage2_candidates, 1:12, drop=FALSE], 1, function(x) sum(x >= Q) >= 12 & all(x >= Q - 15))
      stage2_pass[stage2_candidates] <- temp_stage2
    }
    # Stage 3
    stage3_candidates <- which(stage2_candidates & !stage2_pass)
    stage3_pass <- rep(NA, total_runs)
    if (length(stage3_candidates) > 0) {
      temp_stage3 <- apply(sim_all[stage3_candidates, , drop=FALSE], 1, function(x) sum(x >= Q) >= 21 & all(x >= Q - 15))
      stage3_pass[stage3_candidates] <- temp_stage3
    }
    # UNCONDITIONAL
    prob_stage1_uncond <- mean(!stage1_pass) * 100
    prob_stage2_uncond <- mean(stage2_candidates & !stage2_pass, na.rm=TRUE) * 100
    prob_stage3_uncond <- mean(sapply(stage3_candidates, function(i) !stage3_pass[i]), na.rm=TRUE) * 100
    # CONDITIONAL
    prob_stage2_cond <- if(sum(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates], na.rm=TRUE) * 100 else NA
    prob_stage3_cond <- if(length(stage3_candidates) > 0) mean(!stage3_pass[stage3_candidates], na.rm=TRUE) * 100 else NA
    overall_cond_probs[j, ] <- round(c(Q, prob_stage1_uncond, prob_stage2_uncond, prob_stage3_uncond, prob_stage2_cond, prob_stage3_cond), 6)
  }
  cat("\nOverall Probability of Progressing (pooled across batches):\n")
  print(overall_cond_probs, row.names = FALSE)
  write.csv(overall_cond_probs, file.path("rates", paste0(out_prefix, "_overall.csv")), row.names = FALSE)
  
  # PLOTS -- DISPLAY ONLY, DO NOT SAVE PNGs
  set.seed(42)
  plot_sample <- all_simulated_df %>% sample_n(min(100000, nrow(all_simulated_df)))
  p1 <- ggplot(plot_sample, aes(x = factor(1), y = Simulated_Dissolution)) +
    geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
    annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec),
             hjust = 0, color = c("#0072B2", "#E69F00", "#56B4E9"), family = "Segoe UI", size = 4) +
    labs(x="Simulated Samples", y="Simulated Dissolution (%)") +
    ggtitle(paste0("Sim Dissolution - ", grouping, " = ", group_value)) +
    theme_bw(base_size=12, base_family="Segoe UI") +
    theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())
  print(p1)
  
  plot_sample_2 <- all_simulated_df %>% group_by(Batch) %>% sample_n(size=min(100000, n()), replace=FALSE)
  p2 <- ggplot(plot_sample_2, aes(x = Batch, y = Simulated_Dissolution)) +
    geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
    labs(x = "Batch", y = "Simulated Dissolution (%)",
         title = paste0("Sim Dissolution per Batch\nwith Q Thresholds - ", grouping, " = ", group_value)) +
    theme_bw(base_size = 12, base_family = "Segoe UI") +
    theme(panel.grid.major.x = element_blank())
  print(p2)
  df_input_18 <- df_sub %>% filter(Time == target_time)
  if(nrow(df_input_18) > 0) {
    batch_order <- df_sub %>%
      group_by(Batch) %>%
      summarize(Strength = unique(Strength)[1]) %>%
      arrange(Strength, Batch) %>%
      pull(Batch)
    strength_labels <- df_sub %>%
      group_by(Batch) %>%
      summarize(Strength = unique(Strength)[1])
    plot_sample_2$Batch <- factor(plot_sample_2$Batch, levels = batch_order)
    df_input_18$Batch <- factor(df_input_18$Batch, levels = batch_order)
    qs <- Q_vec
    colors <- c("#0072B2", "#E69F00", "#56B4E9")
    p3 <- ggplot(plot_sample_2, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_jitter(
        data = df_input_18,
        aes(x = Batch, y = Dissolution),
        width = 0.07, alpha = 1, size = 2, color = "#D55E00", show.legend = FALSE
      ) +
      geom_hline(yintercept = qs, linetype = "dashed", color = colors) +
      annotate("text", x = 0.5, y = qs, label = paste0(qs, "%"), 
               color = colors, size = 3.5, hjust = 0, vjust = -0.3, 
               family = "Segoe UI") +
      scale_x_discrete(labels = function(x) {
        lbl <- strength_labels$Strength[match(x, strength_labels$Batch)]
        paste0(x, "\n(", lbl, ")")
      }) +
      labs(
        x = "Batch (Strength)", 
        y = "Dissolution (%)",
        title = paste0("Actual vs Simulated Dissolution by Batch\n",
                       packaging_type, " | ", grouping, " = ", group_value)
      ) +
      theme_bw(base_size = 12, base_family = "Segoe UI") +
      theme(panel.grid.major.x = element_blank())
    print(p3)
  }
  return(list(model=compare_models, rates=results_long_df, overall=overall_cond_probs))
}

##### MAIN LOOP: PACKAGING x CONDITION x STRENGTH #####

strengths <- c("0.3-mg", "0.6-mg", "1.0-mg")
pack_types <- c("21-ct Bottle", "7-ct Blister")
results_list <- list()

for (packaging in pack_types) {
  df_pack <- df %>% filter(Packaging == packaging)
  cond_vals <- unique(df_pack$Condition)
  for (cond in cond_vals) {
    df_pack_cond <- df_pack %>% filter(Condition == cond)
    # ---- POOL ALL STRENGTHS ----
    out_prefix_pooled <- paste0(
      ifelse(packaging == "21-ct Bottle", "21ct", "7ct"),
      "_POOLED_Rate_", cond
    )
    if (nrow(df_pack_cond) > 0) {
      results_list[[out_prefix_pooled]] <- run_sim_analysis(
        df_pack_cond,
        grouping = "Strength (POOLED)",
        group_value = "ALL",
        out_prefix = out_prefix_pooled
      )
    }
    # ---- INDIVIDUAL STRENGTHS ----
    for (strn in strengths) {
      df_sub <- df_pack_cond %>% filter(Strength == strn)
      out_prefix_indiv <- paste0(
        ifelse(packaging == "21-ct Bottle", "21ct", "7ct"),
        "_", strn, "_Rate_", cond
      )
      if (nrow(df_sub) > 0) {
        results_list[[out_prefix_indiv]] <- run_sim_analysis(
          df_sub,
          grouping = "Strength",
          group_value = strn,
          out_prefix = out_prefix_indiv
        )
      }
    }
  }
}
