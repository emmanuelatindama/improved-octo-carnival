### ------------ Libraries ------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(lme4)
library(MuMIn)
library(readxl)
library(fitdistrplus)  

### ------------ Data Loading and Preparation ------------
#' Load and prepare dissolution dataset from Excel
# 

load_and_prepare_data <- function(file_path, needed_cols) {
  df_raw <- read_xlsx(file_path)
  df_raw <- as.data.frame(df_raw)  # Explicitly coerce to data.frame
  present_cols <- colnames(df_raw)
  if (!all(needed_cols %in% present_cols)) {
    stop(paste("Required columns missing! Present:", paste(present_cols, collapse = ", ")))
  }
  df <- dplyr::select(df_raw, all_of(needed_cols)) %>%
    dplyr::filter(!(Condition %in% c("Initial", "5C")))
  df$Batch <- as.character(trimws(df$Batch))
  return(df)
}

### ------------ Model Fitting ------------
fit_dissolution_models <- function(df_sub) {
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
  best_model_idx <- which.max(compare_models$R_squared)
  best_model_type <- compare_models$Model[best_model_idx]
  best_model <- switch(
    best_model_type,
    "Fixed Effects: lm(Time * Batch)"          = mod_fe_slope,
    "Fixed Effects: lm(Batch + Time)"          = mod_fe_int,
    "Mixed Effects: lmer(Time + (1|Batch))"    = mod_mixed_int,
    "Mixed Effects: lmer(Time + (Time|Batch))" = mod_mixed_slope,
    stop("Unexpected model")
  )
  return(list(best_model = best_model, best_type = best_model_type, compare_models = compare_models))
}

### ----------- Weibull Fitting Utility -----------
#' Fit Weibull parameters (shape/scale)
fit_weibull_params <- function(values) {
  values <- values[is.finite(values) & values > 0]
  if (length(values) < 10) return(list(shape = NA, scale = NA))
  f <- fitdist(values, distr = "weibull")
  return(list(shape = f$estimate["shape"], scale = f$estimate["scale"]))
}

### ------------ Batch-Level Simulation (Weibull, shifted mean) ------------
simulate_batch_dissolution <- function(mod, model_type, batch, target_time, N_sim, N_units, df_sub) {
  set.seed(123)
  # Pooled Weibull fit for this group
  weib_params <- fit_weibull_params(df_sub$Dissolution)
  shape <- weib_params$shape
  scale <- weib_params$scale
  if (is.na(shape) || is.na(scale)) return(NULL)
  
  # Model-predicted batch/time mean
  intercept <- NA; slope <- NA
  if (model_type == "Fixed Effects: lm(Time * Batch)") {
    coef_full <- coef(mod)
    intercept <- coef_full["(Intercept)"]
    batch_term <- paste0("Batch", batch)
    if (batch_term %in% names(coef_full)) intercept <- intercept + coef_full[batch_term]
    slope <- coef_full["Time"]
    slope_term <- paste0("Time:Batch", batch)
    if (slope_term %in% names(coef_full)) slope <- slope + coef_full[slope_term]
  } else if (model_type == "Fixed Effects: lm(Batch + Time)") {
    coef_full <- coef(mod)
    intercept <- coef_full["(Intercept)"]
    batch_term <- paste0("Batch", batch)
    if (batch_term %in% names(coef_full)) intercept <- intercept + coef_full[batch_term]
    slope <- coef_full["Time"]
  } else if (model_type == "Mixed Effects: lmer(Time + (1|Batch))") {
    intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
    slope <- fixef(mod)['Time']
  } else if (model_type == "Mixed Effects: lmer(Time + (Time|Batch))") {
    intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
    slope <- fixef(mod)['Time'] + ranef(mod)$Batch[batch, 'Time']
  }
  pred_mean <- intercept + slope * target_time
  
  gamma_factor <- gamma(1 + 1/shape)
  batch_scale <- as.numeric(pred_mean) / gamma_factor # adjust scale so mean matches prediction
  
  sim_matrix <- matrix(
    rweibull(N_sim * N_units, shape = shape, scale = batch_scale),
    nrow = N_sim, ncol = N_units
  )
  if (any(is.na(sim_matrix))) return(NULL)
  return(list(sim_matrix = sim_matrix, pred_mean = pred_mean))
}

### ------------ Qualification Probability Calculation ------------
calculate_stage_probabilities <- function(sim_matrix, Q) {
  N_sim <- nrow(sim_matrix)
  stage1_pass <- apply(sim_matrix[, 1:6, drop = FALSE], 1, function(x) all(x >= Q + 5))
  stage2_candidates <- which(!stage1_pass)
  stage2_pass <- rep(FALSE, N_sim)
  if (length(stage2_candidates) > 0) {
    stage2_results <- apply(sim_matrix[stage2_candidates, 1:12, drop = FALSE], 1, function(x) mean(x) >= Q && all(x >= Q - 15))
    stage2_pass[stage2_candidates] <- stage2_results
  }
  stage3_candidates <- which(!stage1_pass & !stage2_pass)
  stage3_pass <- rep(FALSE, N_sim)
  if (length(stage3_candidates) > 0) {
    stage3_results <- apply(sim_matrix[stage3_candidates, 1:24, drop = FALSE], 1, function(x) mean(x) >= Q && sum(x < Q - 15) <= 2 && all(x >= Q - 25))
    stage3_pass[stage3_candidates] <- stage3_results
  }
  prob_stage1_uncond <- mean(!stage1_pass) * 100
  prob_stage2_uncond <- mean((!stage1_pass) & (!stage2_pass)) * 100
  prob_stage3_uncond <- mean((!stage1_pass) & (!stage2_pass) & (!stage3_pass)) * 100
  prob_stage2_cond <- if (length(stage2_candidates) > 0) mean(!stage2_pass[stage2_candidates]) * 100 else NA
  prob_stage3_cond <- if (length(stage3_candidates) > 0) mean(!stage3_pass[stage3_candidates]) * 100 else NA
  return(list(
    Probability_of_Progressing_to_Stage2_Unconditional      = round(prob_stage1_uncond, 6),
    Probability_of_Progressing_to_Stage3_Unconditional      = round(prob_stage2_uncond, 6),
    Probability_of_Final_Progression_Unconditional          = round(prob_stage3_uncond, 6),
    Probability_of_Progressing_to_Stage3_Conditional        = round(prob_stage2_cond, 6),
    Probability_of_Final_Progression_Conditional            = round(prob_stage3_cond, 6)
  ))
}

### ------------ Plotting (unchanged) ------------

#' Create sample/jitter plot
plot_sample_jitter <- function(sample_df, packaging, condition, strength, target_time, Q_vec, save_path) {
  p1 <- ggplot(sample_df, aes(x = factor(1), y = Simulated_Dissolution)) +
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
  ggsave(filename = save_path, plot = p1, width = 1800, height = 900, dpi = 300, units = "px")
}

#' Create batch violin plot
plot_batch_violin <- function(sample_df, Q_vec, packaging, condition, strength, target_time, save_path) {
  p2 <- ggplot(sample_df, aes(x = Batch, y = Simulated_Dissolution)) +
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
  ggsave(filename = save_path, plot = p2, width = 1800, height = 900, dpi = 300, units = "px")
}

#' Overlay actual values on simulated batch violin
plot_actual_vs_simulated <- function(sample_df, actual_df, Q_vec, packaging, condition, strength, target_time, save_path) {
  strength_labels <- actual_df %>%
    group_by(Batch) %>%
    summarize(Strength = unique(Strength)[1])
  batch_order <- actual_df %>%
    group_by(Batch) %>%
    summarize(Strength = unique(Strength)[1]) %>%
    arrange(Strength, Batch) %>%
    pull(Batch)
  sample_df$Batch <- factor(sample_df$Batch, levels = batch_order)
  actual_df$Batch <- factor(actual_df$Batch, levels = batch_order)
  colors <- c("#0072B2", "#E69F00", "#56B4E9")
  p3 <- ggplot(sample_df, aes(x = Batch, y = Simulated_Dissolution)) +
    geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
    geom_jitter(
      data = actual_df,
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
  ggsave(filename = save_path, plot = p3, width = 1800, height = 900, dpi = 300, units = "px")
}


### ------------ Main Workflow ------------
run_sim_analysis <- function(df_sub, packaging, condition, strength, target_time, rates_folder, sim_folder) {
  cat("\n--- Running analysis for:",
      "\n  Packaging =", packaging,
      "\n  Condition =", condition,
      "\n  Strength  =", strength,
      "\n  Time      =", target_time, "\n")
  
  mod_results <- fit_dissolution_models(df_sub)
  mod         <- mod_results$best_model
  model_type  <- mod_results$best_type
  batch_ids   <- unique(df_sub$Batch)
  N_sim       <- 10800
  N_units     <- 24
  Q_vec       <- c(85, 80, 75)
  all_simulated_long <- list()
  results_long <- list()
  set.seed(123)
  
  cat("\nModel comparison for current run:\n")
  print(mod_results$compare_models)
  
  for (batch in batch_ids) {
    cat("  Simulating batch:", batch, "\n")
    sim_out <- simulate_batch_dissolution(mod, model_type, batch, target_time, N_sim, N_units, df_sub)
    if (is.null(sim_out)) next
    sim_matrix <- sim_out$sim_matrix; pred_mean <- sim_out$pred_mean
    sim_df <- data.frame(Simulated_Dissolution = as.vector(sim_matrix), Batch = batch)
    all_simulated_long[[batch]] <- sim_df
    for (Q in Q_vec) {
      stage_probs <- calculate_stage_probabilities(sim_matrix, Q)
      res <- data.frame(
        Batch = batch, Q = Q,
        Probability_of_Progressing_to_Stage2_Unconditional = stage_probs$Probability_of_Progressing_to_Stage2_Unconditional,
        Probability_of_Progressing_to_Stage3_Unconditional = stage_probs$Probability_of_Progressing_to_Stage3_Unconditional,
        Probability_of_Final_Progression_Unconditional     = stage_probs$Probability_of_Final_Progression_Unconditional,
        Probability_of_Progressing_to_Stage3_Conditional   = stage_probs$Probability_of_Progressing_to_Stage3_Conditional,
        Probability_of_Final_Progression_Conditional       = stage_probs$Probability_of_Final_Progression_Conditional,
        Predicted_Mean_Dissolution = round(pred_mean, 6)
      )
      results_long[[length(results_long) + 1]] <- res
    }
  }
  results_long_df <- do.call(rbind, results_long)
  all_simulated_df <- do.call(rbind, all_simulated_long)
  write.csv(mod_results$compare_models, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_model_comparison.csv")), row.names = FALSE)
  write.csv(results_long_df, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, ".csv")), row.names = FALSE)
  write.csv(all_simulated_df, file.path(sim_folder, paste0(packaging, "_", condition, "_", strength, "_simulated_long.csv")), row.names = FALSE)
  
  # Pooled probability analysis
  overall_cond_probs <- data.frame(Q = Q_vec,
                                   Probability_of_Progressing_to_Stage2_Unconditional = NA,
                                   Probability_of_Progressing_to_Stage3_Unconditional = NA,
                                   Probability_of_Final_Progression_Unconditional = NA,
                                   Probability_of_Progressing_to_Stage3_Conditional = NA,
                                   Probability_of_Final_Progression_Conditional = NA)
  for (j in seq_along(Q_vec)) {
    Q <- Q_vec[j]
    sim_all <- NULL
    for (batch in batch_ids) {
      vals <- subset(all_simulated_df, Batch == batch)$Simulated_Dissolution
      sim_matrix <- matrix(vals, nrow = N_sim, ncol = N_units)
      if (is.null(sim_all)) { sim_all <- sim_matrix } else { sim_all <- rbind(sim_all, sim_matrix) }
    }
    stage_probs <- calculate_stage_probabilities(sim_all, Q)
    overall_cond_probs[j, 2:6] <- unlist(stage_probs)
  }
  
  overall_cond_probs$Packaging <- packaging
  overall_cond_probs$Condition <- condition
  overall_cond_probs$Strength  <- strength
  overall_cond_probs$Time      <- target_time
  overall_cond_probs           <- overall_cond_probs[, c("Packaging", "Condition", "Strength", "Time", setdiff(names(overall_cond_probs), c("Packaging", "Condition", "Strength", "Time")))]
  write.csv(overall_cond_probs, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_overall.csv")), row.names = FALSE)
  
  # Visualization (unchanged, see your code)
  plot_prefix <- paste(packaging, condition, strength, paste0("Time", target_time), sep = "_")
  plot_prefix <- gsub("[^A-Za-z0-9_]", "", plot_prefix)
  if (!dir.exists(sim_folder)) dir.create(sim_folder, recursive = TRUE)
  
  plot_sample <- all_simulated_df %>% sample_n(min(100000, nrow(all_simulated_df)))
  plot_sample_jitter(plot_sample, packaging, condition, strength, target_time, Q_vec, file.path(sim_folder, paste0(plot_prefix, "_SampleDist.png")))
  
  plot_sample_2 <- all_simulated_df %>% group_by(Batch) %>% sample_n(size = min(100000, n()), replace = FALSE)
  plot_batch_violin(plot_sample_2, Q_vec, packaging, condition, strength, target_time, file.path(sim_folder, paste0(plot_prefix, "_BatchViolin.png")))
  
  df_input_time <- df_sub %>% filter(Time == target_time)
  if (nrow(df_input_time) > 0) {
    plot_actual_vs_simulated(plot_sample_2, df_input_time, Q_vec, packaging, condition, strength, target_time, file.path(sim_folder, paste0(plot_prefix, "_BatchVsActual.png")))
  }
  return(list(model = mod_results$compare_models, rates = results_long_df, overall = overall_cond_probs, simulated = all_simulated_df))
}


### ------------ Main Orchestration (edited for optional strengths) ------------
# Add argument run_strengths (character vector, e.g. c("0.3mg","1.0mg","ALL"))

main_analysis_loop <- function(
    df,
    strengths,
    pack_types,
    time_targets,
    run_strengths = c("0.3mg", "0.6mg", "1.0mg", "ALL"),
    run_conditions = NULL
) {
  results_list         <- list()
  overall_results_list <- list()
  simulated_runs_list  <- list()
  for (target_time in time_targets) {
    cat("\n=== Time Point:", target_time, "===\n")
    rates_folder <- file.path("rates", paste0("Time", target_time))
    sim_folder   <- file.path("simulated", paste0("Time", target_time))
    if (!dir.exists(rates_folder)) dir.create(rates_folder, recursive = TRUE)
    if (!dir.exists(sim_folder)) dir.create(sim_folder, recursive = TRUE)
    for (packaging in pack_types) {
      cat("\n--- Packaging:", packaging, "---\n")
      df_pack <- df %>% filter(Packaging == packaging)
      cond_vals <- if (is.null(run_conditions)) unique(df_pack$Condition) else intersect(unique(df_pack$Condition), run_conditions)
      for (cond in cond_vals) {
        cat("\n  -- Condition:", cond, "--")
        df_pack_cond <- df_pack %>% filter(Condition == cond)
        if ("ALL" %in% run_strengths && nrow(df_pack_cond) > 0) {
          cat("\n    >> Running POOLED analysis for ALL strengths...\n")
          out <- run_sim_analysis(df_pack_cond, packaging, cond, "ALL", target_time, rates_folder, sim_folder)
          results_list[[paste0(packaging, "_POOLED_", cond, "_Time", target_time)]] <- out
          overall_results_list[[length(overall_results_list) + 1]] <- out$overall
          if (!is.null(out$simulated) && nrow(out$simulated) > 0) {
            simulated_runs_list[[length(simulated_runs_list) + 1]] <- out$simulated
          }
        }
        for (strn in setdiff(run_strengths, "ALL")) {
          cat("\n    >> Running analysis for Strength:", strn, "\n")
          df_sub <- df_pack_cond %>% filter(Strength == strn)
          if (nrow(df_sub) > 0) {
            out <- run_sim_analysis(df_sub, packaging, cond, strn, target_time, rates_folder, sim_folder)
            results_list[[paste0(packaging, "_", strn, "_", cond, "_Time", target_time)]] <- out
            overall_results_list[[length(overall_results_list) + 1]] <- out$overall
            if (!is.null(out$simulated) && nrow(out$simulated) > 0) {
              simulated_runs_list[[length(simulated_runs_list) + 1]] <- out$simulated
            }
          }
        }
      }
    }
  }
  all_overall_probs_df <- do.call(rbind, overall_results_list)
  write.csv(all_overall_probs_df, "all_overall_probability_rates_SO_19_25.csv", row.names = FALSE)
  return(list(results = results_list, overall = all_overall_probs_df, simulated_runs = simulated_runs_list))
}

### ------------ Execute Analysis ------------
needed_cols <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
df <- load_and_prepare_data("/mnt/Bottle_&amp;_Blister_Dissolution_SO (2).xlsx", needed_cols)
strengths    <- unique(df$Strength)
pack_types   <- unique(df$Packaging)
time_targets <- c(18)
set.seed(123)


pack_types = c("Bottle")
run_strengths <- c("ALL")
run_conditions <- c("25C60RH")    


main_outputs <- main_analysis_loop(df, strengths, pack_types, time_targets, run_strengths, run_conditions)


