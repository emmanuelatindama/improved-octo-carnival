# ------------ Libraries ------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)
library(readxl)
library(brms)
library(bayesplot)

# ------------ Data Loading and Preparation ------------
load_and_prepare_data <- function(file_path, needed_cols) {
  df_raw <- read_xlsx(file_path)
  df_raw <- as.data.frame(df_raw)
  present_cols <- colnames(df_raw)
  if (!all(needed_cols %in% present_cols)) {
    stop(paste("Required columns missing! Present:", paste(present_cols, collapse = ", ")))
  }
  df <- dplyr::select(df_raw, all_of(needed_cols)) %>%
    dplyr::filter(!(Condition %in% c("Initial", "5C")))
  df$Batch <- as.character(trimws(df$Batch))
  return(df)
}  

# --------- Batch group builder ----------
build_group_keys <- function(df, pack_types, strengths, conditions) {
  keys <- expand.grid(Packaging = pack_types, Condition = conditions, Strength = strengths, stringsAsFactors = FALSE)
  keys <- rbind(keys, data.frame(Packaging = rep(pack_types, each = length(conditions)), Condition = rep(conditions, times = length(pack_types)), Strength = "ALL", stringsAsFactors = FALSE))
  keys$key <- paste(keys$Packaging, keys$Condition, keys$Strength, sep = "|")
  keys
}

fit_bayesian_weibull_hierarchical <- function(df_sub) {
  
  
  # Estimate prior values
  mu <- mean(df_sub$Dissolution, na.rm = TRUE)
  sigma <- sd(df_sub$Dissolution, na.rm = TRUE)
  batch_sd <- sd(tapply(df_sub$Dissolution, df_sub$Batch, mean))
  
  priors <- c(
    set_prior(paste0("normal(", round(mu, 4), ", ", round(sigma, 4), ")"), class = "Intercept"),
    set_prior("normal(0, 1)", class = "b", coef = "Time"),         # Prior for overall time effect
    set_prior("student_t(3, 0, 1)", class = "sd", group = "Batch"), # Prior for batch intercepts
    set_prior("normal(0, 0.5)", class = "sd", group = "Batch", coef = "Time"), # Strong prior for batch time slopes
    set_prior("lognormal(0,1)", class = "shape")                   # Shape param for Weibull
  )
  
  fit <- brm(
    Dissolution ~ 1 + Time + (Time | Batch),      # Hierarchical model: random intercept & slope per batch
    data = df_sub,
    family = weibull(),
    prior = priors,
    chains = 4, iter = 2400, warmup = 500, cores = 5, seed = 123, 
    control = list(adapt_delta = 0.99)
  )
  return(fit)
}


calculate_u711_stage_failure_rates <- function(
    df_sub,
    Q_vec = c(85, 80, 75),
    stage_n = c(6, 12, 24)
) {
  # Unique identifiers
  unique_batches <- unique(df_sub$Batch)
  packaging <- unique(df_sub$Packaging)
  condition <- unique(df_sub$Condition)
  unique_time <- sort(unique(df_sub$Time))
  
  results_list <- list()
  
  for(Q in Q_vec) {
    for(tp in unique_time) {
      batch_eval <- data.frame(
        Batch          = unique_batches,
        Stage1_Fail    = NA,
        Stage2_Fail    = NA,
        Stage3_Fail    = NA,
        Overall_Fail   = NA
      )
      for(i in seq_along(unique_batches)) {
        dat <- df_sub %>%
          filter(Batch == unique_batches[i], Time == tp)
        
        # Stage 1: Vessels 1-6
        stage1_units <- dat$Dissolution[dat$Vessel %in% 1:stage_n[1]]
        if(length(stage1_units) == stage_n[1]) {
          stage1_fail <- any(stage1_units < Q + 5)
        } else {
          stage1_fail <- NA
        }
        
        # Stage 2: Vessels 1-12
        stage2_units <- dat$Dissolution[dat$Vessel %in% 1:stage_n[2]]
        if(!is.na(stage1_fail) && !stage1_fail && length(stage2_units) == stage_n[2]) {
          stage2_fail <- (mean(stage2_units) < Q) || any(stage2_units < Q - 15)
        } else {
          stage2_fail <- NA
        }
        
        # Stage 3: Vessels 1-24
        stage3_units <- dat$Dissolution[dat$Vessel %in% 1:stage_n[3]]
        if(!is.na(stage2_fail) && !stage1_fail && !stage2_fail && length(stage3_units) == stage_n[3]) {
          n_below_15 <- sum(stage3_units < (Q - 15))
          stage3_fail <- (mean(stage3_units) < Q) ||
            (n_below_15 > 2) ||
            any(stage3_units < Q - 25)
        } else {
          stage3_fail <- NA
        }
        
        if(!is.na(stage1_fail) && stage1_fail) {
          overall_fail <- TRUE
        } else if(!is.na(stage2_fail) && stage2_fail) {
          overall_fail <- TRUE
        } else if(!is.na(stage3_fail) && stage3_fail) {
          overall_fail <- TRUE
        } else if(!is.na(stage1_fail) || !is.na(stage2_fail) || !is.na(stage3_fail)) {
          overall_fail <- FALSE
        } else {
          overall_fail <- NA
        }
        
        batch_eval[i, 2:5] <- list(stage1_fail, stage2_fail, stage3_fail, overall_fail)
      }
      
      
      # Summary results per timepoint/Q
      n_batches <- nrow(batch_eval)
      n_stage1_eval <- sum(!is.na(batch_eval$Stage1_Fail))
      n_stage2_eval <- sum(!is.na(batch_eval$Stage2_Fail))
      n_stage3_eval <- sum(!is.na(batch_eval$Stage3_Fail))
      n_overall_eval <- sum(!is.na(batch_eval$Overall_Fail))
      
      n_stage1_fail <- sum(batch_eval$Stage1_Fail == TRUE, na.rm=TRUE)
      n_stage2_fail <- sum(batch_eval$Stage2_Fail == TRUE, na.rm=TRUE)
      n_stage3_fail <- sum(batch_eval$Stage3_Fail == TRUE, na.rm=TRUE)
      n_overall_fail <- sum(batch_eval$Overall_Fail == TRUE, na.rm=TRUE)
      
      results_list[[length(results_list) + 1]] <- data.frame(
        Packaging       = packaging,
        Condition       = condition,
        Time            = tp,
        Q               = Q,
        Type            = "Actual",
        N_Batches       = n_batches,
        N_Stage1_Eval   = n_stage1_eval,
        N_Stage1_Fail   = n_stage1_fail,
        Rate_Stage1_Fail= ifelse(n_stage1_eval > 0, round(n_stage1_fail / n_stage1_eval, 4)*100, NA),
        N_Stage2_Eval   = n_stage2_eval,
        N_Stage2_Fail   = n_stage2_fail,
        Rate_Stage2_Fail= ifelse(n_stage2_eval > 0, round(n_stage2_fail / n_stage2_eval, 4)*100, NA),
        N_Stage3_Eval   = n_stage3_eval,
        N_Stage3_Fail   = n_stage3_fail,
        Rate_Stage3_Fail= ifelse(n_stage3_eval > 0, round(n_stage3_fail / n_stage3_eval, 4)*100, NA),
        N_Overall_Eval  = n_overall_eval,
        N_Overall_Fail  = n_overall_fail,
        Rate_Overall_Fail= ifelse(n_overall_eval > 0, round(n_overall_fail / n_overall_eval, 4)*100, NA)
      )
    }
  }
  do.call(rbind, results_list)
}


simulate_batch_dissolution_bayes <- function(mod_bayes, batch, target_time, N_sim = 7600, N_units = 24) {
  if (is.null(mod_bayes)) return(NULL)
  newdata <- data.frame(Batch = rep(batch, N_units), Time = rep(target_time, N_units))
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata, draws = N_sim, allow_new_levels = T)
  pred_mean <- mean(pred_matrix)
  pred_sd <- sd(as.vector(pred_matrix))
  return(list(sim_matrix = pred_matrix, pred_mean = pred_mean, pred_sd = pred_sd))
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
    Stage1_Fail_uncond      = round(prob_stage1_uncond, 6),
    Stage2_Fail_uncond      = round(prob_stage2_uncond, 6),
    Stage3_Fail_uncond         = round(prob_stage3_uncond, 6),
    S2_Fail_cond_S1        = round(prob_stage2_cond, 6),
    S3_Fail_cond_S2            = round(prob_stage3_cond, 6)
  ))
}


# ----------- Fit Bayesian Models For All Groups ----------
prep_model_lookup <- function(df, keys, rates_folder) {
  model_lookup <- list()
  batch_lookup <- list()
  for (i in seq_len(nrow(keys))) {
    packaging <- keys$Packaging[i]
    condition <- keys$Condition[i]
    strength  <- keys$Strength[i]
    df_sub <- df %>% filter(Packaging == packaging, Condition == condition)
    df_sub <- if (strength == "ALL") df_sub else df_sub %>% filter(Strength == strength)
    if (nrow(df_sub) > 0) {
      fit_bayes <- fit_bayesian_weibull_hierarchical(df_sub)
      key <- keys$key[i]
      model_lookup[[key]] <- list(
        mod_bayes_weibull = fit_bayes,
        df_used = df_sub
      )
      batch_lookup[[key]] <- unique(df_sub$Batch)
    }
  }
  list(models = model_lookup, batches = batch_lookup)
}

run_sim_analysis <- function(
    df_sub,
    packaging,
    condition,
    strength,
    target_time,
    rates_folder,
    sim_folder,
    mod_results # Only Bayesian model!
) {
  cat("\n--- Running Bayesian analysis for:",
      "\n  Packaging =", packaging,
      "\n  Condition =", condition,
      "\n  Strength  =", strength,
      "\n  Time      =", target_time, "\n")
  mod_bayes   <- mod_results$mod_bayes_weibull
  batch_ids   <- unique(df_sub$Batch)
  N_sim       <- 7600
  N_units     <- 24
  Q_vec       <- c(85, 80, 75)
  seed_val    <- 123
  set.seed(seed_val)
  
  # Fit summary, trace plot
  bayesian_outfile_base <- paste0(packaging, "_", condition, "_", strength, "_bayesian_weibull")
  bayes_summary <- summary(mod_bayes)
  capture.output(bayes_summary, file = file.path(rates_folder, paste0(bayesian_outfile_base, "_summary.txt")))
  #mcmc_trace_plot <- bayesplot::mcmc_trace(as.array(mod_bayes), regex_pars = c("b_", "sd_"))
  #ggplot2::ggsave(file.path(rates_folder, paste0(bayesian_outfile_base, "_trace.png")), mcmc_trace_plot, width = 9, height = 5, dpi = 200)
  
  # ---------------- BATCH-SPECIFIC SIMULATIONS ----------------
  all_sim_bayes <- list()
  batch_rates_bayes <- list()
  if (!is.null(mod_bayes)) {
    for (batch in batch_ids) {
      sim_out <- simulate_batch_dissolution_bayes(mod_bayes, batch, target_time, N_sim, N_units)
      if (is.null(sim_out)) next
      sim_matrix <- sim_out$sim_matrix; pred_mean <- sim_out$pred_mean
      sim_df <- data.frame(Simulated_Dissolution = as.vector(sim_matrix), Batch = batch)
      all_sim_bayes[[batch]] <- sim_df
      for (Q in Q_vec) {
        stage_probs <- calculate_stage_probabilities(sim_matrix, Q)
        batch_rates_bayes[[length(batch_rates_bayes) + 1]] <- data.frame(
          Model = "Bayesian",
          Batch = batch, Q = Q,
          Stage1_Fail_uncond = stage_probs[[1]],
          Stage2_Fail_uncond = stage_probs[[2]],
          Stage3_Fail_uncond     = stage_probs[[3]],
          S2_Fail_cond_s1   = stage_probs[[4]],
          S3_Fail_cond_S2       = stage_probs[[5]],
          Predicted_Mean_Dissolution = round(pred_mean, 6)
        )
      }
    }
    all_sim_bayes_df <- do.call(rbind, all_sim_bayes)
    batch_rates_bayes_df <- do.call(rbind, batch_rates_bayes)
    #write.csv(batch_rates_bayes_df, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_batch_rates_bayes.csv")), row.names = FALSE)
  } else {
    all_sim_bayes_df <- NULL
    batch_rates_bayes_df <- NULL
  }
  
  # ---------------- GENERAL PROCESS RISK ("NEW BATCH") ----------------
  general_risk_list <- list()
  for (Q in Q_vec) {
    # Important: Simulate as a truly new batch.
    sim_newbatch_out <- simulate_batch_dissolution_bayes(mod_bayes, batch = "newbatch", target_time, N_sim, N_units)
    sim_matrix_new <- sim_newbatch_out$sim_matrix
    general_stage_probs <- calculate_stage_probabilities(sim_matrix_new, Q)
    general_risk_list[[length(general_risk_list) + 1]] <- data.frame(
      Model = "Bayesian",
      Q = Q,
      
      Stage1_Fail_uncond_gen = general_stage_probs[[1]],
      Stage2_Fail_uncond_gen = general_stage_probs[[2]],
      Stage3_Fail_uncond_gen = general_stage_probs[[3]],
      Stage2_Fail_Cond_S1_gen = general_stage_probs[[4]],
      Stage3_Fail_Cond_S2_gen =general_stage_probs[[5]],
      Predicted_Mean_Dissolution_general = round(sim_newbatch_out$pred_mean, 6),
      Packaging = packaging, Condition = condition, Strength = strength, Time = target_time, Type = "General"
    )
  }
  general_risk_df <- do.call(rbind, general_risk_list)
  
  # ---------------- BATCH RISK SUMMARY (min/max/mean/sd) ----------------
  summary_stats_list <- list()
  for (Q in Q_vec) {
    batch_df_Q <- batch_rates_bayes_df[batch_rates_bayes_df$Q == Q, ]
    # Protect against empty batch_df_Q
    if (nrow(batch_df_Q) == 0) next
    summary_stats_list[[length(summary_stats_list) + 1]] <- data.frame(
      Model = "Bayesian",
      Q = Q,
      Stage1_Fail_uncond_min_batch = min(batch_df_Q$Stage1_Fail_uncond, na.rm = TRUE),
      Stage1_Fail_uncond_Max_batch = max(batch_df_Q$Stage1_Fail_uncond, na.rm = TRUE),
      Stage1_Fail_uncond_Mean_batch = mean(batch_df_Q$Stage1_Fail_uncond, na.rm = TRUE),
      Stage1_Fail_uncond_SD_batch = sd(batch_df_Q$Stage1_Fail_uncond, na.rm = TRUE),
      
      Stage2_Fail_uncond_Min_batch = min(batch_df_Q$Stage2_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_Max_batch = max(batch_df_Q$Stage2_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_Mean_batch = mean(batch_df_Q$Stage2_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_SD_batch = sd(batch_df_Q$Stage2_Fail_uncond, na.rm = TRUE),
      
      Stage3_Fail_uncond_Min_batch = min(batch_df_Q$Stage3_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_Max_batch = max(batch_df_Q$Stage3_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_Mean_batch = mean(batch_df_Q$Stage3_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_SD_batch = sd(batch_df_Q$Stage3_Fail_uncond, na.rm = TRUE),
      
      Packaging = packaging, Condition = condition, Strength = strength, Time = target_time, Type = "Batch"
    )
  }
  summary_stats_df <- do.call(rbind, summary_stats_list)
  
  # ---------------- COMBINED REPORT for general and batch specific risk (by Q) ----------------
  combined_report <- general_risk_df %>%
    left_join(summary_stats_df, by = c("Model", "Q", "Packaging", "Condition", "Strength", "Time"))
  
  #write.csv(combined_report,
  #          file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_combined_report.csv")),
  #          row.names = FALSE)
  
  # ----------------- Actual Stage Failure Rate (NEW FUNCTION) -------------------
  actual_fail_rates <- calculate_u711_stage_failure_rates(
    df_sub = df_sub,
    Q_vec = Q_vec,
    stage_n = c(6, 12, 24)
  )
  
 comp_summary <- combined_report %>% 
   left_join(actual_fail_rates,
             by = c("Packaging", "Condition", "Time", "Q"))
 
 # specify the column ordering explicitly
 ordered_cols <- c(
   "Model", "Q",
   # Stage 1
   "Stage1_Fail_uncond_gen", "Stage1_Fail_uncond_min_batch", "Stage1_Fail_uncond_Max_batch", "Rate_Stage1_Fail",
   # Stage 2
   "Stage2_Fail_uncond_gen", "Stage2_Fail_uncond_Min_batch", "Stage2_Fail_uncond_Max_batch", "Rate_Stage2_Fail",
   # Stage 3
   "Stage3_Fail_uncond_gen", "Stage3_Fail_uncond_Min_batch", "Stage3_Fail_uncond_Max_batch", "Rate_Stage3_Fail",
   # Conditional columns
   "Stage2_Fail_Cond_S1_gen", "Stage3_Fail_Cond_S2_gen"
 )
 
 
 # get any remaining columns not specified above
 other_cols <- setdiff(names(comp_summary), ordered_cols)
 
 # create the final column order vector
 final_col_order <- c(ordered_cols, other_cols)
 
 # reorder the dataframe
 comp_summary <- comp_summary[, final_col_order]
 
 comp_summary <- comp_summary %>%
   rename(
     # Stage 1
     Stage1_Fail = Stage1_Fail_uncond_gen,
     Stage1_Fail_Min = Stage1_Fail_uncond_min_batch,
     Stage1_Fail_Max = Stage1_Fail_uncond_Max_batch,
     Stage1_Fail_Actual = Rate_Stage1_Fail,
     # Stage 2
     Stage2_Fail = Stage2_Fail_uncond_gen,
     Stage2_Fail_Min = Stage2_Fail_uncond_Min_batch,
     Stage2_Fail_Max = Stage2_Fail_uncond_Max_batch,
     Stage2_Fail_Actual = Rate_Stage2_Fail,
     # Stage 3
     Stage3_Fail = Stage3_Fail_uncond_gen,
     Stage3_Fail_Min = Stage3_Fail_uncond_Min_batch,
     Stage3_Fail_Max = Stage3_Fail_uncond_Max_batch,
     Stage3_Fail_Actual = Rate_Stage3_Fail,
     # Conditional columns
     Stage2_Fail_Cond_S1 = Stage2_Fail_Cond_S1_gen,
     Stage3_Fail_Cond_S2 = Stage3_Fail_Cond_S2_gen
   )
 
  # Save comparison for review
  write.csv(
    comp_summary,
    file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_fail_comp.csv")),
    row.names = FALSE
  )
  
  ### now comp summary with conditional formatted: 
  stage_main <- c("Stage1_Fail", "Stage2_Fail", "Stage3_Fail")
  cond_cols  <- names(comp_summary)[str_detect(names(comp_summary), "^Stage[0-9]+_Fail_Cond")]
  other_cols <- setdiff(names(comp_summary), c(stage_main, cond_cols))
  
  process_row <- function(row) {
    row <- as.list(row)
    
    # Unconditional: all values as original, add Result_Type
    uncond_row <- row
    uncond_row[["Result_Type"]] <- "Unconditional"
    uncond_row <- uncond_row[setdiff(names(uncond_row), cond_cols)] # drop cond cols
    
    # Conditional: StageX_Fail uses conditional value if exists, else NA; all other columns (besides Result_Type) are NA.
    cond_row <- as.list(rep(NA, length(uncond_row)))
    names(cond_row) <- names(uncond_row)
    cond_row[["Result_Type"]] <- "Conditional"
    
    for (stage_col in stage_main) {
      stage_num <- str_extract(stage_col, "^Stage[0-9]+")
      cond_col <- cond_cols[str_detect(cond_cols, paste0("^", stage_num, "_Fail_Cond"))]
      if (length(cond_col) == 1) {
        val <- row[[cond_col]]
        cond_row[[stage_col]] <- ifelse(!is.na(val), val, NA)
      } else {
        cond_row[[stage_col]] <- NA
      }
    }
    
    bind_rows(as.data.frame(uncond_row), as.data.frame(cond_row))
  }
  
  comp_summary_conditional <- map_dfr(1:nrow(comp_summary), ~process_row(comp_summary[., ]))
  
  comp_summary_conditional <- comp_summary_conditional %>% select(Result_Type, everything())
  
  # Save comparison for review
  write.csv(
    comp_summary_conditional,
    file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_fail_comp_cond.csv")),
    row.names = FALSE
  )
  
  ### ------------ Plotting unchanged ------------
  plot_sample_jitter <- function(sample_df, packaging, condition, strength, target_time, Q_vec, save_path, model_label) {
    p1 <- ggplot(sample_df, aes(x = factor(1), y = Simulated_Dissolution)) +
      geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +      
      annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec),
               hjust = 0, color = c("#0072B2", "#E69F00", "#56B4E9"),
               family = "Segoe UI", size = 2.5) +
      labs(
        x = "Simulated Samples",
        y = "Dissolution (%)",
        title = paste0(
          "Simulated Dissolution (", model_label, ")\nPackaging: ", packaging, 
          " | Condition: ", condition, " | Strength: ", strength, " | Time=", target_time
        )
      ) +
      theme_bw(base_size = 7, base_family = "Segoe UI") +
      theme(axis.text.x = element_blank(), panel.grid.major.x = element_blank())
    ggsave(filename = save_path, plot = p1, width = 1800, height = 900, dpi = 300, units = "px")
  }
  
  plot_batch_violin <- function(sample_df, Q_vec, packaging, condition, strength, target_time, save_path, model_label) {
    p2 <- ggplot(sample_df, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
      annotate("text", x = 1, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
               color = c("#0072B2", "#E69F00", "#56B4E9"), size = 2.5,
               hjust = 0, vjust = -0.3, family = "Segoe UI") +
      labs(
        x = "Batch",
        y = "Dissolution (%)",
        title = paste0(
          "Simulated Dissolution per Batch (", model_label, ")\nQ Thresholds Shown\nPackaging: ", packaging,
          " | Condition: ", condition, " | Strength: ", strength, " | Time=", target_time
        )
      ) +
      theme_bw(base_size = 7, base_family = "Segoe UI") +
      theme(panel.grid.major.x = element_blank())
    ggsave(filename = save_path, plot = p2, width = 1800, height = 900, dpi = 300, units = "px")
  }
  
  plot_actual_vs_simulated <- function(sample_df, actual_df, Q_vec, packaging, condition, strength, target_time, save_path, model_label) {
    strength_labels <- actual_df %>% group_by(Batch) %>% summarize(Strength = unique(Strength)[1])
    batch_order <- actual_df %>% group_by(Batch) %>% summarize(Strength = unique(Strength)[1]) %>%
      arrange(Strength, Batch) %>% pull(Batch)
    sample_df$Batch <- factor(sample_df$Batch, levels = batch_order)
    actual_df$Batch <- factor(actual_df$Batch, levels = batch_order)
    colors <- c("#0072B2", "#E69F00", "#56B4E9")
    p3 <- ggplot(sample_df, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_jitter(data = actual_df,
                  aes(x = Batch, y = Dissolution), width = 0.07, alpha = 1, size = 1.5, color = "#D55E00", show.legend = FALSE) +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors) +
      annotate("text", x = 0.5, y = Q_vec, label = paste0("Q=", Q_vec, "%"), color = colors, size = 2.5,
               hjust = 0, vjust = -0.3, family = "Segoe UI") +
      scale_x_discrete(labels = function(x) {
        lbl <- strength_labels$Strength[match(x, strength_labels$Batch)]
        paste0(x, "\n(", lbl, ")")
      }) +
      labs(
        x = "Batch (Strength)",
        y = "Dissolution (%)",
        title = paste0(
          "Actual vs Simulated Dissolution by Batch (", model_label, ")\nPackaging: ", packaging,
          " | Condition: ", condition, " | Strength: ", strength, " | Time=", target_time
        )
      ) +
      theme_bw(base_size = 7, base_family = "Segoe UI") +
      theme(panel.grid.major.x = element_blank())
    ggsave(filename = save_path, plot = p3, width = 1800, height = 900, dpi = 300, units = "px")
  }
  
  # ----- Plots -----
  plot_prefix <- paste(packaging, condition, strength, paste0("Time", target_time), sep = "_")
  plot_prefix <- gsub("[^A-Za-z0-9_]", "", plot_prefix)
  if (!is.null(all_sim_bayes_df) && nrow(all_sim_bayes_df) > 0) {
    plot_sample_jitter(
      all_sim_bayes_df %>% dplyr::sample_n(min(100000, nrow(all_sim_bayes_df))),
      packaging, condition, strength, target_time, Q_vec,
      file.path(sim_folder, paste0(plot_prefix, "_SampleDist_bayes.png")), 
      model_label = "Bayesian: Hierarchical Weibull (brms)"
    )
    plot_batch_violin(
      all_sim_bayes_df %>% dplyr::group_by(Batch) %>% dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE),
      Q_vec, packaging, condition, strength, target_time,
      file.path(sim_folder, paste0(plot_prefix, "_BatchViolin_bayes.png")), 
      model_label = "Bayesian: Hierarchical Weibull (brms)"
    )
  }
  df_input_time <- df_sub %>% dplyr::filter(Time == target_time)
  if (nrow(df_input_time) > 0 && !is.null(all_sim_bayes_df) && nrow(all_sim_bayes_df) > 0) {
    plot_actual_vs_simulated(
      all_sim_bayes_df %>% dplyr::group_by(Batch) %>% dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE),
      df_input_time, Q_vec, packaging, condition, strength, target_time,
      file.path(sim_folder, paste0(plot_prefix, "_BatchVsActual_bayes.png")),
      model_label = "Bayesian: Hierarchical Weibull (brms)"
    )
  }
  
  # ----------- RETURN ---------------------
  return(list(
    batch_rates = batch_rates_bayes_df,
    general_risk = general_risk_df,
    batch_specific_stats = summary_stats_df,
    combined_report = combined_report,
    simulated_bayes = all_sim_bayes_df,
    actual_fail_rates = actual_fail_rates,   # <--- now using new function!
    comparison = comp_summary, 
    comparison_cond = comp_summary_conditional# <--- side-by-side output
  ))
}


# ----------- Efficient Simulation Routine -----------
run_all_simulations <- function(model_lookup, batch_lookup, time_targets, rates_folder, sim_folder, seed_val = 123) {
  results <- list()
  overall_results_list <- list()
  simulated_runs_list <- list()
  set.seed(seed_val)
  combos <- expand.grid(key = names(model_lookup), time = time_targets, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(combos))) {
    key   <- combos$key[i]
    tpt   <- combos$time[i]
    fit   <- model_lookup[[key]]
    df_sub <- fit$df_used
    batch_ids <- batch_lookup[[key]]
    splits <- strsplit(key, "|", fixed=TRUE)[[1]]
    packaging <- splits[1]; condition <- splits[2]; strength <- splits[3]
    rates_folder_tp <- file.path(rates_folder, paste0("Time", tpt))
    sim_folder_tp   <- file.path(sim_folder, paste0("Time", tpt))
    if (!dir.exists(rates_folder_tp)) dir.create(rates_folder_tp, recursive = TRUE)
    if (!dir.exists(sim_folder_tp)) dir.create(sim_folder_tp, recursive = TRUE)
    
    out <- run_sim_analysis(
      df_sub = df_sub,
      packaging = packaging,
      condition = condition,
      strength = strength,
      target_time = tpt,
      rates_folder = rates_folder_tp,
      sim_folder = sim_folder_tp,
      mod_results = fit # Only Bayesian model!
    )
    results[[paste0(key, "_Time", tpt)]] <- out
    overall_results_list[[length(overall_results_list) + 1]] <- if (!is.null(out$overall_rates_bayes)) out$overall_rates_bayes
    if (!is.null(out$simulated_bayes) && nrow(out$simulated_bayes) > 0) {
      simulated_runs_list[[length(simulated_runs_list) + 1]] <- out$simulated_bayes
    }
  }
  all_overall_probs_df <- do.call(rbind, overall_results_list)
  write.csv(all_overall_probs_df, "all_overall_probability_rates_SO_19_25.csv", row.names = FALSE)
  list(results = results, overall = all_overall_probs_df, simulated_runs = simulated_runs_list)
}

# ------------ Inputs -------------
needed_cols <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
df <- load_and_prepare_data("/mnt/Bottle_&amp;_Blister_Dissolution_SO (2).xlsx", needed_cols)
strengths    <- c("ALL")
pack_types   <- unique(df$Packaging)

# ------------ Efficient Orchestration ------------
keys_40C <- build_group_keys(df, pack_types, strengths, conditions = c("40C75RH"))
keys_25C <- build_group_keys(df, pack_types, strengths, conditions = c("25C60RH"))

keys_30C <- build_group_keys(df, pack_types, strengths, conditions = c("30C75RH"))

keys_40C = keys_40C[1:2,]
keys_25C = keys_25C[1:2,]
keys_30C = keys_30C[1:2,]


# lookup_40 <- prep_model_lookup(df, keys_40C, rates_folder = "rates")
lookup_25 <- prep_model_lookup(df, keys_25C, rates_folder = "rates")
lookup_30 <- prep_model_lookup(df, keys_30C, rates_folder = "rates")

### 25c ####

main_outputs_25 <- run_all_simulations(
  model_lookup   = lookup_25$models,
  batch_lookup   = lookup_25$batches,
  time_targets   = c(6, 18, 24, 27),
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123
)

### 30c ####

main_outputs_30 <- run_all_simulations(
  model_lookup   = lookup_30$models,
  batch_lookup   = lookup_30$batches,
  time_targets   = c(6, 18, 24, 27),
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123
)

### 40c ####

main_outputs_40 <- run_all_simulations(
  model_lookup   = lookup_40$models,
  batch_lookup   = lookup_40$batches,
  time_targets   = c(3, 6),
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123
)





### FUNCTION TO COMBINE ALL RESULTS TOGETHER FOR A SPECIFIC CONDITION:


combine_and_save_comparison_cond <- function(
    results_list,
    rates_folder,
    filename = "comparison_cond_results_all.xlsx"
) {
  comparison_cond_list <- lapply(names(results_list), function(name) {
    tab <- results_list[[name]]$comparison_cond
    if (!is.null(tab)) {
      tab$key_time <- name
      tab
    } else {
      NULL
    }
  })
  combined_comparison_cond <- bind_rows(comparison_cond_list)
  
  combined_comparison_cond <- combined_comparison_cond %>%
    separate(key_time, into = c("Packaging", "Condition", "StrengthTime"), sep = "\\|") %>%
    separate(StrengthTime, into = c("Strength", "Time"), sep = "_Time") %>%
    mutate(Time = as.numeric(Time))
  
  # Reorder columns: Packaging, Condition, Strength, Time first
  col_order <- c("Packaging", "Condition", "Strength", "Time")
  other_cols <- setdiff(names(combined_comparison_cond), col_order)
  combined_comparison_cond <- combined_comparison_cond[, c(col_order, other_cols)]
  
  wb <- createWorkbook()
  addWorksheet(wb, "Combined")
  writeData(wb, "Combined", combined_comparison_cond)
  
  for (nm in names(results_list)) {
    df <- results_list[[nm]]$comparison_cond
    if (!is.null(df)) {
      addWorksheet(wb, nm)
      writeData(wb, nm, df)
    }
  }
  output_xlsx_path <- file.path(rates_folder, filename)
  saveWorkbook(wb, output_xlsx_path, overwrite = TRUE)
  return(combined_comparison_cond)
}





combined_df_25C <- combine_and_save_comparison_cond(
  results_list      = main_outputs_25$results,
  rates_folder      = "rates", 
  filename = "25C60RH_Final_Results.xlsx"
)

combined_df_30C <- combine_and_save_comparison_cond(
  results_list      = main_outputs_30$results,
  rates_folder      = "rates", 
  filename = "30C65RH_Final_Results.xlsx"
)


combined_df_40C <- combine_and_save_comparison_cond(
  results_list      = main_outputs_40$results,
  rates_folder      = "rates", 
  filename = "40C75RH_Final_Results.xlsx"
)


####### HOW DOES IT DO VS THE PPQ DATA #########################################
### Now I want to compare the general, and 
### batch specific risks of stage failures, with the stage 
### failures we observed in the PPQ ####

############ lOAD PPQ Data #####################################################
holdout_data <- readxl::read_excel("/mnt/New_Mezi/PPQ_and_LTSS_Combined.xlsx") %>%
  dplyr::filter(Packaging == "Bottle", Condition == "40C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Dissolution),
    Strength = "ALL"
  )
# Add Vessel column:
holdout_data <- holdout_data %>%
  group_by(Batch, Strength, Condition, Time, Packaging, Group) %>%
  mutate(Vessel = row_number()) %>%
  ungroup()

