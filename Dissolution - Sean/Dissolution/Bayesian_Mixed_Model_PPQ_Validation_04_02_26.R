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


simulate_batch_dissolution_bayes <- function(mod_bayes, batch, target_time, N_sim = 7600, N_units = 24) {
  if (is.null(mod_bayes)) return(NULL)
  newdata <- data.frame(Batch = rep(batch, N_units), Time = rep(target_time, N_units))
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata, draws = N_sim)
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
    Probability_of_Progressing_to_Stage2_Unconditional      = round(prob_stage1_uncond, 6),
    Probability_of_Progressing_to_Stage3_Unconditional      = round(prob_stage2_uncond, 6),
    Probability_of_Final_Progression_Unconditional          = round(prob_stage3_uncond, 6),
    Probability_of_Progressing_to_Stage3_Conditional        = round(prob_stage2_cond, 6),
    Probability_of_Final_Progression_Conditional            = round(prob_stage3_cond, 6)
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
  mcmc_trace_plot <- bayesplot::mcmc_trace(as.array(mod_bayes), regex_pars = c("b_", "sd_"))
  ggplot2::ggsave(file.path(rates_folder, paste0(bayesian_outfile_base, "_trace.png")), mcmc_trace_plot, width = 9, height = 5, dpi = 200)
  
  # Simulate Bayesian Model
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
          Probability_of_Progressing_to_Stage2_Unconditional = stage_probs[[1]],
          Probability_of_Progressing_to_Stage3_Unconditional = stage_probs[[2]],
          Probability_of_Final_Progression_Unconditional     = stage_probs[[3]],
          Probability_of_Progressing_to_Stage3_Conditional   = stage_probs[[4]],
          Probability_of_Final_Progression_Conditional       = stage_probs[[5]],
          Predicted_Mean_Dissolution = round(pred_mean, 6)
        )
      }
    }
    all_sim_bayes_df <- do.call(rbind, all_sim_bayes)
    batch_rates_bayes_df <- do.call(rbind, batch_rates_bayes)
    write.csv(batch_rates_bayes_df, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_batch_rates_bayes.csv")), row.names = FALSE)
    overall_bayes <- data.frame()
    for (Q in Q_vec) {
      # Filter batch_rates data for the current Q
      batch_df_Q <- batch_rates_bayes_df[batch_rates_bayes_df$Q == Q, ]
      
      # Calculate the mean batch-level failure rates for each relevant metric
      overall_bayes <- rbind(overall_bayes, data.frame(
        Model = "Bayesian",
        Q = Q,
        Probability_of_Progressing_to_Stage2_Unconditional = mean(batch_df_Q$Probability_of_Progressing_to_Stage2_Unconditional, na.rm = TRUE),
        Probability_of_Progressing_to_Stage3_Unconditional = mean(batch_df_Q$Probability_of_Progressing_to_Stage3_Unconditional, na.rm = TRUE),
        Probability_of_Final_Progression_Unconditional     = mean(batch_df_Q$Probability_of_Final_Progression_Unconditional, na.rm = TRUE),
        Probability_of_Progressing_to_Stage3_Conditional   = mean(batch_df_Q$Probability_of_Progressing_to_Stage3_Conditional, na.rm = TRUE),
        Probability_of_Final_Progression_Conditional       = mean(batch_df_Q$Probability_of_Final_Progression_Conditional, na.rm = TRUE),
        Packaging = packaging, Condition = condition, Strength = strength, Time = target_time
      ))
    }
    write.csv(overall_bayes, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_overall_rates_bayes.csv")), row.names = FALSE)
  } else {
    all_sim_bayes_df <- NULL
    batch_rates_bayes_df <- NULL
    overall_bayes <- NULL
  }
  
  
  
  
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
  
  #' Create batch violin plot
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
  
  
  #' Overlay actual values on simulated batch violin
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

  
  ### ----- Plots -----
  plot_prefix <- paste(packaging, condition, strength, paste0("Time", target_time), sep = "_")
  plot_prefix <- gsub("[^A-Za-z0-9_]", "", plot_prefix)
  # Bayesian model plots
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
  # Actual vs simulated plots (Bayesian)
  df_input_time <- df_sub %>% dplyr::filter(Time == target_time)
  if (nrow(df_input_time) > 0 && !is.null(all_sim_bayes_df) && nrow(all_sim_bayes_df) > 0) {
    plot_actual_vs_simulated(
      all_sim_bayes_df %>% dplyr::group_by(Batch) %>% dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE),
      df_input_time, Q_vec, packaging, condition, strength, target_time,
      file.path(sim_folder, paste0(plot_prefix, "_BatchVsActual_bayes.png")),
      model_label = "Bayesian: Hierarchical Weibull (brms)"
    )
  }
  
  # Return everything
  return(list(
    batch_rates_bayes = batch_rates_bayes_df,
    overall_rates_bayes = overall_bayes,
    simulated_bayes = all_sim_bayes_df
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
#keys_25C <- build_group_keys(df, pack_types, strengths, conditions = c("25C60RH"))
#keys_30C <- build_group_keys(df, pack_types, strengths, conditions = c("30C75RH"))

keys_40C = keys_40C[1,]

#keys_25C = keys_25C[1:2,]
#keys_30C = keys_30C[1:2,]
#keys_40C = keys_40C[1:2,]

lookup_40 <- prep_model_lookup(df, keys_40C, rates_folder = "rates")
#lookup_25 <- prep_model_lookup(df, keys_25C, rates_folder = "rates")
#lookup_30 <- prep_model_lookup(df, keys_30C, rates_folder = "rates")


### 25c ####
main_outputs_25 <- run_all_simulations(
  model_lookup   = lookup_25$models,
  batch_lookup   = lookup_25$batches,
  time_targets   = c(18, 24, 27),
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123
)

### 30c ####

main_outputs_30 <- run_all_simulations(
  model_lookup   = lookup_30$models,
  batch_lookup   = lookup_30$batches,
  time_targets   = c(18, 24, 27),
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123
)

### 40c ####

main_outputs_40 <- run_all_simulations(
  model_lookup   = lookup_40$models,
  batch_lookup   = lookup_40$batches,
  time_targets   = c(1, 6),
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123
)




##### Validation with PPQ data #################################################
# here i want to load in the PPQ data, BOTTLE/40C, apply the model to this data
# see first how accurate the mu prediction is, and then how realistic the simulated
# failure rate is. 

# load in holdout 
combined = read_excel("/mnt/New_Mezi/PPQ_and_LTSS_Combined.xlsx")

holdout_data <- subset(combined, Packaging == "Bottle" & Condition == "40C75RH" & Group == 'PPQ')
holdout_data$Time <- as.numeric(holdout_data$Time)
holdout_data$Dissolution <- as.numeric(holdout_data$Dissolution)

# For observed values (single batch, one timepoint)
usp_711_actual_stages <- function(obs_vec, Q) {
  n <- length(obs_vec)
  
  # Stage 1 criteria
  stage1_pass <- (n >= 6) && all(obs_vec[1:6] >= Q + 5)
  
  # Stage 2 candidates (did not pass stage 1, but have >=12 units)
  stage2_eligible <- (n >= 12) && !stage1_pass
  stage2_pass <- FALSE
  if (stage2_eligible) {
    stage2_pass <- (mean(obs_vec[1:12]) >= Q) && all(obs_vec[1:12] >= Q - 15)
  }
  
  # Stage 3 candidates (did not pass 1 or 2, but have >=24 units)
  stage3_eligible <- (n >= 24) && !stage1_pass && (!stage2_pass)
  stage3_pass <- FALSE
  if (stage3_eligible) {
    stage3_pass <- (mean(obs_vec[1:24]) >= Q) &&
      (sum(obs_vec[1:24] < Q - 15) <= 2) &&
      (all(obs_vec[1:24] >= Q - 25))
  }
  
  # Overall outcome (fail if all stages fail)
  batch_fail <- !(stage1_pass | stage2_pass | stage3_pass)
  
  return(list(
    Stage1_Pass = stage1_pass,
    Stage2_Eligible = stage2_eligible,
    Stage2_Pass = stage2_pass,
    Stage3_Eligible = stage3_eligible,
    Stage3_Pass = stage3_pass,
    Batch_Fail = batch_fail
  ))
}

Q_val <- 80 # set as needed or loop over Q_vec like your other code

# Calculate observed failure for each batch/time in holdout
actual_failures <- holdout_data %>%
  group_by(Batch, Packaging, Condition, Strength, Time) %>%
  summarize(
    USP_711_Result = list(usp_711_actual_stages(Dissolution, Q_val)),
    .groups = "drop"
  ) %>%
  unnest_wider(USP_711_Result)

View(actual_failures)

# For each row in actual_failures (i.e., each unique holdout batch/time), generate simulated runs
library(purrr)

# Assuming `mod_bayes` is your fitted brms model object for the group (adapt as needed)
N_sim <- 7600
N_units <- 24

mod_bayes = lookup_40$models$`Bottle|40C75RH|ALL`$mod_bayes_weibull

red_results <- actual_failures %>%
  mutate(
    model_rates = pmap(list(Batch, Time, Packaging, Condition, Strength),
                       function(batch, time, packaging, condition, strength) {
                         newdata <- data.frame(Batch = rep(batch, N_units), Time = rep(time, N_units))
                         sim_matrix <- posterior_predict(mod_bayes, newdata = newdata, draws = N_sim, allow_new_levels = TRUE)
                         # Simulate stagewise outcomes
                         stage_lists <- apply(sim_matrix, 1, function(sim_units) usp_711_actual_stages(sim_units, Q_val))
                         stage_df <- do.call(rbind, lapply(stage_lists, as.data.frame))
                         tibble(
                           Stage1_Pass_rate    = mean(stage_df$Stage1_Pass),
                           Stage2_Eligible_rate = mean(stage_df$Stage2_Eligible),
                           Stage2_Pass_rate    = mean(stage_df$Stage2_Pass),
                           Stage3_Eligible_rate = mean(stage_df$Stage3_Eligible),
                           Stage3_Pass_rate    = mean(stage_df$Stage3_Pass),
                           Batch_Fail_rate     = mean(stage_df$Batch_Fail)
                         )
                       }
    )
  ) %>%
  unnest_wider(model_rates)

View(red_results)


##### 

T0 = red_results %>% filter(Time == 0)
View(T0)


