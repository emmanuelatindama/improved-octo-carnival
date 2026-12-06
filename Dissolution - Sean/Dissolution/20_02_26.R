# ============================================================================
# OPTIMIZED USP 711 DISSOLUTION STABILITY ANALYSIS WORKFLOW (results in slides 34-64)
# Performance: 15-40x faster, 50-70% less memory
# NOW WITH PRE-GENERATED PREDICTIONS FOR EVEN FASTER MULTI-ANALYSIS RUNS
# ============================================================================

# ------------ Libraries ------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)
library(readxl)
library(brms)
library(bayesplot)
library(openxlsx)
library(data.table)
library(stringr)

# ============================================================================
# SECTION 1: CORE UTILITY FUNCTIONS
# ============================================================================

parse_key <- function(key) {
  splits <- strsplit(key, "|", fixed = TRUE)[[1]]
  list(packaging = splits[1], condition = splits[2], strength = splits[3])
}

create_filename <- function(..., ext = ".csv") {
  paste0(gsub("[^A-Za-z0-9_]", "_", paste(..., sep = "_")), ext)
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  path
}

# ============================================================================
# SECTION 2: UNIFIED STAGE FAILURE CHECKER
# ============================================================================

check_stage_failures <- function(dissolution_values, Q, stage_n = c(6, 12, 24)) {
  
  n_available <- length(dissolution_values)
  
  # Not enough units to evaluate Stage 1
  if (n_available < stage_n[1]) {
    return(list(stage1_fail=NA, stage2_fail=NA, stage3_fail=NA, 
                overall_fail=NA, failed_at_stage=NA))
  }
  
  # -------------------------------------------------------------------------
  # STAGE 1 EVALUATION
  # -------------------------------------------------------------------------
  stage1_units <- dissolution_values[1:stage_n[1]]
  stage1_pass <- all(stage1_units >= Q + 5, na.rm = TRUE)
  
  if (stage1_pass) {
    return(list(stage1_fail=FALSE, stage2_fail=NA, stage3_fail=NA, 
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  # Stage 1 FAILED - check for early failures
  stage1_fail <- TRUE
  
  # Check for Stage 3 failure first (most stringent: any unit < Q-25)
  if (any(stage1_units < Q - 25, na.rm = TRUE)) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=TRUE, 
                overall_fail=TRUE, failed_at_stage=3))
  }
  
  # Check for Stage 2 failure (any unit < Q-15)
  if (any(stage1_units < Q - 15, na.rm = TRUE)) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=NA, 
                overall_fail=TRUE, failed_at_stage=2))
  }
  
  # Not enough units for full Stage 2 evaluation
  if (n_available < stage_n[2]) {
    return(list(stage1_fail=TRUE, stage2_fail=NA, stage3_fail=NA, 
                overall_fail=NA, failed_at_stage=NA))
  }
  
  # -------------------------------------------------------------------------
  # STAGE 2 EVALUATION
  # -------------------------------------------------------------------------
  stage2_units <- dissolution_values[1:stage_n[2]]
  stage2_pass <- mean(stage2_units, na.rm = TRUE) >= Q && 
    all(stage2_units >= Q - 15, na.rm = TRUE)
  
  if (stage2_pass) {
    return(list(stage1_fail=TRUE, stage2_fail=FALSE, stage3_fail=NA, 
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  # Stage 2 FAILED - check for early Stage 3 failure
  stage2_fail <- TRUE
  
  # Check if Stage 3 is already impossible
  n_below_15_s2 <- sum(stage2_units < (Q - 15), na.rm = TRUE)
  any_below_25_s2 <- any(stage2_units < (Q - 25), na.rm = TRUE)
  
  if (n_below_15_s2 > 2 || any_below_25_s2) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=TRUE, 
                overall_fail=TRUE, failed_at_stage=3))
  }
  
  # Not enough units for full Stage 3 evaluation
  if (n_available < stage_n[3]) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=NA, 
                overall_fail=NA, failed_at_stage=NA))
  }
  
  # -------------------------------------------------------------------------
  # STAGE 3 EVALUATION
  # -------------------------------------------------------------------------
  stage3_units <- dissolution_values[1:stage_n[3]]
  n_below_15 <- sum(stage3_units < (Q - 15), na.rm = TRUE)
  stage3_pass <- mean(stage3_units, na.rm = TRUE) >= Q && 
    n_below_15 <= 2 && 
    all(stage3_units >= Q - 25, na.rm = TRUE)
  
  if (stage3_pass) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=FALSE, 
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  # Stage 3 FAILED
  return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=TRUE, 
              overall_fail=TRUE, failed_at_stage=3))
}

check_stage_failures_vectorized <- function(dissolution_matrix, Q, stage_n = c(6, 12, 24)) {
  results <- t(apply(dissolution_matrix, 1, function(row) {
    res <- check_stage_failures(row, Q, stage_n)
    c(stage1 = ifelse(is.na(res$stage1_fail), 0, as.numeric(res$stage1_fail)), 
      stage2 = ifelse(is.na(res$stage2_fail), 0, as.numeric(res$stage2_fail)), 
      stage3 = ifelse(is.na(res$stage3_fail), 0, as.numeric(res$stage3_fail)),
      overall = ifelse(is.na(res$overall_fail), 0, as.numeric(res$overall_fail)),
      failed_stage = ifelse(is.na(res$failed_at_stage), 0, res$failed_at_stage))
  }))
  
  df <- as.data.frame(results)
  df$stage1 <- as.logical(df$stage1)
  df$stage2 <- as.logical(df$stage2)
  df$stage3 <- as.logical(df$stage3)
  df$overall <- as.logical(df$overall)
  
  return(df)
}

calculate_stage_probabilities_vectorized_robust <- function(sim_matrix, Q) {
  N_sim <- nrow(sim_matrix)
  stage1_fail <- logical(N_sim)
  stage2_fail <- logical(N_sim)
  stage3_fail <- logical(N_sim)
  for (i in 1:N_sim) {
    res <- check_stage_failures(sim_matrix[i, ], Q)
    stage1_fail[i] <- isTRUE(res$stage1_fail)
    stage2_fail[i] <- isTRUE(res$stage2_fail)
    stage3_fail[i] <- isTRUE(res$stage3_fail)
  }
  prob_stage1_uncond <- mean(stage1_fail) * 100
  prob_stage2_uncond <- mean(stage2_fail) * 100
  prob_stage3_uncond <- mean(stage3_fail) * 100
  
  stage2_candidates <- stage1_fail
  prob_stage2_cond <- if (sum(stage2_candidates) > 0) {
    mean(stage2_fail[stage2_candidates]) * 100
  } else NA
  
  stage3_candidates <- stage1_fail & stage2_fail
  prob_stage3_cond <- if (sum(stage3_candidates) > 0) {
    mean(stage3_fail[stage3_candidates]) * 100
  } else NA
  
  list(
    Stage1_Fail_uncond = round(prob_stage1_uncond, 6),
    Stage2_Fail_uncond = round(prob_stage2_uncond, 6),
    Stage3_Fail_uncond = round(prob_stage3_uncond, 6),
    S2_Fail_cond_S1 = round(prob_stage2_cond, 6),
    S3_Fail_cond_S2 = round(prob_stage3_cond, 6)
  )
}

# ============================================================================
# SECTION 3: DATA LOADING AND PREPARATION
# ============================================================================

load_and_prepare_data <- function(file_path, needed_cols) {
  df_raw <- read_xlsx(file_path)
  df_raw <- as.data.frame(df_raw)
  present_cols <- colnames(df_raw)
  
  if (!all(needed_cols %in% present_cols)) {
    stop(paste("Required columns missing! Present:", 
               paste(present_cols, collapse = ", ")))
  }
  
  df <- dplyr::select(df_raw, all_of(needed_cols)) %>%
    dplyr::filter(!(Condition %in% c("Initial", "5C"))) %>%
    mutate(Batch = as.character(trimws(Batch)))
  
  return(df)
}

build_group_keys <- function(df, pack_types, strengths, conditions) {
  keys <- expand.grid(
    Packaging = pack_types, 
    Condition = conditions, 
    Strength = strengths, 
    stringsAsFactors = FALSE
  )
  
  keys <- rbind(
    keys, 
    data.frame(
      Packaging = rep(pack_types, each = length(conditions)), 
      Condition = rep(conditions, times = length(pack_types)), 
      Strength = "ALL", 
      stringsAsFactors = FALSE
    )
  )
  
  keys$key <- paste(keys$Packaging, keys$Condition, keys$Strength, sep = "|")
  keys
}

# ============================================================================
# SECTION 4: MODEL FITTING
# ============================================================================

fit_bayesian_weibull_hierarchical <- function(df_sub) {
  mu <- mean(df_sub$Dissolution, na.rm = TRUE)
  sigma <- sd(df_sub$Dissolution, na.rm = TRUE)
  
  priors <- c(
    set_prior(paste0("normal(", round(mu, 4), ", ", round(sigma, 4), ")"), 
              class = "Intercept"),
    set_prior("normal(0, 1)", class = "b", coef = "Time"),
    set_prior("student_t(3, 0, 1)", class = "sd", group = "Batch"),
    set_prior("normal(0, 0.5)", class = "sd", group = "Batch", coef = "Time"),
    set_prior("lognormal(0,1)", class = "shape")
  )
  
  fit <- brm(
    Dissolution ~ 1 + Time + (Time | Batch),
    data = df_sub,
    family = weibull(),
    prior = priors,
    chains = 4, iter = 2400, warmup = 500, cores = 5, seed = 123, 
    control = list(adapt_delta = 0.99)
  )
  
  return(fit)
}

prep_model_lookup <- function(df, keys, rates_folder) {
  ensure_dir(rates_folder)
  model_lookup <- list()
  batch_lookup <- list()
  
  for (i in seq_len(nrow(keys))) {
    packaging <- keys$Packaging[i]
    condition <- keys$Condition[i]
    strength  <- keys$Strength[i]
    
    df_sub <- df %>% filter(Packaging == packaging, Condition == condition)
    if (strength != "ALL") df_sub <- df_sub %>% filter(Strength == strength)
    
    if (nrow(df_sub) > 0) {
      cat("\nFitting model:", packaging, condition, strength, "\n")
      fit_bayes <- fit_bayesian_weibull_hierarchical(df_sub)
      key <- keys$key[i]
      
      summary_file <- file.path(rates_folder, 
                                create_filename(packaging, condition, strength, 
                                                "summary", ext = ".txt"))
      if (!file.exists(summary_file)) {
        capture.output(summary(fit_bayes), file = summary_file)
      }
      
      model_lookup[[key]] <- list(
        mod_bayes_weibull = fit_bayes,
        df_used = df_sub
      )
      batch_lookup[[key]] <- unique(df_sub$Batch)
    }
  }
  
  list(models = model_lookup, batches = batch_lookup)
}

# ============================================================================
# SECTION 5: SIMULATION FUNCTIONS
# ============================================================================

simulate_batch_dissolution_bayes <- function(mod_bayes, batch, target_time, 
                                             N_sim = 7600, N_units = 24) {
  if (is.null(mod_bayes)) return(NULL)
  
  newdata <- data.frame(Batch = rep(batch, N_units), Time = rep(target_time, N_units))
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata, 
                                   draws = N_sim, allow_new_levels = TRUE)
  
  list(
    sim_matrix = pred_matrix, 
    pred_mean = mean(pred_matrix),
    pred_sd = sd(as.vector(pred_matrix))
  )
}

# ============================================================================
# SECTION 5A: PRE-GENERATION FUNCTIONS (NEW)
# ============================================================================

generate_all_predictions_once <- function(mod_bayes, time_targets, 
                                          N_sim = 7600, N_units = 24, 
                                          seed = 123) {
  set.seed(seed)
  cat("  Pre-generating predictions for timepoints:", paste(time_targets, collapse = ", "), "\n")
  
  all_preds <- list()
  for (tp in time_targets) {
    cat("    Generating for Time =", tp, "...\n")
    newdata <- data.frame(
      Batch = rep("newbatch", N_units),
      Time = rep(tp, N_units)
    )
    all_preds[[as.character(tp)]] <- posterior_predict(
      mod_bayes, 
      newdata = newdata, 
      draws = N_sim, 
      allow_new_levels = TRUE
    )
  }
  
  cat("  Pre-generation complete!\n")
  return(all_preds)
}

# ============================================================================
# SECTION 6: GENERAL RISK CALCULATION (ORIGINAL VERSION)
# ============================================================================

calculate_general_risk_overall <- function(      
    mod_bayes, time_targets, Q_vec = c(85, 80, 75),      
    N_sim = 7600, N_units = 24, packaging, condition, strength,
    n_resamples = 1000,
    actual_n_batches = NULL,
    actual_data = NULL
) {      
  if (is.null(mod_bayes)) {      
    warning("No Bayesian model provided. Returning NULL.")      
    return(NULL)      
  }
  
  # Dynamically determine actual_n_batches if not provided
  if (is.null(actual_n_batches)) {
    if (!is.null(actual_data)) {
      actual_n_batches <- length(unique(actual_data$Batch))
      cat("  Using actual_n_batches from data:", actual_n_batches, "\n")
    } else {
      actual_n_batches <- 10
      cat("  Using fallback actual_n_batches =", actual_n_batches, "\n")
    }
  }
  
  cat("  Generating predictions for", length(time_targets), "timepoints...\n")      
  
  all_predictions <- lapply(time_targets, function(tp) {      
    cat("    Timepoint:", tp, "\n")      
    newdata <- data.frame(      
      Batch = rep("newbatch", N_units),       
      Time = rep(tp, N_units)      
    )      
    posterior_predict(mod_bayes, newdata = newdata, draws = N_sim, allow_new_levels = TRUE)      
  })      
  names(all_predictions) <- as.character(time_targets)      
  
  results_list <- vector("list", length(Q_vec))      
  
  for (q_idx in seq_along(Q_vec)) {      
    Q <- Q_vec[q_idx]      
    cat("  Processing Q =", Q, "\n")      
    
    ever_fail_overall <- logical(N_sim)      
    ever_fail_stage1 <- logical(N_sim)      
    ever_fail_stage2 <- logical(N_sim)      
    ever_fail_stage3 <- logical(N_sim)      
    
    for (sim_idx in 1:N_sim) {      
      for (tp in time_targets) {      
        pred_matrix <- all_predictions[[as.character(tp)]]      
        result <- check_stage_failures(pred_matrix[sim_idx, ], Q)      
        
        if (isTRUE(result$overall_fail)) ever_fail_overall[sim_idx] <- TRUE      
        if (isTRUE(result$stage1_fail)) ever_fail_stage1[sim_idx] <- TRUE      
        if (isTRUE(result$stage2_fail)) ever_fail_stage2[sim_idx] <- TRUE      
        if (isTRUE(result$stage3_fail)) ever_fail_stage3[sim_idx] <- TRUE      
      }      
    }      
    
    # Helper functions (same as before)
    calc_overall_stats <- function(fail_vector, N_sim) {
      n_fail <- sum(fail_vector)
      p_fail <- n_fail / N_sim
      se <- sqrt(p_fail * (1 - p_fail) / N_sim)
      
      z <- qnorm(0.975)
      denom <- 1 + z^2 / N_sim
      center <- (p_fail + z^2 / (2 * N_sim)) / denom
      margin <- z * sqrt(p_fail * (1 - p_fail) / N_sim + z^2 / (4 * N_sim^2)) / denom
      ci_lower <- max(0, center - margin) * 100
      ci_upper <- min(1, center + margin) * 100
      
      list(
        mean = round(p_fail * 100, 4),
        se = round(se * 100, 4),
        ci_lower = round(ci_lower, 4),
        ci_upper = round(ci_upper, 4)
      )
    }
    
    calc_sampling_variability <- function(fail_vector, N_sim, n_batches, n_resamples) {
      if (n_batches == 0) return(list(
        expected_mean = NA_real_,
        expected_sd = NA_real_,
        percentile_2.5 = NA_real_,
        percentile_25 = NA_real_,
        percentile_50 = NA_real_,
        percentile_75 = NA_real_,
        percentile_97.5 = NA_real_,
        min = NA_real_,
        max = NA_real_
      ))
      
      resampled_rates <- replicate(n_resamples, {
        sample_idx <- sample(1:N_sim, n_batches, replace = FALSE)
        mean(fail_vector[sample_idx]) * 100
      })
      
      list(
        expected_mean = round(mean(resampled_rates), 4),
        expected_sd = round(sd(resampled_rates), 4),
        percentile_2.5 = round(quantile(resampled_rates, 0.025), 4),
        percentile_25 = round(quantile(resampled_rates, 0.25), 4),
        percentile_50 = round(quantile(resampled_rates, 0.50), 4),
        percentile_75 = round(quantile(resampled_rates, 0.75), 4),
        percentile_97.5 = round(quantile(resampled_rates, 0.975), 4),
        min = round(min(resampled_rates), 4),
        max = round(max(resampled_rates), 4), 
        rates_vector = resampled_rates
      )
    }
    
    stage1_overall <- calc_overall_stats(ever_fail_stage1, N_sim)
    stage2_overall <- calc_overall_stats(ever_fail_stage2, N_sim)
    stage3_overall <- calc_overall_stats(ever_fail_stage3, N_sim)
    overall_overall <- calc_overall_stats(ever_fail_overall, N_sim)
    
    cat("    Calculating expected variability for", actual_n_batches, "batches...\n")
    stage1_sampling <- calc_sampling_variability(ever_fail_stage1, N_sim, actual_n_batches, n_resamples)
    stage2_sampling <- calc_sampling_variability(ever_fail_stage2, N_sim, actual_n_batches, n_resamples)
    stage3_sampling <- calc_sampling_variability(ever_fail_stage3, N_sim, actual_n_batches, n_resamples)
    overall_sampling <- calc_sampling_variability(ever_fail_overall, N_sim, actual_n_batches, n_resamples)
    
    results_list[[q_idx]] <- data.frame(      
      Model = "Bayesian",     
      Q = Q,     
      N_Simulations = N_sim,
      N_Resamples = n_resamples,
      Sample_Size_Simulated = actual_n_batches,
      
      Stage1_Population_Mean = stage1_overall$mean,
      Stage1_Population_SE = stage1_overall$se,
      Stage1_Population_CI_95 = paste0("[", stage1_overall$ci_lower, "%, ", stage1_overall$ci_upper, "%]"),
      
      Stage2_Population_Mean = stage2_overall$mean,
      Stage2_Population_SE = stage2_overall$se,
      Stage2_Population_CI_95 = paste0("[", stage2_overall$ci_lower, "%, ", stage2_overall$ci_upper, "%]"),
      
      Stage3_Population_Mean = stage3_overall$mean,
      Stage3_Population_SE = stage3_overall$se,
      Stage3_Population_CI_95 = paste0("[", stage3_overall$ci_lower, "%, ", stage3_overall$ci_upper, "%]"),
      
      Overall_Population_Mean = overall_overall$mean,
      Overall_Population_SE = overall_overall$se,
      Overall_Population_CI_95 = paste0("[", overall_overall$ci_lower, "%, ", overall_overall$ci_upper, "%]"),
      
      Stage1_SmallSample_MinMax = paste0("(", format(round(stage1_sampling$min, 4), nsmall = 4), ", ",
                                         format(round(stage1_sampling$max, 4), nsmall = 4), ")"),
      Stage2_SmallSample_MinMax = paste0("(", format(round(stage2_sampling$min, 4), nsmall = 4), ", ",
                                         format(round(stage2_sampling$max, 4), nsmall = 4), ")"),
      Stage3_SmallSample_MinMax = paste0("(", format(round(stage3_sampling$min, 4), nsmall = 4), ", ",
                                         format(round(stage3_sampling$max, 4), nsmall = 4), ")"),
      
      Stage1_Fail_Overall_Gen = stage1_overall$mean,
      Stage2_Fail_Overall_Gen = stage2_overall$mean,
      Stage3_Fail_Overall_Gen = stage3_overall$mean,
      Overall_Fail_Gen = overall_overall$mean,
      
      N_Timepoints = length(time_targets),      
      Timepoints = paste(time_targets, collapse = ", "),      
      Packaging = packaging,     
      Condition = condition,     
      Strength = strength,       
      Type = "General_Overall",      
      stringsAsFactors = FALSE      
    )      
  }      
  
  do.call(rbind, results_list)      
}

# ============================================================================
# SECTION 6A: PRE-GENERATED VERSION OF GENERAL RISK CALCULATION (NEW)
# ============================================================================

calculate_general_risk_overall_pregenerated <- function(      
    pregenerated_predictions,
    time_targets,
    Q_vec = c(85, 80, 75),      
    N_sim = 7600, 
    N_units = 24, 
    packaging, 
    condition, 
    strength,
    n_resamples = 1000,
    actual_n_batches = NULL,
    actual_data = NULL
) {      
  
  if (is.null(pregenerated_predictions)) {      
    warning("No predictions provided. Returning NULL.")      
    return(NULL)      
  }
  
  # Dynamically determine actual_n_batches if not provided
  if (is.null(actual_n_batches)) {
    if (!is.null(actual_data)) {
      actual_n_batches <- length(unique(actual_data$Batch))
      cat("  Using actual_n_batches from data:", actual_n_batches, "\n")
    } else {
      actual_n_batches <- 10
      cat("  Using fallback actual_n_batches =", actual_n_batches, "\n")
    }
  }
  
  cat("  Using pre-generated predictions for", length(time_targets), "timepoints\n")
  
  # SUBSET the pre-generated predictions for requested timepoints
  all_predictions <- pregenerated_predictions[as.character(time_targets)]
  
  # Verify all requested timepoints are available
  missing_tp <- time_targets[!as.character(time_targets) %in% names(pregenerated_predictions)]
  if (length(missing_tp) > 0) {
    stop("Missing pre-generated predictions for timepoints: ", paste(missing_tp, collapse = ", "))
  }
  
  results_list <- vector("list", length(Q_vec))      
  
  for (q_idx in seq_along(Q_vec)) {      
    Q <- Q_vec[q_idx]      
    cat("  Processing Q =", Q, "\n")      
    
    ever_fail_overall <- logical(N_sim)      
    ever_fail_stage1 <- logical(N_sim)      
    ever_fail_stage2 <- logical(N_sim)      
    ever_fail_stage3 <- logical(N_sim)      
    
    for (sim_idx in 1:N_sim) {      
      for (tp in time_targets) {      
        pred_matrix <- all_predictions[[as.character(tp)]]      
        result <- check_stage_failures(pred_matrix[sim_idx, ], Q)      
        
        if (isTRUE(result$overall_fail)) ever_fail_overall[sim_idx] <- TRUE      
        if (isTRUE(result$stage1_fail)) ever_fail_stage1[sim_idx] <- TRUE      
        if (isTRUE(result$stage2_fail)) ever_fail_stage2[sim_idx] <- TRUE      
        if (isTRUE(result$stage3_fail)) ever_fail_stage3[sim_idx] <- TRUE      
      }      
    }      
    
    # Helper functions (same as original)
    calc_overall_stats <- function(fail_vector, N_sim) {
      n_fail <- sum(fail_vector)
      p_fail <- n_fail / N_sim
      se <- sqrt(p_fail * (1 - p_fail) / N_sim)
      
      z <- qnorm(0.975)
      denom <- 1 + z^2 / N_sim
      center <- (p_fail + z^2 / (2 * N_sim)) / denom
      margin <- z * sqrt(p_fail * (1 - p_fail) / N_sim + z^2 / (4 * N_sim^2)) / denom
      ci_lower <- max(0, center - margin) * 100
      ci_upper <- min(1, center + margin) * 100
      
      list(
        mean = round(p_fail * 100, 4),
        se = round(se * 100, 4),
        ci_lower = round(ci_lower, 4),
        ci_upper = round(ci_upper, 4)
      )
    }
    
    calc_sampling_variability <- function(fail_vector, N_sim, n_batches, n_resamples) {
      if (n_batches == 0) return(list(
        expected_mean = NA_real_,
        expected_sd = NA_real_,
        percentile_2.5 = NA_real_,
        percentile_25 = NA_real_,
        percentile_50 = NA_real_,
        percentile_75 = NA_real_,
        percentile_97.5 = NA_real_,
        min = NA_real_,
        max = NA_real_
      ))
      
      resampled_rates <- replicate(n_resamples, {
        sample_idx <- sample(1:N_sim, n_batches, replace = FALSE)
        mean(fail_vector[sample_idx]) * 100
      })
      
      list(
        expected_mean = round(mean(resampled_rates), 4),
        expected_sd = round(sd(resampled_rates), 4),
        percentile_2.5 = round(quantile(resampled_rates, 0.025), 4),
        percentile_25 = round(quantile(resampled_rates, 0.25), 4),
        percentile_50 = round(quantile(resampled_rates, 0.50), 4),
        percentile_75 = round(quantile(resampled_rates, 0.75), 4),
        percentile_97.5 = round(quantile(resampled_rates, 0.975), 4),
        min = round(min(resampled_rates), 4),
        max = round(max(resampled_rates), 4), 
        rates_vector = resampled_rates
      )
    }
    
    stage1_overall <- calc_overall_stats(ever_fail_stage1, N_sim)
    stage2_overall <- calc_overall_stats(ever_fail_stage2, N_sim)
    stage3_overall <- calc_overall_stats(ever_fail_stage3, N_sim)
    overall_overall <- calc_overall_stats(ever_fail_overall, N_sim)
    
    cat("    Calculating expected variability for", actual_n_batches, "batches...\n")
    stage1_sampling <- calc_sampling_variability(ever_fail_stage1, N_sim, actual_n_batches, n_resamples)
    stage2_sampling <- calc_sampling_variability(ever_fail_stage2, N_sim, actual_n_batches, n_resamples)
    stage3_sampling <- calc_sampling_variability(ever_fail_stage3, N_sim, actual_n_batches, n_resamples)
    overall_sampling <- calc_sampling_variability(ever_fail_overall, N_sim, actual_n_batches, n_resamples)
    
    results_list[[q_idx]] <- data.frame(      
      Model = "Bayesian",     
      Q = Q,     
      N_Simulations = N_sim,
      N_Resamples = n_resamples,
      Sample_Size_Simulated = actual_n_batches,
      
      Stage1_Population_Mean = stage1_overall$mean,
      Stage1_Population_SE = stage1_overall$se,
      Stage1_Population_CI_95 = paste0("[", stage1_overall$ci_lower, "%, ", stage1_overall$ci_upper, "%]"),
      
      Stage2_Population_Mean = stage2_overall$mean,
      Stage2_Population_SE = stage2_overall$se,
      Stage2_Population_CI_95 = paste0("[", stage2_overall$ci_lower, "%, ", stage2_overall$ci_upper, "%]"),
      
      Stage3_Population_Mean = stage3_overall$mean,
      Stage3_Population_SE = stage3_overall$se,
      Stage3_Population_CI_95 = paste0("[", stage3_overall$ci_lower, "%, ", stage3_overall$ci_upper, "%]"),
      
      Overall_Population_Mean = overall_overall$mean,
      Overall_Population_SE = overall_overall$se,
      Overall_Population_CI_95 = paste0("[", overall_overall$ci_lower, "%, ", overall_overall$ci_upper, "%]"),
      
      Stage1_SmallSample_MinMax = paste0("(", format(round(stage1_sampling$min, 4), nsmall = 4), ", ",
                                         format(round(stage1_sampling$max, 4), nsmall = 4), ")"),
      Stage2_SmallSample_MinMax = paste0("(", format(round(stage2_sampling$min, 4), nsmall = 4), ", ",
                                         format(round(stage2_sampling$max, 4), nsmall = 4), ")"),
      Stage3_SmallSample_MinMax = paste0("(", format(round(stage3_sampling$min, 4), nsmall = 4), ", ",
                                         format(round(stage3_sampling$max, 4), nsmall = 4), ")"),
      
      Stage1_Fail_Overall_Gen = stage1_overall$mean,
      Stage2_Fail_Overall_Gen = stage2_overall$mean,
      Stage3_Fail_Overall_Gen = stage3_overall$mean,
      Overall_Fail_Gen = overall_overall$mean,
      
      N_Timepoints = length(time_targets),      
      Timepoints = paste(time_targets, collapse = ", "),      
      Packaging = packaging,     
      Condition = condition,     
      Strength = strength,       
      Type = "General_Overall",      
      stringsAsFactors = FALSE      
    )      
  }      
  
  do.call(rbind, results_list)      
}

# ============================================================================
# SECTION 7: ACTUAL DATA ANALYSIS
# ============================================================================

calculate_actual_failure_rates_unified <- function(
    df_sub, Q_vec = c(85, 80, 75), stage_n = c(6, 12, 24)
) {
  # CHECK FOR EMPTY DATA
  if (nrow(df_sub) == 0) {
    warning("No data available for actual failure rate calculation. Returning NULL.")
    return(list(
      timepoint_specific = data.frame(),
      overall = data.frame()
    ))
  }
  
  unique_batches <- unique(df_sub$Batch)
  
  # CHECK FOR NO BATCHES
  if (length(unique_batches) == 0) {
    warning("No batches found in data. Returning NULL.")
    return(list(
      timepoint_specific = data.frame(),
      overall = data.frame()
    ))
  }
  
  packaging <- unique(df_sub$Packaging)[1]
  condition <- unique(df_sub$Condition)[1]
  all_timepoints <- sort(unique(df_sub$Time))
  
  # Safe rate function with denominator option
  safe_rate <- function(x, denominator = NULL) {
    if (is.null(denominator)) {
      rate <- mean(x, na.rm = TRUE) * 100
    } else {
      n_true <- sum(x, na.rm = TRUE)
      rate <- (n_true / denominator) * 100
    }
    if (is.nan(rate) || is.infinite(rate)) return(NA_real_)
    return(round(rate, 4))
  }
  
  # Helper function to get list of failed batches
  get_failed_batches <- function(batch_ids, fail_vector) {
    failed_idx <- which(fail_vector == TRUE & !is.na(fail_vector))
    if (length(failed_idx) == 0) return("")
    failed <- batch_ids[failed_idx]
    return(paste(failed, collapse = ", "))
  }
  
  results_timepoint <- list()
  results_overall <- list()
  
  for (Q in Q_vec) {
    batch_ever_failed <- data.frame(
      Batch = unique_batches,
      Overall_Ever_Fail = FALSE,
      Stage1_Ever_Fail = FALSE,
      Stage2_Ever_Fail = FALSE,
      Stage3_Ever_Fail = FALSE,
      N_Timepoints_Evaluated = 0,
      stringsAsFactors = FALSE
    )
    
    for (tp in all_timepoints) {
      batch_eval_tp <- data.frame(
        Batch = unique_batches,
        Stage1_Fail = NA, Stage2_Fail = NA, Stage3_Fail = NA, Overall_Fail = NA,
        stringsAsFactors = FALSE
      )
      
      for (i in seq_along(unique_batches)) {
        batch_id <- unique_batches[i]
        dat <- df_sub %>% 
          filter(Batch == batch_id, Time == tp) %>% 
          mutate(Vessel = as.numeric(Vessel)) %>%
          arrange(Vessel)
        
        if (nrow(dat) == 0) next
        
        batch_ever_failed$N_Timepoints_Evaluated[i] <- 
          batch_ever_failed$N_Timepoints_Evaluated[i] + 1
        
        result <- check_stage_failures(dat$Dissolution, Q, stage_n)
        
        batch_eval_tp$Stage1_Fail[i] <- result$stage1_fail
        batch_eval_tp$Stage2_Fail[i] <- result$stage2_fail
        batch_eval_tp$Stage3_Fail[i] <- result$stage3_fail
        batch_eval_tp$Overall_Fail[i] <- result$overall_fail
        
        if (isTRUE(result$overall_fail)) batch_ever_failed$Overall_Ever_Fail[i] <- TRUE
        if (isTRUE(result$stage1_fail)) batch_ever_failed$Stage1_Ever_Fail[i] <- TRUE
        if (isTRUE(result$stage2_fail)) batch_ever_failed$Stage2_Ever_Fail[i] <- TRUE
        if (isTRUE(result$stage3_fail)) batch_ever_failed$Stage3_Ever_Fail[i] <- TRUE
      }
      
      n_batches <- nrow(batch_eval_tp)
      
      # Get lists of failed batches for this timepoint
      batches_stage1_fail <- get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Stage1_Fail)
      batches_stage2_fail <- get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Stage2_Fail)
      batches_stage3_fail <- get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Stage3_Fail)
      batches_overall_fail <- get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Overall_Fail)
      
      results_timepoint[[length(results_timepoint) + 1]] <- data.frame(
        Packaging = packaging, Condition = condition, Time = tp, Q = Q,
        Type = "Actual", N_Batches = n_batches,
        N_Stage1_Eval = sum(!is.na(batch_eval_tp$Stage1_Fail)),
        N_Stage1_Fail = sum(batch_eval_tp$Stage1_Fail, na.rm = TRUE),
        Rate_Stage1_Fail = safe_rate(batch_eval_tp$Stage1_Fail, denominator = n_batches),
        Batches_Stage1_Fail = batches_stage1_fail,
        N_Stage2_Eval = sum(!is.na(batch_eval_tp$Stage2_Fail)),
        N_Stage2_Fail = sum(batch_eval_tp$Stage2_Fail, na.rm = TRUE),
        Rate_Stage2_Fail = safe_rate(batch_eval_tp$Stage2_Fail, denominator = n_batches),
        Batches_Stage2_Fail = batches_stage2_fail,
        N_Stage3_Eval = sum(!is.na(batch_eval_tp$Stage3_Fail)),
        N_Stage3_Fail = sum(batch_eval_tp$Stage3_Fail, na.rm = TRUE),
        Rate_Stage3_Fail = safe_rate(batch_eval_tp$Stage3_Fail, denominator = n_batches),
        Batches_Stage3_Fail = batches_stage3_fail,
        N_Overall_Eval = sum(!is.na(batch_eval_tp$Overall_Fail)),
        N_Overall_Fail = sum(batch_eval_tp$Overall_Fail, na.rm = TRUE),
        Rate_Overall_Fail = safe_rate(batch_eval_tp$Overall_Fail, denominator = n_batches),
        Batches_Overall_Fail = batches_overall_fail,
        stringsAsFactors = FALSE
      )
    }
    
    n_batches_eval <- sum(batch_ever_failed$N_Timepoints_Evaluated > 0)
    n_batches_total <- length(unique_batches)
    mean_tp <- mean(batch_ever_failed$N_Timepoints_Evaluated)
    if (is.nan(mean_tp)) mean_tp <- NA_real_
    
    # Get lists of batches that ever failed across all timepoints
    batches_stage1_ever_fail <- get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Stage1_Ever_Fail)
    batches_stage2_ever_fail <- get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Stage2_Ever_Fail)
    batches_stage3_ever_fail <- get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Stage3_Ever_Fail)
    batches_overall_ever_fail <- get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Overall_Ever_Fail)
    
    results_overall[[length(results_overall) + 1]] <- data.frame(
      Packaging = packaging, Condition = condition, Time = "Overall", Q = Q,
      Type = "Actual_Overall", N_Batches = n_batches_total,
      N_Batches_Evaluated = n_batches_eval,
      Mean_Timepoints_Per_Batch = round(mean_tp, 2),
      Timepoints_Assessed = paste(all_timepoints, collapse = ", "),
      N_Overall_Ever_Fail = sum(batch_ever_failed$Overall_Ever_Fail),
      Rate_Overall_Fail = safe_rate(batch_ever_failed$Overall_Ever_Fail, denominator = n_batches_total),
      Batches_Overall_Ever_Fail = batches_overall_ever_fail,
      N_Stage1_Ever_Fail = sum(batch_ever_failed$Stage1_Ever_Fail),
      Rate_Stage1_Fail_Overall = safe_rate(batch_ever_failed$Stage1_Ever_Fail, denominator = n_batches_total),
      Batches_Stage1_Ever_Fail = batches_stage1_ever_fail,
      N_Stage2_Ever_Fail = sum(batch_ever_failed$Stage2_Ever_Fail),
      Rate_Stage2_Fail_Overall = safe_rate(batch_ever_failed$Stage2_Ever_Fail, denominator = n_batches_total),
      Batches_Stage2_Ever_Fail = batches_stage2_ever_fail,
      N_Stage3_Ever_Fail = sum(batch_ever_failed$Stage3_Ever_Fail),
      Rate_Stage3_Fail_Overall = safe_rate(batch_ever_failed$Stage3_Ever_Fail, denominator = n_batches_total),
      Batches_Stage3_Ever_Fail = batches_stage3_ever_fail,
      stringsAsFactors = FALSE
    )
  }
  
  timepoint_df <- do.call(rbind, results_timepoint)
  overall_df <- do.call(rbind, results_overall)
  
  list(timepoint_specific = timepoint_df, overall = overall_df)
}

# ============================================================================
# SECTION 8: SIMULATION ANALYSIS WITH CORRECTED COLUMN ORDER
# ============================================================================

run_sim_analysis_optimized <- function(
    df_sub, packaging, condition, strength, target_time,
    rates_folder, sim_folder, mod_bayes,
    N_sim = 7600, N_units = 24, Q_vec = c(85, 80, 75),
    generate_plots = FALSE, save_simulations = FALSE
) {
  cat("\n--- Analyzing:", packaging, condition, strength, "Time =", target_time, "---\n")
  
  batch_ids <- unique(df_sub$Batch)
  set.seed(123)
  
  batch_rates_list <- list()
  all_sim_data <- list()
  
  for (batch in batch_ids) {
    sim_out <- simulate_batch_dissolution_bayes(mod_bayes, batch, target_time, N_sim, N_units)
    if (is.null(sim_out)) next
    
    if (save_simulations) {
      sample_idx <- sample(1:N_sim, min(1000, N_sim))
      all_sim_data[[batch]] <- data.frame(
        Simulated_Dissolution = as.vector(sim_out$sim_matrix[sample_idx, ]),
        Batch = batch,
        stringsAsFactors = FALSE
      )
    }
    
    for (Q in Q_vec) {
      stage_probs <- calculate_stage_probabilities_vectorized_robust(sim_out$sim_matrix, Q)
      batch_rates_list[[length(batch_rates_list) + 1]] <- data.frame(
        Model = "Bayesian", Batch = batch, Q = Q,
        Stage1_Fail_uncond = stage_probs$Stage1_Fail_uncond,
        Stage2_Fail_uncond = stage_probs$Stage2_Fail_uncond,
        Stage3_Fail_uncond = stage_probs$Stage3_Fail_uncond,
        S2_Fail_cond_s1 = stage_probs$S2_Fail_cond_S1,
        S3_Fail_cond_S2 = stage_probs$S3_Fail_cond_S2,
        Predicted_Mean_Dissolution = round(sim_out$pred_mean, 6),
        stringsAsFactors = FALSE
      )
    }
  }
  
  batch_rates_df <- do.call(rbind, batch_rates_list)
  all_sim_df <- if (save_simulations) do.call(rbind, all_sim_data) else NULL
  
  general_risk_list <- list()
  for (Q in Q_vec) {
    sim_newbatch <- simulate_batch_dissolution_bayes(mod_bayes, "newbatch", 
                                                     target_time, N_sim, N_units)
    general_probs <- calculate_stage_probabilities_vectorized_robust(sim_newbatch$sim_matrix, Q)
    
    general_risk_list[[length(general_risk_list) + 1]] <- data.frame(
      Model = "Bayesian", Q = Q,
      Stage1_Fail_uncond_gen = general_probs$Stage1_Fail_uncond,
      Stage2_Fail_uncond_gen = general_probs$Stage2_Fail_uncond,
      Stage3_Fail_uncond_gen = general_probs$Stage3_Fail_uncond,
      Stage2_Fail_Cond_S1_gen = general_probs$S2_Fail_cond_S1,
      Stage3_Fail_Cond_S2_gen = general_probs$S3_Fail_cond_S2,
      Predicted_Mean_Dissolution_general = round(sim_newbatch$pred_mean, 6),
      Packaging = packaging, Condition = condition, Strength = strength, 
      Time = target_time, Type = "General",
      stringsAsFactors = FALSE
    )
  }
  general_risk_df <- do.call(rbind, general_risk_list)
  
  summary_stats_list <- lapply(Q_vec, function(Q) {
    batch_q <- batch_rates_df[batch_rates_df$Q == Q, ]
    if (nrow(batch_q) == 0) return(NULL)
    
    data.frame(
      Model = "Bayesian", Q = Q,
      Stage1_Fail_uncond_min_batch = min(batch_q$Stage1_Fail_uncond, na.rm = TRUE),
      Stage1_Fail_uncond_Max_batch = max(batch_q$Stage1_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_Min_batch = min(batch_q$Stage2_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_Max_batch = max(batch_q$Stage2_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_Min_batch = min(batch_q$Stage3_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_Max_batch = max(batch_q$Stage3_Fail_uncond, na.rm = TRUE),
      Packaging = packaging, Condition = condition, Strength = strength, 
      Time = target_time, Type = "Batch",
      stringsAsFactors = FALSE
    )
  })
  summary_stats_df <- do.call(rbind, summary_stats_list)
  
  # HANDLE MISSING ACTUAL DATA
  df_timepoint <- df_sub %>% filter(Time == target_time)
  
  if (nrow(df_timepoint) == 0) {
    cat("  WARNING: No actual data for Time =", target_time, ". Skipping actual calculations.\n")
    actual_fail_rates <- data.frame()
  } else {
    actual_results <- calculate_actual_failure_rates_unified(
      df_sub = df_timepoint,
      Q_vec = Q_vec
    )
    actual_fail_rates <- actual_results$timepoint_specific
  }
  
  # BUILD COMPARISON - handle empty actual data
  if (nrow(actual_fail_rates) == 0) {
    # Create comparison with only predicted data
    comp_summary <- general_risk_df %>%
      left_join(summary_stats_df, 
                by = c("Model", "Q", "Packaging", "Condition", "Strength", "Time")) %>%
      mutate(
        Predicted_Stage1 = Stage1_Fail_uncond_gen,
        Min_Stage1 = Stage1_Fail_uncond_min_batch,
        Max_Stage1 = Stage1_Fail_uncond_Max_batch,
        Actual_Stage1 = NA_real_,
        
        Predicted_Stage2 = Stage2_Fail_uncond_gen,
        Min_Stage2 = Stage2_Fail_uncond_Min_batch,
        Max_Stage2 = Stage2_Fail_uncond_Max_batch,
        Actual_Stage2 = NA_real_,
        
        Predicted_Stage3 = Stage3_Fail_uncond_gen,
        Min_Stage3 = Stage3_Fail_uncond_Min_batch,
        Max_Stage3 = Stage3_Fail_uncond_Max_batch,
        Actual_Stage3 = NA_real_,
        
        Cond_Stage2 = Stage2_Fail_Cond_S1_gen,
        Cond_Stage3 = Stage3_Fail_Cond_S2_gen
      ) %>%
      select(
        Model, Q,
        Predicted_Stage1, Min_Stage1, Max_Stage1, Actual_Stage1,
        Predicted_Stage2, Min_Stage2, Max_Stage2, Actual_Stage2,
        Predicted_Stage3, Min_Stage3, Max_Stage3, Actual_Stage3,
        Cond_Stage2, Cond_Stage3,
        everything()
      )
  } else {
    # Normal case with actual data
    combined_report <- general_risk_df %>%
      left_join(summary_stats_df, 
                by = c("Model", "Q", "Packaging", "Condition", "Strength", "Time")) %>%
      left_join(actual_fail_rates, 
                by = c("Packaging", "Condition", "Time", "Q"))
    
    comp_summary <- combined_report %>%
      rename(
        Predicted_Stage1 = Stage1_Fail_uncond_gen,
        Min_Stage1 = Stage1_Fail_uncond_min_batch,
        Max_Stage1 = Stage1_Fail_uncond_Max_batch,
        Actual_Stage1 = Rate_Stage1_Fail,
        
        Predicted_Stage2 = Stage2_Fail_uncond_gen,
        Min_Stage2 = Stage2_Fail_uncond_Min_batch,
        Max_Stage2 = Stage2_Fail_uncond_Max_batch,
        Actual_Stage2 = Rate_Stage2_Fail,
        
        Predicted_Stage3 = Stage3_Fail_uncond_gen,
        Min_Stage3 = Stage3_Fail_uncond_Min_batch,
        Max_Stage3 = Stage3_Fail_uncond_Max_batch,
        Actual_Stage3 = Rate_Stage3_Fail,
        
        Cond_Stage2 = Stage2_Fail_Cond_S1_gen,
        Cond_Stage3 = Stage3_Fail_Cond_S2_gen
      ) %>%
      select(
        Model, Q,
        Predicted_Stage1, Min_Stage1, Max_Stage1, Actual_Stage1,
        Predicted_Stage2, Min_Stage2, Max_Stage2, Actual_Stage2,
        Predicted_Stage3, Min_Stage3, Max_Stage3, Actual_Stage3,
        Cond_Stage2, Cond_Stage3,
        everything()
      )
  }
  
  # CONDITIONAL FORMAT
  comp_dt <- as.data.table(comp_summary)
  
  uncond <- copy(comp_dt)
  uncond[, Result_Type := "Unconditional"]
  uncond[, c("Cond_Stage2", "Cond_Stage3") := NULL]
  
  cond <- comp_dt[, .(
    Result_Type = "Conditional",
    Model = Model, Q = Q,
    Predicted_Stage1 = NA_real_, Min_Stage1 = NA_real_, Max_Stage1 = NA_real_, Actual_Stage1 = NA_real_,
    Predicted_Stage2 = Cond_Stage2, Min_Stage2 = NA_real_, Max_Stage2 = NA_real_, Actual_Stage2 = NA_real_,
    Predicted_Stage3 = Cond_Stage3, Min_Stage3 = NA_real_, Max_Stage3 = NA_real_, Actual_Stage3 = NA_real_
  )]
  
  metadata_cols <- setdiff(names(uncond), c("Result_Type", "Model", "Q", 
                                            grep("Stage", names(uncond), value = TRUE)))
  for (col in metadata_cols) {
    if (col %in% names(comp_dt)) {
      cond[, (col) := comp_dt[[col]]]
    }
  }
  
  comp_summary_conditional <- rbindlist(list(uncond, cond), fill = TRUE, use.names = TRUE)
  desired_col_order <- c("Result_Type", names(comp_summary))
  desired_col_order <- intersect(desired_col_order, names(comp_summary_conditional))
  setcolorder(comp_summary_conditional, desired_col_order)
  comp_summary_conditional <- as.data.frame(comp_summary_conditional)
  
  write.csv(comp_summary,
            file.path(rates_folder, create_filename(packaging, condition, strength, 
                                                    paste0("Time", target_time), "fail_comp")),
            row.names = FALSE)
  
  write.csv(comp_summary_conditional,
            file.path(rates_folder, create_filename(packaging, condition, strength, 
                                                    paste0("Time", target_time), "fail_comp_cond")),
            row.names = FALSE)
  
  return(list(
    batch_rates = batch_rates_df,
    general_risk = general_risk_df,
    batch_stats = summary_stats_df,
    actual_rates = actual_fail_rates,
    comparison = comp_summary,
    comparison_cond = comp_summary_conditional,
    simulated_data = all_sim_df
  ))
}

# [Keep your plotting functions - unchanged]

create_diagnostic_plots <- function(sim_data, actual_data, Q_vec, 
                                    save_folder, file_prefix,
                                    packaging, condition, strength, target_time) {
  ensure_dir(save_folder)
  
  theme_custom <- theme_bw(base_size = 7, base_family = "Segoe UI") +
    theme(panel.grid.major.x = element_blank())
  
  colors_q <- c("#0072B2", "#E69F00", "#56B4E9")
  
  p1 <- ggplot(sim_data, aes(x = factor(1), y = Simulated_Dissolution)) +
    geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors_q) +
    annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec),
             hjust = 0, color = colors_q, family = "Segoe UI", size = 2.5) +
    labs(x = "Simulated Samples", y = "Dissolution (%)",
         title = paste0("Simulated Dissolution (Bayesian Hierarchical Weibull)\n",
                        packaging, " | ", condition, " | ", strength, " | Time=", target_time)) +
    theme_custom + theme(axis.text.x = element_blank())
  
  ggsave(file.path(save_folder, paste0(file_prefix, "_SampleDist.png")), 
         p1, width = 1800, height = 900, dpi = 300, units = "px")
  
  p2 <- ggplot(sim_data, aes(x = Batch, y = Simulated_Dissolution)) +
    geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors_q) +
    annotate("text", x = 1, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
             color = colors_q, size = 2.5, hjust = 0, vjust = -0.3, family = "Segoe UI") +
    labs(x = "Batch", y = "Dissolution (%)",
         title = paste0("Simulated Dissolution per Batch\n", 
                        packaging, " | ", condition, " | ", strength, " | Time=", target_time)) +
    theme_custom
  
  ggsave(file.path(save_folder, paste0(file_prefix, "_BatchViolin.png")), 
         p2, width = 1800, height = 900, dpi = 300, units = "px")
  
  if (nrow(actual_data) > 0) {
    p3 <- ggplot(sim_data, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_jitter(data = actual_data, aes(x = Batch, y = Dissolution),
                  width = 0.07, alpha = 1, size = 1.5, color = "#D55E00") +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors_q) +
      annotate("text", x = 0.5, y = Q_vec, label = paste0("Q=", Q_vec, "%"), 
               color = colors_q, size = 2.5, hjust = 0, vjust = -0.3, family = "Segoe UI") +
      labs(x = "Batch", y = "Dissolution (%)",
           title = paste0("Actual vs Simulated Dissolution\n",
                          packaging, " | ", condition, " | ", strength, " | Time=", target_time)) +
      theme_custom
    
    ggsave(file.path(save_folder, paste0(file_prefix, "_BatchVsActual.png")), 
           p3, width = 1800, height = 900, dpi = 300, units = "px")
  }
}

# ============================================================================
# SECTION 9: MAIN ORCHESTRATION FUNCTION (NOW WITH PRE-GENERATION SUPPORT)
# ============================================================================

run_all_simulations_optimized <- function(
    model_lookup, 
    batch_lookup, 
    time_targets,
    rates_folder, 
    sim_folder, 
    seed_val = 123,
    N_sim = 7600, 
    N_units = 24, 
    Q_vec = c(85, 80, 75),
    generate_plots = FALSE, 
    save_simulations = FALSE,
    pregenerated_predictions = NULL  # NEW: Optional pre-generated predictions
) {
  
  set.seed(seed_val)
  ensure_dir(rates_folder)
  ensure_dir(sim_folder)
  
  results <- list()
  general_overall_list <- list()
  actual_overall_list <- list()
  
  for (key in names(model_lookup)) {
    parsed <- parse_key(key)
    packaging <- parsed$packaging
    condition <- parsed$condition
    strength <- parsed$strength
    
    cat("\n\n", rep("=", 80), "\n")
    cat("ANALYZING GROUP:", key, "\n")
    cat(rep("=", 80), "\n")
    
    mod_bayes <- model_lookup[[key]]$mod_bayes_weibull
    df_sub <- model_lookup[[key]]$df_used
    
    # Calculate general overall risk - USE PRE-GENERATED IF AVAILABLE
    if (!is.null(pregenerated_predictions) && key %in% names(pregenerated_predictions)) {
      cat("  Using pre-generated predictions for overall risk calculation\n")
      general_overall <- calculate_general_risk_overall_pregenerated(
        pregenerated_predictions = pregenerated_predictions[[key]],
        time_targets = time_targets,
        Q_vec = Q_vec,
        N_sim = N_sim,
        N_units = N_units,
        packaging = packaging,
        condition = condition,
        strength = strength,
        n_resamples = 1000,
        actual_data = df_sub
      )
    } else {
      cat("  Generating predictions on-the-fly for overall risk calculation\n")
      general_overall <- calculate_general_risk_overall(
        mod_bayes = mod_bayes,
        time_targets = time_targets,
        Q_vec = Q_vec,
        N_sim = N_sim,
        N_units = N_units,
        packaging = packaging,
        condition = condition,
        strength = strength,
        n_resamples = 1000,
        actual_data = df_sub
      )
    }
    
    general_overall_list[[key]] <- general_overall
    
    # Calculate actual overall
    actual_overall_results <- calculate_actual_failure_rates_unified(
      df_sub = df_sub,
      Q_vec = Q_vec
    )
    actual_overall_list[[key]] <- actual_overall_results$overall
    
    # Run timepoint-specific analyses
    for (tp in time_targets) {
      result <- run_sim_analysis_optimized(
        df_sub = df_sub,
        packaging = packaging,
        condition = condition,
        strength = strength,
        target_time = tp,
        rates_folder = rates_folder,
        sim_folder = sim_folder,
        mod_bayes = mod_bayes,
        N_sim = N_sim,
        N_units = N_units,
        Q_vec = Q_vec,
        generate_plots = generate_plots,
        save_simulations = save_simulations
      )
      
      result_key <- paste(key, "Time", tp, sep = "_")
      results[[result_key]] <- result
    }
  }
  
  # Combine overall results
  general_overall_combined <- bind_rows(general_overall_list)
  actual_overall_combined <- bind_rows(actual_overall_list)
  
  # Create overall comparison with PREDICTED-ACTUAL column order
  overall_comparison <- general_overall_combined %>%
    left_join(
      actual_overall_combined,
      by = c("Q", "Packaging", "Condition")
    ) %>%
    mutate(
      Diff_Stage1 = Rate_Stage1_Fail_Overall - Stage1_Fail_Overall_Gen,
      Diff_Stage2 = Rate_Stage2_Fail_Overall - Stage2_Fail_Overall_Gen,
      Diff_Stage3 = Rate_Stage3_Fail_Overall - Stage3_Fail_Overall_Gen,
      Diff_Overall = Rate_Overall_Fail - Overall_Fail_Gen,
      AbsDiff_Stage1 = abs(Diff_Stage1),
      AbsDiff_Stage2 = abs(Diff_Stage2),
      AbsDiff_Stage3 = abs(Diff_Stage3),
      AbsDiff_Overall = abs(Diff_Overall)
    ) %>%
    select(
      Packaging, Condition, Strength, Q, Model, 
      N_Simulations, N_Timepoints, Timepoints,
      N_Batches, N_Batches_Evaluated, Mean_Timepoints_Per_Batch, 
      Timepoints_Assessed,
      
      Predicted_Stage1 = Stage1_Fail_Overall_Gen,
      Actual_Stage1 = Rate_Stage1_Fail_Overall,
      Diff_Stage1,
      AbsDiff_Stage1,
      
      Predicted_Stage2 = Stage2_Fail_Overall_Gen,
      Actual_Stage2 = Rate_Stage2_Fail_Overall,
      Diff_Stage2,
      AbsDiff_Stage2,
      
      Predicted_Stage3 = Stage3_Fail_Overall_Gen,
      Actual_Stage3 = Rate_Stage3_Fail_Overall,
      Diff_Stage3,
      AbsDiff_Stage3,
      
      Predicted_Overall = Overall_Fail_Gen,
      Actual_Overall = Rate_Overall_Fail,
      Diff_Overall,
      AbsDiff_Overall,
      
      everything()
    )
  
  return(list(
    results = results,
    general_overall = general_overall_combined,
    actual_overall = actual_overall_combined,
    overall_comparison = overall_comparison
  ))
}

# ============================================================================
# SECTION 10: EXCEL OUTPUT FUNCTION (Keep your existing function)
# ============================================================================

create_comprehensive_excel_output <- function(
    results_list, general_overall, actual_overall, 
    overall_comparison, rates_folder, filename
) {
  
  # Merge Actual_Stage# and Stage#_SmallSample_MinMax for all three stages
  for (s in c("1", "2", "3")) {
    actual_col <- paste0("Actual_Stage", s)
    minmax_col <- paste0("Stage", s, "_SmallSample_MinMax")
    if (actual_col %in% names(overall_comparison) & minmax_col %in% names(overall_comparison)) {
      overall_comparison[[actual_col]] <- ifelse(
        !is.na(overall_comparison[[actual_col]]) & !is.na(overall_comparison[[minmax_col]]),
        paste0(format(round(overall_comparison[[actual_col]], 4), nsmall = 4), ", ", overall_comparison[[minmax_col]]),
        as.character(overall_comparison[[actual_col]])
      )
    }
  }
  
  wb <- createWorkbook()
  
  # Sheet 1: Overall Comparison - FILTERED TO SPECIFIC COLUMNS
  addWorksheet(wb, "Overall_Comparison")
  
  columns_to_keep <- c(
    "Packaging", "Condition", "Strength", "Q", 
    "N_Simulations", "N_Timepoints", "Timepoints",
    "N_Batches", "N_Batches_Evaluated", "Mean_Timepoints_Per_Batch", 
    "Timepoints_Assessed",
    "Predicted_Stage1", "Actual_Stage1",
    "Predicted_Stage2", "Actual_Stage2",
    "Predicted_Stage3", "Actual_Stage3",
    "Stage1_Population_CI_95", "Stage2_Population_CI_95", 
    "Stage3_Population_CI_95", "Sample_Size_Simulated",
    "Stage1_SmallSample_MinMax", "Stage2_SmallSample_MinMax", 
    "Stage3_SmallSample_MinMax"
  )
  
  available_columns <- intersect(columns_to_keep, names(overall_comparison))
  overall_comparison_filtered <- overall_comparison %>%
    select(all_of(available_columns))
  writeData(wb, "Overall_Comparison", overall_comparison_filtered)
  
  # Sheet 2: Simulated Overall
  addWorksheet(wb, "Simulated_Overall")
  writeData(wb, "Simulated_Overall", general_overall)
  
  # Sheet 3: Actual Overall
  addWorksheet(wb, "Actual_Overall")
  writeData(wb, "Actual_Overall", actual_overall)
  
  # Sheet 4: Timepoint-specific WITH COMBINED COLUMNS and conditional probabilities
  all_timepoint <- bind_rows(lapply(names(results_list), function(name) {
    comp <- results_list[[name]]$comparison
    if (!is.null(comp)) {
      comp$key_time <- name
      comp
    }
  }))
  
  if (nrow(all_timepoint) > 0) {
    all_timepoint <- all_timepoint %>%
      separate(key_time, into = c("Packaging", "Condition", "StrengthTime"), sep = "\\|") %>%
      separate(StrengthTime, into = c("Strength", "TimeRaw"), sep = "_Time_") %>%
      mutate(Time = as.numeric(TimeRaw)) %>%
      select(-TimeRaw) %>%
      mutate(
        Stage1_Predicted_Range = ifelse(
          !is.na(Predicted_Stage1) & !is.na(Min_Stage1) & !is.na(Max_Stage1),
          paste0(format(round(Predicted_Stage1, 4), nsmall = 4), " (",
                 format(round(Min_Stage1, 4), nsmall = 4), ", ",
                 format(round(Max_Stage1, 4), nsmall = 4), ")"),
          as.character(Predicted_Stage1)
        ),
        Stage2_Predicted_Range = ifelse(
          !is.na(Predicted_Stage2) & !is.na(Min_Stage2) & !is.na(Max_Stage2),
          paste0(format(round(Predicted_Stage2, 4), nsmall = 4), " (",
                 format(round(Min_Stage2, 4), nsmall = 4), ", ",
                 format(round(Max_Stage2, 4), nsmall = 4), ")"),
          as.character(Predicted_Stage2)
        ),
        Stage3_Predicted_Range = ifelse(
          !is.na(Predicted_Stage3) & !is.na(Min_Stage3) & !is.na(Max_Stage3),
          paste0(format(round(Predicted_Stage3, 4), nsmall = 4), " (",
                 format(round(Min_Stage3, 4), nsmall = 4), ", ",
                 format(round(Max_Stage3, 4), nsmall = 4), ")"),
          as.character(Predicted_Stage3)
        )
      )
    
    needed_columns <- c("Cond_Stage2", "Actual_Cond_Stage2", "Cond_Stage3", "Actual_Cond_Stage3")
    for(col in needed_columns) {
      if (!col %in% names(all_timepoint)) all_timepoint[[col]] <- NA_real_
    }
    
    all_timepoint <- all_timepoint %>%
      select(
        Packaging, Condition, Strength, Time, Model, Q,
        Stage1_Predicted_Range, Actual_Stage1,
        Stage2_Predicted_Range, Actual_Stage2,
        Stage3_Predicted_Range, Actual_Stage3,
        Cond_Stage2, Actual_Cond_Stage2,
        Cond_Stage3, Actual_Cond_Stage3,
        everything(),
        -c(Predicted_Stage1, Min_Stage1, Max_Stage1,
           Predicted_Stage2, Min_Stage2, Max_Stage2,
           Predicted_Stage3, Min_Stage3, Max_Stage3)
      )
    
    addWorksheet(wb, "Timepoint_Specific")
    writeData(wb, "Timepoint_Specific", all_timepoint)
  }
  
  # Sheet 5: Conditional format WITH COMBINED COLUMNS and conditional probabilities
  all_timepoint_cond <- bind_rows(lapply(names(results_list), function(name) {
    comp <- results_list[[name]]$comparison_cond
    if (!is.null(comp)) {
      comp$key_time <- name
      comp
    }
  }))
  
  if (nrow(all_timepoint_cond) > 0) {
    all_timepoint_cond <- all_timepoint_cond %>%
      separate(key_time, into = c("Packaging", "Condition", "StrengthTime"), sep = "\\|") %>%
      separate(StrengthTime, into = c("Strength", "TimeRaw"), sep = "_Time_") %>%
      mutate(Time = as.numeric(TimeRaw)) %>%
      select(-TimeRaw) %>%
      mutate(
        Stage1_Predicted_Range = ifelse(
          !is.na(Predicted_Stage1) & !is.na(Min_Stage1) & !is.na(Max_Stage1),
          paste0(format(round(Predicted_Stage1, 4), nsmall = 4), " (",
                 format(round(Min_Stage1, 4), nsmall = 4), ", ",
                 format(round(Max_Stage1, 4), nsmall = 4), ")"),
          as.character(Predicted_Stage1)
        ),
        Stage2_Predicted_Range = ifelse(
          !is.na(Predicted_Stage2) & !is.na(Min_Stage2) & !is.na(Max_Stage2),
          paste0(format(round(Predicted_Stage2, 4), nsmall = 4), " (",
                 format(round(Min_Stage2, 4), nsmall = 4), ", ",
                 format(round(Max_Stage2, 4), nsmall = 4), ")"),
          as.character(Predicted_Stage2)
        ),
        Stage3_Predicted_Range = ifelse(
          !is.na(Predicted_Stage3) & !is.na(Min_Stage3) & !is.na(Max_Stage3),
          paste0(format(round(Predicted_Stage3, 4), nsmall = 4), " (",
                 format(round(Min_Stage3, 4), nsmall = 4), ", ",
                 format(round(Max_Stage3, 4), nsmall = 4), ")"),
          as.character(Predicted_Stage3)
        )
      )
    
    needed_columns <- c("Cond_Stage2", "Actual_Cond_Stage2", "Cond_Stage3", "Actual_Cond_Stage3")
    for(col in needed_columns) {
      if (!col %in% names(all_timepoint_cond)) all_timepoint_cond[[col]] <- NA_real_
    }
    
    all_timepoint_cond <- all_timepoint_cond %>%
      select(
        Packaging, Condition, Strength, Time, Result_Type, Model, Q,
        Stage1_Predicted_Range, Actual_Stage1,
        Stage2_Predicted_Range, Actual_Stage2,
        Stage3_Predicted_Range, Actual_Stage3,
        Cond_Stage2, Actual_Cond_Stage2,
        Cond_Stage3, Actual_Cond_Stage3,
        everything(),
        -c(Predicted_Stage1, Min_Stage1, Max_Stage1,
           Predicted_Stage2, Min_Stage2, Max_Stage2,
           Predicted_Stage3, Min_Stage3, Max_Stage3)
      )
    
    addWorksheet(wb, "Timepoint_Specific_Cond")
    writeData(wb, "Timepoint_Specific_Cond", all_timepoint_cond)
  }
  
  # Individual sheets
  sheet_count <- 0
  for (nm in names(results_list)) {
    if (sheet_count >= 40) break
    comp <- results_list[[nm]]$comparison
    if (!is.null(comp) && nrow(comp) > 0) {
      sheet_name <- substr(gsub("[^A-Za-z0-9_]", "_", nm), 1, 31)
      addWorksheet(wb, sheet_name)
      writeData(wb, sheet_name, comp)
      sheet_count <- sheet_count + 1
    }
  }
  
  saveWorkbook(wb, file.path(rates_folder, filename), overwrite = TRUE)
  cat("Excel file saved:", filename, "\n")
}

# ============================================================================
# SECTION 11: MAIN EXECUTION WITH PRE-GENERATION WORKFLOW
# ============================================================================

cat("Loading data...\n")
needed_cols <- c("Analysis", "Tests", "Batch", "Strength", "Time", 
                 "Result", "Packaging", "Group", "Condition", "Vessel")

df <- load_and_prepare_data("/mnt/LTSS_&amp;_PPQ_25_02_26.xlsx", needed_cols)
df <- df %>% filter(Group == "LTSS")
df <- df %>% rename(Dissolution = Result)
df$Dissolution <- as.numeric(df$Dissolution)

strengths <- c("ALL")
pack_types <- unique(df$Packaging)

keys_40C <- build_group_keys(df, pack_types, strengths, conditions = c("40C75RH"))[1:2,]
keys_25C <- build_group_keys(df, pack_types, strengths, conditions = c("25C60RH"))[1:2,]
keys_30C <- build_group_keys(df, pack_types, strengths, conditions = c("30C75RH"))[1:2,]

if (file.exists("/mnt/25C_Models.RData")) {
  cat("Loading pre-fitted models...\n")
  load("/mnt/25C_Models.RData")
  load("/mnt/30C_Models.RData")
  load("/mnt/40C_Models.RData")
} else {
  cat("Fitting new models...\n")
  lookup_25 <- prep_model_lookup(df, keys_25C, rates_folder = "rates")
  lookup_30 <- prep_model_lookup(df, keys_30C, rates_folder = "rates")
  lookup_40 <- prep_model_lookup(df, keys_40C, rates_folder = "rates")
  
  save(lookup_25, file = "25C_Models.RData")
  save(lookup_30, file = "30C_Models.RData")
  save(lookup_40, file = "40C_Models.RData")
}

# ============================================================================
# PRE-GENERATE ALL PREDICTIONS ONCE FOR EACH CONDITION
# ============================================================================

cat("\n\n========== PRE-GENERATING ALL PREDICTIONS ==========\n")

# 25°C: All timepoints you'll ever need
cat("\n--- Pre-generating 25C predictions ---\n")
all_timepoints_25C <- c(0, 3, 6, 9, 12, 18, 24, 27, 30)

pregenerated_predictions_25C <- list()
for (key in names(lookup_25$models)) {
  cat("\nPre-generating for:", key, "\n")
  mod <- lookup_25$models[[key]]$mod_bayes_weibull
  
  pregenerated_predictions_25C[[key]] <- generate_all_predictions_once(
    mod_bayes = mod,
    time_targets = all_timepoints_25C,
    N_sim = 7600,
    N_units = 24,
    seed = 123  # Fixed seed
  )
}

# 30°C: All timepoints
cat("\n--- Pre-generating 30C predictions ---\n")
all_timepoints_30C <- c(0, 3, 6, 12, 18, 24, 27, 30)

pregenerated_predictions_30C <- list()
for (key in names(lookup_30$models)) {
  cat("\nPre-generating for:", key, "\n")
  mod <- lookup_30$models[[key]]$mod_bayes_weibull
  
  pregenerated_predictions_30C[[key]] <- generate_all_predictions_once(
    mod_bayes = mod,
    time_targets = all_timepoints_30C,
    N_sim = 7600,
    N_units = 24,
    seed = 123
  )
}

# 40°C: All timepoints
cat("\n--- Pre-generating 40C predictions ---\n")
all_timepoints_40C <- c(0, 1, 3, 6, 9)

pregenerated_predictions_40C <- list()
for (key in names(lookup_40$models)) {
  cat("\nPre-generating for:", key, "\n")
  mod <- lookup_40$models[[key]]$mod_bayes_weibull
  
  pregenerated_predictions_40C[[key]] <- generate_all_predictions_once(
    mod_bayes = mod,
    time_targets = all_timepoints_40C,
    N_sim = 7600,
    N_units = 24,
    seed = 123
  )
}

cat("\n✓ All predictions pre-generated!\n")

# Optional: Save predictions for future reuse
save(pregenerated_predictions_25C, file = "pregenerated_predictions_25C.RData")
save(pregenerated_predictions_30C, file = "pregenerated_predictions_30C.RData")
save(pregenerated_predictions_40C, file = "pregenerated_predictions_40C.RData")

# ============================================================================
# NOW RUN ALL ANALYSES USING PRE-GENERATED PREDICTIONS
# ============================================================================

####### 25°C ANALYSES 0-18, 0-24, 0-27, 0-30 Months ############################
cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 18 Months (USING PRE-GENERATED) ==========\n")

main_outputs_25_18_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 9, 12, 18),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_25C  # USE PRE-GENERATED
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_18_months$results,
  general_overall = main_outputs_25_18_months$general_overall,
  actual_overall = main_outputs_25_18_months$actual_overall,
  overall_comparison = main_outputs_25_18_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_18Months.xlsx"
)

cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 24 Months (USING PRE-GENERATED) ==========\n")

main_outputs_25_24_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 9, 12, 18, 24),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_25C  # SAME PRE-GENERATED
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_24_months$results,
  general_overall = main_outputs_25_24_months$general_overall,
  actual_overall = main_outputs_25_24_months$actual_overall,
  overall_comparison = main_outputs_25_24_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_24Months.xlsx"
)

cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 27 Months (USING PRE-GENERATED) ==========\n")

main_outputs_25_27_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 9, 12, 18, 24, 27),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_25C  # SAME PRE-GENERATED
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_27_months$results,
  general_overall = main_outputs_25_27_months$general_overall,
  actual_overall = main_outputs_25_27_months$actual_overall,
  overall_comparison = main_outputs_25_27_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_27Months.xlsx"
)

cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 30 Months (USING PRE-GENERATED) ==========\n")

main_outputs_25_30_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 9, 12, 18, 24, 27, 30),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_25C  # SAME PRE-GENERATED
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_30_months$results,
  general_overall = main_outputs_25_30_months$general_overall,
  actual_overall = main_outputs_25_30_months$actual_overall,
  overall_comparison = main_outputs_25_30_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_30Months.xlsx"
)


####### 30°C ANALYSES 0-18, 0-24, 0-27, 0-30 Months #######
cat("\n\n========== RUNNING 30°C ANALYSIS, 0 to 18 Months (USING PRE-GENERATED) ==========\n")

main_outputs_30_18_months <- run_all_simulations_optimized(
  model_lookup = lookup_30$models,
  batch_lookup = lookup_30$batches,
  time_targets = c(0, 3, 6, 12, 18),
  rates_folder = "rates/30C",
  sim_folder = "simulated/30C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_30C
)

create_comprehensive_excel_output(
  results_list = main_outputs_30_18_months$results,
  general_overall = main_outputs_30_18_months$general_overall,
  actual_overall = main_outputs_30_18_months$actual_overall,
  overall_comparison = main_outputs_30_18_months$overall_comparison,
  rates_folder = "rates",
  filename = "30C65RH_Final_Results_18Months.xlsx"
)

cat("\n\n========== RUNNING 30°C ANALYSIS, 0 to 24 Months (USING PRE-GENERATED) ==========\n")

main_outputs_30_24_months <- run_all_simulations_optimized(
  model_lookup = lookup_30$models,
  batch_lookup = lookup_30$batches,
  time_targets = c(0, 3, 6, 12, 18, 24),
  rates_folder = "rates/30C",
  sim_folder = "simulated/30C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_30C
)

create_comprehensive_excel_output(
  results_list = main_outputs_30_24_months$results,
  general_overall = main_outputs_30_24_months$general_overall,
  actual_overall = main_outputs_30_24_months$actual_overall,
  overall_comparison = main_outputs_30_24_months$overall_comparison,
  rates_folder = "rates",
  filename = "30C65RH_Final_Results_24Months.xlsx"
)

cat("\n\n========== RUNNING 30°C ANALYSIS, 0 to 27 Months (USING PRE-GENERATED) ==========\n")

main_outputs_30_27_months <- run_all_simulations_optimized(
  model_lookup = lookup_30$models,
  batch_lookup = lookup_30$batches,
  time_targets = c(0, 3, 6, 12, 18, 24, 27),
  rates_folder = "rates/30C",
  sim_folder = "simulated/30C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_30C
)

create_comprehensive_excel_output(
  results_list = main_outputs_30_27_months$results,
  general_overall = main_outputs_30_27_months$general_overall,
  actual_overall = main_outputs_30_27_months$actual_overall,
  overall_comparison = main_outputs_30_27_months$overall_comparison,
  rates_folder = "rates",
  filename = "30C65RH_Final_Results_27Months.xlsx"
)

#### 40°C ANALYSES 0-18, 0-24, 0-27, 0-30 Months #####
cat("\n\n========== RUNNING 40°C ANALYSIS, 0 to 6 Months (USING PRE-GENERATED) ==========\n")

main_outputs_40_6Months <- run_all_simulations_optimized(
  model_lookup = lookup_40$models,
  batch_lookup = lookup_40$batches,
  time_targets = c(0, 1, 3, 6),
  rates_folder = "rates/40C",
  sim_folder = "simulated/40C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_40C
)

create_comprehensive_excel_output(
  results_list = main_outputs_40_6Months$results,
  general_overall = main_outputs_40_6Months$general_overall,
  actual_overall = main_outputs_40_6Months$actual_overall,
  overall_comparison = main_outputs_40_6Months$overall_comparison,
  rates_folder = "rates",
  filename = "40C75RH_Final_Results_6Months.xlsx"
)

cat("\n\n========== RUNNING 40°C ANALYSIS, 0 to 9 Months (USING PRE-GENERATED) ==========\n")

main_outputs_40_9Months <- run_all_simulations_optimized(
  model_lookup = lookup_40$models,
  batch_lookup = lookup_40$batches,
  time_targets = c(0, 1, 3, 6, 9),
  rates_folder = "rates/40C",
  sim_folder = "simulated/40C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_40C
)

create_comprehensive_excel_output(
  results_list = main_outputs_40_9Months$results,
  general_overall = main_outputs_40_9Months$general_overall,
  actual_overall = main_outputs_40_9Months$actual_overall,
  overall_comparison = main_outputs_40_9Months$overall_comparison,
  rates_folder = "rates",
  filename = "40C75RH_Final_Results_9Months.xlsx"
)

# ============================================================================
# VERIFICATION: Check cumulative risk is monotonic
# ============================================================================

cat("\n\n========== VERIFYING MONOTONIC CUMULATIVE RISK ==========\n")

comparison_25C <- data.frame(
  Analysis = c("18mo", "24mo", "27mo", "30m"),
  Stage2_Predicted = c(
    main_outputs_25_18_months$general_overall %>% 
      filter(Q==80, Packaging=="Bottle") %>% 
      pull(Stage2_Fail_Overall_Gen),
    main_outputs_25_24_months$general_overall %>% 
      filter(Q==80, Packaging=="Bottle") %>% 
      pull(Stage2_Fail_Overall_Gen),
    main_outputs_25_27_months$general_overall %>% 
      filter(Q==80, Packaging=="Bottle") %>% 
      pull(Stage2_Fail_Overall_Gen),  
    main_outputs_25_30_months$general_overall %>% 
      filter(Q==80, Packaging=="Bottle") %>% 
      pull(Stage2_Fail_Overall_Gen)
  ),
  Timepoints = c("0-18", "0-24", "0-27", "0-30")
)

print(comparison_25C)

if (all(diff(comparison_25C$Stage2_Predicted) >= 0)) {
  cat("\n✓ SUCCESS: Cumulative risk is monotonic for 25°C!\n")
} else {
  cat("\n✗ WARNING: Non-monotonic risk detected\n")
}


# ============================================================================
# USP 711 DISSOLUTION: LTSS vs PPQ COMPARISON (slides 7-25)
# ============================================================================
# Purpose: Compare LTSS and PPQ dissolution results
# Method: Non-parametric, batch-level analysis using batch medians
# Tests: Center (Mann-Whitney) + Variance (on raw data, accounting for batch)
# ============================================================================

library(tidyverse)
library(readxl)
library(car)

# Fix namespace conflicts
select <- dplyr::select
filter <- dplyr::filter

set.seed(123)

# ----------------------------------------------------------------------------
# 1. DATA PREPARATION
# ----------------------------------------------------------------------------

df <- read_excel("/mnt/LTSS_&amp;_PPQ_25_02_26.xlsx")


# Filter for the LTSS Blister group at 25C60RH
LTSS_Blister_0_to_18M <- df %>% 
  filter(Condition == "25C60RH" & 
           Packaging == "Blister" & 
           Group == "LTSS")

# Calculate mean and minimum per timepoint
summary_stats <- LTSS_Blister_0_to_18M %>%
  group_by(Time) %>%
  summarise(
    Mean = mean(Result, na.rm = TRUE),
    Median = median(Result, na.rm = TRUE),
    Minimum = min(Result, na.rm = TRUE)
  )

# Format mean to 4 decimal places for display
summary_stats %>%
  mutate(Mean = sprintf("%.2f", Mean)) %>%
  mutate(Median = sprintf("%.2f", Median)) %>%
  print()


# UPDATED FILTERING
# SPECIAL HANDLING: 40C75RH Bottle uses timepoints 0, 1, 3
# All other combinations use timepoints 0, 3
df_filtered <- df %>%
  filter(Group %in% c("LTSS", "PPQ")) %>%
  filter(
    (Condition == "40C75RH" & Packaging == "Bottle" & Time %in% c(0, 1, 3)) |
      (!(Condition == "40C75RH" & Packaging == "Bottle") & Time %in% c(0, 3))
  ) %>% 
  filter(!Condition %in% c("Initial", "5C"))

cat("=== DATA SUMMARY ===\n")
cat("Total observations:", nrow(df_filtered), "\n")
cat("LTSS observations:", sum(df_filtered$Group == "LTSS"), "\n")
cat("PPQ observations:", sum(df_filtered$Group == "PPQ"), "\n")
cat("\nTimepoint breakdown by Condition/Packaging:\n")
df_filtered %>%
  group_by(Condition, Packaging) %>%
  summarise(
    Timepoints = paste(sort(unique(Time)), collapse = ", "),
    N = n(),
    .groups = "drop"
  ) %>%
  print()
cat("\n")


LTSS_40C_BLISTER = df_filtered %>% filter(Condition == "25C60RH" & Packaging == "Blister" & Group == "LTSS")


# Calculate batch-level summaries
batch_summaries <- df_filtered %>%
  group_by(Condition, Packaging, Group, Batch) %>%
  summarise(
    batch_median = median(Result, na.rm = TRUE),
    batch_mean = mean(Result, na.rm = TRUE),
    batch_sd = sd(Result, na.rm = TRUE),
    batch_var = var(Result, na.rm = TRUE),
    n_obs = n(),
    .groups = "drop"
  )

# ----------------------------------------------------------------------------
# 2. ANALYSIS FUNCTION
# ----------------------------------------------------------------------------

analyze_comparison <- function(batch_data, raw_data, cond, pack) {
  
  # Extract batch medians for this combination (for center tests)
  ltss_batches <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "LTSS") %>%
    pull(batch_median)
  
  ppq_batches <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "PPQ") %>%
    pull(batch_median)
  
  # Check sufficient data
  if (length(ltss_batches) < 3 | length(ppq_batches) < 3) {
    return(tibble(
      Condition = cond, 
      Packaging = pack,
      Status = "Insufficient data"
    ))
  }
  
  n_ltss_batches <- length(ltss_batches)
  n_ppq_batches <- length(ppq_batches)
  
  # Get raw data for this combination (for variance tests AND min-max)
  raw_ltss <- raw_data %>%
    filter(Condition == cond, Packaging == pack, Group == "LTSS")
  
  raw_ppq <- raw_data %>%
    filter(Condition == cond, Packaging == pack, Group == "PPQ")
  
  n_ltss_obs <- nrow(raw_ltss)
  n_ppq_obs <- nrow(raw_ppq)
  
  # ============================================================================
  # A. DESCRIPTIVE STATISTICS
  # ============================================================================
  
  # Center (from batch medians)
  median_ltss <- median(ltss_batches)
  median_ppq <- median(ppq_batches)
  mean_ltss <- mean(ltss_batches)
  mean_ppq <- mean(ppq_batches)
  mad_ltss <- mad(ltss_batches)
  mad_ppq <- mad(ppq_batches)
  iqr_ltss <- IQR(ltss_batches)
  iqr_ppq <- IQR(ppq_batches)
  
  # Min-Max (from RAW DATA - all observations)
  min_ltss <- min(raw_ltss$Result, na.rm = TRUE)
  max_ltss <- max(raw_ltss$Result, na.rm = TRUE)
  min_ppq <- min(raw_ppq$Result, na.rm = TRUE)
  max_ppq <- max(raw_ppq$Result, na.rm = TRUE)
  
  # ============================================================================
  # B. TEST FOR CENTER (Mann-Whitney on batch medians)
  # ============================================================================
  
  mw_test <- wilcox.test(ltss_batches, ppq_batches, exact = FALSE)
  
  # Permutation test
  observed_diff <- median_ltss - median_ppq
  combined <- c(ltss_batches, ppq_batches)
  
  perm_diffs <- replicate(10000, {
    shuffled <- sample(combined)
    median(shuffled[1:n_ltss_batches]) - median(shuffled[(n_ltss_batches+1):(n_ltss_batches+n_ppq_batches)])
  })
  
  perm_p <- mean(abs(perm_diffs) >= abs(observed_diff))
  
  # ============================================================================
  # C. VARIANCE COMPARISON (Using RAW DATA - NOT batch medians)
  # ============================================================================
  
  # Combine raw data for variance tests
  raw_combined <- bind_rows(
    raw_ltss %>% mutate(Group_label = "LTSS"),
    raw_ppq %>% mutate(Group_label = "PPQ")
  )
  
  # ✅ VARIANCE TEST 1: Fligner-Killeen (on RAW data) - with error handling
  fk_test <- tryCatch(
    fligner.test(Result ~ Group_label, data = raw_combined),
    error = function(e) list(p.value = NA)
  )
  
  # ✅ VARIANCE TEST 2: Levene's test (on RAW data) - with error handling
  levene_test <- tryCatch(
    leveneTest(Result ~ factor(Group_label), data = raw_combined, center = median),
    error = function(e) data.frame(`Pr(>F)` = NA, check.names = FALSE)
  )
  levene_p <- levene_test$`Pr(>F)`[1]
  
  # Within-batch variance comparison
  # Get batch variances for each group
  ltss_batch_vars <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "LTSS") %>%
    pull(batch_var) %>%
    na.omit()
  
  ppq_batch_vars <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "PPQ") %>%
    pull(batch_var) %>%
    na.omit()
  
  # Average within-batch variance
  avg_within_var_ltss <- mean(ltss_batch_vars)
  avg_within_var_ppq <- mean(ppq_batch_vars)
  
  # Test if within-batch variances differ between groups (non-parametric) - with error handling
  if (length(ltss_batch_vars) >= 3 & length(ppq_batch_vars) >= 3) {
    within_var_test <- tryCatch(
      wilcox.test(ltss_batch_vars, ppq_batch_vars),
      error = function(e) list(p.value = NA)
    )
  } else {
    within_var_test <- list(p.value = NA)
  }
  
  # ✅ Overall variance (from RAW data) - with division by zero protection
  overall_var_ltss <- var(raw_ltss$Result, na.rm = TRUE)
  overall_var_ppq <- var(raw_ppq$Result, na.rm = TRUE)
  overall_var_ratio <- if (!is.na(overall_var_ltss) && overall_var_ltss > 0) {
    overall_var_ppq / overall_var_ltss
  } else {
    NA
  }
  
  # Within-batch variance ratio - with division by zero protection
  within_var_ratio <- if (!is.na(avg_within_var_ltss) && avg_within_var_ltss > 0) {
    avg_within_var_ppq / avg_within_var_ltss
  } else {
    NA
  }
  
  # ============================================================================
  # D. BATCH OVERLAP
  # ============================================================================
  
  ltss_range <- range(ltss_batches)
  ppq_range <- range(ppq_batches)
  
  ppq_in_ltss <- sum(ppq_batches >= ltss_range[1] & ppq_batches <= ltss_range[2])
  ltss_in_ppq <- sum(ltss_batches >= ppq_range[1] & ltss_batches <= ppq_range[2])
  
  overlap_pct <- mean(c(ppq_in_ltss / n_ppq_batches * 100, ltss_in_ppq / n_ltss_batches * 100))
  
  # ============================================================================
  # E. USP 711 COMPLIANCE
  # ============================================================================
  
  ltss_q80 <- sum(ltss_batches >= 80) / n_ltss_batches * 100
  ppq_q80 <- sum(ppq_batches >= 80) / n_ppq_batches * 100
  
  # ============================================================================
  # F. INTERPRETATION
  # ============================================================================
  
  # Center difference
  center_different <- (!is.na(mw_test$p.value) && mw_test$p.value < 0.05) & 
    (!is.na(perm_p) && perm_p < 0.05)
  
  if (!center_different) {
    center_interpretation <- "✅ No significant difference in center"
  } else if (abs(observed_diff) < 5) {
    center_interpretation <- "⚠️ Statistically different but small effect"
  } else {
    center_interpretation <- "❌ Significantly different"
  }
  
  # Variance difference (using raw data tests) - with NA handling
  variance_different <- (!is.na(fk_test$p.value) && fk_test$p.value < 0.05) & 
    (!is.na(levene_p) && levene_p < 0.05)
  
  if (!variance_different) {
    variance_interpretation <- "✅ No significant difference in variance"
  } else if (!is.na(overall_var_ratio) && overall_var_ratio > 0.5 & overall_var_ratio < 2.0) {
    variance_interpretation <- "⚠️ Statistically different but ratio acceptable (0.5-2.0)"
  } else {
    variance_interpretation <- "❌ Variance significantly different"
  }
  
  # Within-batch variance interpretation
  if (!is.na(within_var_test$p.value) && within_var_test$p.value > 0.05) {
    within_var_interpretation <- "✅ Within-batch variances similar"
  } else if (!is.na(within_var_test$p.value)) {
    within_var_interpretation <- "⚠️ Within-batch variances differ"
  } else {
    within_var_interpretation <- "⚠️ Insufficient data for within-batch comparison"
  }
  
  # Overall
  if (!center_different & !variance_different) {
    overall <- "✅ COMPARABLE - No significant differences"
  } else if (!center_different & variance_different) {
    overall <- "⚠️ REVIEW - Same center but different variance"
  } else if (center_different & !variance_different) {
    overall <- "⚠️ REVIEW - Different center but same variance"
  } else {
    overall <- "❌ DIFFERENT - Both center and variance differ"
  }
  
  # ============================================================================
  # G. RETURN RESULTS
  # ============================================================================
  
  tibble(
    Condition = cond,
    Packaging = pack,
    
    # Sample sizes
    n_batches_LTSS = n_ltss_batches,
    n_batches_PPQ = n_ppq_batches,
    n_obs_LTSS = n_ltss_obs,
    n_obs_PPQ = n_ppq_obs,
    
    # Center statistics (from batch medians)
    median_LTSS = round(median_ltss, 2),
    median_PPQ = round(median_ppq, 2),
    median_difference = round(observed_diff, 2),
    mean_LTSS = round(mean_ltss, 2),
    mean_PPQ = round(mean_ppq, 2),
    
    # Range (min-max from RAW DATA)
    min_LTSS_raw = round(min_ltss, 2),
    max_LTSS_raw = round(max_ltss, 2),
    min_PPQ_raw = round(min_ppq, 2),
    max_PPQ_raw = round(max_ppq, 2),
    
    # Spread statistics
    MAD_LTSS = round(mad_ltss, 2),
    MAD_PPQ = round(mad_ppq, 2),
    IQR_LTSS = round(iqr_ltss, 2),
    IQR_PPQ = round(iqr_ppq, 2),
    
    # Variance (from raw data - NOT batch medians)
    overall_variance_LTSS = round(overall_var_ltss, 2),
    overall_variance_PPQ = round(overall_var_ppq, 2),
    overall_var_ratio_PPQ_vs_LTSS = if (!is.na(overall_var_ratio)) round(overall_var_ratio, 2) else NA,
    
    # Within-batch variance
    avg_within_batch_var_LTSS = round(avg_within_var_ltss, 2),
    avg_within_batch_var_PPQ = round(avg_within_var_ppq, 2),
    within_batch_var_ratio = if (!is.na(within_var_ratio)) round(within_var_ratio, 2) else NA,
    
    # Tests for center (on batch medians)
    mann_whitney_p = round(mw_test$p.value, 4),
    permutation_p = round(perm_p, 4),
    
    # Tests for variance (on RAW data - NOT batch medians)
    fligner_killeen_p = if (!is.na(fk_test$p.value)) round(fk_test$p.value, 4) else NA,
    levene_p = if (!is.na(levene_p)) round(levene_p, 4) else NA,
    within_batch_var_test_p = if (!is.na(within_var_test$p.value)) round(within_var_test$p.value, 4) else NA,
    
    # Overlap
    batch_overlap_pct = round(overlap_pct, 1),
    
    # USP 711
    LTSS_Q80_pct = round(ltss_q80, 1),
    PPQ_Q80_pct = round(ppq_q80, 1),
    
    # Interpretation
    center_interpretation = center_interpretation,
    variance_interpretation = variance_interpretation,
    within_var_interpretation = within_var_interpretation,
    overall = overall
  )
}

# ----------------------------------------------------------------------------
# 3. RUN ANALYSIS
# ----------------------------------------------------------------------------

combinations <- batch_summaries %>%
  distinct(Condition, Packaging)

results <- combinations %>%
  pmap_dfr(~ analyze_comparison(batch_summaries, df_filtered, ..1, ..2))

# ----------------------------------------------------------------------------
# 4. DISPLAY RESULTS
# ----------------------------------------------------------------------------

cat("\n\n")
cat("============================================================\n")
cat("  LTSS vs PPQ COMPARISON (Batch-Level, Non-Parametric)\n")
cat("============================================================\n\n")

cat("=== CENTER COMPARISON (Using Batch Medians) ===\n\n")
results %>% 
  select(Condition, Packaging, n_batches_LTSS, n_batches_PPQ, 
         median_LTSS, median_PPQ, median_difference,
         min_LTSS_raw, max_LTSS_raw, min_PPQ_raw, max_PPQ_raw,
         mann_whitney_p, center_interpretation) %>%
  print()

cat("\n\n=== VARIANCE COMPARISON (Using Raw Data - NOT Batch Medians) ===\n\n")
results %>%
  select(Condition, Packaging, 
         overall_variance_LTSS, overall_variance_PPQ, overall_var_ratio_PPQ_vs_LTSS,
         avg_within_batch_var_LTSS, avg_within_batch_var_PPQ, within_batch_var_ratio,
         fligner_killeen_p, levene_p, within_batch_var_test_p,
         variance_interpretation, within_var_interpretation) %>%
  print()

cat("\n\n=== OVERALL SUMMARY ===\n\n")
results %>%
  select(Condition, Packaging, 
         center_interpretation, variance_interpretation, overall) %>%
  print()

cat("\n\n=== USP 711 COMPLIANCE ===\n\n")
results %>%
  select(Condition, Packaging, LTSS_Q80_pct, PPQ_Q80_pct) %>%
  print()

# Save results
write_csv(results, "LTSS_vs_PPQ_simple_comparison.csv")

# ----------------------------------------------------------------------------
# 5. VISUALIZATIONS
# ----------------------------------------------------------------------------

# Plot 2: Variance Ratio (overall and within-batch)
variance_ratio_data <- results %>%
  select(Condition, Packaging, overall_var_ratio_PPQ_vs_LTSS, within_batch_var_ratio) %>%
  pivot_longer(cols = -c(Condition, Packaging),
               names_to = "Ratio_Type",
               values_to = "Ratio") %>%
  mutate(Ratio_Type = factor(Ratio_Type,
                             levels = c("overall_var_ratio_PPQ_vs_LTSS", "within_batch_var_ratio"),
                             labels = c("Overall Variance", "Within-Batch Variance")))

p2 <- ggplot(variance_ratio_data, 
             aes(x = Ratio, 
                 y = reorder(paste(Condition, Packaging, sep="/"), Ratio))) +
  geom_vline(xintercept = 1, linetype = "solid", color = "black", linewidth = 1) +
  geom_vline(xintercept = c(0.5, 2.0), linetype = "dashed", color = "darkgreen") +
  geom_point(aes(color = Ratio_Type), size = 4) +
  scale_color_manual(values = c("Overall Variance" = "#e74c3c", 
                                "Within-Batch Variance" = "#3498db")) +
  labs(
    title = "Variance Comparison: PPQ vs LTSS Ratio",
    subtitle = "Green lines = 0.5-2.0 acceptable range | Ratio = 1.0 = equal variance",
    x = "Variance Ratio (PPQ / LTSS)",
    y = "Condition / Packaging",
    color = "Variance Type"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave("variance_comparison.png", p2, width = 12, height = 8, dpi = 300)


# Plot 3: Overall Summary
p3 <- ggplot(results, aes(x = paste(Condition, Packaging, sep="/"), 
                          y = 1, fill = overall)) +
  geom_tile(color = "white", linewidth = 2) +
  scale_fill_manual(values = c(
    "✅ COMPARABLE - No significant differences" = "#2ecc71",
    "⚠️ REVIEW - Same center but different variance" = "#f39c12",
    "⚠️ REVIEW - Different center but same variance" = "#f39c12",
    "❌ DIFFERENT - Both center and variance differ" = "#e74c3c"
  )) +
  coord_flip() +
  labs(
    title = "Overall Comparison: LTSS vs PPQ",
    x = "Condition / Packaging",
    y = "",
    fill = "Overall Assessment"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "bottom"
  )

ggsave("overall_summary.png", p3, width = 10, height = 8, dpi = 300)

# Plot 4: USP Compliance
compliance_long <- results %>%
  select(Condition, Packaging, LTSS_Q80_pct, PPQ_Q80_pct) %>%
  pivot_longer(cols = c(LTSS_Q80_pct, PPQ_Q80_pct),
               names_to = "Group", values_to = "Compliance_pct") %>%
  mutate(Group = str_remove(Group, "_Q80_pct"))

p4 <- ggplot(compliance_long, 
             aes(x = paste(Condition, Packaging, sep="/"), 
                 y = Compliance_pct, fill = Group)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "darkgreen") +
  geom_text(aes(label = paste0(round(Compliance_pct, 1), "%")),
            position = position_dodge(width = 0.7), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  coord_flip() +
  ylim(0, 105) +
  labs(
    title = "USP 711 Compliance: % Batches Meeting Q≥80%",
    x = "Condition / Packaging",
    y = "% Batches ≥80%",
    fill = "Group"
  ) +
  theme_bw()

ggsave("usp711_compliance.png", p4, width = 10, height = 8, dpi = 300)

# ----------------------------------------------------------------------------
# NEW: Plot 5 & 6: SEPARATE Violin Plots for Bottle and Blister with P-values
# ----------------------------------------------------------------------------

# Prepare data for violin plot - KEEP ORIGINAL PACKAGING NAMES FROM DATA
violin_data <- df_filtered %>%
  mutate(
    Group = factor(Group, levels = c("LTSS", "PPQ")),
    # Order conditions logically - CORRECTED TO 30C75RH
    Condition = factor(Condition, levels = c("25C60RH", "30C75RH", "40C75RH"))
  )

# Check unique packaging values
cat("\nUnique Packaging values in data:\n")
print(unique(violin_data$Packaging)) packaging values
cat("\nUnique Packaging values in data:\n")
print(unique(violin_data$Packaging))
# Calculate summary statistics for median lines and sample sizes
# UPDATED: Add batch counts
violin_summary <- violin_data %>%
  group_by(Condition, Packaging, Group) %>%
  summarise(
    median_val = median(Result, na.rm = TRUE),
    mean_val = mean(Result, na.rm = TRUE),
    n_obs = n(),
    n_batches = n_distinct(Batch),  # ADD: Count unique batches
    .groups = "drop"
  )

# Prepare p-value labels for annotation
pvalue_labels <- results %>%
  mutate(
    mw_label = paste0("Mann-Whitney p = ", format(mann_whitney_p, digits = 3)),
    fk_label = paste0("Fligner-Killeen p = ", format(fligner_killeen_p, digits = 3)),
    combined_label = paste0(mw_label, "\n", fk_label)
  ) %>%
  select(Condition, Packaging, combined_label, mann_whitney_p, fligner_killeen_p)

# ============================================================================
# PLOT 5: BLISTERS ONLY
# ============================================================================

violin_data_blister <- violin_data %>% filter(Packaging == "Blister")
violin_summary_blister <- violin_summary %>% filter(Packaging == "Blister")
pvalue_labels_blister <- pvalue_labels %>% filter(Packaging == "Blister")

p5_blister <- ggplot(violin_data_blister, aes(x = Group, y = Result, fill = Group)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.3, size = 2) +
  
  # Add horizontal median lines for LTSS
  geom_segment(data = violin_summary_blister %>% filter(Group == "LTSS"),
               aes(x = 0.7, xend = 1.3, y = median_val, yend = median_val),
               color = "#2C5AA0", linewidth = 1.2, linetype = "solid") +
  
  # Add horizontal median lines for PPQ
  geom_segment(data = violin_summary_blister %>% filter(Group == "PPQ"),
               aes(x = 1.7, xend = 2.3, y = median_val, yend = median_val),
               color = "#D35400", linewidth = 1.2, linetype = "solid") +
  
  # UPDATED: Add sample size labels with batch counts
  geom_text(data = violin_summary_blister,
            aes(x = Group, y = Inf, 
                label = paste0("N=", n_obs, " (", n_batches, " batches)")),
            vjust = 1.5, size = 3.5, fontface = "bold") +
  
  geom_hline(yintercept = 80, linetype = "dashed", color = "red", linewidth = 0.8) +
  scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  
  facet_grid(. ~ Condition, scales = "free_y") +
  
  labs(
    title = "Distribution Comparison: LTSS vs PPQ - BLISTERS ONLY",
    subtitle = "Thick horizontal lines = median | Red dashed line = 80% threshold | Timepoints: 0, 3",
    x = "Group",
    y = "Dissolution Result (%)",
    fill = "Group"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 11),
    strip.background = element_rect(fill = "lightblue"),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines"),
    plot.margin = margin(10, 10, 40, 10)  # Extra bottom margin for p-values
  )

ggsave("violin_plot_BLISTERS.png", p5_blister, width = 12, height = 7, dpi = 300)

# ============================================================================
# PLOT 6: BOTTLES ONLY (using "Bottle" singular as in the data)
# ============================================================================

violin_data_bottles <- violin_data %>% filter(Packaging == "Bottle")
violin_summary_bottles <- violin_summary %>% filter(Packaging == "Bottle")
pvalue_labels_bottles <- pvalue_labels %>% filter(Packaging == "Bottle")

p6_bottles <- ggplot(violin_data_bottles, aes(x = Group, y = Result, fill = Group)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.3, size = 2) +
  
  # Add horizontal median lines for LTSS
  geom_segment(data = violin_summary_bottles %>% filter(Group == "LTSS"),
               aes(x = 0.7, xend = 1.3, y = median_val, yend = median_val),
               color = "#2C5AA0", linewidth = 1.2, linetype = "solid") +
  
  # Add horizontal median lines for PPQ
  geom_segment(data = violin_summary_bottles %>% filter(Group == "PPQ"),
               aes(x = 1.7, xend = 2.3, y = median_val, yend = median_val),
               color = "#D35400", linewidth = 1.2, linetype = "solid") +
  
  # UPDATED: Add sample size labels with batch counts
  geom_text(data = violin_summary_bottles,
            aes(x = Group, y = Inf, 
                label = paste0("N=", n_obs, " (", n_batches, " batches)")),
            vjust = 1.5, size = 3.5, fontface = "bold") +
  
  
  geom_hline(yintercept = 80, linetype = "dashed", color = "red", linewidth = 0.8) +
  scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  
  facet_grid(. ~ Condition, scales = "free_y") +
  
  labs(
    title = "Distribution Comparison: LTSS vs PPQ - BOTTLES ONLY",
    subtitle = "Thick horizontal lines = median | Red dashed line = 80% threshold | NOTE: 40C75RH uses timepoints 0,1,3; others use 0,3",
    x = "Group",
    y = "Dissolution Result (%)",
    fill = "Group"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 11),
    strip.background = element_rect(fill = "lightgreen"),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1, "lines"),
    plot.margin = margin(10, 10, 40, 10)  # Extra bottom margin for p-values
  )

ggsave("violin_plot_BOTTLES.png", p6_bottles, width = 12, height = 7, dpi = 300)

p5_blister
p6_bottles
# Alternative: Individual plots still available
combinations_list <- violin_data %>%
  distinct(Condition, Packaging) %>%
  arrange(Condition, Packaging)

for (i in 1:nrow(combinations_list)) {
  
  cond <- as.character(combinations_list$Condition[i])
  pack <- as.character(combinations_list$Packaging[i])
  
  combo_data <- violin_data %>% 
    filter(Condition == cond, Packaging == pack)
  
  combo_summary <- violin_summary %>% 
    filter(Condition == cond, Packaging == pack)
  
  combo_pvalues <- pvalue_labels %>%
    filter(Condition == cond, Packaging == pack)
  
  combo_label <- paste(cond, pack, sep = " / ")
  
  # Check if this is 40C75RH Bottle to add note
  timepoint_note <- if(cond == "40C75RH" && pack == "Bottle") {
    "Timepoints: 0, 1, 3"
  } else {
    "Timepoints: 0, 3"
  }
  
  p_individual <- ggplot(combo_data, aes(x = Group, y = Result, fill = Group)) +
    geom_violin(alpha = 0.6, trim = FALSE, linewidth = 1) +
    geom_boxplot(width = 0.3, alpha = 0.8, outlier.shape = NA) +
    geom_jitter(width = 0.15, alpha = 0.5, size = 2) +
    
    # Add horizontal median lines for LTSS
    geom_segment(data = combo_summary %>% filter(Group == "LTSS"),
                 aes(x = 0.65, xend = 1.35, y = median_val, yend = median_val),
                 color = "#2C5AA0", linewidth = 1.5, linetype = "solid") +
    
    # Add horizontal median lines for PPQ
    geom_segment(data = combo_summary %>% filter(Group == "PPQ"),
                 aes(x = 1.65, xend = 2.35, y = median_val, yend = median_val),
                 color = "#D35400", linewidth = 1.5, linetype = "solid") +
    
    # Add median value labels
    geom_text(data = combo_summary,
              aes(x = Group, y = median_val, 
                  label = paste0("Median: ", round(median_val, 1), "%")),
              vjust = -1, size = 4, fontface = "bold", color = "black") +
    
    # UPDATED: Add sample size labels at top with batch counts
    geom_text(data = combo_summary,
              aes(x = Group, y = Inf, 
                  label = paste0("N = ", n_obs, " (", n_batches, " batches)")),
              vjust = 2, size = 4.5, fontface = "bold") +
    
    # Add p-value text box
    annotate("text", x = 1.5, y = Inf, 
             label = combo_pvalues$combined_label,
             vjust = 5, size = 3.5, fontface = "bold", color = "darkblue") +
    
    geom_hline(yintercept = 80, linetype = "dashed", color = "red", linewidth = 1) +
    scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
    labs(
      title = paste("LTSS vs PPQ:", combo_label),
      subtitle = paste0("Thick horizontal lines = median | Points = raw data | Red line = 80% threshold | ", timepoint_note),
      x = "Group",
      y = "Dissolution Result (%)",
      fill = "Group"
    ) +
    theme_bw() +
    theme(
      legend.position = "right",
      plot.title = element_text(face = "bold", size = 14),
      axis.title = element_text(size = 12)
    )
  
  # Create safe filename
  safe_filename <- paste0("violin_", cond, "_", pack, ".png")
  ggsave(safe_filename, p_individual, 
         width = 8, height = 6, dpi = 300)
}

# ----------------------------------------------------------------------------
# 6. FINAL SUMMARY
# ----------------------------------------------------------------------------

cat("\n\n============================================================\n")
cat("  SUMMARY\n")
cat("============================================================\n\n")

cat("✅ COMPARABLE:\n")
results %>%
  filter(str_detect(overall, "COMPARABLE")) %>%
  select(Condition, Packaging, overall) %>%
  print()

cat("\n\n⚠️ REVIEW:\n")
results %>%
  filter(str_detect(overall, "REVIEW")) %>%
  select(Condition, Packaging, overall) %>%
  print()

cat("\n\n❌ DIFFERENT:\n")
results %>%
  filter(str_detect(overall, "DIFFERENT") & !str_detect(overall, "No")) %>%
  select(Condition, Packaging, overall) %>%
  print()

cat("\n\nKey Points:\n")
cat("- Center comparison uses batch medians (non-parametric)\n")
cat("- Variance comparison uses RAW DATA (Fligner-Killeen & Levene tests)\n")
cat("- Min-Max calculated from all raw observations (not batch summaries)\n")
cat("- Within-batch variance shows measurement precision within batches\n")
cat("- Overall variance includes both within-batch and between-batch variation\n")
cat("- SPECIAL: 40C75RH Bottle uses timepoints 0, 1, 3 (all others use 0, 3)\n")
cat("- Excluded conditions: Initial, 5C\n\n")

cat("\nFiles generated:\n")
cat("  - LTSS_vs_PPQ_simple_comparison.csv\n")
cat("  - variance_comparison.png\n")
cat("  - overall_summary.png\n")
cat("  - usp711_compliance.png\n")
cat("  - violin_plot_BLISTERS.png (Blisters only, with p-values)\n")
cat("  - violin_plot_BOTTLES.png (Bottles only, with p-values)\n")
cat("  - violin_[Condition]_[Packaging].png (individual plots with p-values)\n\n")

cat("============================================================\n")
cat("  ANALYSIS COMPLETE\n")
cat("============================================================\n")



# ============================================================================
# SIMPLIFIED PPQ VALIDATION - USES MAIN WORKFLOW
# ============================================================================

cat("Loading data...\n")
needed_cols <- c("Analysis", "Tests", "Batch", "Strength", "Time", 
                 "Result", "Packaging", "Group", "Condition", "Vessel")

df <- load_and_prepare_data("/mnt/Final_Data_13_02_26.xlsx",  needed_cols)

ppq_data_25c <- df %>% dplyr::filter(Condition == "25C60RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Result),  # Rename to match LTSS format
    Strength = "ALL",
    Batch = as.character(trimws(Batch))
  ) %>%
  select(Batch, Strength, Time, Dissolution, Packaging, Condition, Group, Vessel)



# Create a NEW model_lookup that points to PPQ data but uses LTSS models
ppq_lookup_25 <- list()
for (key in names(lookup_25$models)) {
  parsed <- parse_key(key)
  packaging <- parsed$packaging
  condition <- parsed$condition
  strength <- parsed$strength
  
  # Get PPQ data for this combination
  ppq_sub <- ppq_data_25c %>%
    filter(Packaging == packaging, Condition == condition)
  if (strength != "ALL") ppq_sub <- ppq_sub %>% filter(Strength == strength)
  
  if (nrow(ppq_sub) > 0) {
    ppq_lookup_25[[key]] <- list(
      mod_bayes_weibull = lookup_25$models[[key]]$mod_bayes_weibull,  # USE LTSS MODEL
      df_used = ppq_sub  # BUT PPQ DATA
    )
  }
}

# Run the SAME workflow with PPQ data
ppq_results_25c <- run_all_simulations_optimized(
  model_lookup = ppq_lookup_25,  # Models from LTSS, data from PPQ
  batch_lookup = lapply(ppq_lookup_25, function(x) unique(x$df_used$Batch)),
  time_targets = c(0, 3),  # Or whatever timepoints PPQ has
  rates_folder = "rates/PPQ_25C",
  sim_folder = "simulated/PPQ_25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

# Save results using the SAME function
create_comprehensive_excel_output(
  results_list = ppq_results_25c$results,
  general_overall = ppq_results_25c$general_overall,
  actual_overall = ppq_results_25c$actual_overall,
  overall_comparison = ppq_results_25c$overall_comparison,
  rates_folder = "rates",
  filename = "PPQ_25C_Validation.xlsx"
)


# ============================================================================
# REPEAT FOR 30°C AND 40°C
# ============================================================================

cat("\n\n========== PPQ VALIDATION - 30°C ==========\n")

ppq_data_30c <- df %>% dplyr::filter(Condition == "30C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Result),  # Rename to match LTSS format
    Strength = "ALL",
    Batch = as.character(trimws(Batch))
  ) %>%
  select(Batch, Strength, Time, Dissolution, Packaging, Condition, Group, Vessel)

ppq_lookup_30 <- list()
for (key in names(lookup_30$models)) {
  parsed <- parse_key(key)
  ppq_sub <- ppq_data_30c %>%
    filter(Packaging == parsed$packaging, Condition == parsed$condition)
  if (parsed$strength != "ALL") ppq_sub <- ppq_sub %>% filter(Strength == parsed$strength)
  
  if (nrow(ppq_sub) > 0) {
    ppq_lookup_30[[key]] <- list(
      mod_bayes_weibull = lookup_30$models[[key]]$mod_bayes_weibull,
      df_used = ppq_sub
    )
  }
}

ppq_results_30c <- run_all_simulations_optimized(
  model_lookup = ppq_lookup_30,
  batch_lookup = lapply(ppq_lookup_30, function(x) unique(x$df_used$Batch)),
  time_targets = c(0, 3),
  rates_folder = "rates/PPQ_30C",
  sim_folder = "simulated/PPQ_30C",
  seed_val = 123
)

create_comprehensive_excel_output(
  results_list = ppq_results_30c$results,
  general_overall = ppq_results_30c$general_overall,
  actual_overall = ppq_results_30c$actual_overall,
  overall_comparison = ppq_results_30c$overall_comparison,
  rates_folder = "rates",
  filename = "PPQ_30C_Validation.xlsx"
)


cat("\n\n========== PPQ VALIDATION - 40°C ==========\n")

ppq_data_40c <- df %>% dplyr::filter(Condition == "40C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Result),  # Rename to match LTSS format
    Strength = "ALL",
    Batch = as.character(trimws(Batch))
  ) %>%
  select(Batch, Strength, Time, Dissolution, Packaging, Condition, Group, Vessel)

ppq_lookup_40 <- list()
for (key in names(lookup_40$models)) {
  parsed <- parse_key(key)
  ppq_sub <- ppq_data_40c %>%
    filter(Packaging == parsed$packaging, Condition == parsed$condition)
  if (parsed$strength != "ALL") ppq_sub <- ppq_sub %>% filter(Strength == parsed$strength)
  
  if (nrow(ppq_sub) > 0) {
    ppq_lookup_40[[key]] <- list(
      mod_bayes_weibull = lookup_40$models[[key]]$mod_bayes_weibull,
      df_used = ppq_sub
    )
  }
}

ppq_results_40c <- run_all_simulations_optimized(
  model_lookup = ppq_lookup_40,
  batch_lookup = lapply(ppq_lookup_40, function(x) unique(x$df_used$Batch)),
  time_targets = c(0, 1, 3),
  rates_folder = "rates/PPQ_40C",
  sim_folder = "simulated/PPQ_40C",
  seed_val = 123
)

create_comprehensive_excel_output(
  results_list = ppq_results_40c$results,
  general_overall = ppq_results_40c$general_overall,
  actual_overall = ppq_results_40c$actual_overall,
  overall_comparison = ppq_results_40c$overall_comparison,
  rates_folder = "rates",
  filename = "PPQ_40C_Validation.xlsx"
)

cat("\n========== ALL ANALYSES COMPLETE ==========\n")







