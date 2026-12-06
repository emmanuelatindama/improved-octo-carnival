###### PPQ - BLISTER / 25C60RH ONLY ##############################

# ============================================================================
# USP 711 DISSOLUTION STABILITY ANALYSIS WORKFLOW
# Dataset: Blister packaging, 25C60RH condition only
# Model:   Bayesian Hierarchical Normal (Gaussian)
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
  
  if (n_available < stage_n[1]) {
    return(list(stage1_fail=NA, stage2_fail=NA, stage3_fail=NA,
                overall_fail=NA, failed_at_stage=NA))
  }
  
  stage1_units <- dissolution_values[1:stage_n[1]]
  stage1_pass  <- all(stage1_units >= Q + 5, na.rm = TRUE)
  
  if (stage1_pass) {
    return(list(stage1_fail=FALSE, stage2_fail=NA, stage3_fail=NA,
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  stage1_fail <- TRUE
  
  if (any(stage1_units < Q - 25, na.rm = TRUE)) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=TRUE,
                overall_fail=TRUE, failed_at_stage=3))
  }
  
  if (any(stage1_units < Q - 15, na.rm = TRUE)) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=NA,
                overall_fail=TRUE, failed_at_stage=2))
  }
  
  if (n_available < stage_n[2]) {
    return(list(stage1_fail=TRUE, stage2_fail=NA, stage3_fail=NA,
                overall_fail=NA, failed_at_stage=NA))
  }
  
  stage2_units <- dissolution_values[1:stage_n[2]]
  stage2_pass  <- mean(stage2_units, na.rm = TRUE) >= Q &&
    all(stage2_units >= Q - 15, na.rm = TRUE)
  
  if (stage2_pass) {
    return(list(stage1_fail=TRUE, stage2_fail=FALSE, stage3_fail=NA,
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  stage2_fail <- TRUE
  
  n_below_15_s2   <- sum(stage2_units < (Q - 15), na.rm = TRUE)
  any_below_25_s2 <- any(stage2_units < (Q - 25), na.rm = TRUE)
  
  if (n_below_15_s2 > 2 || any_below_25_s2) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=TRUE,
                overall_fail=TRUE, failed_at_stage=3))
  }
  
  if (n_available < stage_n[3]) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=NA,
                overall_fail=NA, failed_at_stage=NA))
  }
  
  stage3_units <- dissolution_values[1:stage_n[3]]
  n_below_15   <- sum(stage3_units < (Q - 15), na.rm = TRUE)
  stage3_pass  <- mean(stage3_units, na.rm = TRUE) >= Q &&
    n_below_15 <= 2 &&
    all(stage3_units >= Q - 25, na.rm = TRUE)
  
  if (stage3_pass) {
    return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=FALSE,
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  return(list(stage1_fail=TRUE, stage2_fail=TRUE, stage3_fail=TRUE,
              overall_fail=TRUE, failed_at_stage=3))
}

check_stage_failures_vectorized <- function(dissolution_matrix, Q, stage_n = c(6, 12, 24)) {
  results <- t(apply(dissolution_matrix, 1, function(row) {
    res <- check_stage_failures(row, Q, stage_n)
    c(stage1       = ifelse(is.na(res$stage1_fail),    0, as.numeric(res$stage1_fail)),
      stage2       = ifelse(is.na(res$stage2_fail),    0, as.numeric(res$stage2_fail)),
      stage3       = ifelse(is.na(res$stage3_fail),    0, as.numeric(res$stage3_fail)),
      overall      = ifelse(is.na(res$overall_fail),   0, as.numeric(res$overall_fail)),
      failed_stage = ifelse(is.na(res$failed_at_stage),0, res$failed_at_stage))
  }))
  
  df <- as.data.frame(results)
  df$stage1  <- as.logical(df$stage1)
  df$stage2  <- as.logical(df$stage2)
  df$stage3  <- as.logical(df$stage3)
  df$overall <- as.logical(df$overall)
  return(df)
}

calculate_stage_probabilities_vectorized_robust <- function(sim_matrix, Q) {
  N_sim       <- nrow(sim_matrix)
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
  prob_stage2_cond  <- if (sum(stage2_candidates) > 0) {
    mean(stage2_fail[stage2_candidates]) * 100
  } else NA
  
  stage3_candidates <- stage1_fail & stage2_fail
  prob_stage3_cond  <- if (sum(stage3_candidates) > 0) {
    mean(stage3_fail[stage3_candidates]) * 100
  } else NA
  
  list(
    Stage1_Fail_uncond = round(prob_stage1_uncond, 6),
    Stage2_Fail_uncond = round(prob_stage2_uncond, 6),
    Stage3_Fail_uncond = round(prob_stage3_uncond, 6),
    S2_Fail_cond_S1    = round(prob_stage2_cond,   6),
    S3_Fail_cond_S2    = round(prob_stage3_cond,   6)
  )
}

# ============================================================================
# SECTION 3: DATA LOADING AND PREPARATION
# ============================================================================

load_and_prepare_data <- function(file_path, needed_cols) {
  df_raw       <- read_xlsx(file_path)
  df_raw       <- as.data.frame(df_raw)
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
    Packaging  = pack_types,
    Condition  = conditions,
    Strength   = strengths,
    stringsAsFactors = FALSE
  )
  
  keys <- rbind(
    keys,
    data.frame(
      Packaging  = rep(pack_types, each = length(conditions)),
      Condition  = rep(conditions, times = length(pack_types)),
      Strength   = "ALL",
      stringsAsFactors = FALSE
    )
  )
  
  keys$key <- paste(keys$Packaging, keys$Condition, keys$Strength, sep = "|")
  keys
}

# ============================================================================
# SECTION 4: MODEL FITTING — BAYESIAN HIERARCHICAL NORMAL (GAUSSIAN), 
# ============================================================================

fit_bayesian_skewnormal_hierarchical <- function(df_sub) {
  mu    <- mean(df_sub$Dissolution, na.rm = TRUE)
  sigma <- sd(df_sub$Dissolution,   na.rm = TRUE)
  
  priors <- c(
    set_prior(paste0("normal(", round(mu, 4), ", ", round(sigma, 4), ")"),
              class = "Intercept"),
    set_prior("normal(0, 1)",       class = "b",   coef = "Time"),
    set_prior("student_t(3, 0, 1)", class = "sd",  group = "Batch"),
    set_prior("normal(0, 0.5)",     class = "sd",  group = "Batch", coef = "Time"),
    set_prior(paste0("normal(0, ", round(sigma, 4), ")"),
              class = "sigma", lb = "0"),
    # Alpha controls skewness:
    # alpha > 0 = right skew, alpha < 0 = left skew, alpha = 0 = Normal
    # Weakly informative prior — lets the data determine the direction
    set_prior("normal(0, 2)", class = "alpha")
  )
  
  fit <- brm(
    Dissolution ~ 1 + Time + (Time | Batch),
    data    = df_sub,
    family  = skew_normal(),      # Skew-Normal family
    prior   = priors,
    chains  = 4, iter = 2400, warmup = 500, cores = 5, seed = 123,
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
      fit_bayes <- fit_bayesian_skewnormal_hierarchical(df_sub)   # ← updated call
      key       <- keys$key[i]
      
      summary_file <- file.path(
        rates_folder,
        create_filename(packaging, condition, strength, "summary", ext = ".txt")
      )
      if (!file.exists(summary_file)) {
        capture.output(summary(fit_bayes), file = summary_file)
      }
      
      model_lookup[[key]] <- list(
        mod_bayes_normal = fit_bayes,   # ← renamed from mod_bayes_weibull
        df_used          = df_sub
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
  
  newdata     <- data.frame(Batch = rep(batch, N_units), Time = rep(target_time, N_units))
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata,
                                   draws = N_sim, allow_new_levels = TRUE)
  
  list(
    sim_matrix = pred_matrix,
    pred_mean  = mean(pred_matrix),
    pred_sd    = sd(as.vector(pred_matrix))
  )
}

# ============================================================================
# SECTION 5A: PRE-GENERATION FUNCTIONS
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
      Time  = rep(tp, N_units)
    )
    all_preds[[as.character(tp)]] <- posterior_predict(
      mod_bayes,
      newdata          = newdata,
      draws            = N_sim,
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
      Time  = rep(tp, N_units)
    )
    posterior_predict(mod_bayes, newdata = newdata, draws = N_sim, allow_new_levels = TRUE)
  })
  names(all_predictions) <- as.character(time_targets)
  
  results_list <- vector("list", length(Q_vec))
  
  for (q_idx in seq_along(Q_vec)) {
    Q <- Q_vec[q_idx]
    cat("  Processing Q =", Q, "\n")
    
    ever_fail_overall <- logical(N_sim)
    ever_fail_stage1  <- logical(N_sim)
    ever_fail_stage2  <- logical(N_sim)
    ever_fail_stage3  <- logical(N_sim)
    
    for (sim_idx in 1:N_sim) {
      for (tp in time_targets) {
        pred_matrix <- all_predictions[[as.character(tp)]]
        result <- check_stage_failures(pred_matrix[sim_idx, ], Q)
        if (isTRUE(result$overall_fail)) ever_fail_overall[sim_idx] <- TRUE
        if (isTRUE(result$stage1_fail))  ever_fail_stage1[sim_idx]  <- TRUE
        if (isTRUE(result$stage2_fail))  ever_fail_stage2[sim_idx]  <- TRUE
        if (isTRUE(result$stage3_fail))  ever_fail_stage3[sim_idx]  <- TRUE
      }
    }
    
    calc_overall_stats <- function(fail_vector, N_sim) {
      n_fail   <- sum(fail_vector)
      p_fail   <- n_fail / N_sim
      se       <- sqrt(p_fail * (1 - p_fail) / N_sim)
      z        <- qnorm(0.975)
      denom    <- 1 + z^2 / N_sim
      center   <- (p_fail + z^2 / (2 * N_sim)) / denom
      margin   <- z * sqrt(p_fail * (1 - p_fail) / N_sim + z^2 / (4 * N_sim^2)) / denom
      ci_lower <- max(0, center - margin) * 100
      ci_upper <- min(1, center + margin) * 100
      list(mean = round(p_fail * 100, 4), se = round(se * 100, 4),
           ci_lower = round(ci_lower, 4), ci_upper = round(ci_upper, 4))
    }
    
    calc_sampling_variability <- function(fail_vector, N_sim, n_batches, n_resamples) {
      if (n_batches == 0) return(list(
        expected_mean = NA_real_, expected_sd = NA_real_,
        percentile_2.5 = NA_real_, percentile_25 = NA_real_,
        percentile_50 = NA_real_, percentile_75 = NA_real_,
        percentile_97.5 = NA_real_, min = NA_real_, max = NA_real_
      ))
      resampled_rates <- replicate(n_resamples, {
        sample_idx <- sample(1:N_sim, n_batches, replace = FALSE)
        mean(fail_vector[sample_idx]) * 100
      })
      list(
        expected_mean   = round(mean(resampled_rates), 4),
        expected_sd     = round(sd(resampled_rates),   4),
        percentile_2.5  = round(quantile(resampled_rates, 0.025), 4),
        percentile_25   = round(quantile(resampled_rates, 0.25),  4),
        percentile_50   = round(quantile(resampled_rates, 0.50),  4),
        percentile_75   = round(quantile(resampled_rates, 0.75),  4),
        percentile_97.5 = round(quantile(resampled_rates, 0.975), 4),
        min  = round(min(resampled_rates), 4),
        max  = round(max(resampled_rates), 4),
        rates_vector = resampled_rates
      )
    }
    
    stage1_overall  <- calc_overall_stats(ever_fail_stage1,  N_sim)
    stage2_overall  <- calc_overall_stats(ever_fail_stage2,  N_sim)
    stage3_overall  <- calc_overall_stats(ever_fail_stage3,  N_sim)
    overall_overall <- calc_overall_stats(ever_fail_overall, N_sim)
    
    cat("    Calculating expected variability for", actual_n_batches, "batches...\n")
    stage1_sampling  <- calc_sampling_variability(ever_fail_stage1,  N_sim, actual_n_batches, n_resamples)
    stage2_sampling  <- calc_sampling_variability(ever_fail_stage2,  N_sim, actual_n_batches, n_resamples)
    stage3_sampling  <- calc_sampling_variability(ever_fail_stage3,  N_sim, actual_n_batches, n_resamples)
    overall_sampling <- calc_sampling_variability(ever_fail_overall, N_sim, actual_n_batches, n_resamples)
    
    results_list[[q_idx]] <- data.frame(
      Model = "Bayesian_Normal", Q = Q,       # ← model label updated
      N_Simulations = N_sim, N_Resamples = n_resamples,
      Sample_Size_Simulated = actual_n_batches,
      Stage1_Population_Mean  = stage1_overall$mean,
      Stage1_Population_SE    = stage1_overall$se,
      Stage1_Population_CI_95 = paste0("[", stage1_overall$ci_lower, "%, ", stage1_overall$ci_upper, "%]"),
      Stage2_Population_Mean  = stage2_overall$mean,
      Stage2_Population_SE    = stage2_overall$se,
      Stage2_Population_CI_95 = paste0("[", stage2_overall$ci_lower, "%, ", stage2_overall$ci_upper, "%]"),
      Stage3_Population_Mean  = stage3_overall$mean,
      Stage3_Population_SE    = stage3_overall$se,
      Stage3_Population_CI_95 = paste0("[", stage3_overall$ci_lower, "%, ", stage3_overall$ci_upper, "%]"),
      Overall_Population_Mean  = overall_overall$mean,
      Overall_Population_SE    = overall_overall$se,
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
      Overall_Fail_Gen        = overall_overall$mean,
      N_Timepoints = length(time_targets),
      Timepoints   = paste(time_targets, collapse = ", "),
      Packaging = packaging, Condition = condition, Strength = strength,
      Type = "General_Overall",
      stringsAsFactors = FALSE
    )
  }
  
  do.call(rbind, results_list)
}

# ============================================================================
# SECTION 6A: PRE-GENERATED VERSION OF GENERAL RISK CALCULATION
# ============================================================================

calculate_general_risk_overall_pregenerated <- function(
    pregenerated_predictions,
    time_targets,
    Q_vec = c(85, 80, 75),
    N_sim = 7600, N_units = 24,
    packaging, condition, strength,
    n_resamples = 1000,
    actual_n_batches = NULL,
    actual_data = NULL
) {
  if (is.null(pregenerated_predictions)) {
    warning("No predictions provided. Returning NULL.")
    return(NULL)
  }
  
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
  
  all_predictions <- pregenerated_predictions[as.character(time_targets)]
  
  missing_tp <- time_targets[!as.character(time_targets) %in% names(pregenerated_predictions)]
  if (length(missing_tp) > 0) {
    stop("Missing pre-generated predictions for timepoints: ", paste(missing_tp, collapse = ", "))
  }
  
  results_list <- vector("list", length(Q_vec))
  
  for (q_idx in seq_along(Q_vec)) {
    Q <- Q_vec[q_idx]
    cat("  Processing Q =", Q, "\n")
    
    ever_fail_overall <- logical(N_sim)
    ever_fail_stage1  <- logical(N_sim)
    ever_fail_stage2  <- logical(N_sim)
    ever_fail_stage3  <- logical(N_sim)
    
    for (sim_idx in 1:N_sim) {
      for (tp in time_targets) {
        pred_matrix <- all_predictions[[as.character(tp)]]
        result <- check_stage_failures(pred_matrix[sim_idx, ], Q)
        if (isTRUE(result$overall_fail)) ever_fail_overall[sim_idx] <- TRUE
        if (isTRUE(result$stage1_fail))  ever_fail_stage1[sim_idx]  <- TRUE
        if (isTRUE(result$stage2_fail))  ever_fail_stage2[sim_idx]  <- TRUE
        if (isTRUE(result$stage3_fail))  ever_fail_stage3[sim_idx]  <- TRUE
      }
    }
    
    calc_overall_stats <- function(fail_vector, N_sim) {
      n_fail   <- sum(fail_vector)
      p_fail   <- n_fail / N_sim
      se       <- sqrt(p_fail * (1 - p_fail) / N_sim)
      z        <- qnorm(0.975)
      denom    <- 1 + z^2 / N_sim
      center   <- (p_fail + z^2 / (2 * N_sim)) / denom
      margin   <- z * sqrt(p_fail * (1 - p_fail) / N_sim + z^2 / (4 * N_sim^2)) / denom
      ci_lower <- max(0, center - margin) * 100
      ci_upper <- min(1, center + margin) * 100
      list(mean = round(p_fail * 100, 4), se = round(se * 100, 4),
           ci_lower = round(ci_lower, 4), ci_upper = round(ci_upper, 4))
    }
    
    calc_sampling_variability <- function(fail_vector, N_sim, n_batches, n_resamples) {
      if (n_batches == 0) return(list(
        expected_mean = NA_real_, expected_sd = NA_real_,
        percentile_2.5 = NA_real_, percentile_25 = NA_real_,
        percentile_50 = NA_real_, percentile_75 = NA_real_,
        percentile_97.5 = NA_real_, min = NA_real_, max = NA_real_
      ))
      resampled_rates <- replicate(n_resamples, {
        sample_idx <- sample(1:N_sim, n_batches, replace = FALSE)
        mean(fail_vector[sample_idx]) * 100
      })
      list(
        expected_mean   = round(mean(resampled_rates), 4),
        expected_sd     = round(sd(resampled_rates),   4),
        percentile_2.5  = round(quantile(resampled_rates, 0.025), 4),
        percentile_25   = round(quantile(resampled_rates, 0.25),  4),
        percentile_50   = round(quantile(resampled_rates, 0.50),  4),
        percentile_75   = round(quantile(resampled_rates, 0.75),  4),
        percentile_97.5 = round(quantile(resampled_rates, 0.975), 4),
        min  = round(min(resampled_rates), 4),
        max  = round(max(resampled_rates), 4),
        rates_vector = resampled_rates
      )
    }
    
    stage1_overall  <- calc_overall_stats(ever_fail_stage1,  N_sim)
    stage2_overall  <- calc_overall_stats(ever_fail_stage2,  N_sim)
    stage3_overall  <- calc_overall_stats(ever_fail_stage3,  N_sim)
    overall_overall <- calc_overall_stats(ever_fail_overall, N_sim)
    
    cat("    Calculating expected variability for", actual_n_batches, "batches...\n")
    stage1_sampling  <- calc_sampling_variability(ever_fail_stage1,  N_sim, actual_n_batches, n_resamples)
    stage2_sampling  <- calc_sampling_variability(ever_fail_stage2,  N_sim, actual_n_batches, n_resamples)
    stage3_sampling  <- calc_sampling_variability(ever_fail_stage3,  N_sim, actual_n_batches, n_resamples)
    overall_sampling <- calc_sampling_variability(ever_fail_overall, N_sim, actual_n_batches, n_resamples)
    
    results_list[[q_idx]] <- data.frame(
      Model = "Bayesian_Normal", Q = Q,       # ← model label updated
      N_Simulations = N_sim, N_Resamples = n_resamples,
      Sample_Size_Simulated = actual_n_batches,
      Stage1_Population_Mean  = stage1_overall$mean,
      Stage1_Population_SE    = stage1_overall$se,
      Stage1_Population_CI_95 = paste0("[", stage1_overall$ci_lower, "%, ", stage1_overall$ci_upper, "%]"),
      Stage2_Population_Mean  = stage2_overall$mean,
      Stage2_Population_SE    = stage2_overall$se,
      Stage2_Population_CI_95 = paste0("[", stage2_overall$ci_lower, "%, ", stage2_overall$ci_upper, "%]"),
      Stage3_Population_Mean  = stage3_overall$mean,
      Stage3_Population_SE    = stage3_overall$se,
      Stage3_Population_CI_95 = paste0("[", stage3_overall$ci_lower, "%, ", stage3_overall$ci_upper, "%]"),
      Overall_Population_Mean  = overall_overall$mean,
      Overall_Population_SE    = overall_overall$se,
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
      Overall_Fail_Gen        = overall_overall$mean,
      N_Timepoints = length(time_targets),
      Timepoints   = paste(time_targets, collapse = ", "),
      Packaging = packaging, Condition = condition, Strength = strength,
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
  if (nrow(df_sub) == 0) {
    warning("No data available for actual failure rate calculation. Returning NULL.")
    return(list(timepoint_specific = data.frame(), overall = data.frame()))
  }
  
  unique_batches <- unique(df_sub$Batch)
  if (length(unique_batches) == 0) {
    warning("No batches found in data. Returning NULL.")
    return(list(timepoint_specific = data.frame(), overall = data.frame()))
  }
  
  packaging      <- unique(df_sub$Packaging)[1]
  condition      <- unique(df_sub$Condition)[1]
  all_timepoints <- sort(unique(df_sub$Time))
  
  safe_rate <- function(x, denominator = NULL) {
    if (is.null(denominator)) {
      rate <- mean(x, na.rm = TRUE) * 100
    } else {
      n_true <- sum(x, na.rm = TRUE)
      rate   <- (n_true / denominator) * 100
    }
    if (is.nan(rate) || is.infinite(rate)) return(NA_real_)
    return(round(rate, 4))
  }
  
  get_failed_batches <- function(batch_ids, fail_vector) {
    failed_idx <- which(fail_vector == TRUE & !is.na(fail_vector))
    if (length(failed_idx) == 0) return("")
    paste(batch_ids[failed_idx], collapse = ", ")
  }
  
  results_timepoint <- list()
  results_overall   <- list()
  
  for (Q in Q_vec) {
    batch_ever_failed <- data.frame(
      Batch = unique_batches,
      Overall_Ever_Fail = FALSE, Stage1_Ever_Fail = FALSE,
      Stage2_Ever_Fail  = FALSE, Stage3_Ever_Fail  = FALSE,
      N_Timepoints_Evaluated = 0,
      stringsAsFactors = FALSE
    )
    
    for (tp in all_timepoints) {
      batch_eval_tp <- data.frame(
        Batch = unique_batches,
        Stage1_Fail = NA, Stage2_Fail = NA,
        Stage3_Fail = NA, Overall_Fail = NA,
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
        
        batch_eval_tp$Stage1_Fail[i]  <- result$stage1_fail
        batch_eval_tp$Stage2_Fail[i]  <- result$stage2_fail
        batch_eval_tp$Stage3_Fail[i]  <- result$stage3_fail
        batch_eval_tp$Overall_Fail[i] <- result$overall_fail
        
        if (isTRUE(result$overall_fail)) batch_ever_failed$Overall_Ever_Fail[i] <- TRUE
        if (isTRUE(result$stage1_fail))  batch_ever_failed$Stage1_Ever_Fail[i]  <- TRUE
        if (isTRUE(result$stage2_fail))  batch_ever_failed$Stage2_Ever_Fail[i]  <- TRUE
        if (isTRUE(result$stage3_fail))  batch_ever_failed$Stage3_Ever_Fail[i]  <- TRUE
      }
      
      n_batches <- nrow(batch_eval_tp)
      
      results_timepoint[[length(results_timepoint) + 1]] <- data.frame(
        Packaging = packaging, Condition = condition, Time = tp, Q = Q,
        Type = "Actual", N_Batches = n_batches,
        N_Stage1_Eval    = sum(!is.na(batch_eval_tp$Stage1_Fail)),
        N_Stage1_Fail    = sum(batch_eval_tp$Stage1_Fail, na.rm = TRUE),
        Rate_Stage1_Fail = safe_rate(batch_eval_tp$Stage1_Fail, denominator = n_batches),
        Batches_Stage1_Fail = get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Stage1_Fail),
        N_Stage2_Eval    = sum(!is.na(batch_eval_tp$Stage2_Fail)),
        N_Stage2_Fail    = sum(batch_eval_tp$Stage2_Fail, na.rm = TRUE),
        Rate_Stage2_Fail = safe_rate(batch_eval_tp$Stage2_Fail, denominator = n_batches),
        Batches_Stage2_Fail = get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Stage2_Fail),
        N_Stage3_Eval    = sum(!is.na(batch_eval_tp$Stage3_Fail)),
        N_Stage3_Fail    = sum(batch_eval_tp$Stage3_Fail, na.rm = TRUE),
        Rate_Stage3_Fail = safe_rate(batch_eval_tp$Stage3_Fail, denominator = n_batches),
        Batches_Stage3_Fail = get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Stage3_Fail),
        N_Overall_Eval   = sum(!is.na(batch_eval_tp$Overall_Fail)),
        N_Overall_Fail   = sum(batch_eval_tp$Overall_Fail, na.rm = TRUE),
        Rate_Overall_Fail = safe_rate(batch_eval_tp$Overall_Fail, denominator = n_batches),
        Batches_Overall_Fail = get_failed_batches(batch_eval_tp$Batch, batch_eval_tp$Overall_Fail),
        stringsAsFactors = FALSE
      )
    }
    
    n_batches_eval  <- sum(batch_ever_failed$N_Timepoints_Evaluated > 0)
    n_batches_total <- length(unique_batches)
    mean_tp         <- mean(batch_ever_failed$N_Timepoints_Evaluated)
    if (is.nan(mean_tp)) mean_tp <- NA_real_
    
    results_overall[[length(results_overall) + 1]] <- data.frame(
      Packaging = packaging, Condition = condition, Time = "Overall", Q = Q,
      Type = "Actual_Overall", N_Batches = n_batches_total,
      N_Batches_Evaluated = n_batches_eval,
      Mean_Timepoints_Per_Batch = round(mean_tp, 2),
      Timepoints_Assessed = paste(all_timepoints, collapse = ", "),
      N_Overall_Ever_Fail = sum(batch_ever_failed$Overall_Ever_Fail),
      Rate_Overall_Fail   = safe_rate(batch_ever_failed$Overall_Ever_Fail, denominator = n_batches_total),
      Batches_Overall_Ever_Fail = get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Overall_Ever_Fail),
      N_Stage1_Ever_Fail  = sum(batch_ever_failed$Stage1_Ever_Fail),
      Rate_Stage1_Fail_Overall = safe_rate(batch_ever_failed$Stage1_Ever_Fail, denominator = n_batches_total),
      Batches_Stage1_Ever_Fail = get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Stage1_Ever_Fail),
      N_Stage2_Ever_Fail  = sum(batch_ever_failed$Stage2_Ever_Fail),
      Rate_Stage2_Fail_Overall = safe_rate(batch_ever_failed$Stage2_Ever_Fail, denominator = n_batches_total),
      Batches_Stage2_Ever_Fail = get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Stage2_Ever_Fail),
      N_Stage3_Ever_Fail  = sum(batch_ever_failed$Stage3_Ever_Fail),
      Rate_Stage3_Fail_Overall = safe_rate(batch_ever_failed$Stage3_Ever_Fail, denominator = n_batches_total),
      Batches_Stage3_Ever_Fail = get_failed_batches(batch_ever_failed$Batch, batch_ever_failed$Stage3_Ever_Fail),
      stringsAsFactors = FALSE
    )
  }
  
  list(
    timepoint_specific = do.call(rbind, results_timepoint),
    overall            = do.call(rbind, results_overall)
  )
}

# ============================================================================
# SECTION 8: SIMULATION ANALYSIS
# ============================================================================

run_sim_analysis_optimized <- function(
    df_sub, packaging, condition, strength, target_time,
    rates_folder, sim_folder, mod_bayes,
    N_sim = 7600, N_units = 24, Q_vec = c(85, 80, 75),
    generate_plots = FALSE, save_simulations = FALSE,
    plots_folder = NULL
) {
  cat("\n--- Analyzing:", packaging, condition, strength, "Time =", target_time, "---\n")
  
  batch_ids        <- unique(df_sub$Batch)
  set.seed(123)
  batch_rates_list <- list()
  all_sim_data     <- list()
  plot_sim_data    <- list()
  
  for (batch in batch_ids) {
    sim_out <- simulate_batch_dissolution_bayes(mod_bayes, batch, target_time, N_sim, N_units)
    if (is.null(sim_out)) next
    
    # ── Collect rows for disk saving ──────────────────────────────────────────
    if (save_simulations) {
      sample_idx <- sample(1:N_sim, min(1000, N_sim))
      all_sim_data[[batch]] <- data.frame(
        Simulated_Dissolution = as.vector(sim_out$sim_matrix[sample_idx, ]),
        Batch = batch, stringsAsFactors = FALSE
      )
    }
    
    # ── Collect rows for plots (independent of save_simulations) ─────────────
    if (generate_plots) {
      plot_idx <- sample(1:N_sim, min(1000, N_sim))
      plot_sim_data[[batch]] <- data.frame(
        Simulated_Dissolution = as.vector(sim_out$sim_matrix[plot_idx, ]),
        Batch = batch, stringsAsFactors = FALSE
      )
    }
    
    for (Q in Q_vec) {
      stage_probs <- calculate_stage_probabilities_vectorized_robust(sim_out$sim_matrix, Q)
      batch_rates_list[[length(batch_rates_list) + 1]] <- data.frame(
        Model = "Bayesian_Normal", Batch = batch, Q = Q,   # ← label updated
        Stage1_Fail_uncond = stage_probs$Stage1_Fail_uncond,
        Stage2_Fail_uncond = stage_probs$Stage2_Fail_uncond,
        Stage3_Fail_uncond = stage_probs$Stage3_Fail_uncond,
        S2_Fail_cond_s1    = stage_probs$S2_Fail_cond_S1,
        S3_Fail_cond_S2    = stage_probs$S3_Fail_cond_S2,
        Predicted_Mean_Dissolution = round(sim_out$pred_mean, 6),
        stringsAsFactors = FALSE
      )
    }
  }
  
  batch_rates_df <- do.call(rbind, batch_rates_list)
  all_sim_df     <- if (save_simulations) do.call(rbind, all_sim_data) else NULL
  plot_sim_df    <- if (generate_plots)   do.call(rbind, plot_sim_data) else NULL
  
  general_risk_list <- list()
  for (Q in Q_vec) {
    sim_newbatch  <- simulate_batch_dissolution_bayes(mod_bayes, "newbatch",
                                                      target_time, N_sim, N_units)
    general_probs <- calculate_stage_probabilities_vectorized_robust(sim_newbatch$sim_matrix, Q)
    
    general_risk_list[[length(general_risk_list) + 1]] <- data.frame(
      Model = "Bayesian_Normal", Q = Q,       # ← label updated
      Stage1_Fail_uncond_gen  = general_probs$Stage1_Fail_uncond,
      Stage2_Fail_uncond_gen  = general_probs$Stage2_Fail_uncond,
      Stage3_Fail_uncond_gen  = general_probs$Stage3_Fail_uncond,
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
      Model = "Bayesian_Normal", Q = Q,       # ← label updated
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
  
  df_timepoint <- df_sub %>% filter(Time == target_time)
  
  if (nrow(df_timepoint) == 0) {
    cat("  WARNING: No actual data for Time =", target_time, ". Skipping actual calculations.\n")
    actual_fail_rates <- data.frame()
  } else {
    actual_results    <- calculate_actual_failure_rates_unified(df_sub = df_timepoint, Q_vec = Q_vec)
    actual_fail_rates <- actual_results$timepoint_specific
  }
  
  if (nrow(actual_fail_rates) == 0) {
    comp_summary <- general_risk_df %>%
      left_join(summary_stats_df, by = c("Model", "Q", "Packaging", "Condition", "Strength", "Time")) %>%
      mutate(
        Predicted_Stage1 = Stage1_Fail_uncond_gen,
        Min_Stage1 = Stage1_Fail_uncond_min_batch, Max_Stage1 = Stage1_Fail_uncond_Max_batch,
        Actual_Stage1 = NA_real_,
        Predicted_Stage2 = Stage2_Fail_uncond_gen,
        Min_Stage2 = Stage2_Fail_uncond_Min_batch, Max_Stage2 = Stage2_Fail_uncond_Max_batch,
        Actual_Stage2 = NA_real_,
        Predicted_Stage3 = Stage3_Fail_uncond_gen,
        Min_Stage3 = Stage3_Fail_uncond_Min_batch, Max_Stage3 = Stage3_Fail_uncond_Max_batch,
        Actual_Stage3 = NA_real_,
        Cond_Stage2 = Stage2_Fail_Cond_S1_gen,
        Cond_Stage3 = Stage3_Fail_Cond_S2_gen
      ) %>%
      select(Model, Q,
             Predicted_Stage1, Min_Stage1, Max_Stage1, Actual_Stage1,
             Predicted_Stage2, Min_Stage2, Max_Stage2, Actual_Stage2,
             Predicted_Stage3, Min_Stage3, Max_Stage3, Actual_Stage3,
             Cond_Stage2, Cond_Stage3, everything())
  } else {
    comp_summary <- general_risk_df %>%
      left_join(summary_stats_df, by = c("Model", "Q", "Packaging", "Condition", "Strength", "Time")) %>%
      left_join(actual_fail_rates, by = c("Packaging", "Condition", "Time", "Q")) %>%
      rename(
        Predicted_Stage1 = Stage1_Fail_uncond_gen,
        Min_Stage1 = Stage1_Fail_uncond_min_batch, Max_Stage1 = Stage1_Fail_uncond_Max_batch,
        Actual_Stage1 = Rate_Stage1_Fail,
        Predicted_Stage2 = Stage2_Fail_uncond_gen,
        Min_Stage2 = Stage2_Fail_uncond_Min_batch, Max_Stage2 = Stage2_Fail_uncond_Max_batch,
        Actual_Stage2 = Rate_Stage2_Fail,
        Predicted_Stage3 = Stage3_Fail_uncond_gen,
        Min_Stage3 = Stage3_Fail_uncond_Min_batch, Max_Stage3 = Stage3_Fail_uncond_Max_batch,
        Actual_Stage3 = Rate_Stage3_Fail,
        Cond_Stage2 = Stage2_Fail_Cond_S1_gen,
        Cond_Stage3 = Stage3_Fail_Cond_S2_gen
      ) %>%
      select(Model, Q,
             Predicted_Stage1, Min_Stage1, Max_Stage1, Actual_Stage1,
             Predicted_Stage2, Min_Stage2, Max_Stage2, Actual_Stage2,
             Predicted_Stage3, Min_Stage3, Max_Stage3, Actual_Stage3,
             Cond_Stage2, Cond_Stage3, everything())
  }
  
  comp_dt <- as.data.table(comp_summary)
  
  uncond <- copy(comp_dt)
  uncond[, Result_Type := "Unconditional"]
  uncond[, c("Cond_Stage2", "Cond_Stage3") := NULL]
  
  cond <- comp_dt[, .(
    Result_Type  = "Conditional",
    Model = Model, Q = Q,
    Predicted_Stage1 = NA_real_, Min_Stage1 = NA_real_, Max_Stage1 = NA_real_, Actual_Stage1 = NA_real_,
    Predicted_Stage2 = Cond_Stage2, Min_Stage2 = NA_real_, Max_Stage2 = NA_real_, Actual_Stage2 = NA_real_,
    Predicted_Stage3 = Cond_Stage3, Min_Stage3 = NA_real_, Max_Stage3 = NA_real_, Actual_Stage3 = NA_real_
  )]
  
  metadata_cols <- setdiff(names(uncond), c("Result_Type", "Model", "Q",
                                            grep("Stage", names(uncond), value = TRUE)))
  for (col in metadata_cols) {
    if (col %in% names(comp_dt)) cond[, (col) := comp_dt[[col]]]
  }
  
  comp_summary_conditional <- rbindlist(list(uncond, cond), fill = TRUE, use.names = TRUE)
  desired_col_order <- intersect(c("Result_Type", names(comp_summary)), names(comp_summary_conditional))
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
  
  # ── Generate diagnostic plots ──────────────────────────────────────────────
  if (generate_plots && !is.null(plot_sim_df) && nrow(plot_sim_df) > 0) {
    
    resolved_plots_folder <- if (!is.null(plots_folder)) {
      plots_folder
    } else {
      file.path(sim_folder, "plots")
    }
    
    file_prefix <- gsub("[^A-Za-z0-9_]", "_",
                        paste(packaging, condition, strength,
                              paste0("Time", target_time), sep = "_"))
    
    actual_for_plot <- if (nrow(df_timepoint) > 0) df_timepoint else NULL
    
    create_diagnostic_plots(
      sim_data    = plot_sim_df,
      actual_data = actual_for_plot,
      Q_vec       = Q_vec,
      save_folder = resolved_plots_folder,
      file_prefix = file_prefix,
      packaging   = packaging,
      condition   = condition,
      strength    = strength,
      target_time = target_time
    )
  }
  
  return(list(
    batch_rates     = batch_rates_df,
    general_risk    = general_risk_df,
    batch_stats     = summary_stats_df,
    actual_rates    = actual_fail_rates,
    comparison      = comp_summary,
    comparison_cond = comp_summary_conditional,
    simulated_data  = all_sim_df
  ))
}

# ============================================================================
# SECTION 8A: DIAGNOSTIC PLOT GENERATION
# ============================================================================

create_diagnostic_plots <- function(sim_data, actual_data, Q_vec,
                                    save_folder, file_prefix,
                                    packaging, condition, strength, target_time) {
  ensure_dir(save_folder)
  
  theme_custom <- theme_bw(base_size = 7, base_family = "Segoe UI") +
    theme(panel.grid.major.x = element_blank())
  
  colors_q <- c("#0072B2", "#E69F00", "#56B4E9")
  
  # ── Plot 1: Overall simulated distribution ─────────────────────────────────
  p1 <- ggplot(sim_data, aes(x = factor(1), y = Simulated_Dissolution)) +
    geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors_q) +
    annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec),
             hjust = 0, color = colors_q, family = "Segoe UI", size = 2.5) +
    labs(x = "Simulated Samples", y = "Dissolution (%)",
         title = paste0("Simulated Dissolution (Bayesian Hierarchical Normal)\n",  # ← updated
                        packaging, " | ", condition, " | ", strength,
                        " | Time=", target_time)) +
    theme_custom +
    theme(axis.text.x = element_blank())
  
  ggsave(file.path(save_folder, paste0(file_prefix, "_SampleDist.png")),
         p1, width = 1800, height = 900, dpi = 300, units = "px")
  
  # ── Plot 2: Per-batch violin ────────────────────────────────────────────────
  p2 <- ggplot(sim_data, aes(x = Batch, y = Simulated_Dissolution)) +
    geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors_q) +
    annotate("text", x = 1, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
             color = colors_q, size = 2.5, hjust = 0, vjust = -0.3,
             family = "Segoe UI") +
    labs(x = "Batch", y = "Dissolution (%)",
         title = paste0("Simulated Dissolution per Batch\n",
                        packaging, " | ", condition, " | ", strength,
                        " | Time=", target_time)) +
    theme_custom
  
  ggsave(file.path(save_folder, paste0(file_prefix, "_BatchViolin.png")),
         p2, width = 1800, height = 900, dpi = 300, units = "px")
  
  # ── Plot 3: Actual vs Simulated (only when actual data exists) ─────────────
  if (!is.null(actual_data) && nrow(actual_data) > 0) {
    p3 <- ggplot(sim_data, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_jitter(data = actual_data, aes(x = Batch, y = Dissolution),
                  width = 0.07, alpha = 1, size = 1.5, color = "#D55E00") +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = colors_q) +
      annotate("text", x = 0.5, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
               color = colors_q, size = 2.5, hjust = 0, vjust = -0.3,
               family = "Segoe UI") +
      labs(x = "Batch", y = "Dissolution (%)",
           title = paste0("Actual vs Simulated Dissolution\n",
                          packaging, " | ", condition, " | ", strength,
                          " | Time=", target_time)) +
      theme_custom
    
    ggsave(file.path(save_folder, paste0(file_prefix, "_BatchVsActual.png")),
           p3, width = 1800, height = 900, dpi = 300, units = "px")
  }
  
  cat("  Plots saved to:", save_folder, "\n")
}

# ============================================================================
# SECTION 9: MAIN ORCHESTRATION FUNCTION
# ============================================================================

run_all_simulations_optimized <- function(
    model_lookup, batch_lookup, time_targets,
    rates_folder, sim_folder, seed_val = 123,
    N_sim = 7600, N_units = 24, Q_vec = c(85, 80, 75),
    generate_plots = FALSE, save_simulations = FALSE,
    pregenerated_predictions = NULL,
    plots_folder = NULL
) {
  set.seed(seed_val)
  ensure_dir(rates_folder)
  ensure_dir(sim_folder)
  
  results              <- list()
  general_overall_list <- list()
  actual_overall_list  <- list()
  
  for (key in names(model_lookup)) {
    parsed    <- parse_key(key)
    packaging <- parsed$packaging
    condition <- parsed$condition
    strength  <- parsed$strength
    
    cat("\n\n", rep("=", 80), "\n")
    cat("ANALYZING GROUP:", key, "\n")
    cat(rep("=", 80), "\n")
    
    mod_bayes <- model_lookup[[key]]$mod_bayes_normal   # ← updated key name
    df_sub    <- model_lookup[[key]]$df_used
    
    if (!is.null(pregenerated_predictions) && key %in% names(pregenerated_predictions)) {
      cat("  Using pre-generated predictions for overall risk calculation\n")
      general_overall <- calculate_general_risk_overall_pregenerated(
        pregenerated_predictions = pregenerated_predictions[[key]],
        time_targets = time_targets,
        Q_vec = Q_vec, N_sim = N_sim, N_units = N_units,
        packaging = packaging, condition = condition, strength = strength,
        n_resamples = 1000, actual_data = df_sub
      )
    } else {
      cat("  Generating predictions on-the-fly for overall risk calculation\n")
      general_overall <- calculate_general_risk_overall(
        mod_bayes = mod_bayes,
        time_targets = time_targets,
        Q_vec = Q_vec, N_sim = N_sim, N_units = N_units,
        packaging = packaging, condition = condition, strength = strength,
        n_resamples = 1000, actual_data = df_sub
      )
    }
    
    general_overall_list[[key]] <- general_overall
    
    actual_overall_results     <- calculate_actual_failure_rates_unified(df_sub = df_sub, Q_vec = Q_vec)
    actual_overall_list[[key]] <- actual_overall_results$overall
    
    for (tp in time_targets) {
      result <- run_sim_analysis_optimized(
        df_sub       = df_sub,
        packaging    = packaging,
        condition    = condition,
        strength     = strength,
        target_time  = tp,
        rates_folder = rates_folder,
        sim_folder   = sim_folder,
        mod_bayes    = mod_bayes,
        N_sim        = N_sim,
        N_units      = N_units,
        Q_vec        = Q_vec,
        generate_plots   = generate_plots,
        save_simulations = save_simulations,
        plots_folder     = plots_folder
      )
      results[[paste(key, "Time", tp, sep = "_")]] <- result
    }
  }
  
  general_overall_combined <- bind_rows(general_overall_list)
  actual_overall_combined  <- bind_rows(actual_overall_list)
  
  overall_comparison <- general_overall_combined %>%
    left_join(actual_overall_combined, by = c("Q", "Packaging", "Condition")) %>%
    mutate(
      Diff_Stage1   = Rate_Stage1_Fail_Overall - Stage1_Fail_Overall_Gen,
      Diff_Stage2   = Rate_Stage2_Fail_Overall - Stage2_Fail_Overall_Gen,
      Diff_Stage3   = Rate_Stage3_Fail_Overall - Stage3_Fail_Overall_Gen,
      Diff_Overall  = Rate_Overall_Fail        - Overall_Fail_Gen,
      AbsDiff_Stage1  = abs(Diff_Stage1),
      AbsDiff_Stage2  = abs(Diff_Stage2),
      AbsDiff_Stage3  = abs(Diff_Stage3),
      AbsDiff_Overall = abs(Diff_Overall)
    ) %>%
    select(
      Packaging, Condition, Strength, Q, Model,
      N_Simulations, N_Timepoints, Timepoints,
      N_Batches, N_Batches_Evaluated, Mean_Timepoints_Per_Batch, Timepoints_Assessed,
      Predicted_Stage1 = Stage1_Fail_Overall_Gen, Actual_Stage1 = Rate_Stage1_Fail_Overall,
      Diff_Stage1, AbsDiff_Stage1,
      Predicted_Stage2 = Stage2_Fail_Overall_Gen, Actual_Stage2 = Rate_Stage2_Fail_Overall,
      Diff_Stage2, AbsDiff_Stage2,
      Predicted_Stage3 = Stage3_Fail_Overall_Gen, Actual_Stage3 = Rate_Stage3_Fail_Overall,
      Diff_Stage3, AbsDiff_Stage3,
      Predicted_Overall = Overall_Fail_Gen, Actual_Overall = Rate_Overall_Fail,
      Diff_Overall, AbsDiff_Overall, everything()
    )
  
  return(list(
    results            = results,
    general_overall    = general_overall_combined,
    actual_overall     = actual_overall_combined,
    overall_comparison = overall_comparison
  ))
}

# ============================================================================
# SECTION 10: EXCEL OUTPUT FUNCTION
# ============================================================================

create_comprehensive_excel_output <- function(
    results_list, general_overall, actual_overall,
    overall_comparison, rates_folder, filename
) {
  for (s in c("1", "2", "3")) {
    actual_col <- paste0("Actual_Stage", s)
    minmax_col <- paste0("Stage", s, "_SmallSample_MinMax")
    if (actual_col %in% names(overall_comparison) & minmax_col %in% names(overall_comparison)) {
      overall_comparison[[actual_col]] <- ifelse(
        !is.na(overall_comparison[[actual_col]]) & !is.na(overall_comparison[[minmax_col]]),
        paste0(format(round(overall_comparison[[actual_col]], 4), nsmall = 4), ", ",
               overall_comparison[[minmax_col]]),
        as.character(overall_comparison[[actual_col]])
      )
    }
  }
  
  wb <- createWorkbook()
  
  # ── Sheet 1: Overall Comparison ────────────────────────────────────────────
  addWorksheet(wb, "Overall_Comparison")
  columns_to_keep <- c(
    "Packaging", "Condition", "Strength", "Q",
    "N_Simulations", "N_Timepoints", "Timepoints",
    "N_Batches", "N_Batches_Evaluated", "Mean_Timepoints_Per_Batch", "Timepoints_Assessed",
    "Predicted_Stage1", "Actual_Stage1",
    "Predicted_Stage2", "Actual_Stage2",
    "Predicted_Stage3", "Actual_Stage3",
    "Stage1_Population_CI_95", "Stage2_Population_CI_95", "Stage3_Population_CI_95",
    "Sample_Size_Simulated",
    "Stage1_SmallSample_MinMax", "Stage2_SmallSample_MinMax", "Stage3_SmallSample_MinMax"
  )
  overall_comparison_filtered <- overall_comparison %>%
    select(all_of(intersect(columns_to_keep, names(overall_comparison))))
  writeData(wb, "Overall_Comparison", overall_comparison_filtered)
  
  # ── Sheet 2: Simulated Overall ─────────────────────────────────────────────
  addWorksheet(wb, "Simulated_Overall")
  writeData(wb, "Simulated_Overall", general_overall)
  
  # ── Sheet 3: Actual Overall ────────────────────────────────────────────────
  addWorksheet(wb, "Actual_Overall")
  writeData(wb, "Actual_Overall", actual_overall)
  
  # ── Sheet 4: Timepoint Specific ────────────────────────────────────────────
  all_timepoint <- bind_rows(lapply(names(results_list), function(name) {
    comp <- results_list[[name]]$comparison
    if (!is.null(comp)) { comp$key_time <- name; comp }
  }))
  
  if (nrow(all_timepoint) > 0) {
    all_timepoint <- all_timepoint %>%
      separate(key_time, into = c("Packaging", "Condition", "StrengthTime"), sep = "\\|") %>%
      separate(StrengthTime, into = c("Strength", "TimeRaw"), sep = "_Time_") %>%
      mutate(Time = as.numeric(TimeRaw)) %>% select(-TimeRaw) %>%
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
    
    for (col in c("Cond_Stage2", "Actual_Cond_Stage2", "Cond_Stage3", "Actual_Cond_Stage3")) {
      if (!col %in% names(all_timepoint)) all_timepoint[[col]] <- NA_real_
    }
    
    all_timepoint <- all_timepoint %>%
      select(
        Packaging, Condition, Strength, Time, Model, Q,
        Stage1_Predicted_Range, Actual_Stage1,
        Stage2_Predicted_Range, Actual_Stage2,
        Stage3_Predicted_Range, Actual_Stage3,
        Cond_Stage2, Actual_Cond_Stage2, Cond_Stage3, Actual_Cond_Stage3,
        everything(),
        -c(Predicted_Stage1, Min_Stage1, Max_Stage1,
           Predicted_Stage2, Min_Stage2, Max_Stage2,
           Predicted_Stage3, Min_Stage3, Max_Stage3)
      )
    
    addWorksheet(wb, "Timepoint_Specific")
    writeData(wb, "Timepoint_Specific", all_timepoint)
  }
  
  # ── Sheet 5: Timepoint Specific Conditional ────────────────────────────────
  all_timepoint_cond <- bind_rows(lapply(names(results_list), function(name) {
    comp <- results_list[[name]]$comparison_cond
    if (!is.null(comp)) { comp$key_time <- name; comp }
  }))
  
  if (nrow(all_timepoint_cond) > 0) {
    all_timepoint_cond <- all_timepoint_cond %>%
      separate(key_time, into = c("Packaging", "Condition", "StrengthTime"), sep = "\\|") %>%
      separate(StrengthTime, into = c("Strength", "TimeRaw"), sep = "_Time_") %>%
      mutate(Time = as.numeric(TimeRaw)) %>% select(-TimeRaw) %>%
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
    
    for (col in c("Cond_Stage2", "Actual_Cond_Stage2", "Cond_Stage3", "Actual_Cond_Stage3")) {
      if (!col %in% names(all_timepoint_cond)) all_timepoint_cond[[col]] <- NA_real_
    }
    
    all_timepoint_cond <- all_timepoint_cond %>%
      select(
        Packaging, Condition, Strength, Time, Result_Type, Model, Q,
        Stage1_Predicted_Range, Actual_Stage1,
        Stage2_Predicted_Range, Actual_Stage2,
        Stage3_Predicted_Range, Actual_Stage3,
        Cond_Stage2, Actual_Cond_Stage2, Cond_Stage3, Actual_Cond_Stage3,
        everything(),
        -c(Predicted_Stage1, Min_Stage1, Max_Stage1,
           Predicted_Stage2, Min_Stage2, Max_Stage2,
           Predicted_Stage3, Min_Stage3, Max_Stage3)
      )
    
    addWorksheet(wb, "Timepoint_Specific_Cond")
    writeData(wb, "Timepoint_Specific_Cond", all_timepoint_cond)
  }
  
  # ── Individual result sheets ───────────────────────────────────────────────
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
# SECTION 11: MAIN EXECUTION
# ============================================================================

cat("Loading data...\n")
needed_cols <- c("Analysis", "Tests", "Batch", "Strength", "Time",
                 "Result", "Packaging", "Condition", "Vessel")

# ── Load dataset ──────────────────────────────────────────────────────────────
df_all <- load_and_prepare_data("/mnt/Golcadomide/Dissolution_data.xlsx", needed_cols)
df_all <- df_all %>% rename(Dissolution = Result)
df_all$Dissolution <- as.numeric(df_all$Dissolution)

# ── Restrict to Blister packaging and 25C60RH condition ───────────────────────
df_25C_blister <- df_all %>%
  filter(Packaging == "Blister", Condition == "25C60RH")

cat("\n--- Dataset summary ---\n")
cat("Blister / 25C60RH rows:", nrow(df_25C_blister), "\n")
cat("Unique batches:        ", length(unique(df_25C_blister$Batch)), "\n")

# ── Build group keys ──────────────────────────────────────────────────────────
keys_25C_blister <- build_group_keys(
  df         = df_25C_blister,
  pack_types = "Blister",
  strengths  = "ALL",
  conditions = "25C60RH"
)
keys_25C_blister <- keys_25C_blister[!duplicated(keys_25C_blister$key), ]

# ============================================================================
# MODEL LOADING / FITTING
# ============================================================================

model_file_25C_blister <- "/mnt/Golcadomide/Golcadomide_25C_Blister_SKEW_Normal_Model.RData"

if (file.exists(model_file_25C_blister)) {
  cat("\nLoading pre-fitted Blister / 25C60RH Normal model...\n")
  load(model_file_25C_blister)   # → lookup_25_blister
} else {
  cat("\nFitting Blister / 25C60RH Normal model...\n")
  lookup_25_blister <- prep_model_lookup(
    df           = df_25C_blister,
    keys         = keys_25C_blister,
    rates_folder = "rates/SKEW/25C_Blister"
  )
  save(lookup_25_blister, file = model_file_25C_blister)
  cat("Model saved →", model_file_25C_blister, "\n")
}

# ============================================================================
# PRE-GENERATE ALL PREDICTIONS
# ============================================================================

cat("\n\n========== PRE-GENERATING PREDICTIONS (Blister / 25C60RH) ==========\n")

all_timepoints_25C <- c(0, 3, 6, 9, 12, 18, 24, 30)

pregenerated_predictions_25C_blister <- list()
for (key in names(lookup_25_blister$models)) {
  cat("\nPre-generating for:", key, "\n")
  pregenerated_predictions_25C_blister[[key]] <- generate_all_predictions_once(
    mod_bayes    = lookup_25_blister$models[[key]]$mod_bayes_normal,   # ← updated key name
    time_targets = all_timepoints_25C,
    N_sim = 7600, N_units = 24, seed = 123
  )
}
cat("\n✓ All predictions pre-generated!\n")

save(pregenerated_predictions_25C_blister,
     file = "/mnt/Golcadomide/pregenerated_predictions_25C_Blister_SKEW_Normal.RData")

# ============================================================================
# RUN ANALYSES
# ============================================================================

# ── Analysis 1: 0–18 months ───────────────────────────────────────────────────
cat("\n\n========== RUNNING 25C60RH / BLISTER ANALYSIS, 0–18 Months ==========\n")
main_outputs_25C_blister_18mo <- run_all_simulations_optimized(
  model_lookup = lookup_25_blister$models,
  batch_lookup = lookup_25_blister$batches,
  time_targets = c(0, 3, 6, 9, 12, 18),
  rates_folder = "/mnt/Golcadomide/rates/25C_Blister/SKEW",
  sim_folder   = "/mnt/Golcadomide/simulated/25C_Blister/SKEW",
  plots_folder = "/mnt/Golcadomide/plots/25C_Blister/SKEW",
  seed_val = 123, generate_plots = TRUE, save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_25C_blister
)

create_comprehensive_excel_output(
  results_list       = main_outputs_25C_blister_18mo$results,
  general_overall    = main_outputs_25C_blister_18mo$general_overall,
  actual_overall     = main_outputs_25C_blister_18mo$actual_overall,
  overall_comparison = main_outputs_25C_blister_18mo$overall_comparison,
  rates_folder = "/mnt/Golcadomide/rates/25C_Blister/SKEW",
  filename = "25C60RH_Blister_Normal_Final_Results_18Months.xlsx"
)

# ── Analysis 2: 0–30 months ───────────────────────────────────────────────────
cat("\n\n========== RUNNING 25C60RH / BLISTER ANALYSIS, 0–30 Months ==========\n")
main_outputs_25C_blister_30mo <- run_all_simulations_optimized(
  model_lookup = lookup_25_blister$models,
  batch_lookup = lookup_25_blister$batches,
  time_targets = c(0, 3, 6, 9, 12, 18, 24, 30),
  rates_folder = "/mnt/Golcadomide/rates/25C_Blister/SKEW",
  sim_folder   = "/mnt/Golcadomide/simulated/25C_Blister/SKEW",
  plots_folder = "/mnt/Golcadomide/plots/25C_Blister/SKEW",
  seed_val = 123, generate_plots = TRUE, save_simulations = FALSE,
  pregenerated_predictions = pregenerated_predictions_25C_blister
)

create_comprehensive_excel_output(
  results_list       = main_outputs_25C_blister_30mo$results,
  general_overall    = main_outputs_25C_blister_30mo$general_overall,
  actual_overall     = main_outputs_25C_blister_30mo$actual_overall,
  overall_comparison = main_outputs_25C_blister_30mo$overall_comparison,
  rates_folder = "/mnt/Golcadomide/rates",
  filename = "25C60RH_Blister_Normal_Final_Results_30Months.xlsx"
)

# ============================================================================
# VERIFICATION: Monotonic cumulative risk check
# ============================================================================

cat("\n\n========== VERIFYING MONOTONIC CUMULATIVE RISK (Blister / 25C60RH) ==========\n")

comparison_25C_blister <- data.frame(
  Analysis = c("18mo", "30mo"),
  Stage2_Predicted = c(
    main_outputs_25C_blister_18mo$general_overall %>%
      filter(Q == 80, Packaging == "Blister") %>%
      pull(Stage2_Fail_Overall_Gen),
    main_outputs_25C_blister_30mo$general_overall %>%
      filter(Q == 80, Packaging == "Blister") %>%
      pull(Stage2_Fail_Overall_Gen)
  ),
  Timepoints = c("0-18", "0-30")
)
print(comparison_25C_blister)

if (all(diff(comparison_25C_blister$Stage2_Predicted) >= 0)) {
  cat("\n✓ SUCCESS: Cumulative risk is monotonic for Blister / 25C60RH!\n")
} else {
  cat("\n✗ WARNING: Non-monotonic risk detected for Blister / 25C60RH\n")
}
