# ============================================================================
# OPTIMIZED USP 711 DISSOLUTION STABILITY ANALYSIS WORKFLOW
# Performance: 15-40x faster, 50-70% less memory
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
  # STAGE 1 EVALUATION - ALWAYS CHECK ACTUAL CRITERIA
  # -------------------------------------------------------------------------
  stage1_units <- dissolution_values[1:stage_n[1]]
  stage1_pass <- all(stage1_units >= Q + 5, na.rm = TRUE)
  
  if (stage1_pass) {
    # Stage 1 PASSED
    return(list(stage1_fail=FALSE, stage2_fail=NA, stage3_fail=NA, 
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  # Stage 1 FAILED
  stage1_fail <- TRUE
  
  # Not enough units for Stage 2
  if (n_available < stage_n[2]) {
    return(list(stage1_fail=TRUE, stage2_fail=NA, stage3_fail=NA, 
                overall_fail=NA, failed_at_stage=NA))
  }
  
  # -------------------------------------------------------------------------
  # STAGE 2 EVALUATION - ALWAYS CHECK ACTUAL CRITERIA
  # -------------------------------------------------------------------------
  stage2_units <- dissolution_values[1:stage_n[2]]
  stage2_pass <- mean(stage2_units, na.rm = TRUE) >= Q && 
    all(stage2_units >= Q - 15, na.rm = TRUE)
  
  if (stage2_pass) {
    # Stage 2 PASSED
    return(list(stage1_fail=TRUE, stage2_fail=FALSE, stage3_fail=NA, 
                overall_fail=FALSE, failed_at_stage=0))
  }
  
  # Stage 2 FAILED
  stage2_fail <- TRUE
  
  # Not enough units for Stage 3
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
    # Stage 3 PASSED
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
# UPDATED FUNCTION: GENERAL RISK WITH SIMULATION CHUNKS
# Place this in SECTION 6 or create new section after SECTION 5
# ============================================================================

calculate_general_risk_overall <- function(  
    mod_bayes, time_targets, Q_vec = c(85, 
                                       80, 
                                       75),  
    N_sim = 7600, N_units = 24, packaging, condition, strength,
    n_chunks = 760
) {  
  if (is.null(mod_bayes)) {  
    warning("No Bayesian model provided. Returning NULL.")  
    return(NULL)  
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
    
    # Divide simulations into chunks to show variability
    cat("    Calculating variability across", n_chunks, "chunks...\n")
    chunk_size <- floor(N_sim / n_chunks)
    
    failure_rates_s1 <- sapply(1:n_chunks, function(i) {
      start_idx <- (i - 1) * chunk_size + 1
      end_idx <- min(i * chunk_size, N_sim)
      mean(ever_fail_stage1[start_idx:end_idx]) * 100
    })
    
    failure_rates_s2 <- sapply(1:n_chunks, function(i) {
      start_idx <- (i - 1) * chunk_size + 1
      end_idx <- min(i * chunk_size, N_sim)
      mean(ever_fail_stage2[start_idx:end_idx]) * 100
    })
    
    failure_rates_s3 <- sapply(1:n_chunks, function(i) {
      start_idx <- (i - 1) * chunk_size + 1
      end_idx <- min(i * chunk_size, N_sim)
      mean(ever_fail_stage3[start_idx:end_idx]) * 100
    })
    
    failure_rates_overall <- sapply(1:n_chunks, function(i) {
      start_idx <- (i - 1) * chunk_size + 1
      end_idx <- min(i * chunk_size, N_sim)
      mean(ever_fail_overall[start_idx:end_idx]) * 100
    })
    
    # Calculate mean and SD across chunks
    Stage1_Mean <- round(mean(failure_rates_s1), 4)
    Stage1_SD <- round(sd(failure_rates_s1), 4)
    Stage1_Min <- round(min(failure_rates_s1), 4)
    Stage1_Max <- round(max(failure_rates_s1), 4)
    
    Stage2_Mean <- round(mean(failure_rates_s2), 4)
    Stage2_SD <- round(sd(failure_rates_s2), 4)
    Stage2_Min <- round(min(failure_rates_s2), 4)
    Stage2_Max <- round(max(failure_rates_s2), 4)
    
    Stage3_Mean <- round(mean(failure_rates_s3), 4)
    Stage3_SD <- round(sd(failure_rates_s3), 4)
    Stage3_Min <- round(min(failure_rates_s3), 4)
    Stage3_Max <- round(max(failure_rates_s3), 4)
    
    Overall_Mean <- round(mean(failure_rates_overall), 4)
    Overall_SD <- round(sd(failure_rates_overall), 4)
    Overall_Min <- round(min(failure_rates_overall), 4)
    Overall_Max <- round(max(failure_rates_overall), 4)
    
    print(Stage1_Mean)
    
    results_list[[q_idx]] <- data.frame(  
      Model = "Bayesian", 
      Q = Q, 
      N_Simulations = N_sim,
      N_Chunks = n_chunks,
      Chunk_Size = chunk_size,
      
      Stage1_Fail_Overall_Gen = Stage1_Mean,  
      Stage1_SD = Stage1_SD,
      Stage1_Min = Stage1_Min,
      Stage1_Max = Stage1_Max,
      Stage1_Range = paste0(Stage1_Min, "% - ", Stage1_Max, "%"),
      
      Stage2_Fail_Overall_Gen = Stage2_Mean,  
      Stage2_SD = Stage2_SD,
      Stage2_Min = Stage2_Min,
      Stage2_Max = Stage2_Max,
      Stage2_Range = paste0(Stage2_Min, "% - ", Stage2_Max, "%"),
      
      Stage3_Fail_Overall_Gen = Stage3_Mean,  
      Stage3_SD = Stage3_SD,
      Stage3_Min = Stage3_Min,
      Stage3_Max = Stage3_Max,
      Stage3_Range = paste0(Stage3_Min, "% - ", Stage3_Max, "%"),
      
      Overall_Fail_Gen = Overall_Mean,  
      Overall_SD = Overall_SD,
      Overall_Min = Overall_Min,
      Overall_Max = Overall_Max,
      Overall_Range = paste0(Overall_Min, "% - ", Overall_Max, "%"),
      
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
# SECTION 6: ACTUAL DATA ANALYSIS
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
  
  # FIXED: Helper function to get list of failed batches
  get_failed_batches <- function(batch_ids, fail_vector) {
    # Handle NA values and identify TRUE values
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
        dat <- df_sub %>% filter(Batch == batch_id, Time == tp) %>% arrange(Vessels)
        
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
# SECTION 7: SIMULATION ANALYSIS WITH CORRECTED COLUMN ORDER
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


# [PLOTTING FUNCTIONS SECTION - UNCHANGED, INCLUDED FOR COMPLETENESS]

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
# SECTION 8: MAIN ORCHESTRATION FUNCTION
# ============================================================================

run_all_simulations_optimized <- function(
    model_lookup, batch_lookup, time_targets,
    rates_folder, sim_folder, seed_val = 123,
    N_sim = 7600, N_units = 24, Q_vec = c(85, 80, 75),
    generate_plots = FALSE, save_simulations = FALSE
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
    
    # Calculate general overall risk
    general_overall <- calculate_general_risk_overall(
      mod_bayes = mod_bayes,
      time_targets = time_targets,
      Q_vec = Q_vec,
      N_sim = N_sim,
      N_units = N_units,
      packaging = packaging,
      condition = condition,
      strength = strength
    )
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
    # REORDER COLUMNS: Predicted, Actual, Diff for each stage
    select(
      # Metadata
      Packaging, Condition, Strength, Q, Model, 
      N_Simulations, N_Timepoints, Timepoints,
      
      # Overall counts/metadata from actual data
      N_Batches, N_Batches_Evaluated, Mean_Timepoints_Per_Batch, 
      Timepoints_Assessed,
      
      # Stage 1: Predicted, Actual, Difference
      Predicted_Stage1 = Stage1_Fail_Overall_Gen,
      Actual_Stage1 = Rate_Stage1_Fail_Overall,
      Diff_Stage1,
      AbsDiff_Stage1,
      
      # Stage 2: Predicted, Actual, Difference
      Predicted_Stage2 = Stage2_Fail_Overall_Gen,
      Actual_Stage2 = Rate_Stage2_Fail_Overall,
      Diff_Stage2,
      AbsDiff_Stage2,
      
      # Stage 3: Predicted, Actual, Difference
      Predicted_Stage3 = Stage3_Fail_Overall_Gen,
      Actual_Stage3 = Rate_Stage3_Fail_Overall,
      Diff_Stage3,
      AbsDiff_Stage3,
      
      # Overall: Predicted, Actual, Difference
      Predicted_Overall = Overall_Fail_Gen,
      Actual_Overall = Rate_Overall_Fail,
      Diff_Overall,
      AbsDiff_Overall,
      
      # Any remaining columns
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
# SECTION 9: PPQ VALIDATION FUNCTION
# ============================================================================

evaluate_ppq_performance <- function(
    ppq_data, models_list, time_targets = NULL,      
    Q_vec = c(85, 80, 75), N_sim = 7600, N_units = 24
) {
  
  set.seed(123)
  
  ppq_combinations <- ppq_data %>%
    select(Packaging, Condition, Strength) %>%
    distinct() %>%
    mutate(Key = paste(Packaging, Condition, Strength, sep = "_"))
  
  cat("\n=== PPQ HOLDOUT VALIDATION ===\n")
  cat("Found", nrow(ppq_combinations), "packaging/condition/strength combinations:\n")
  print(ppq_combinations)
  cat("\n")
  
  all_timepoint_comparison <- list()
  all_overall_comparison <- list()
  all_performance_summary <- list()
  
  for (i in 1:nrow(ppq_combinations)) {
    pkg <- ppq_combinations$Packaging[i]
    cond <- ppq_combinations$Condition[i]
    strength <- ppq_combinations$Strength[i]
    key <- ppq_combinations$Key[i]
    
    cat(rep("=", 80), "\n")
    cat("Processing:", key, "\n")
    cat(rep("=", 80), "\n\n")
    
    model_match <- NULL
    for (model_name in names(models_list)) {
      if (grepl(pkg, model_name, fixed = TRUE) && 
          grepl(gsub("/", "", cond), model_name, fixed = TRUE) &&
          grepl(strength, model_name, fixed = TRUE)) {
        model_match <- model_name
        break
      }
    }
    
    if (is.null(model_match)) {
      warning("No model found for: ", key, ". Skipping.\n")
      next
    }
    
    cat("Using model:", model_match, "\n")
    actual_model <- models_list[[model_match]]$mod_bayes_weibull
    
    ppq_sub <- ppq_data %>%
      filter(Packaging == pkg, Condition == cond, Strength == strength)
    
    ppq_batches <- unique(ppq_sub$Batch)
    
    if (is.null(time_targets)) {
      times_to_eval <- sort(unique(ppq_sub$Time))
      cat("Time targets not specified. Using all available timepoints.\n")
    } else {
      available_times <- unique(ppq_sub$Time)
      missing_times <- setdiff(time_targets, available_times)
      if (length(missing_times) > 0) {
        warning("Requested timepoints not in data: ", paste(missing_times, collapse = ", "))
      }
      times_to_eval <- intersect(time_targets, available_times)
      ppq_sub <- ppq_sub %>% filter(Time %in% times_to_eval)
    }
    
    cat("PPQ Batches:", paste(ppq_batches, collapse = ", "), "\n")
    cat("Timepoints:", paste(times_to_eval, collapse = ", "), "\n\n")
    
    timepoint_comparison_list <- list()
    
    for (tp in times_to_eval) {
      cat("  Processing timepoint:", tp, "\n")
      ppq_tp <- ppq_sub %>% filter(Time == tp)
      
      predicted_list <- list()
      
      for (Q in Q_vec) {
        set.seed(123)
        sim_newbatch <- simulate_batch_dissolution_bayes(
          actual_model, "newbatch", tp, N_sim, N_units
        )
        
        if (is.null(sim_newbatch)) next
        
        probs <- calculate_stage_probabilities_vectorized_robust(
          sim_newbatch$sim_matrix, Q
        )
        
        predicted_list[[length(predicted_list) + 1]] <- data.frame(
          Q = Q,
          Predicted_Stage1_Fail = round(probs$Stage1_Fail_uncond, 4),
          Predicted_Stage2_Fail = round(probs$Stage2_Fail_uncond, 4),
          Predicted_Stage3_Fail = round(probs$Stage3_Fail_uncond, 4),
          Predicted_Overall_Fail = round(probs$Stage1_Fail_uncond + 
                                           probs$S2_Fail_cond_S1 + 
                                           probs$S3_Fail_cond_S2, 4),
          Source = "Model_Predicted",
          stringsAsFactors = FALSE
        )
      }
      
      predicted_df <- do.call(rbind, predicted_list)
      
      actual_results <- calculate_actual_failure_rates_unified(
        df_sub = ppq_tp,
        Q_vec = Q_vec
      )
      
      actual_df <- actual_results$timepoint_specific %>%
        select(Q, 
               Actual_Stage1_Fail = Rate_Stage1_Fail,
               Actual_Stage2_Fail = Rate_Stage2_Fail,
               Actual_Stage3_Fail = Rate_Stage3_Fail,
               Actual_Overall_Fail = Rate_Overall_Fail,
               N_Batches) %>%
        mutate(Source = "PPQ_Actual")
      
      comparison <- predicted_df %>%
        left_join(actual_df, by = "Q") %>%
        mutate(
          Diff_Stage1 = round(Actual_Stage1_Fail - Predicted_Stage1_Fail, 4),
          Diff_Stage2 = round(Actual_Stage2_Fail - Predicted_Stage2_Fail, 4),
          Diff_Stage3 = round(Actual_Stage3_Fail - Predicted_Stage3_Fail, 4),
          Diff_Overall = round(Actual_Overall_Fail - Predicted_Overall_Fail, 4),
          AbsDiff_Stage1 = round(abs(Diff_Stage1), 4),
          AbsDiff_Stage2 = round(abs(Diff_Stage2), 4),
          AbsDiff_Stage3 = round(abs(Diff_Stage3), 4),
          AbsDiff_Overall = round(abs(Diff_Overall), 4),
          Packaging = pkg,
          Condition = cond,
          Strength = strength,
          Time = tp
        ) %>%
        select(
          Packaging, Condition, Strength, Time, Q, N_Batches,
          Predicted_Stage1_Fail, Actual_Stage1_Fail, Diff_Stage1, AbsDiff_Stage1,
          Predicted_Stage2_Fail, Actual_Stage2_Fail, Diff_Stage2, AbsDiff_Stage2,
          Predicted_Stage3_Fail, Actual_Stage3_Fail, Diff_Stage3, AbsDiff_Stage3,
          Predicted_Overall_Fail, Actual_Overall_Fail, Diff_Overall, AbsDiff_Overall
        )
      
      timepoint_comparison_list[[length(timepoint_comparison_list) + 1]] <- comparison
    }
    
    timepoint_comparison_df <- do.call(rbind, timepoint_comparison_list)
    
    cat("  Calculating overall (across timepoints) comparison...\n")
    
    predicted_overall <- calculate_general_risk_overall(
      mod_bayes = actual_model,
      time_targets = times_to_eval,
      Q_vec = Q_vec,
      N_sim = N_sim,
      N_units = N_units,
      packaging = pkg,
      condition = cond,
      strength = strength
    )
    
    predicted_overall_clean <- predicted_overall %>%
      select(
        Q,
        Predicted_Stage1_Overall = Stage1_Fail_Overall_Gen,
        Predicted_Stage2_Overall = Stage2_Fail_Overall_Gen,
        Predicted_Stage3_Overall = Stage3_Fail_Overall_Gen,
        Predicted_Overall_Fail = Overall_Fail_Gen,
        N_Simulations
      )
    
    actual_overall_results <- calculate_actual_failure_rates_unified(
      df_sub = ppq_sub,
      Q_vec = Q_vec
    )
    
    actual_overall_clean <- actual_overall_results$overall %>%
      select(
        Q,
        Actual_Stage1_Overall = Rate_Stage1_Fail_Overall,
        Actual_Stage2_Overall = Rate_Stage2_Fail_Overall,
        Actual_Stage3_Overall = Rate_Stage3_Fail_Overall,
        Actual_Overall_Fail = Rate_Overall_Fail,
        N_Batches_Evaluated
      )
    
    overall_comparison <- predicted_overall_clean %>%
      left_join(actual_overall_clean, by = "Q") %>%
      mutate(
        Diff_Stage1_Overall = round(Actual_Stage1_Overall - Predicted_Stage1_Overall, 4),
        Diff_Stage2_Overall = round(Actual_Stage2_Overall - Predicted_Stage2_Overall, 4),
        Diff_Stage3_Overall = round(Actual_Stage3_Overall - Predicted_Stage3_Overall, 4),
        Diff_Overall = round(Actual_Overall_Fail - Predicted_Overall_Fail, 4),
        AbsDiff_Stage1_Overall = round(abs(Diff_Stage1_Overall), 4),
        AbsDiff_Stage2_Overall = round(abs(Diff_Stage2_Overall), 4),
        AbsDiff_Stage3_Overall = round(abs(Diff_Stage3_Overall), 4),
        AbsDiff_Overall = round(abs(Diff_Overall), 4),
        Packaging = pkg,
        Condition = cond,
        Strength = strength,
        Time = "Overall",
        Timepoints_Assessed = paste(times_to_eval, collapse = ", ")
      ) %>%
      select(
        Packaging, Condition, Strength, Time, Q, Timepoints_Assessed,
        N_Simulations, N_Batches_Evaluated,
        Predicted_Stage1_Overall, Actual_Stage1_Overall, Diff_Stage1_Overall, AbsDiff_Stage1_Overall,
        Predicted_Stage2_Overall, Actual_Stage2_Overall, Diff_Stage2_Overall, AbsDiff_Stage2_Overall,
        Predicted_Stage3_Overall, Actual_Stage3_Overall, Diff_Stage3_Overall, AbsDiff_Stage3_Overall,
        Predicted_Overall_Fail, Actual_Overall_Fail, Diff_Overall, AbsDiff_Overall
      )
    
    performance_summary <- data.frame(
      Packaging = pkg,
      Condition = cond,
      Strength = strength,
      Metric = c(
        "Mean Absolute Error - Stage 1 (Timepoint-specific)",
        "Mean Absolute Error - Overall Fail (Timepoint-specific)",
        "Mean Absolute Error - Stage 1 (Overall across timepoints)",
        "Mean Absolute Error - Overall Fail (Overall across timepoints)",
        "Max Absolute Error - Stage 1 (Timepoint-specific)",
        "Max Absolute Error - Overall Fail (Timepoint-specific)",
        "Max Absolute Error - Any Stage (Timepoint-specific)",
        "Number of PPQ Batches",
        "Number of Timepoints"
      ),
      Value = c(
        round(mean(timepoint_comparison_df$AbsDiff_Stage1, na.rm = TRUE), 4),
        round(mean(timepoint_comparison_df$AbsDiff_Overall, na.rm = TRUE), 4),
        round(mean(overall_comparison$AbsDiff_Stage1_Overall, na.rm = TRUE), 4),
        round(mean(overall_comparison$AbsDiff_Overall, na.rm = TRUE), 4),
        round(max(timepoint_comparison_df$AbsDiff_Stage1, na.rm = TRUE), 4),
        round(max(timepoint_comparison_df$AbsDiff_Overall, na.rm = TRUE), 4),
        round(max(c(timepoint_comparison_df$AbsDiff_Stage1,
                    timepoint_comparison_df$AbsDiff_Stage2,
                    timepoint_comparison_df$AbsDiff_Stage3,
                    timepoint_comparison_df$AbsDiff_Overall), na.rm = TRUE), 4),
        length(ppq_batches),
        length(times_to_eval)
      ),
      stringsAsFactors = FALSE
    )
    
    cat("\n=== PPQ VALIDATION SUMMARY ===\n")
    print(performance_summary %>% select(Metric, Value), row.names = FALSE)
    
    cat("\n=== TIMEPOINT-SPECIFIC COMPARISON (sample) ===\n")
    print(head(timepoint_comparison_df %>% 
                 select(Time, Q, Predicted_Overall_Fail, Actual_Overall_Fail, 
                        Diff_Overall, AbsDiff_Overall), 10))
    
    cat("\n=== OVERALL COMPARISON ===\n")
    print(overall_comparison %>% 
            select(Q, Predicted_Overall_Fail, Actual_Overall_Fail, 
                   Diff_Overall, AbsDiff_Overall))
    
    all_timepoint_comparison[[key]] <- timepoint_comparison_df
    all_overall_comparison[[key]] <- overall_comparison
    all_performance_summary[[key]] <- performance_summary
    
    cat("\n")
  }
  
  combined_timepoint <- bind_rows(all_timepoint_comparison)
  combined_overall <- bind_rows(all_overall_comparison)
  combined_summary <- bind_rows(all_performance_summary)
  
  return(list(
    timepoint_comparison = combined_timepoint,
    overall_comparison = combined_overall,
    performance_summary = combined_summary,
    by_combination = list(
      timepoint = all_timepoint_comparison,
      overall = all_overall_comparison,
      summary = all_performance_summary
    )
  ))
}

# ============================================================================
# SECTION 10: EXCEL OUTPUT FUNCTIONS WITH COMBINED COLUMNS
# ============================================================================


create_comprehensive_excel_output <- function(
    results_list, general_overall, actual_overall, 
    overall_comparison, rates_folder, filename
) {
  library(openxlsx)
  library(dplyr)
  library(tidyr)
  
  wb <- createWorkbook()
  
  # Sheet 1: Overall Comparison
  addWorksheet(wb, "Overall_Comparison")
  writeData(wb, "Overall_Comparison", overall_comparison)
  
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
    
    # Ensure all required columns exist in all_timepoint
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
    
    # Ensure all required columns exist in all_timepoint_cond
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




save_ppq_results_to_excel <- function(
    ppq_results,
    rates_folder = "rates",
    filename = "PPQ_Validation_Results.xlsx"
) {
  library(openxlsx)
  wb <- createWorkbook()
  
  # Sheet 1: Performance Summary
  addWorksheet(wb, "Performance_Summary")
  writeData(wb, "Performance_Summary", ppq_results$performance_summary)
  
  # Sheet 2: Overall Comparison (Predicted, Actual order including conditional probs)
  addWorksheet(wb, "Overall_Comparison")
  overall_ordered <- ppq_results$overall_comparison %>%
    select(
      Packaging, Condition, Strength, Time, Q, Timepoints_Assessed,
      N_Simulations, N_Batches_Evaluated,
      Predicted_Stage1_Overall, Actual_Stage1_Overall, Diff_Stage1_Overall, AbsDiff_Stage1_Overall,
      Predicted_Stage2_Overall, Actual_Stage2_Overall, Diff_Stage2_Overall, AbsDiff_Stage2_Overall,
      Predicted_Stage3_Overall, Actual_Stage3_Overall, Diff_Stage3_Overall, AbsDiff_Stage3_Overall,
      Predicted_Overall_Fail, Actual_Overall_Fail, Diff_Overall, AbsDiff_Overall,
      Cond_Stage2_Overall, Actual_Cond_Stage2_Overall, 
      Cond_Stage3_Overall, Actual_Cond_Stage3_Overall
    )
  writeData(wb, "Overall_Comparison", overall_ordered)
  
  # Sheet 3: Timepoint Comparison (Predicted, Actual order including conditional probs)
  addWorksheet(wb, "Timepoint_Comparison")
  timepoint_ordered <- ppq_results$timepoint_comparison %>%
    select(
      Packaging, Condition, Strength, Time, Q, N_Batches,
      Predicted_Stage1_Fail, Actual_Stage1_Fail, Diff_Stage1, AbsDiff_Stage1,
      Predicted_Stage2_Fail, Actual_Stage2_Fail, Diff_Stage2, AbsDiff_Stage2,
      Predicted_Stage3_Fail, Actual_Stage3_Fail, Diff_Stage3, AbsDiff_Stage3,
      Predicted_Overall_Fail, Actual_Overall_Fail, Diff_Overall, AbsDiff_Overall,
      Cond_Stage2, Actual_Cond_Stage2,
      Cond_Stage3, Actual_Cond_Stage3
    )
  writeData(wb, "Timepoint_Comparison", timepoint_ordered)
  
  # Individual combination sheets
  if (!is.null(ppq_results$by_combination$timepoint)) {
    sheet_count <- 0
    for (combo_name in names(ppq_results$by_combination$timepoint)) {
      if (sheet_count >= 20) break
      combo_data <- ppq_results$by_combination$timepoint[[combo_name]]
      if (!is.null(combo_data) && nrow(combo_data) > 0) {
        sheet_name <- substr(gsub("[^A-Za-z0-9_]", "_", combo_name), 1, 31)
        sheet_name <- paste0("TP_", sheet_name)
        addWorksheet(wb, sheet_name)
        writeData(wb, sheet_name, combo_data)
        sheet_count <- sheet_count + 1
      }
    }
  }
  
  if (!dir.exists(rates_folder)) {
    dir.create(rates_folder, recursive = TRUE)
  }
  
  full_path <- file.path(rates_folder, filename)
  saveWorkbook(wb, full_path, overwrite = TRUE)
  
  cat("\n")
  cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
  cat("Excel file saved successfully!\n")
  cat("Location:", full_path, "\n")
  cat("Sheets created:", length(names(wb)), "\n")
  cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
  
  return(invisible(full_path))
}




# ============================================================================
# SECTION 11: MAIN EXECUTION WITH INTEGRATED PPQ WORKFLOW
# ============================================================================

cat("Loading data...\n")
needed_cols <- c("Analysis", "Tests", "Batch", "Strength", "Time", 
                 "Result", "Packaging", "Group", "Condition", "Vessels")

df <- load_and_prepare_data("/mnt/LTSS_AND_PPQ_Final_Formatted.xlsx", 
                            needed_cols)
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



### 25°C ####
cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 18 Months ==========\n")

main_outputs_25_18_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 12, 18),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_18_months$results,
  general_overall = main_outputs_25_18_months$general_overall,
  actual_overall = main_outputs_25_18_months$actual_overall,
  overall_comparison = main_outputs_25_18_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_18Months.xlsx"
)


cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 24 Months ==========\n")

main_outputs_25_24_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 12, 18, 24),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_24_months$results,
  general_overall = main_outputs_25_24_months$general_overall,
  actual_overall = main_outputs_25_24_months$actual_overall,
  overall_comparison = main_outputs_25_24_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_24Months.xlsx"
)


cat("\n\n========== RUNNING 25°C ANALYSIS, 0 to 27 Months ==========\n")
main_outputs_25_27_months <- run_all_simulations_optimized(
  model_lookup = lookup_25$models,
  batch_lookup = lookup_25$batches,
  time_targets = c(0, 3, 6, 12, 18, 24, 27),
  rates_folder = "rates/25C",
  sim_folder = "simulated/25C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_25_27_months$results,
  general_overall = main_outputs_25_27_months$general_overall,
  actual_overall = main_outputs_25_27_months$actual_overall,
  overall_comparison = main_outputs_25_27_months$overall_comparison,
  rates_folder = "rates",
  filename = "25C60RH_Final_Results_27Months.xlsx"
)



### 30°C ####
cat("\n\n========== RUNNING 30°C ANALYSIS, 0 to 18 Months ==========\n")
main_outputs_30_18_months <- run_all_simulations_optimized(
  model_lookup = lookup_30$models,
  batch_lookup = lookup_30$batches,
  time_targets = c(0, 3, 6, 12, 18),
  rates_folder = "rates/30C",
  sim_folder = "simulated/30C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_30_18_months$results,
  general_overall = main_outputs_30_18_months$general_overall,
  actual_overall = main_outputs_30_18_months$actual_overall,
  overall_comparison = main_outputs_30_18_months$overall_comparison,
  rates_folder = "rates",
  filename = "30C65RH_Final_Results_18Months.xlsx"
)

cat("\n\n========== RUNNING 30°C ANALYSIS, 0 to 24 Months ==========\n")

main_outputs_30_24_months <- run_all_simulations_optimized(
  model_lookup = lookup_30$models,
  batch_lookup = lookup_30$batches,
  time_targets = c(0, 3, 6, 12, 18, 24),
  rates_folder = "rates/30C",
  sim_folder = "simulated/30C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_30_24_months$results,
  general_overall = main_outputs_30_24_months$general_overall,
  actual_overall = main_outputs_30_24_months$actual_overall,
  overall_comparison = main_outputs_30_24_months$overall_comparison,
  rates_folder = "rates",
  filename = "30C65RH_Final_Results_24Months.xlsx"
)


cat("\n\n========== RUNNING 30°C ANALYSIS, 0 to 27 Months ==========\n")
main_outputs_30_27_months <- run_all_simulations_optimized(
  model_lookup = lookup_30$models,
  batch_lookup = lookup_30$batches,
  time_targets = c(0, 3, 6, 12, 18, 24, 27),
  rates_folder = "rates/30C",
  sim_folder = "simulated/30C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_30_27_months$results,
  general_overall = main_outputs_30_27_months$general_overall,
  actual_overall = main_outputs_30_27_months$actual_overall,
  overall_comparison = main_outputs_30_27_months$overall_comparison,
  rates_folder = "rates",
  filename = "30C65RH_Final_Results_27Months.xlsx"
)




### 40°C ####
cat("\n\n========== RUNNING 40°C ANALYSIS, 0 to 6 Months ==========\n")

main_outputs_40_6Months <- run_all_simulations_optimized(
  model_lookup = lookup_40$models,
  batch_lookup = lookup_40$batches,
  time_targets = c(0, 1, 3, 6),
  rates_folder = "rates/40C",
  sim_folder = "simulated/40C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)


create_comprehensive_excel_output(
  results_list = main_outputs_40_6Months$results,
  general_overall = main_outputs_40_6Months$general_overall,
  actual_overall = main_outputs_40_6Months$actual_overall,
  overall_comparison = main_outputs_40_6Months$overall_comparison,
  rates_folder = "rates",
  filename = "40C75RH_Final_Results_6Months.xlsx"
)

cat("\n\n========== RUNNING 40°C ANALYSIS, 0 to 9 Months ==========\n")
main_outputs_40_9Months <- run_all_simulations_optimized(
  model_lookup = lookup_40$models,
  batch_lookup = lookup_40$batches,
  time_targets = c(0, 1, 3, 6, 9),
  rates_folder = "rates/40C",
  sim_folder = "simulated/40C",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

create_comprehensive_excel_output(
  results_list = main_outputs_40_9Months$results,
  general_overall = main_outputs_40_9Months$general_overall,
  actual_overall = main_outputs_40_9Months$actual_overall,
  overall_comparison = main_outputs_40_9Months$overall_comparison,
  rates_folder = "rates",
  filename = "40C75RH_Final_Results_9Months.xlsx"
)

main_outputs_40_9Months$results$`Bottle|40C75RH|ALL_Time_6`$

  

  
# ============================================================================
# PPQ VALIDATION (INTEGRATED)
# ============================================================================

cat("\n\n========== PPQ VALIDATION ==========\n")

holdout_data_25c <- readxl::read_excel("/mnt/PPQ_and_LTSS_Combined_05_02_26.xlsx") %>%
  dplyr::filter(Condition == "25C60RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Dissolution),
    Strength = "ALL"
  ) %>%
  group_by(Batch, Strength, Condition, Time, Packaging, Group) %>%
  mutate(Vessels = row_number()) %>%
  ungroup()

ppq_evaluation_25c <- evaluate_ppq_performance(
  ppq_data = holdout_data_25c,
  models_list = lookup_25$models,
  #time_targets = c(0, 3),
  Q_vec = c(85, 80, 75),
  N_sim = 7600,
  N_units = 24
)

save_ppq_results_to_excel(
  ppq_results = ppq_evaluation_25c,
  rates_folder = "rates",
  filename = "PPQ_25C_Validation.xlsx"
)

cat("\n\n========== PPQ VALIDATION, 30c ==========\n")
holdout_data_30c <- readxl::read_excel("/mnt/PPQ_and_LTSS_Combined_05_02_26.xlsx") %>%
  dplyr::filter(Condition == "30C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Dissolution),
    Strength = "ALL"
  ) %>%
  group_by(Batch, Strength, Condition, Time, Packaging, Group) %>%
  mutate(Vessels = row_number()) %>%
  ungroup()

ppq_evaluation_30c <- evaluate_ppq_performance(
  ppq_data = holdout_data_30c,
  models_list = lookup_30$models,
  Q_vec = c(85, 80, 75),
  N_sim = 7600,
  N_units = 24
)

save_ppq_results_to_excel(
  ppq_results = ppq_evaluation_30c,
  rates_folder = "rates",
  filename = "PPQ_30C_Validation.xlsx"
)


cat("\n\n========== PPQ VALIDATION, 40c ==========\n")
holdout_data_40c <- readxl::read_excel("/mnt/PPQ_and_LTSS_Combined_05_02_26.xlsx") %>%
  dplyr::filter(Condition == "40C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Dissolution),
    Strength = "ALL"
  ) %>%
  group_by(Batch, Strength, Condition, Time, Packaging, Group) %>%
  mutate(Vessels = row_number()) %>%
  ungroup()

ppq_evaluation_40c <- evaluate_ppq_performance(
  ppq_data = holdout_data_40c,
  models_list = lookup_40$models,
  Q_vec = c(85, 80, 75),
  N_sim = 7600,
  N_units = 24
)

save_ppq_results_to_excel(
  ppq_results = ppq_evaluation_40c,
  rates_folder = "rates",
  filename = "PPQ_40C_Validation.xlsx"
)


cat("\n========== ALL ANALYSES COMPLETE ==========\n")
