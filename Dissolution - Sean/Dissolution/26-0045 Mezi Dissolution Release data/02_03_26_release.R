
# RELEASE DISSOLUTION ANALYSIS
# Model: Bayesian Hierarchical Weibull — Batch Random Intercept Only
# Simulation: Single time-point (release), no Packaging/Condition/Strength strat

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

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  path
}

create_filename <- function(..., ext = ".csv") {
  paste0(gsub("[^A-Za-z0-9_]", "_", paste(..., sep = "_")), ext)
}

# ============================================================================
# SECTION 2: UNIFIED STAGE FAILURE CHECKER
# ============================================================================

check_stage_failures <- function(dissolution_values, Q, stage_n = c(6, 12, 24)) {
  n_available <- length(dissolution_values)
  
  if (n_available < stage_n[1]) {
    return(list(stage1_fail = NA, stage2_fail = NA, stage3_fail = NA,
                overall_fail = NA, failed_at_stage = NA))
  }
  
  stage1_units <- dissolution_values[1:stage_n[1]]
  stage1_pass  <- all(stage1_units >= Q + 5, na.rm = TRUE)
  
  if (stage1_pass) {
    return(list(stage1_fail = FALSE, stage2_fail = NA, stage3_fail = NA,
                overall_fail = FALSE, failed_at_stage = 0))
  }
  
  stage1_fail <- TRUE
  
  if (any(stage1_units < Q - 25, na.rm = TRUE)) {
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = TRUE,
                overall_fail = TRUE, failed_at_stage = 3))
  }
  
  if (any(stage1_units < Q - 15, na.rm = TRUE)) {
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = NA,
                overall_fail = TRUE, failed_at_stage = 2))
  }
  
  if (n_available < stage_n[2]) {
    return(list(stage1_fail = TRUE, stage2_fail = NA, stage3_fail = NA,
                overall_fail = NA, failed_at_stage = NA))
  }
  
  stage2_units <- dissolution_values[1:stage_n[2]]
  stage2_pass  <- mean(stage2_units, na.rm = TRUE) >= Q &&
    all(stage2_units >= Q - 15, na.rm = TRUE)
  
  if (stage2_pass) {
    return(list(stage1_fail = TRUE, stage2_fail = FALSE, stage3_fail = NA,
                overall_fail = FALSE, failed_at_stage = 0))
  }
  
  stage2_fail    <- TRUE
  n_below_15_s2  <- sum(stage2_units < (Q - 15), na.rm = TRUE)
  any_below_25_s2 <- any(stage2_units < (Q - 25), na.rm = TRUE)
  
  if (n_below_15_s2 > 2 || any_below_25_s2) {
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = TRUE,
                overall_fail = TRUE, failed_at_stage = 3))
  }
  
  if (n_available < stage_n[3]) {
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = NA,
                overall_fail = NA, failed_at_stage = NA))
  }
  
  stage3_units <- dissolution_values[1:stage_n[3]]
  n_below_15   <- sum(stage3_units < (Q - 15), na.rm = TRUE)
  stage3_pass  <- mean(stage3_units, na.rm = TRUE) >= Q &&
    n_below_15 <= 2 &&
    all(stage3_units >= Q - 25, na.rm = TRUE)
  
  if (stage3_pass) {
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = FALSE,
                overall_fail = FALSE, failed_at_stage = 0))
  }
  
  return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = TRUE,
              overall_fail = TRUE, failed_at_stage = 3))
}

# ============================================================================
# SECTION 3: STAGE PROBABILITY CALCULATOR (VECTORIZED ROBUST)
# ============================================================================

calculate_stage_probabilities_vectorized_robust <- function(sim_matrix, Q) {
  N_sim       <- nrow(sim_matrix)
  stage1_fail <- logical(N_sim)
  stage2_fail <- logical(N_sim)
  stage3_fail <- logical(N_sim)
  
  for (i in seq_len(N_sim)) {
    res <- check_stage_failures(sim_matrix[i, ], Q)
    stage1_fail[i] <- isTRUE(res$stage1_fail)
    stage2_fail[i] <- isTRUE(res$stage2_fail)
    stage3_fail[i] <- isTRUE(res$stage3_fail)
  }
  
  stage2_candidates <- stage1_fail
  stage3_candidates <- stage1_fail & stage2_fail
  
  list(
    Stage1_Fail_uncond = round(mean(stage1_fail) * 100, 6),
    Stage2_Fail_uncond = round(mean(stage2_fail) * 100, 6),
    Stage3_Fail_uncond = round(mean(stage3_fail) * 100, 6),
    S2_Fail_cond_S1    = round(if (sum(stage2_candidates) > 0)
      mean(stage2_fail[stage2_candidates]) * 100 else NA, 6),
    S3_Fail_cond_S2    = round(if (sum(stage3_candidates) > 0)
      mean(stage3_fail[stage3_candidates]) * 100 else NA, 6)
  )
}

# ============================================================================
# SECTION 4: DATA LOADING
# ============================================================================

load_and_prepare_data <- function(file_path, needed_cols) {
  df_raw       <- read_xlsx(file_path)
  df_raw       <- as.data.frame(df_raw)
  present_cols <- colnames(df_raw)
  
  if (!all(needed_cols %in% present_cols)) {
    stop(paste("Required columns missing! Present:",
               paste(present_cols, collapse = ", ")))
  }
  
  df <- dplyr::select(df_raw, all_of(needed_cols))
  df$Batch <- as.character(trimws(df$Batch))
  return(df)
}

# ============================================================================
# SECTION 5: MODEL FITTING — BATCH RANDOM INTERCEPT ONLY, NO TIME
# ============================================================================

fit_bayesian_weibull_hierarchical <- function(df_sub) {
  mu    <- mean(df_sub$Dissolution, na.rm = TRUE)
  sigma <- sd(df_sub$Dissolution,   na.rm = TRUE)
  
  priors <- c(
    set_prior(paste0("normal(", round(mu, 4), ", ", round(sigma, 4), ")"),
              class = "Intercept"),
    set_prior("student_t(3, 0, 1)", class = "sd", group = "Batch"),
    set_prior("lognormal(0, 1)",    class = "shape")
  )
  
  fit <- brm(
    Dissolution ~ 1 + (1 | Batch),   # random intercept per batch; no Time
    data    = df_sub,
    family  = weibull(),
    prior   = priors,
    chains  = 4, iter = 2400, warmup = 500, cores = 5, seed = 123,
    control = list(adapt_delta = 0.99)
  )
  return(fit)
}

prep_model_lookup <- function(df, rates_folder) {
  ensure_dir(rates_folder)
  if (nrow(df) == 0) stop("No data available for model fitting.")
  
  cat("\nFitting release model on full dataset...\n")
  fit_bayes    <- fit_bayesian_weibull_hierarchical(df)
  model_lookup <- list(release = list(mod_bayes_weibull = fit_bayes, df_used = df))
  batch_lookup <- list(release = unique(df$Batch))
  
  capture.output(summary(fit_bayes),
                 file = file.path(rates_folder, "release_bayesian_weibull_summary.txt"))
  
  list(models = model_lookup, batches = batch_lookup)
}

# ============================================================================
# SECTION 6: SIMULATION — NO TIME COLUMN
# ============================================================================

simulate_batch_dissolution_bayes <- function(mod_bayes, batch,
                                             N_sim = 7600, N_units = 24) {
  if (is.null(mod_bayes)) return(NULL)
  
  newdata     <- data.frame(Batch = rep(batch, N_units))   # no Time
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata,
                                   draws = N_sim, allow_new_levels = TRUE)
  list(
    sim_matrix = pred_matrix,
    pred_mean  = mean(pred_matrix),
    pred_sd    = sd(as.vector(pred_matrix))
  )
}

# ============================================================================
# SECTION 7: GENERAL RISK (NEW BATCH) WITH CI + SAMPLING VARIABILITY
# ============================================================================

calculate_general_risk_release <- function(
    mod_bayes,
    Q_vec          = c(85, 80, 75),
    N_sim          = 7600,
    N_units        = 24,
    n_resamples    = 1000,
    actual_n_batches = NULL,
    actual_data    = NULL
) {
  if (is.null(mod_bayes)) { warning("No model provided."); return(NULL) }
  
  if (is.null(actual_n_batches)) {
    actual_n_batches <- if (!is.null(actual_data)) length(unique(actual_data$Batch)) else 10
    cat("  Using actual_n_batches:", actual_n_batches, "\n")
  }
  
  cat("  Simulating new batch at release...\n")
  newdata     <- data.frame(Batch = rep("newbatch", N_units))
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata,
                                   draws = N_sim, allow_new_levels = TRUE)
  
  calc_overall_stats <- function(fail_vector) {
    p_fail <- mean(fail_vector)
    se     <- sqrt(p_fail * (1 - p_fail) / N_sim)
    z      <- qnorm(0.975)
    denom  <- 1 + z^2 / N_sim
    center <- (p_fail + z^2 / (2 * N_sim)) / denom
    margin <- z * sqrt(p_fail * (1 - p_fail) / N_sim +
                         z^2 / (4 * N_sim^2)) / denom
    list(
      mean     = round(p_fail * 100, 4),
      se       = round(se * 100, 4),
      ci_lower = round(max(0, center - margin) * 100, 4),
      ci_upper = round(min(1, center + margin) * 100, 4)
    )
  }
  
  calc_sampling_variability <- function(fail_vector) {
    resampled_rates <- replicate(n_resamples, {
      idx <- sample(seq_len(N_sim), actual_n_batches, replace = FALSE)
      mean(fail_vector[idx]) * 100
    })
    list(
      expected_mean  = round(mean(resampled_rates), 4),
      expected_sd    = round(sd(resampled_rates), 4),
      percentile_2.5 = round(quantile(resampled_rates, 0.025), 4),
      percentile_97.5= round(quantile(resampled_rates, 0.975), 4),
      min            = round(min(resampled_rates), 4),
      max            = round(max(resampled_rates), 4)
    )
  }
  
  results_list <- vector("list", length(Q_vec))
  
  for (q_idx in seq_along(Q_vec)) {
    Q <- Q_vec[q_idx]
    cat("  Processing Q =", Q, "\n")
    
    stage1_fail <- logical(N_sim)
    stage2_fail <- logical(N_sim)
    stage3_fail <- logical(N_sim)
    overall_fail <- logical(N_sim)
    
    for (i in seq_len(N_sim)) {
      res <- check_stage_failures(pred_matrix[i, ], Q)
      stage1_fail[i]  <- isTRUE(res$stage1_fail)
      stage2_fail[i]  <- isTRUE(res$stage2_fail)
      stage3_fail[i]  <- isTRUE(res$stage3_fail)
      overall_fail[i] <- isTRUE(res$overall_fail)
    }
    
    s1 <- calc_overall_stats(stage1_fail)
    s2 <- calc_overall_stats(stage2_fail)
    s3 <- calc_overall_stats(stage3_fail)
    ov <- calc_overall_stats(overall_fail)
    
    s1_samp <- calc_sampling_variability(stage1_fail)
    s2_samp <- calc_sampling_variability(stage2_fail)
    s3_samp <- calc_sampling_variability(stage3_fail)
    ov_samp <- calc_sampling_variability(overall_fail)
    
    results_list[[q_idx]] <- data.frame(
      Model                   = "Bayesian",
      Q                       = Q,
      N_Simulations           = N_sim,
      N_Resamples             = n_resamples,
      Sample_Size_Simulated   = actual_n_batches,
      # Stage 1
      Stage1_Population_Mean  = s1$mean,
      Stage1_Population_SE    = s1$se,
      Stage1_Population_CI_95 = paste0("[", s1$ci_lower, "%, ", s1$ci_upper, "%]"),
      Stage1_SmallSample_MinMax = paste0("(", s1_samp$min, ", ", s1_samp$max, ")"),
      Stage1_Fail_Overall_Gen = s1$mean,
      # Stage 2
      Stage2_Population_Mean  = s2$mean,
      Stage2_Population_SE    = s2$se,
      Stage2_Population_CI_95 = paste0("[", s2$ci_lower, "%, ", s2$ci_upper, "%]"),
      Stage2_SmallSample_MinMax = paste0("(", s2_samp$min, ", ", s2_samp$max, ")"),
      Stage2_Fail_Overall_Gen = s2$mean,
      # Stage 3
      Stage3_Population_Mean  = s3$mean,
      Stage3_Population_SE    = s3$se,
      Stage3_Population_CI_95 = paste0("[", s3$ci_lower, "%, ", s3$ci_upper, "%]"),
      Stage3_SmallSample_MinMax = paste0("(", s3_samp$min, ", ", s3_samp$max, ")"),
      Stage3_Fail_Overall_Gen = s3$mean,
      # Overall
      Overall_Population_Mean = ov$mean,
      Overall_Population_SE   = ov$se,
      Overall_Population_CI_95= paste0("[", ov$ci_lower, "%, ", ov$ci_upper, "%]"),
      Overall_Fail_Gen        = ov$mean,
      Type                    = "General_Release",
      stringsAsFactors        = FALSE
    )
  }
  
  do.call(rbind, results_list)
}

# ============================================================================
# SECTION 8: ACTUAL FAILURE RATES (NO TIME LOOP — SINGLE RELEASE SNAPSHOT)
# ============================================================================

calculate_actual_failure_rates_release <- function(
    df_sub,
    Q_vec   = c(85, 80, 75),
    stage_n = c(6, 12, 24)
) {
  if (nrow(df_sub) == 0) {
    warning("No data for actual failure rate calculation.")
    return(data.frame())
  }
  
  unique_batches <- unique(df_sub$Batch)
  results_list   <- list()
  
  safe_rate <- function(x, denom) {
    r <- (sum(x, na.rm = TRUE) / denom) * 100
    if (is.nan(r) || is.infinite(r)) return(NA_real_)
    round(r, 4)
  }
  
  get_failed_batches <- function(batch_ids, fail_vector) {
    idx <- which(fail_vector == TRUE & !is.na(fail_vector))
    if (length(idx) == 0) return("")
    paste(batch_ids[idx], collapse = ", ")
  }
  
  for (Q in Q_vec) {
    batch_eval <- data.frame(
      Batch        = unique_batches,
      Stage1_Fail  = NA,
      Stage2_Fail  = NA,
      Stage3_Fail  = NA,
      Overall_Fail = NA,
      stringsAsFactors = FALSE
    )
    
    for (i in seq_along(unique_batches)) {
      dat <- df_sub %>%
        filter(Batch == unique_batches[i]) %>%
        mutate(Vessel = as.numeric(Vessel)) %>%
        arrange(Vessel)
      
      if (nrow(dat) == 0) next
      res <- check_stage_failures(dat$Dissolution, Q, stage_n)
      
      batch_eval$Stage1_Fail[i]  <- res$stage1_fail
      batch_eval$Stage2_Fail[i]  <- res$stage2_fail
      batch_eval$Stage3_Fail[i]  <- res$stage3_fail
      batch_eval$Overall_Fail[i] <- res$overall_fail
    }
    
    n <- nrow(batch_eval)
    
    results_list[[length(results_list) + 1]] <- data.frame(
      Q                    = Q,
      Type                 = "Actual",
      N_Batches            = n,
      N_Stage1_Eval        = sum(!is.na(batch_eval$Stage1_Fail)),
      N_Stage1_Fail        = sum(batch_eval$Stage1_Fail,  na.rm = TRUE),
      Rate_Stage1_Fail     = safe_rate(batch_eval$Stage1_Fail,  n),
      Batches_Stage1_Fail  = get_failed_batches(batch_eval$Batch, batch_eval$Stage1_Fail),
      N_Stage2_Eval        = sum(!is.na(batch_eval$Stage2_Fail)),
      N_Stage2_Fail        = sum(batch_eval$Stage2_Fail,  na.rm = TRUE),
      Rate_Stage2_Fail     = safe_rate(batch_eval$Stage2_Fail,  n),
      Batches_Stage2_Fail  = get_failed_batches(batch_eval$Batch, batch_eval$Stage2_Fail),
      N_Stage3_Eval        = sum(!is.na(batch_eval$Stage3_Fail)),
      N_Stage3_Fail        = sum(batch_eval$Stage3_Fail,  na.rm = TRUE),
      Rate_Stage3_Fail     = safe_rate(batch_eval$Stage3_Fail,  n),
      Batches_Stage3_Fail  = get_failed_batches(batch_eval$Batch, batch_eval$Stage3_Fail),
      N_Overall_Eval       = sum(!is.na(batch_eval$Overall_Fail)),
      N_Overall_Fail       = sum(batch_eval$Overall_Fail, na.rm = TRUE),
      Rate_Overall_Fail    = safe_rate(batch_eval$Overall_Fail, n),
      Batches_Overall_Fail = get_failed_batches(batch_eval$Batch, batch_eval$Overall_Fail),
      stringsAsFactors     = FALSE
    )
  }
  
  do.call(rbind, results_list)
}

# ============================================================================
# SECTION 9: CORE SIMULATION ANALYSIS
# ============================================================================

run_sim_analysis_release <- function(
    df_sub,
    rates_folder,
    sim_folder,
    mod_bayes,
    N_sim    = 7600,
    N_units  = 24,
    Q_vec    = c(85, 80, 75)
) {
  cat("\n--- Running Bayesian release-point analysis ---\n")
  batch_ids <- unique(df_sub$Batch)
  set.seed(123)
  
  # ---------- Batch-specific simulations ----------
  batch_rates_list <- list()
  all_sim_data     <- list()
  
  for (batch in batch_ids) {
    sim_out <- simulate_batch_dissolution_bayes(mod_bayes, batch, N_sim, N_units)
    if (is.null(sim_out)) next
    
    all_sim_data[[batch]] <- data.frame(
      Simulated_Dissolution = as.vector(sim_out$sim_matrix),
      Batch                 = batch,
      stringsAsFactors      = FALSE
    )
    
    for (Q in Q_vec) {
      sp <- calculate_stage_probabilities_vectorized_robust(sim_out$sim_matrix, Q)
      batch_rates_list[[length(batch_rates_list) + 1]] <- data.frame(
        Model                      = "Bayesian",
        Batch                      = batch,
        Q                          = Q,
        Stage1_Fail_uncond         = sp$Stage1_Fail_uncond,
        Stage2_Fail_uncond         = sp$Stage2_Fail_uncond,
        Stage3_Fail_uncond         = sp$Stage3_Fail_uncond,
        S2_Fail_cond_s1            = sp$S2_Fail_cond_S1,
        S3_Fail_cond_S2            = sp$S3_Fail_cond_S2,
        Predicted_Mean_Dissolution = round(sim_out$pred_mean, 6),
        stringsAsFactors           = FALSE
      )
    }
  }
  
  batch_rates_df <- do.call(rbind, batch_rates_list)
  all_sim_df     <- do.call(rbind, all_sim_data)
  
  # ---------- Batch summary stats (min/max per Q) ----------
  summary_stats_list <- lapply(Q_vec, function(Q) {
    bq <- batch_rates_df[batch_rates_df$Q == Q, ]
    if (nrow(bq) == 0) return(NULL)
    data.frame(
      Model = "Bayesian", Q = Q,
      Stage1_Fail_uncond_min_batch  = min(bq$Stage1_Fail_uncond,  na.rm = TRUE),
      Stage1_Fail_uncond_Max_batch  = max(bq$Stage1_Fail_uncond,  na.rm = TRUE),
      Stage2_Fail_uncond_Min_batch  = min(bq$Stage2_Fail_uncond,  na.rm = TRUE),
      Stage2_Fail_uncond_Max_batch  = max(bq$Stage2_Fail_uncond,  na.rm = TRUE),
      Stage3_Fail_uncond_Min_batch  = min(bq$Stage3_Fail_uncond,  na.rm = TRUE),
      Stage3_Fail_uncond_Max_batch  = max(bq$Stage3_Fail_uncond,  na.rm = TRUE),
      Type                          = "Batch",
      stringsAsFactors              = FALSE
    )
  })
  summary_stats_df <- do.call(rbind, summary_stats_list)
  
  # ---------- General risk (new batch) ----------
  general_risk_df <- calculate_general_risk_release(
    mod_bayes        = mod_bayes,
    Q_vec            = Q_vec,
    N_sim            = N_sim,
    N_units          = N_units,
    n_resamples      = 1000,
    actual_data      = df_sub
  )
  
  # ---------- Actual failure rates ----------
  actual_fail_rates <- calculate_actual_failure_rates_release(
    df_sub  = df_sub,
    Q_vec   = Q_vec,
    stage_n = c(6, 12, 24)
  )
  
  # ---------- Combined comparison ----------
  general_risk_simple <- general_risk_df %>%
    select(Model, Q,
           Stage1_Fail_uncond_gen  = Stage1_Fail_Overall_Gen,
           Stage2_Fail_uncond_gen  = Stage2_Fail_Overall_Gen,
           Stage3_Fail_uncond_gen  = Stage3_Fail_Overall_Gen,
           Stage1_Population_CI_95, Stage2_Population_CI_95, Stage3_Population_CI_95,
           Stage1_SmallSample_MinMax, Stage2_SmallSample_MinMax, Stage3_SmallSample_MinMax,
           Overall_Fail_Gen, Type)
  
  combined_report <- general_risk_simple %>%
    left_join(summary_stats_df, by = c("Model", "Q"))
  
  if (nrow(actual_fail_rates) > 0) {
    combined_report <- combined_report %>%
      left_join(actual_fail_rates, by = "Q")
  }
  
  comp_summary <- combined_report %>%
    rename(
      Predicted_Stage1  = Stage1_Fail_uncond_gen,
      Min_Stage1        = Stage1_Fail_uncond_min_batch,
      Max_Stage1        = Stage1_Fail_uncond_Max_batch,
      Actual_Stage1     = Rate_Stage1_Fail,
      Predicted_Stage2  = Stage2_Fail_uncond_gen,
      Min_Stage2        = Stage2_Fail_uncond_Min_batch,
      Max_Stage2        = Stage2_Fail_uncond_Max_batch,
      Actual_Stage2     = Rate_Stage2_Fail,
      Predicted_Stage3  = Stage3_Fail_uncond_gen,
      Min_Stage3        = Stage3_Fail_uncond_Min_batch,
      Max_Stage3        = Stage3_Fail_uncond_Max_batch,
      Actual_Stage3     = Rate_Stage3_Fail
    ) %>%
    select(
      Model, Q,
      Predicted_Stage1, Min_Stage1, Max_Stage1, Actual_Stage1,
      Predicted_Stage2, Min_Stage2, Max_Stage2, Actual_Stage2,
      Predicted_Stage3, Min_Stage3, Max_Stage3, Actual_Stage3,
      Stage1_Population_CI_95, Stage2_Population_CI_95, Stage3_Population_CI_95,
      Stage1_SmallSample_MinMax, Stage2_SmallSample_MinMax, Stage3_SmallSample_MinMax,
      Overall_Fail_Gen,
      everything()
    )
  
  # ---------- Conditional / unconditional reshape (data.table) ----------
  comp_dt <- as.data.table(comp_summary)
  
  # --- pull conditional values from batch rates ---
  cond_vals <- batch_rates_df %>%
    group_by(Q) %>%
    summarise(
      Cond_Stage2 = mean(S2_Fail_cond_s1, na.rm = TRUE),
      Cond_Stage3 = mean(S3_Fail_cond_S2, na.rm = TRUE),
      .groups = "drop"
    )
  
  comp_dt <- merge(comp_dt, as.data.table(cond_vals), by = "Q", all.x = TRUE)
  
  uncond <- copy(comp_dt)
  uncond[, Result_Type := "Unconditional"]
  uncond[, c("Cond_Stage2", "Cond_Stage3") := NULL]
  
  cond <- comp_dt[, .(
    Result_Type      = "Conditional",
    Model            = Model,
    Q                = Q,
    Predicted_Stage1 = NA_real_, Min_Stage1 = NA_real_,
    Max_Stage1       = NA_real_, Actual_Stage1 = NA_real_,
    Predicted_Stage2 = Cond_Stage2, Min_Stage2 = NA_real_,
    Max_Stage2       = NA_real_, Actual_Stage2 = NA_real_,
    Predicted_Stage3 = Cond_Stage3, Min_Stage3 = NA_real_,
    Max_Stage3       = NA_real_, Actual_Stage3 = NA_real_
  )]
  
  comp_summary_conditional <- rbindlist(list(uncond, cond),
                                        fill = TRUE, use.names = TRUE)
  setcolorder(comp_summary_conditional,
              intersect(c("Result_Type", names(comp_summary)),
                        names(comp_summary_conditional)))
  comp_summary_conditional <- as.data.frame(comp_summary_conditional)
  
  # ---------- Save CSVs ----------
  write.csv(comp_summary,
            file.path(rates_folder, "release_fail_comp.csv"),
            row.names = FALSE)
  write.csv(comp_summary_conditional,
            file.path(rates_folder, "release_fail_comp_cond.csv"),
            row.names = FALSE)
  
  # ============================================================
  # PLOTS
  # ============================================================
  if (!is.null(all_sim_df) && nrow(all_sim_df) > 0) {
    
    # ---------- Sample ONCE — p2 and p3 only ----------
    set.seed(123)
    violin_sim_df <- all_sim_df %>%
      dplyr::group_by(Batch) %>%
      dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE) %>%
      dplyr::ungroup()
    
    # -- p1: Jitter (pooled) — exactly as requested, untouched --
    p1 <- ggplot(
      all_sim_df %>% dplyr::sample_n(min(100000, nrow(all_sim_df))),
      aes(x = factor(1), y = Simulated_Dissolution)
    ) +
      geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
      geom_hline(yintercept = Q_vec, linetype = "dashed",
                 color = c("#0072B2", "#E69F00", "#56B4E9")) +
      annotate("text", x = 1.08, y = Q_vec,
               label = paste0("Q=", Q_vec),
               hjust = 0, color = c("#0072B2", "#E69F00", "#56B4E9"),
               family = "Segoe UI", size = 2.5) +
      labs(x = "Simulated Samples", y = "Dissolution (%)",
           title = "Simulated Dissolution at Release\nBayesian Hierarchical Weibull (brms)") +
      theme_bw(base_size = 7, base_family = "Segoe UI") +
      theme(axis.text.x = element_blank(),
            panel.grid.major.x = element_blank())
    ggsave(file.path(sim_folder, "release_SampleDist_bayes.png"),
           p1, width = 1800, height = 900, dpi = 300, units = "px")
    
    # -- p2: Violin per batch — violin_sim_df --
    p2 <- ggplot(
      violin_sim_df,
      aes(x = Batch, y = Simulated_Dissolution)
    ) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_hline(yintercept = Q_vec, linetype = "dashed",
                 color = c("#0072B2", "#E69F00", "#56B4E9")) +
      annotate("text", x = 1, y = Q_vec,
               label = paste0("Q=", Q_vec, "%"),
               color = c("#0072B2", "#E69F00", "#56B4E9"),
               size = 2.5, hjust = 0, vjust = -0.3, family = "Segoe UI") +
      labs(x = "Batch", y = "Dissolution (%)",
           title = "Simulated Dissolution per Batch at Release\nBayesian Hierarchical Weibull (brms)") +
      theme_bw(base_size = 7, base_family = "Segoe UI") +
      theme(
        panel.grid.major.x = element_blank(),
        axis.text.x        = element_text(angle = 45, hjust = 1, vjust = 1)
      )
    ggsave(file.path(sim_folder, "release_BatchViolin_bayes.png"),
           p2, width = 1800, height = 900, dpi = 300, units = "px")
    
    # -- p3: Actual vs Simulated — same violin_sim_df --
    if (nrow(df_sub) > 0) {
      p3 <- ggplot(
        violin_sim_df,
        aes(x = Batch, y = Simulated_Dissolution)
      ) +
        geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
        geom_jitter(data = df_sub,
                    aes(x = Batch, y = Dissolution),
                    width = 0.07, alpha = 1, size = 1.5,
                    color = "#D55E00", show.legend = FALSE) +
        geom_hline(yintercept = Q_vec, linetype = "dashed",
                   color = c("#0072B2", "#E69F00", "#56B4E9")) +
        annotate("text", x = 0.5, y = Q_vec,
                 label = paste0("Q=", Q_vec, "%"),
                 color = c("#0072B2", "#E69F00", "#56B4E9"),
                 size = 2.5, hjust = 0, vjust = -0.3, family = "Segoe UI") +
        labs(x = "Batch", y = "Dissolution (%)",
             title = "Actual vs Simulated Dissolution at Release\nBayesian Hierarchical Weibull (brms)") +
        theme_bw(base_size = 7, base_family = "Segoe UI") +
        theme(
          panel.grid.major.x = element_blank(),
          axis.text.x        = element_text(angle = 45, hjust = 1, vjust = 1)
        )
      ggsave(file.path(sim_folder, "release_BatchVsActual_bayes.png"),
             p3, width = 1800, height = 900, dpi = 300, units = "px")
    }
  }
  
  
  list(
    batch_rates          = batch_rates_df,
    general_risk         = general_risk_df,
    batch_stats          = summary_stats_df,
    actual_rates         = actual_fail_rates,
    comparison           = comp_summary,
    comparison_cond      = comp_summary_conditional,
    simulated_data       = all_sim_df
  )
}

# ============================================================================
# SECTION 10: ORCHESTRATION
# ============================================================================

run_release_simulation <- function(model_lookup, rates_folder, sim_folder,
                                   seed_val = 123) {
  set.seed(seed_val)
  ensure_dir(rates_folder)
  ensure_dir(sim_folder)
  
  fit    <- model_lookup$models[["release"]]
  result <- run_sim_analysis_release(
    df_sub       = fit$df_used,
    rates_folder = rates_folder,
    sim_folder   = sim_folder,
    mod_bayes    = fit$mod_bayes_weibull
  )
  list(results = list(release = result))
}

# ============================================================================
# SECTION 11: EXCEL OUTPUT
# ============================================================================

create_release_excel_output <- function(
    results_list,
    general_risk_df,
    actual_rates_df,
    rates_folder,
    filename = "Release_Final_Results.xlsx"
) {
  wb <- createWorkbook()
  
  # Sheet 1: Overall comparison (general risk vs actual)
  overall_comp <- general_risk_df %>%
    left_join(actual_rates_df %>%
                select(Q, Rate_Stage1_Fail, Rate_Stage2_Fail,
                       Rate_Stage3_Fail, Rate_Overall_Fail,
                       Batches_Stage1_Fail, Batches_Stage2_Fail,
                       Batches_Stage3_Fail, Batches_Overall_Fail),
              by = "Q") %>%
    mutate(
      Diff_Stage1   = Rate_Stage1_Fail   - Stage1_Fail_Overall_Gen,
      Diff_Stage2   = Rate_Stage2_Fail   - Stage2_Fail_Overall_Gen,
      Diff_Stage3   = Rate_Stage3_Fail   - Stage3_Fail_Overall_Gen,
      Diff_Overall  = Rate_Overall_Fail  - Overall_Fail_Gen
    ) %>%
    select(
      Q, Model, N_Simulations, N_Resamples, Sample_Size_Simulated,
      Stage1_Population_Mean, Stage1_Population_SE, Stage1_Population_CI_95,
      Stage1_SmallSample_MinMax, Rate_Stage1_Fail, Diff_Stage1,
      Batches_Stage1_Fail,
      Stage2_Population_Mean, Stage2_Population_SE, Stage2_Population_CI_95,
      Stage2_SmallSample_MinMax, Rate_Stage2_Fail, Diff_Stage2,
      Batches_Stage2_Fail,
      Stage3_Population_Mean, Stage3_Population_SE, Stage3_Population_CI_95,
      Stage3_SmallSample_MinMax, Rate_Stage3_Fail, Diff_Stage3,
      Batches_Stage3_Fail,
      Overall_Population_Mean, Overall_Fail_Gen, Rate_Overall_Fail,
      Diff_Overall
    )
  
  addWorksheet(wb, "Overall_Comparison")
  writeData(wb, "Overall_Comparison", overall_comp)
  
  # Sheet 2: Simulated (general risk detail)
  addWorksheet(wb, "Simulated_General_Risk")
  writeData(wb, "Simulated_General_Risk", general_risk_df)
  
  # Sheet 3: Actual rates
  addWorksheet(wb, "Actual_Rates")
  writeData(wb, "Actual_Rates", actual_rates_df)
  
  # Sheet 4: Batch-level rates
  batch_rates <- results_list[["release"]]$batch_rates
  if (!is.null(batch_rates)) {
    addWorksheet(wb, "Batch_Rates")
    writeData(wb, "Batch_Rates", batch_rates)
  }
  
  # Sheet 5: Full comparison (unconditional)
  comp <- results_list[["release"]]$comparison
  if (!is.null(comp)) {
    addWorksheet(wb, "Comparison_Unconditional")
    writeData(wb, "Comparison_Unconditional", comp)
  }
  
  # Sheet 6: Conditional / unconditional side-by-side
  comp_cond <- results_list[["release"]]$comparison_cond
  if (!is.null(comp_cond)) {
    addWorksheet(wb, "Comparison_Conditional")
    writeData(wb, "Comparison_Conditional", comp_cond)
  }
  
  saveWorkbook(wb, file.path(rates_folder, filename), overwrite = TRUE)
  cat("Excel saved:", filename, "\n")
}

# ============================================================================
# SECTION 12: EXECUTION
# ============================================================================

cat("Loading data...\n")
needed_cols <- c("Batch", "Dissolution")   # no Vessel in file — we create it

df <- load_and_prepare_data(
  "/mnt/26-0045 Mezi Dissolution Release data/data_release_dissolution_noPPQ.xlsx",
  needed_cols
)

# ---------- Add Vessel column (V1–V12 per batch) ----------
df <- df %>%
  group_by(Batch) %>%
  mutate(Vessel = as.numeric(row_number())) %>%
  ungroup()

cat("Batches found:", length(unique(df$Batch)), "\n")
cat("Total rows:   ", nrow(df), "\n")
cat("Vessels per batch (should be 12):\n")
print(df %>% group_by(Batch) %>% summarise(N_Vessels = n(), .groups = "drop"))

# Fit model
lookup <- prep_model_lookup(df, rates_folder = "rates")

# Run simulation
main_outputs <- run_release_simulation(
  model_lookup = lookup,
  rates_folder = "rates",
  sim_folder   = "simulated",
  seed_val     = 123
)

# Save Excel
create_release_excel_output(
  results_list    = main_outputs$results,
  general_risk_df = main_outputs$results[["release"]]$general_risk,
  actual_rates_df = main_outputs$results[["release"]]$actual_rates,
  rates_folder    = "rates",
  filename        = "Release_Final_Results.xlsx"
)