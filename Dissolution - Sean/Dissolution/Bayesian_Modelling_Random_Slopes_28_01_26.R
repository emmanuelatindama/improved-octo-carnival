# ------------ Libraries ------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)
library(lme4)
library(MuMIn)
library(readxl)
library(fitdistrplus)
library(gamlss)
library(brms)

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
  keys <- rbind(keys, data.frame(Packaging=rep(pack_types, each=length(conditions)), Condition=rep(conditions, times=length(pack_types)), Strength="ALL", stringsAsFactors = FALSE))
  keys$key <- paste(keys$Packaging, keys$Condition, keys$Strength, sep="|")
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


fit_dissolution_models <- function(df_sub, packaging = NA, condition = NA, strength = NA, rates_folder = ".") {
  
  df_sub <- as.data.frame(df_sub)
  mod_fe_int    <- lm(Dissolution ~ Batch + Time, data = df_sub)
  mod_fe_slope  <- lm(Dissolution ~ Time * Batch, data = df_sub)
  mod_mixed_int <- tryCatch(lmer(Dissolution ~ Time + (1 | Batch), data = df_sub), error = function(e) NULL)
  mod_gamlss_weibull        <- tryCatch(gamlss(Dissolution ~ Time * Batch, data = df_sub, family = WEI), error = function(e) NULL)
  mod_gamlss_weibull_batch  <- tryCatch(gamlss(Dissolution ~ Time * Batch, sigma.formula = ~Batch, data = df_sub, family = WEI), error = function(e) NULL)
  mod_bayes_weibull <- fit_bayesian_weibull_hierarchical(df_sub)
  
  
  if (!is.null(mod_bayes_weibull)) {
    bayesian_outfile_base <- paste0(packaging, "_", condition, "_", strength, "_bayesian_weibull")
    #saveRDS(mod_bayes_weibull, file = file.path(rates_folder, paste0(bayesian_outfile_base, ".rds")))
    bayes_summary <- summary(mod_bayes_weibull)
    capture.output(bayes_summary, file = file.path(rates_folder, paste0(bayesian_outfile_base, "_summary.txt")))
    mcmc_trace_plot <- bayesplot::mcmc_trace(as.array(mod_bayes_weibull), regex_pars = c("b_", "sd_"))
    ggplot2::ggsave(file.path(rates_folder, paste0(bayesian_outfile_base, "_trace.png")), mcmc_trace_plot, width = 9, height = 5, dpi = 200)
  }
  
  RMSE_func <- function(model, type = "response") {
    res <- tryCatch(residuals(model, type = type), error = function(e) NA)
    if (is.numeric(res) && length(res) > 0 && !all(is.na(res))) {
      sqrt(mean(res^2, na.rm = TRUE))
    } else NA
  }
  
  
  gamlss_batch_RMSE <- if (!is.null(mod_gamlss_weibull_batch)) RMSE_func(mod_gamlss_weibull_batch, type="simple") else NA
  gamlss_batch_R2 <- tryCatch({
    if (!is.null(mod_gamlss_weibull_batch)) {
      null_model <- gamlss(Dissolution ~ 1, data = df_sub, family = WEI)
      1 - mod_gamlss_weibull_batch$G.deviance / null_model$G.deviance
    } else NA
  }, error = function(e) NA)
  
  # For Bayesian outputs
  bayes_R2 <- if (!is.null(mod_bayes_weibull)) {
    tryCatch(brms::bayes_R2(mod_bayes_weibull)[[1]], error = function(e) NA)
  } else NA
  
  
  bayes_RMSE <- if (!is.null(mod_bayes_weibull)) {
    tryCatch(sd(residuals(mod_bayes_weibull)), error = function(e) NA)
  } else NA
  
  
  bayes_AICc <- if (!is.null(mod_bayes_weibull)) {
    tryCatch(LOO(mod_bayes_weibull)$estimates['looic', 'Estimate'], error = function(e) NA)
  } else NA
  
  
  resid_sd_vec <- c(
    RMSE_func(mod_fe_int),
    RMSE_func(mod_fe_slope),
    if (is.null(mod_mixed_int)) NA else RMSE_func(mod_mixed_int),
    if (is.null(mod_gamlss_weibull)) NA else RMSE_func(mod_gamlss_weibull, type = "simple"),
    gamlss_batch_RMSE,
    bayes_RMSE
  )
  
  
  AICc_vec <- c(
    tryCatch(AICc(mod_fe_int), error = function(e) NA),
    tryCatch(AICc(mod_fe_slope), error = function(e) NA),
    if (is.null(mod_mixed_int)) NA else tryCatch(AICc(mod_mixed_int), error = function(e) NA),
    if (is.null(mod_gamlss_weibull)) NA else tryCatch(AIC(mod_gamlss_weibull), error = function(e) NA),
    if (is.null(mod_gamlss_weibull_batch)) NA else tryCatch(AIC(mod_gamlss_weibull_batch), error = function(e) NA),
    bayes_AICc
  )
  
  R2_vec <- c(
    tryCatch(summary(mod_fe_int)$r.squared, error = function(e) NA),
    tryCatch(summary(mod_fe_slope)$r.squared, error = function(e) NA),
    if (is.null(mod_mixed_int)) NA else tryCatch(r.squaredGLMM(mod_mixed_int)[1], error = function(e) NA),
    tryCatch({
      if (!is.null(mod_gamlss_weibull)) {
        null_model <- gamlss(Dissolution ~ 1, data = df_sub, family = WEI)
        1 - mod_gamlss_weibull$G.deviance / null_model$G.deviance
      } else NA
    }, error = function(e) NA),
    gamlss_batch_R2,
    bayes_R2
  )
  
  compare_models <- data.frame(
    Model = c(
      "Fixed Effects: lm(Batch + Time)",
      "Fixed Effects: lm(Time * Batch)",
      "Mixed Effects: lmer(Time + (1|Batch))",
      "GAMLSS: Weibull (global scale)",
      "GAMLSS: Weibull (batch-specific scale)",
      "Bayesian: Hierarchical Weibull (brms)"
    ),
    AICc = AICc_vec,
    R_squared = R2_vec,
    RMSE = resid_sd_vec,
    stringsAsFactors = FALSE
  )
  
  
  # Force best model selection
  best_model_type <- "GAMLSS: Weibull (global scale)"
  best_model <- mod_gamlss_weibull_batch
  
  # If batch-specific model fails, optionally fallback or throw warning:
  if (is.null(best_model)) {
    warning("Batch-specific GAMLSS Weibull failed to fit; returning NULL for best model.")
  }
  
  #best_model_idx <- which.min(ifelse(is.na(compare_models$RMSE), Inf, compare_models$RMSE))
  #best_model_type <- compare_models$Model[best_model_idx]
  #best_model <- switch(
  #  best_model_type,
  #  "Fixed Effects: lm(Time * Batch)"           = mod_fe_slope,
  #  "Fixed Effects: lm(Batch + Time)"           = mod_fe_int,
  #  "Mixed Effects: lmer(Time + (1|Batch))"     = mod_mixed_int,
  #  "GAMLSS: Weibull (global scale)"            = mod_gamlss_weibull,
  #  "GAMLSS: Weibull (batch-specific scale)"    = mod_gamlss_weibull_batch,
  #  "Bayesian: Hierarchical Weibull (brms)"     = mod_bayes_weibull,
  #  NULL
  #)
  
  cat(sprintf(
    "\n[Selection] Packaging: %s | Condition: %s | Strength: %s | Best Model: %s\n",
    as.character(packaging), as.character(condition), as.character(strength), best_model_type
  ))
  return(list(
    best_model = best_model, 
    best_type = best_model_type, 
    compare_models = compare_models,
    mod_bayes_weibull = mod_bayes_weibull # Always present in output!
  ))
}

simulate_batch_dissolution_bayes <- function(mod_bayes, batch, target_time, N_sim = 7600, N_units = 24) {
  if (is.null(mod_bayes)) return(NULL)
  newdata <- data.frame(Batch = rep(batch, N_units), Time = rep(target_time, N_units))
  
  #print(dim(newdata))
  #print(head(newdata))
  
  # posterior_predict returns matrix: rows = draws, cols = units
  pred_matrix <- posterior_predict(mod_bayes, newdata = newdata, draws = N_sim)
  pred_mean <- mean(pred_matrix)
  pred_sd <- sd(as.vector(pred_matrix))
  return(list(sim_matrix = pred_matrix, pred_mean = pred_mean, pred_sd = pred_sd))
}

simulate_batch_dissolution_gamlss <- function(mod, batch, target_time, N_sim, N_units, df_sub) {
  set.seed(seed_val)
  newdata <- data.frame(Batch = batch, Time = target_time)
  # Ensure df_sub exists as a global object for predict.gamlss
  assign("df_sub", df_sub, envir = .GlobalEnv)
  if (is.null(mod) || !inherits(mod, "gamlss")) return(NULL)
  pred_mu <- predict(mod, newdata = newdata, type = "response")
  callnames <- names(mod$call)
  if ("sigma.formula" %in% callnames) {
    pred_sigma <- as.numeric(predict(mod, newdata = newdata, what = "sigma", type = "response"))
  } else {
    pred_sigma <- as.numeric(exp(coef(mod, what="sigma")))
  }
  sim_matrix <- matrix(rweibull(N_sim * N_units, shape = pred_sigma, scale = pred_mu),
                       nrow = N_sim, ncol = N_units)
  if (any(is.na(sim_matrix))) return(NULL)
  return(list(sim_matrix = sim_matrix, pred_mean = pred_mu, pred_sigma = pred_sigma))
}


simulate_batch_dissolution <- function(mod, model_type, batch, target_time, N_sim, N_units, df_sub) {
  set.seed(seed_val)
  if (is.null(mod)) return(NULL)
  intercept <- NA; slope <- NA
  pred_mean <- NA; pred_sd <- NA
  
  if (inherits(mod, "lm")) {
    coef_full <- coef(mod)
    intercept <- coef_full["(Intercept)"]
    batch_term <- paste0("Batch", batch)
    if (batch_term %in% names(coef_full)) intercept <- intercept + coef_full[batch_term]
    slope <- coef_full["Time"]
    if (model_type == "Fixed Effects: lm(Time * Batch)") {
      slope_term <- paste0("Time:Batch", batch)
      if (slope_term %in% names(coef_full)) slope <- slope + coef_full[slope_term]
    }
    pred_mean <- intercept + slope * target_time
    pred_sd <- summary(mod)$sigma
    sim_matrix <- matrix(rnorm(N_sim * N_units, mean = pred_mean, sd = pred_sd),
                         nrow = N_sim, ncol = N_units)
  } else if (inherits(mod, "merMod")) {
    # Mixed model
    if ("Time" %in% names(fixef(mod)) && batch %in% rownames(ranef(mod)$Batch)) {
      intercept <- fixef(mod)['(Intercept)'] + ranef(mod)$Batch[batch, '(Intercept)']
      slope <- fixef(mod)['Time']
      if (model_type == "Mixed Effects: lmer(Time + (Time|Batch))" && "Time" %in% colnames(ranef(mod)$Batch)) {
        slope <- slope + ranef(mod)$Batch[batch, 'Time']
      }
      pred_mean <- intercept + slope * target_time
      pred_sd <- sigma(mod)
      sim_matrix <- matrix(rnorm(N_sim * N_units, mean = pred_mean, sd = pred_sd),
                           nrow = N_sim, ncol = N_units)
    } else {
      return(NULL)
    }
  } else {
    warning("Unsupported or NULL model_type in simulate_batch_dissolution")
    return(NULL)
  }
  if (any(is.na(sim_matrix))) return(NULL)
  return(list(sim_matrix = sim_matrix, pred_mean = pred_mean, pred_sd = pred_sd))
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

run_sim_analysis <- function(
    df_sub,
    packaging,
    condition,
    strength,
    target_time,
    rates_folder,
    sim_folder,
    mod_results # Pass pre-fitted models here!
) {
  cat("\n--- Running analysis for:",
      "\n  Packaging =", packaging,
      "\n  Condition =", condition,
      "\n  Strength  =", strength,
      "\n  Time      =", target_time, "\n")
  # Use pre-fitted model!
  model_type  <- mod_results$best_type
  mod_best    <- mod_results$best_model
  mod_bayes   <- mod_results$mod_bayes_weibull
  batch_ids   <- unique(df_sub$Batch)
  N_sim       <- 7600
  N_units     <- 24
  Q_vec       <- c(85, 80, 75)
  seed_val    <- 123
  set.seed(seed_val)
  print(mod_results$compare_models)
  write.csv(mod_results$compare_models,
            file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_model_comparison.csv")),
            row.names = FALSE
  )
  
  # Simulate with Best Model
  all_sim_best <- list()
  batch_rates_best <- list()
  for (batch in batch_ids) {
    sim_out <- NULL
    if (model_type == "GAMLSS: Weibull (global scale)" ||
        model_type == "GAMLSS: Weibull (batch-specific scale)"){
      sim_out <- simulate_batch_dissolution_gamlss(mod_best, batch, target_time, N_sim, N_units, df_sub)
    } else if (model_type == "Bayesian: Hierarchical Weibull (brms)"){
      sim_out <- simulate_batch_dissolution_bayes(mod_bayes, batch, target_time, N_sim, N_units)
    } else {
      sim_out <- simulate_batch_dissolution(mod_best, model_type, batch, target_time, N_sim, N_units, df_sub)
    }
    if (is.null(sim_out)) next
    sim_matrix <- sim_out$sim_matrix; pred_mean <- sim_out$pred_mean
    sim_df <- data.frame(Simulated_Dissolution = as.vector(sim_matrix), Batch = batch)
    all_sim_best[[batch]] <- sim_df
    for (Q in Q_vec) {
      stage_probs <- calculate_stage_probabilities(sim_matrix, Q)
      batch_rates_best[[length(batch_rates_best) + 1]] <- data.frame(
        Model = "Best",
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
  all_sim_best_df <- do.call(rbind, all_sim_best)
  batch_rates_best_df <- do.call(rbind, batch_rates_best)
  write.csv(batch_rates_best_df, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_batch_rates_best.csv")), row.names = FALSE)
  
  # POOLED rates (Best)
  overall_best <- data.frame()
  for (Q in Q_vec) {
    sim_all <- matrix(all_sim_best_df$Simulated_Dissolution, nrow = N_sim, ncol = N_units * length(batch_ids))
    stage_probs <- calculate_stage_probabilities(sim_all, Q)
    overall_best <- rbind(overall_best, data.frame(
      Model = "Best",
      Q = Q,
      Probability_of_Progressing_to_Stage2_Unconditional = stage_probs[[1]],
      Probability_of_Progressing_to_Stage3_Unconditional = stage_probs[[2]],
      Probability_of_Final_Progression_Unconditional     = stage_probs[[3]],
      Probability_of_Progressing_to_Stage3_Conditional   = stage_probs[[4]],
      Probability_of_Final_Progression_Conditional       = stage_probs[[5]],
      Packaging = packaging, Condition = condition, Strength = strength, Time = target_time
    ))
  }
  write.csv(overall_best, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_overall_rates_best.csv")), row.names = FALSE)
  
  # Simulate with Bayesian Model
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
      sim_all <- matrix(all_sim_bayes_df$Simulated_Dissolution, nrow = N_sim, ncol = N_units * length(batch_ids))
      stage_probs <- calculate_stage_probabilities(sim_all, Q)
      overall_bayes <- rbind(overall_bayes, data.frame(
        Model = "Bayesian",
        Q = Q,
        Probability_of_Progressing_to_Stage2_Unconditional = stage_probs[[1]],
        Probability_of_Progressing_to_Stage3_Unconditional = stage_probs[[2]],
        Probability_of_Final_Progression_Unconditional     = stage_probs[[3]],
        Probability_of_Progressing_to_Stage3_Conditional   = stage_probs[[4]],
        Probability_of_Final_Progression_Conditional       = stage_probs[[5]],
        Packaging = packaging, Condition = condition, Strength = strength, Time = target_time
      ))
    }
    write.csv(overall_bayes, file.path(rates_folder, paste0(packaging, "_", condition, "_", strength, "_overall_rates_bayes.csv")), row.names = FALSE)
  } else {
    all_sim_bayes_df <- NULL
    batch_rates_bayes_df <- NULL
    overall_bayes <- NULL
  }
  
  ### ----- Plots -----
  plot_prefix <- paste(packaging, condition, strength, paste0("Time", target_time), sep = "_")
  plot_prefix <- gsub("[^A-Za-z0-9_]", "", plot_prefix)
  # Best model plots
  if (!is.null(all_sim_best_df) && nrow(all_sim_best_df) > 0) {
    plot_sample_jitter(
      all_sim_best_df %>% dplyr::sample_n(min(100000, nrow(all_sim_best_df))),
      packaging, condition, strength, target_time, Q_vec,
      file.path(sim_folder, paste0(plot_prefix, "_SampleDist_best.png")), model_label = paste("Best Fit Model: ", model_type)
    )
    plot_batch_violin(
      all_sim_best_df %>% dplyr::group_by(Batch) %>% dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE),
      Q_vec, packaging, condition, strength, target_time,
      file.path(sim_folder, paste0(plot_prefix, "_BatchViolin_best.png")), model_label = paste("Best Fit Model: ", model_type)
    )
  }
  # Bayesian model plots
  if (!is.null(all_sim_bayes_df) && nrow(all_sim_bayes_df) > 0) {
    plot_sample_jitter(
      all_sim_bayes_df %>% dplyr::sample_n(min(100000, nrow(all_sim_bayes_df))),
      packaging, condition, strength, target_time, Q_vec,
      file.path(sim_folder, paste0(plot_prefix, "_SampleDist_bayes.png")), model_label = "Bayesian: Hierarchical Weibull (brms)"
    )
    plot_batch_violin(
      all_sim_bayes_df %>% dplyr::group_by(Batch) %>% dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE),
      Q_vec, packaging, condition, strength, target_time,
      file.path(sim_folder, paste0(plot_prefix, "_BatchViolin_bayes.png")), model_label = "Bayesian: Hierarchical Weibull (brms)"
    )
  }
  # Actual vs simulated plots (Best)
  df_input_time <- df_sub %>% dplyr::filter(Time == target_time)
  if (nrow(df_input_time) > 0 && !is.null(all_sim_best_df) && nrow(all_sim_best_df) > 0) {
    plot_actual_vs_simulated(
      all_sim_best_df %>% dplyr::group_by(Batch) %>% dplyr::sample_n(size = min(100000, dplyr::n()), replace = FALSE),
      df_input_time, Q_vec, packaging, condition, strength, target_time,
      file.path(sim_folder, paste0(plot_prefix, "_BatchVsActual_best.png")),
      model_label = paste("Best Fit Model: ", model_type)
    )
  }
  # Actual vs simulated plots (Bayesian)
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
    model      = mod_results$compare_models,
    batch_rates_best = batch_rates_best_df,
    overall_rates_best = overall_best,
    batch_rates_bayes = batch_rates_bayes_df,
    overall_rates_bayes = overall_bayes,
    simulated_best = all_sim_best_df,
    simulated_bayes = all_sim_bayes_df
  ))
}



# ----------- Fit Models For All Groups ----------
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
      fit <- fit_dissolution_models(df_sub, packaging, condition, strength, rates_folder)
      key <- keys$key[i]
      model_lookup[[key]] <- fit
      batch_lookup[[key]] <- unique(df_sub$Batch)
      # Save df_sub in fit for simulation use
      model_lookup[[key]]$df_used <- df_sub
    }
  }
  list(models = model_lookup, batches = batch_lookup)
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
    fit   <- model_lookup[[key]]   # Pre-fitted model!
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
      mod_results = fit # Pass the fitted model (no refit!)
    )
    results[[paste0(key, "_Time", tpt)]] <- out
    overall_results_list[[length(overall_results_list)+1]] <- if (!is.null(out$overall_rates_best)) out$overall_rates_best
    if (!is.null(out$simulated_best) && nrow(out$simulated_best) > 0) {
      simulated_runs_list[[length(simulated_runs_list)+1]] <- out$simulated_best
    }
    if (!is.null(out$simulated_bayes) && nrow(out$simulated_bayes) > 0) {
      simulated_runs_list[[length(simulated_runs_list)+1]] <- out$simulated_bayes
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
long_term    <- c("25C60RH", "30C75RH")

# ------------ Efficient Orchestration ------------


keys_40C <- build_group_keys(df, pack_types, strengths, conditions = c("40C75RH"))
keys_25C <- build_group_keys(df, pack_types, strengths, conditions = c("25C60RH"))
keys_30C <- build_group_keys(df, pack_types, strengths, conditions = c("30C75RH"))

keys_25C = keys_25C[1:2,]
keys_30C = keys_30C[1:2,]
keys_40C = keys_40C[1:2,]

keys_25C
keys_30C
keys_40C

keys_40C = keys_40C[1,]
keys_40C

lookup_40 <- prep_model_lookup(df, keys_40C, rates_folder = "rates")

exp(summary(lookup_40$models$`Bottle|40C75RH|ALL`$mod_bayes_weibull))

summ <- summary(lookup_40$models$`Bottle|40C75RH|ALL`$mod_bayes_weibull)

df_fixed <- as.data.frame(summ$fixed)
df_fixed$Estimate_exp <- exp(df_fixed$Estimate)
df_fixed$Lower_exp <- exp(df_fixed$`l-95% CI`)
df_fixed$Upper_exp <- exp(df_fixed$`u-95% CI`)



# 1. Fixed effects (edit these if needed)
fixef_mod <- fixef(mod)             # Replace 'mod' with your model object
fixed_intercept <- fixef_mod["Intercept", "Estimate"]
fixed_time      <- fixef_mod["Time", "Estimate"]

# 2. Random effects arrays (as you've extracted)
# Subset random effects arrays:
re_int <- ranef_mod[, , "Intercept"]
re_time <- ranef_mod[, , "Time"]
batch_names <- rownames(re_int)

# 3. Compute batch-specific log-scale intercepts/slopes
batch_intercepts_log <- fixed_intercept + re_int[, "Estimate"]
batch_slopes_log     <- fixed_time + re_time[, "Estimate"]

# (OPTIONAL) Compute lower/upper 95% intervals if desired:
batch_intercepts_log_lo <- fixed_intercept + re_int[, "Q2.5"]
batch_intercepts_log_hi <- fixed_intercept + re_int[, "Q97.5"]

batch_slopes_log_lo     <- fixed_time + re_time[, "Q2.5"]
batch_slopes_log_hi     <- fixed_time + re_time[, "Q97.5"]

# 4. Transform to original scale
batch_intercepts_orig    <- exp(batch_intercepts_log)
batch_intercepts_orig_lo <- exp(batch_intercepts_log_lo)
batch_intercepts_orig_hi <- exp(batch_intercepts_log_hi)

batch_slopes_orig    <- exp(batch_slopes_log)
batch_slopes_orig_lo <- exp(batch_slopes_log_lo)
batch_slopes_orig_hi <- exp(batch_slopes_log_hi)

# 5. Predicted value for a specified timepoint (e.g., t_val = 12)
t_val <- 6

batch_pred_log    <- batch_intercepts_log + batch_slopes_log * t_val
batch_pred_orig   <- exp(batch_pred_log)

batch_pred_log_lo <- batch_intercepts_log_lo + batch_slopes_log_lo * t_val
batch_pred_orig_lo <- exp(batch_pred_log_lo)

batch_pred_log_hi <- batch_intercepts_log_hi + batch_slopes_log_hi * t_val
batch_pred_orig_hi <- exp(batch_pred_log_hi)

# 6. Assemble final table
results <- data.frame(
  Batch                     = batch_names,
  Intercept_log             = round(batch_intercepts_log, 4),
  Intercept_orig            = round(batch_intercepts_orig, 4),
  Intercept_orig_lo_95CI    = round(batch_intercepts_orig_lo, 4),
  Intercept_orig_hi_95CI    = round(batch_intercepts_orig_hi, 4),
  Slope_log                 = round(batch_slopes_log, 4),
  Slope_orig                = round(batch_slopes_orig, 4),
  Slope_orig_lo_95CI        = round(batch_slopes_orig_lo, 4),
  Slope_orig_hi_95CI        = round(batch_slopes_orig_hi, 4),
  Pred_log_t12              = round(batch_pred_log, 4),
  Pred_orig_t12             = round(batch_pred_orig, 4),
  Pred_orig_t12_lo_95CI     = round(batch_pred_orig_lo, 4),
  Pred_orig_t12_hi_95CI     = round(batch_pred_orig_hi, 4)
)

# 7. Print summary table
print(results)

results[c(1,3,7,11)]

# 8. Optional: Pretty table
library(knitr)
kable(results, digits = 4)


#lookup_25 <- prep_model_lookup(df, keys_25C, rates_folder = "rates") # returns list(models=..., batches=...)
#lookup_30 <- prep_model_lookup(df, keys_30C, rates_folder = "rates") # returns list(models=..., batches=...)



main_outputs_25 <- run_all_simulations(
  model_lookup   = lookup_25$models,
  batch_lookup   = lookup_25$batches,
  time_targets   = c(18, 24, 27),         # or whatever times you want
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123                        # optional, sets reproducibility
)

main_outputs_30 <- run_all_simulations(
  model_lookup   = lookup_30$models,
  batch_lookup   = lookup_30$batches,
  time_targets   = c(18, 24, 27),         # or whatever times you want
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123                        # optional, sets reproducibility
)


main_outputs_40 <- run_all_simulations(
  model_lookup   = lookup_40$models,
  batch_lookup   = lookup_40$batches,
  time_targets   = c(6),         # or whatever times you want
  rates_folder   = "rates",
  sim_folder     = "simulated",
  seed_val       = 123                        # optional, sets reproducibility
)



main_outputs_25$results$`Bottle|25C60RH|ALL_Time18`$simulated_bayes$Batch
table(main_outputs_25$results$`Bottle|25C60RH|ALL_Time18`$simulated_bayes$Batch)

# Access combined results for reporting:
main_outputs$overall$

main_outputs_40
