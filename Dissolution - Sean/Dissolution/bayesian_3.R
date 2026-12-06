library(fitdistrplus)
library(brms)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)

# ======= Distribution Selection =====================================
choose_best_distribution <- function(y, beta_bounds=c(0,100)) {
  families <- c("normal","t","lognormal","gamma","cauchy","beta")
  results  <- lapply(families, function(fam) {
    tryCatch({
      if (fam == "lognormal" && any(y <= 0)) return(list(fam=fam, aic = Inf))
      if (fam == "gamma"    && any(y <= 0)) return(list(fam=fam, aic = Inf))
      if (fam == "beta") {
        lo <- beta_bounds[1]; hi <- beta_bounds[2]
        y01 <- (y - lo)/(hi-lo)
        if (any(y01 <= 0 | y01 >= 1)) return(list(fam = fam, aic = Inf))
      }
      fit <-
        if (fam == "normal")   fitdist(y, "norm")
      else if (fam == "t")   fitdist(y, "t")
      else if (fam == "lognormal") fitdist(y, "lnorm")
      else if (fam == "gamma")     fitdist(y, "gamma")
      else if (fam == "cauchy")    fitdist(y, "cauchy")
      else if (fam == "beta") {
        y01 <- pmax(pmin((y-beta_bounds[1])/(beta_bounds[2]-beta_bounds[1]), 1-1e-9), 1e-9)
        fitdist(y01, "beta")
      }
      list(fam = fam, aic = fit$aic, fit = fit)
    }, error = function(e) list(fam = fam, aic = Inf))
  })
  best <- results[[which.min(sapply(results, function(x) x$aic))]]
  df_est <- if (best$fam == "t") best$fit$estimate['df'] else NA
  list(family = best$fam, df_est = df_est, fit = best$fit)
}

# ======= Prepare Data ===============================================
prepare_data_for_model <- function(df, y_col, batch_col, time_col, beta_bounds=c(0,100), family) {
  y <- df[[y_col]]
  if (family %in% c("lognormal","gamma")) 
    base <- log(pmax(y, 1e-12))
  else if (family == "beta") {
    base <- log((pmax(pmin((y-beta_bounds[1])/(beta_bounds[2]-beta_bounds[1]), 1-1e-9), 1e-9)) /
                  (1-pmax(pmin((y-beta_bounds[1])/(beta_bounds[2]-beta_bounds[1]), 1-1e-9), 1e-9)))
  } else base <- y
  df$base <- base
  df$batch_idx <- as.integer(as.factor(df[[batch_col]]))
  df
}

# ======= Bayesian Model Setup ======================================= 
fit_bayesian_model <- function(df, family, time_col, batch_col) {
  formula_obj <- as.formula(paste("base ~", time_col, "+ (1|", batch_col, ")"))
  if (family == "cauchy") {
    brms_family <- student()
    priors <- prior(constant(1), class = "nu")
  } else {
    brms_family <- switch(family,
                          normal    = gaussian(),
                          t         = student(),
                          lognormal = lognormal(),
                          gamma     = Gamma(),
                          beta      = beta(),
                          gaussian()
    )
    priors <- NULL
  }
  brm(
    formula = formula_obj,
    data = df,
    family = brms_family,
    prior = priors,
    chains = 4,
    iter = 2700,
    warmup = 200,
    seed = 123,
    cores = 2
  )
}

# ======= Simulation Function (with run storage) ============================= 
simulate_batch_acceptance_with_runs <- function(post, batches, timepoints, Q, dist,
                                                beta_bounds = c(0,100), n_per_lot = 24,
                                                moderate_heavy_tails = TRUE, min_df = 8,
                                                collect_run_data = TRUE) {
  #ns <- nrow(post)
  ns <- 200
  summary_rows <- list()
  all_runs <- list()
  
  rvs_lot <- function(mu, sig, nu=NA, phi=NA, family) {
    if (is.na(mu) | is.na(sig) | !is.finite(mu) | !is.finite(sig) | sig < 1e-9)
      return(rep(NA, n_per_lot))
    if (family == "normal")      rnorm(n_per_lot, mean = mu, sd = sig)
    else if (family == "t")      mu + sig * rt(n_per_lot, df = ifelse(!is.na(nu), nu, min_df))
    else if (family == "cauchy") mu + sig * rt(n_per_lot, df = min_df)
    else if (family == "lognormal")   rlnorm(n_per_lot, meanlog = mu, sdlog = sig)
    else if (family == "gamma")       rgamma(n_per_lot, shape = phi, scale = exp(mu)/phi)
    else if (family == "beta") {
      lo <- beta_bounds[1]; hi <- beta_bounds[2]
      p <- 1/(1+exp(-mu))
      a <- p*phi; b <- (1-p)*phi
      rbeta(n_per_lot, shape1 = a, shape2 = b) * (hi-lo) + lo
    }
    else rnorm(n_per_lot, mu, sig)
  }
  
  for (batch in c(batches, "Future")) {
    for (time_val in timepoints) {
      if (batch != "Future") {
        col_matches <- grep(paste0("r_Batch\\[", batch, ","), colnames(post), value=TRUE)
        batch_eff <- if (length(col_matches) > 0) post[[col_matches[1]]] else rep(0, ns)
      } else {
        batch_eff <- rnorm(ns, 0, post$sd_Batch__Intercept)
      }
      time_col <- grep("^b_", colnames(post), value=TRUE)
      time_coef <- if ("b_Time" %in% time_col) post[["b_Time"]] else 0
      mu_draws <- post[["b_Intercept"]] + time_coef * time_val + batch_eff
      sigma <- if ("sigma" %in% colnames(post)) post$sigma else 1
      nu <- if ("nu" %in% colnames(post)) post$nu else NA
      phi <- if ("phi" %in% colnames(post)) post$phi else NA
      
      stage1_pass <- stage2_pass <- stage3_pass <- fail <- 0
      entered_stage2 <- entered_stage3 <- conditional_stage2_pass <- conditional_stage3_pass <- 0
      
      if (collect_run_data) {
        runs_df <- data.frame()
      }
      
      for (i in seq_len(ns)) {
        x <- rvs_lot(mu_draws[i], sigma[i], nu[i], phi[i], dist)
        s1  <- x[1:6]; s12 <- x[1:12]; s24 <- x
        if (any(is.na(x))) {
          fail <- fail + 1
          run_outcome <- "Fail"
        } else if (min(s1) >= (Q+5)) {
          stage1_pass <- stage1_pass + 1
          run_outcome <- "Stage 1 Pass"
        } else {
          entered_stage2 <- entered_stage2 + 1
          if (mean(s12) >= Q && min(s12) >= (Q-15)) {
            stage2_pass <- stage2_pass + 1
            conditional_stage2_pass <- conditional_stage2_pass + 1
            run_outcome <- "Stage 2 Pass"
          } else {
            entered_stage3 <- entered_stage3 + 1
            if (mean(s24) >= Q && sum(s24 < (Q-15)) <= 2 && min(s24) >= (Q-25)) {
              stage3_pass <- stage3_pass + 1
              conditional_stage3_pass <- conditional_stage3_pass + 1
              run_outcome <- "Stage 3 Pass"
            } else {
              fail <- fail + 1
              run_outcome <- "Fail"
            }
          }
        }
        if (collect_run_data) {
          runs_df <- rbind(
            runs_df,
            data.frame(Run = i, dissolution = x, Stage = run_outcome)
          )
        }
      }
      # Conditional probabilities (with numerator/denominator)
      P_stage2_given_1_fail <- if (entered_stage2 > 0) conditional_stage2_pass / entered_stage2 else NA
      P_stage3_given_1_2_fail <- if (entered_stage3 > 0) conditional_stage3_pass / entered_stage3 else NA
      P_stage2_conditional_str <- if (!is.na(P_stage2_given_1_fail)) {
        sprintf("%.3f (%d/%d)", P_stage2_given_1_fail, conditional_stage2_pass, entered_stage2)
      } else NA
      P_stage3_conditional_str <- if (!is.na(P_stage3_given_1_2_fail)) {
        sprintf("%.3f (%d/%d)", P_stage3_given_1_2_fail, conditional_stage3_pass, entered_stage3)
      } else NA
      
      summary_rows[[length(summary_rows)+1]] <- data.frame(
        Batch = batch, Time = time_val, Q = Q, Family = dist,
        stage1_pass, stage2_pass, stage3_pass, fail,
        P_stage2_given_1_fail, P_stage2_given_1_fail_with_n = P_stage2_conditional_str,
        P_stage3_given_1_2_fail, P_stage3_given_1_2_fail_with_n = P_stage3_conditional_str,
        n_simulations = ns, entered_stage2, entered_stage3, status = "ok"
      )
      if (collect_run_data) {
        runs_df$Batch <- batch
        runs_df$Time <- time_val
        runs_df$Q <- Q
        all_runs[[length(all_runs)+1]] <- runs_df
      }
    }
  }
  list(summary = bind_rows(summary_rows),
       runs = bind_rows(all_runs))
}

# ======= Visualization Helper =============================================
plot_simulated_dissolution <- function(sim_run_df, font_size = 12) {
  ggplot(sim_run_df, aes(x = dissolution, fill = Stage)) +
    geom_histogram(bins = 40, alpha = 0.7, position = "identity") +
    facet_grid(Batch ~ Q, switch = "y") +
    geom_vline(aes(xintercept = Q), color = "black", linetype = "dashed") +
    geom_vline(aes(xintercept = Q + 5), color = "red", linetype = "dotted") +
    geom_vline(aes(xintercept = Q - 15), color = "orange", linetype = "dotted") +
    geom_vline(aes(xintercept = Q - 25), color = "blue", linetype = "dotted") +
    labs(
      title = "Simulated Dissolution Distribution by Stage",
      x = "Dissolution",
      y = "Count",
      fill = "USP Stage"
    ) +
    theme_minimal(base_family = "Segoe UI") +
    theme(
      text = element_text(size = font_size, family = "Segoe UI"),
      strip.text = element_text(size = font_size),
      axis.text = element_text(size = font_size),
      legend.position = "bottom"
    )
}

# ===============================================
# MAIN WORKFLOW
# ===============================================
# Example: Load & filter data
# df = read_excel("your_excel_sheet.xlsx")
conditions = c("25C60RH")
packages =c("Blister")
df_sub = df %>% filter(Condition %in% conditions & Packaging %in% packages)
beta_bounds <- c(0,100)
y_obs <- df_sub$Dissolution
best_dist <- choose_best_distribution(y_obs, beta_bounds=beta_bounds)
prep_df <- prepare_data_for_model(df_sub, "Dissolution", "Batch", "Time", beta_bounds, best_dist$family)

# Fit Bayesian model
# brms_fit <- fit_bayesian_model(prep_df, best_dist$family, "Time", "Batch")
# posterior_samples <- as.data.frame(brms_fit)


posterior_samples

# Get batch names ("levels"), as present in model
batches <- unique(df_sub$Batch)
# Choose timepoints for simulation
timepoints <- c(18)
Q_values <- c(75, 80, 85)

# Simulate and store run-level results
result <- simulate_batch_acceptance_with_runs(
  posterior_samples, batches, timepoints, Q = 85, dist = best_dist$family,
  beta_bounds = beta_bounds
)


library(ggplot2)
# ======= Plot (use subsample for performance/clarity) =======
plot_simulated_dissolution(sim_run_df_vis, font_size = 13)

# ======= Summary Table Selection Example =========
simulation_summary_df <- as.data.frame(result$summary)
simulation_summary_df %>%
  dplyr::select(Time, Batch, Q, Family,
                stage1_pass, stage2_pass, stage3_pass, fail,
                P_stage2_given_1_fail_with_n, P_stage3_given_1_2_fail_with_n,
                n_simulations, entered_stage2, entered_stage3, status)

Q_vec <- c(75, 80, 85) 
result$runs$Batch =="Future"
future = result$runs[result$runs$Batch =="Future",] 

ggplot(future, aes(x = Batch, y = dissolution, color = Stage)) +
  geom_jitter(width = 0.3, alpha = 0.4, size = 1) +
  geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
  labs(
    title = "Simulated Dissolution by Batch vs Q Thresholds",
    x = "Batch",
    y = "Simulated Dissolution (%)",
    color = "USP Stage"
  ) +
  theme_minimal(base_family = "Segoe UI", base_size = 13) +
  theme(panel.grid.major.x = element_blank())


ggplot(future, aes(x = Batch, y = dissolution)) +
  geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
  geom_hline(yintercept = Q_vec, linetype = "dashed", color = c("#0072B2", "#E69F00", "#56B4E9")) +
  labs(x = "Batch", y = "Simulated Dissolution (%)",
       title = "Simulated Dissolution per Batch\nwith USP <711> Q Thresholds (Violin Plot)") +
  theme_bw(base_size = 12, base_family = "Segoe UI") +
  theme(panel.grid.major.x = element_blank())



