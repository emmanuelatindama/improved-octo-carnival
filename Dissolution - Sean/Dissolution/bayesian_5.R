# ---- Libraries ----
library(fitdistrplus)
library(brms)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)

-- 1. Distribution Selection with Fitdistrplus ---
  choose_best_distribution <- function(y, beta_bounds = c(0, 100)) {
    families <- c("normal", "t", "lognormal", "gamma", "cauchy", "beta")
    results <- lapply(families, function(fam) {
      tryCatch({
        if (fam %in% c("lognormal", "gamma") && any(y <= 0)) return(list(fam = fam, aic = Inf))
        if (fam == "beta") {
          lo <- beta_bounds[1]; hi <- beta_bounds[2]
          y01 <- (y - lo)/(hi-lo)
          if (any(y01 <= 0 | y01 >= 1)) return(list(fam = fam, aic = Inf))
          y01 <- pmax(pmin(y01, 1-1e-9), 1e-9)
          fit <- fitdist(y01, "beta", fix.arg = list(shape1 = NULL, shape2 = NULL, location = 0, scale = 1))
        } else if (fam == "normal") {
          fit <- fitdist(y, "norm")
        } else if (fam == "t") {
          fit <- fitdist(y, "t")
        } else if (fam == "lognormal") {
          fit <- fitdist(y, "lnorm")
        } else if (fam == "gamma") {
          fit <- fitdist(y, "gamma")
        } else if (fam == "cauchy") {
          fit <- fitdist(y, "cauchy")
        }
        list(fam = fam, aic = fit$aic, fit = fit)
      },
      error = function(e) list(fam = fam, aic = Inf)
      )
    })
    best <- results[[which.min(sapply(results, function(x) x$aic))]]
    df_est <- if (best$fam == "t") best$fit$estimate['df'] else NA
    list(family = best$fam, df_est = df_est, fit = best$fit)
  }

# ---- 2. Prepare Data for brms ----
prepare_data_for_model <- function(df, y_col, batch_col, time_col, beta_bounds=c(0,100), family) {
  y <- df[[y_col]]
  if (family %in% c("lognormal","gamma")) 
    base <- log(pmax(y, 1e-12))
  else if (family == "beta") {
    base <- log(
      (pmax(pmin((y-beta_bounds[1])/(beta_bounds[2]-beta_bounds[1]), 1-1e-9), 1e-9))/
        (1-pmax(pmin((y-beta_bounds[1])/(beta_bounds[2]-beta_bounds[1]), 1-1e-9), 1e-9))
    )
  } else base <- y
  df$base <- base
  df$batch_idx <- as.integer(as.factor(df[[batch_col]]))
  df
}

# ---- 3. Fit Bayesian Model ----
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
    chains = 2,
    iter = 2700,  # For demonstration; increase for your analysis
    warmup = 100,
    seed = 123,
    cores = 2
  )
}

# ---- 4. Simulate Unit-level Data (Unit, Batch, Time, Q, Draw) ----
simulate_unit_level_data <- function(post, batch, time_val, Q, dist,
                                     beta_bounds = c(0,100), n_per_lot = 24, n_draws = 200) {
  all_units <- list()
  for (i in seq_len(n_draws)) {
    batch_eff <- if (batch != "Future") {
      col_matches <- grep(paste0("r_Batch\\[", batch, ","), colnames(post), value=TRUE)
      if (length(col_matches) > 0) post[[col_matches[1]]][i] else 0
    } else rnorm(1, 0, post$sd_Batch__Intercept[i])
    time_col <- grep("^b_", colnames(post), value=TRUE)
    time_coef <- if ("b_Time" %in% time_col) post[["b_Time"]][i] else 0
    mu_draw <- post[["b_Intercept"]][i] + time_coef * time_val + batch_eff
    sigma <- if ("sigma" %in% colnames(post)) post$sigma[i] else 1
    nu <- if ("nu" %in% colnames(post)) post$nu[i] else NA
    phi <- if ("phi" %in% colnames(post)) post$phi[i] else NA
    # Simulate: pick distribution
    if (dist == "normal")      x <- rnorm(n_per_lot, mean = mu_draw, sd = sigma)
    else if (dist == "t")      x <- mu_draw + sigma * rt(n_per_lot, df = ifelse(!is.na(nu), nu, 8))
    else if (dist == "cauchy") x <- mu_draw + sigma * rt(n_per_lot, df = 8)
    else if (dist == "lognormal") x <- rlnorm(n_per_lot, meanlog = mu_draw, sdlog = sigma)
    else if (dist == "gamma")     x <- rgamma(n_per_lot, shape = phi, scale = exp(mu_draw)/phi)
    else if (dist == "beta") {
      lo <- beta_bounds[1]; hi <- beta_bounds[2]
      p <- 1/(1+exp(-mu_draw))
      a <- p*phi; b <- (1-p)*phi
      x <- rbeta(n_per_lot, shape1 = a, shape2 = b) * (hi-lo) + lo
    } else x <- rnorm(n_per_lot, mean = mu_draw, sd = sigma)
    # Save each simulated run as a tidy df
    all_units[[i]] <- data.frame(
      Batch = batch,
      Time = time_val,
      Q = Q,
      Draw = i,
      Unit = seq_len(n_per_lot),
      Value = x
    )
  }
  do.call(rbind, all_units)
}

collect_simulated_units_all <- function(post, batches, timepoints, Q_values, dist, beta_bounds = c(0,100), n_sim_each = 200) {
  unit_df_list <- list()
  for (batch in c(batches, "Future")) {
    for (time_val in timepoints) {
      for (Q in Q_values) {
        unit_df_list[[length(unit_df_list) + 1]] <- simulate_unit_level_data(
          post, batch, time_val, Q, dist, beta_bounds, n_per_lot = 24, n_draws = n_sim_each
        )
      }
    }
  }
  bind_rows(unit_df_list)
}

# ---- 5. Calculate Stage Probabilities from Unit Data ----
summarize_stages <- function(df) {
  df %>%
    group_by(Batch, Time, Q, Draw) %>%
    summarize(
      s1_pass = min(Value[Unit <= 6])            >= (Q + 5),
      s2_pass = (mean(Value[Unit <= 12])         >= Q) & (min(Value[Unit <= 12]) >= (Q - 15)),
      s3_pass = (mean(Value)                     >= Q) & (sum(Value < (Q - 15)) <= 2) & (min(Value) >= (Q - 25)),
      .groups = "drop"
    ) %>%
    mutate(
      stage_result = case_when(
        s1_pass         ~ "stage1_pass",
        !s1_pass & s2_pass   ~ "stage2_pass",
        !s1_pass & !s2_pass & s3_pass ~ "stage3_pass",
        TRUE            ~ "fail"
      )
    )
}

aggregate_probabilities <- function(stage_results_df) {
  stage_results_df %>%
    group_by(Batch, Time, Q) %>%
    summarize(
      stage1_prob = mean(stage_result == "stage1_pass"),
      stage2_prob = mean(stage_result == "stage2_pass"),
      stage3_prob = mean(stage_result == "stage3_pass"),
      fail_prob   = mean(stage_result == "fail"),
      # Conditional probabilities:
      P_stage2_given_1_fail  = mean(stage_result == "stage2_pass") / mean(stage_result != "stage1_pass"),
      P_stage3_given_1_2_fail = mean(stage_result == "stage3_pass") / mean(!stage_result %in% c("stage1_pass","stage2_pass")),
      n_sim = n(),
      .groups = "drop"
    )
}




####### Main workflow #########################################################

df = read_excel("/mnt/New_Mezi/Blister_&_Bottle_Dissolution.xlsx")

conditions = c("25C60RH")
packages =c("Blister")
df_sub = df %>% filter(Condition %in% conditions & Packaging %in% packages)

df_sub$Dissolution




# 1. Choose best distribution
best_dist <- choose_best_distribution(df_sub$Dissolution, beta_bounds = beta_bounds)

# 2. Prepare data for model
prep_df <- prepare_data_for_model(df_sub, "Dissolution", "Batch", "Time", beta_bounds, best_dist$family)



# 3. Fit Bayesian model (for workflow only; here, use faster settings)
#brms_fit <- fit_bayesian_model(prep_df, best_dist$family, "Time", "Batch")

# 4. Extract posterior samples
posterior_samples <- as.data.frame(brms_fit)

# 5. Set batches, times, Qs for simulation
batches <- unique(df_sub$Batch)
timepoints <- c(18)
Q_values <- c(75, 80, 85)
dist <- as.character(best_dist$family)

dist <- "t"
n_sim_each <- 1000

# 6. Simulate unit-level data (all batches/time/Qs)
sim_units_df <- collect_simulated_units_all(
  posterior_samples, batches, timepoints, Q_values, dist, beta_bounds, n_sim_each
)

# 7. Calculate stage results
stage_results_df <- summarize_stages(sim_units_df)

# 8. Aggregate probabilities
prob_results_from_units <- aggregate_probabilities(stage_results_df)
print(prob_results_from_units)

# 9. Violin plot (each batch, by Q)
ggplot(sim_units_df, aes(x = Batch, y = Value, fill = Batch)) +
  geom_violin(trim = FALSE, alpha = 0.7) +
  geom_hline(yintercept = unique(sim_units_df$Q), color = "red", linetype = "dashed", linewidth = 1) +
  labs(title = "Simulated Dissolution Values per Batch (All Units)", 
       y = "Simulated Dissolution Value", x = "Batch") +
  theme_minimal(base_family = "Segoe UI", base_size = 12)







