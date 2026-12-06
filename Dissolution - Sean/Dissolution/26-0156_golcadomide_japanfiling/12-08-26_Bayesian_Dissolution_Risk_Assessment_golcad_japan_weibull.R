# USP 711 DISSOLUTION STABILITY ANALYSIS WORKFLOW
# Adapted for: 30minDisso.xlsx  (sheet "Cleaned_Data")


library(ggplot2); library(dplyr); library(tidyr); library(purrr)
library(readxl);  library(brms);  library(bayesplot); library(openxlsx)
library(data.table); library(stringr)

# ============================================================================
# SECTION 0: CONFIGURATION  ← only section that changes per dataset
# ============================================================================

CONFIG <- list(

  # ── Input file ────────────────────────────────────────────────────────────
  data_file   = "/mnt/26-0156_golcadomide_japanfiling/30minDisso.xlsx",
  sheet       = "Cleaned_Data",

  # These are the RAW column names that must exist in the source file
  # (renaming happens AFTER this selection, see rename_map below).
  needed_cols = c("Analysis", "Tests", "TestArticle", "Column1", "Column2",
                   "Column3", "Condition", "Time", "Result"),

  # Rename source columns → internal names the code expects.
  # Internal names required: Dissolution, Batch, Packaging, Condition,
  #                          Time, Vessel
  # (Vessel isn't a raw column here — it's derived from "Tests" in
  #  SECTION 0B below, right after this rename happens.)
  rename_map  = list(
    Dissolution = "Result",
    Batch       = "Column1",
    Strength    = "Column2",
    Packaging   = "Column3"
  ),

  # Condition values to drop on load. "Initial" is intentionally NOT listed
  # here anymore — it is redistributed as Time=0 into each stability
  # condition below (SECTION 0B) instead of being dropped or pooled.
  exclude_conditions = c(),

  # ── Baseline (T0) redistribution ──────────────────────────────────────────
  # baseline_condition: the Condition value in the raw data that holds the
  #   shared Time=0 / release data (here: "Initial").
  # stability_conditions: every Condition the baseline rows should be copied
  #   into, EACH AS ITS OWN INDEPENDENT COPY (not pooled together). Each
  #   condition below gets its own duplicate of the Initial rows at Time=0.
  baseline_condition   = "Initial",
  stability_conditions = c("25C60RH", "30C75RH"),

  # ── Population filter (applied after loading + baseline redistribution) ──
  # Use quote(TRUE) to keep all rows.
  subset_filter = quote(TRUE),

  # ── Packaging × Condition groups ─────────────────────────────────────────
  # One list entry per group you want to model.
  # Each entry MUST contain:
  #   Packaging            – value matching the Packaging column
  #   Condition            – value matching the Condition column
  #   all_timepoints       – every timepoint present in the data for this group
  #                          (used for pre-generation) — includes 0, since
  #                          Initial was redistributed into each group above.
  #   projected_timepoints – endpoints at which cumulative risk is assessed.
  #                          For each value t, the run uses:
  #                            time_targets = all_timepoints[all_timepoints <= t]
  #
  # All folders and Excel filenames are derived automatically — nothing else
  # to specify here.
  pack_conditions = list(

    list(
      Packaging            = "Blister",
      Condition             = "25C60RH",
      # 36 has no observed data yet (last actual pull is 24mo) — it's included
      # here purely so posterior_predict() can extrapolate the fitted
      # Time-trend out to 36mo. The "Actual_*" columns for Time=36 in the
      # output will be blank/NA, which is expected for a pure projection.
      all_timepoints        = c(0, 3, 6, 9, 12, 18, 24, 36),
      # Two runs -> two Excel files: ..._Results_24Months.xlsx and
      # ..._Results_36Months.xlsx. Each file's detail tabs only cover its
      # own endpoint (5 rows: Overall/"ALL" + one per strength) — see
      # detail_timepoints in Section 9/11.
      projected_timepoints  = c(24, 36),
      model_family          = "weibull"        # ← "weibull" or "gaussian"
    ),
    list(
      Packaging            = "Blister",
      Condition             = "30C75RH",
      # Same note as above: 36 is an extrapolated (not observed) timepoint.
      all_timepoints        = c(0, 3, 6, 9, 12, 18, 24, 36),
      projected_timepoints  = c(24, 36),
      model_family          = "weibull"        # ← "weibull" or "gaussian"
    )
  ),

  # ── USP 711 parameters ────────────────────────────────────────────────────
  Q_vec   = c(80),
  stage_n = c(6, 12, 24),

  # ── Simulation parameters ─────────────────────────────────────────────────
  N_sim        = 7600,
  N_units      = 24,
  n_resamples  = 1000,
  seed         = 123,

  # ── Output root (all sub-folders created automatically) ───────────────────
  # Structure per group:
  #   <output_root>/models/<Pkg>_<Cond>_Model.RData
  #   <output_root>/models/<Pkg>_<Cond>_Predictions.RData
  #   <output_root>/rates/<Pkg>_<Cond>/   ← CSVs + Excel
  #   <output_root>/simulated/<Pkg>_<Cond>/
  #   <output_root>/plots/<Pkg>_<Cond>/
  output_root = "/mnt/26-0156_golcadomide_japanfiling/output",

  # ── Plot / save flags ─────────────────────────────────────────────────────
  generate_plots   = TRUE,
  save_simulations = FALSE,

  # ── Monotonic verification ────────────────────────────────────────────────
  # Checked automatically for every group defined in pack_conditions above.
  mono_Q = 80
)

# ============================================================================
# SECTION 0A: DERIVED-PATH HELPERS  (no editing needed)
# ============================================================================

# Safe filesystem label for a Packaging × Condition pair
group_label <- function(packaging, condition){
  gsub("[^A-Za-z0-9]", "_", paste(packaging, condition, sep = "_"))
}


# All paths for one group
group_paths <- function(packaging, condition, cfg = CONFIG) {
  lbl <- group_label(packaging, condition)
  list(
    label            = lbl,
    rates_folder     = file.path(cfg$output_root, "rates",     lbl),
    sim_folder       = file.path(cfg$output_root, "simulated", lbl),
    plots_folder     = file.path(cfg$output_root, "plots",     lbl),
    model_file       = file.path(cfg$output_root, "models",
                                 paste0(lbl, "_Model.RData")),
    predictions_file = file.path(cfg$output_root, "models",
                                 paste0(lbl, "_Predictions.RData"))
  )
}

# Run label and Excel filename for one projected timepoint in one group
run_meta <- function(packaging, condition, projected_tp) {
  lbl <- group_label(packaging, condition)
  list(
    name       = paste0(lbl, "_", projected_tp, "mo"),
    excel_file = paste0(lbl, "_Results_", projected_tp, "Months.xlsx")
  )
}

# For a given group entry, derive all runs (time_targets + meta)
expand_group_runs <- function(grp_cfg) {
  lapply(grp_cfg$projected_timepoints, function(proj_tp) {
    list(
      packaging    = grp_cfg$Packaging,
      condition    = grp_cfg$Condition,
      proj_tp      = proj_tp,
      # cumulative: all observed timepoints up to (and including) proj_tp
      time_targets = grp_cfg$all_timepoints[
        grp_cfg$all_timepoints <= proj_tp
      ],
      meta         = run_meta(grp_cfg$Packaging, grp_cfg$Condition, proj_tp),
      paths        = group_paths(grp_cfg$Packaging, grp_cfg$Condition)
    )
  })
}

# ============================================================================
# SECTION 0B: BASELINE (T0) REDISTRIBUTION  ← new for this dataset
# ============================================================================
# In this file, Time=0 only exists under Condition == CONFIG$baseline_condition
# ("Initial"). Neither stability arm has its own Time=0 rows. This function
# takes the Initial rows and, for EACH condition in
# CONFIG$stability_conditions, makes an INDEPENDENT copy of them tagged with
# that condition (still at Time = 0). The two copies are unrelated to each
# other — this is "run Time 0 with 25C60RH" and "run Time 0 (Initial) with
# 30C75RH" as two separate baselines, not one pooled Time=0 group. The
# original Initial rows (Condition == "Initial") are then dropped, since
# "Initial" itself is not a modeled stability arm.
#
# If a future dataset already has its own Time=0 rows per condition, just set
# CONFIG$baseline_condition <- NULL and this function becomes a no-op.
# ============================================================================

redistribute_baseline <- function(df,
                                  baseline_condition   = CONFIG$baseline_condition,
                                  stability_conditions = CONFIG$stability_conditions) {
  if (is.null(baseline_condition)) return(df)

  baseline_rows <- df %>% filter(Condition == baseline_condition)
  other_rows    <- df %>% filter(Condition != baseline_condition)

  if (!nrow(baseline_rows)) {
    warning("No rows found for baseline_condition = '", baseline_condition,
            "' — nothing to redistribute.")
    return(other_rows)
  }

  dup_list <- lapply(stability_conditions, function(cnd) {
    baseline_rows %>% mutate(Condition = cnd)
  })

  bound <- bind_rows(other_rows, dup_list)
  cat("Baseline redistribution: duplicated", nrow(baseline_rows),
      "'", baseline_condition, "' rows independently into each of:",
      paste(stability_conditions, collapse = ", "), "\n")
  bound
}

# ============================================================================
# SECTION 1: CORE UTILITY FUNCTIONS
# ============================================================================

parse_key <- function(key) {
  s <- strsplit(key, "|", fixed = TRUE)[[1]]
  list(packaging = s[1], condition = s[2], strength = s[3])
}

create_filename <- function(..., ext = ".csv"){
  paste0(gsub("[^A-Za-z0-9_]", "_", paste(..., sep = "_")), ext)
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  invisible(path)
}

# ============================================================================
# SECTION 2: SHARED STATISTICAL HELPERS
# ============================================================================

calc_overall_stats <- function(fail_vector, N_sim) {
  p    <- mean(fail_vector)
  se   <- sqrt(p * (1 - p) / N_sim)
  z    <- qnorm(0.975)
  den  <- 1 + z^2 / N_sim
  ctr  <- (p + z^2 / (2 * N_sim)) / den
  mrg  <- z * sqrt(p * (1 - p) / N_sim + z^2 / (4 * N_sim^2)) / den
  list(
    mean     = round(p * 100, 4),
    se       = round(se * 100, 4),
    ci_lower = round(max(0, ctr - mrg) * 100, 4),
    ci_upper = round(min(1, ctr + mrg) * 100, 4)
  )
}

calc_sampling_variability <- function(fail_vector, N_sim, n_batches,
                                      n_resamples) {
  if (n_batches == 0)
    return(list(expected_mean = NA_real_, expected_sd = NA_real_,
                percentile_2.5 = NA_real_, percentile_25 = NA_real_,
                percentile_50  = NA_real_, percentile_75 = NA_real_,
                percentile_97.5 = NA_real_, min = NA_real_, max = NA_real_))
  rates <- replicate(n_resamples,
                     mean(fail_vector[sample(N_sim, n_batches, replace = FALSE)]) * 100)
  list(
    expected_mean   = round(mean(rates),            4),
    expected_sd     = round(sd(rates),              4),
    percentile_2.5  = round(quantile(rates, 0.025), 4),
    percentile_25   = round(quantile(rates, 0.25),  4),
    percentile_50   = round(quantile(rates, 0.50),  4),
    percentile_75   = round(quantile(rates, 0.75),  4),
    percentile_97.5 = round(quantile(rates, 0.975), 4),
    min             = round(min(rates),             4),
    max             = round(max(rates),             4),
    rates_vector    = rates
  )
}

# ============================================================================
# SECTION 3: USP 711 STAGE FAILURE CHECKER
# ============================================================================

check_stage_failures <- function(dissolution_values, Q,
                                 stage_n = CONFIG$stage_n) {
  n <- length(dissolution_values)

  if (n < stage_n[1])
    return(list(stage1_fail = NA, stage2_fail = NA, stage3_fail = NA,
                overall_fail = NA, failed_at_stage = NA))

  s1 <- dissolution_values[1:stage_n[1]]
  if (all(s1 >= Q + 5, na.rm = TRUE))
    return(list(stage1_fail = FALSE, stage2_fail = NA, stage3_fail = NA,
                overall_fail = FALSE, failed_at_stage = 0))
  if (any(s1 < Q - 25, na.rm = TRUE))
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = TRUE,
                overall_fail = TRUE, failed_at_stage = 3))
  if (any(s1 < Q - 15, na.rm = TRUE))
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = NA,
                overall_fail = TRUE, failed_at_stage = 2))

  if (n < stage_n[2])
    return(list(stage1_fail = TRUE, stage2_fail = NA, stage3_fail = NA,
                overall_fail = NA, failed_at_stage = NA))

  s2 <- dissolution_values[1:stage_n[2]]
  if (mean(s2, na.rm = TRUE) >= Q && all(s2 >= Q - 15, na.rm = TRUE))
    return(list(stage1_fail = TRUE, stage2_fail = FALSE, stage3_fail = NA,
                overall_fail = FALSE, failed_at_stage = 0))
  if (sum(s2 < Q - 15, na.rm = TRUE) > 2 || any(s2 < Q - 25, na.rm = TRUE))
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = TRUE,
                overall_fail = TRUE, failed_at_stage = 3))

  if (n < stage_n[3])
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = NA,
                overall_fail = NA, failed_at_stage = NA))

  s3 <- dissolution_values[1:stage_n[3]]
  if (mean(s3, na.rm = TRUE) >= Q &&
      sum(s3 < Q - 15, na.rm = TRUE) <= 2 &&
      all(s3 >= Q - 25, na.rm = TRUE))
    return(list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = FALSE,
                overall_fail = FALSE, failed_at_stage = 0))

  list(stage1_fail = TRUE, stage2_fail = TRUE, stage3_fail = TRUE,
       overall_fail = TRUE, failed_at_stage = 3)
}

check_stage_failures_vectorized <- function(dissolution_matrix, Q,
                                            stage_n = CONFIG$stage_n) {
  res <- t(apply(dissolution_matrix, 1, function(row) {
    r <- check_stage_failures(row, Q, stage_n)
    c(stage1       = ifelse(is.na(r$stage1_fail),    0, as.numeric(r$stage1_fail)),
      stage2       = ifelse(is.na(r$stage2_fail),    0, as.numeric(r$stage2_fail)),
      stage3       = ifelse(is.na(r$stage3_fail),    0, as.numeric(r$stage3_fail)),
      overall      = ifelse(is.na(r$overall_fail),   0, as.numeric(r$overall_fail)),
      failed_stage = ifelse(is.na(r$failed_at_stage),0, r$failed_at_stage))
  }))
  df         <- as.data.frame(res)
  df$stage1  <- as.logical(df$stage1)
  df$stage2  <- as.logical(df$stage2)
  df$stage3  <- as.logical(df$stage3)
  df$overall <- as.logical(df$overall)
  df
}

calculate_stage_probabilities_vectorized_robust <- function(sim_matrix, Q) {
  N <- nrow(sim_matrix)
  s1 <- s2 <- s3 <- logical(N)
  for (i in seq_len(N)) {
    r     <- check_stage_failures(sim_matrix[i, ], Q)
    s1[i] <- isTRUE(r$stage1_fail)
    s2[i] <- isTRUE(r$stage2_fail)
    s3[i] <- isTRUE(r$stage3_fail)
  }
  list(
    Stage1_Fail_uncond = round(mean(s1)          * 100, 6),
    Stage2_Fail_uncond = round(mean(s2)          * 100, 6),
    Stage3_Fail_uncond = round(mean(s3)          * 100, 6),
    S2_Fail_cond_S1    = if (any(s1)) round(mean(s2[s1])    * 100, 6) else NA,
    S3_Fail_cond_S2    = if (any(s1 & s2))
      round(mean(s3[s1 & s2]) * 100, 6) else NA
  )
}

# ============================================================================
# SECTION 4: DATA LOADING AND PREPARATION
# ============================================================================

load_and_prepare_data <- function(file_path    = CONFIG$data_file,
                                  sheet        = CONFIG$sheet,
                                  needed_cols  = CONFIG$needed_cols,
                                  rename_map   = CONFIG$rename_map,
                                  exclude_cond = CONFIG$exclude_conditions) {
  df <- as.data.frame(read_xlsx(file_path, sheet = sheet))
  missing <- setdiff(needed_cols, colnames(df))
  if (length(missing))
    stop("Required columns missing: ", paste(missing, collapse = ", "),
         "\nPresent: ", paste(colnames(df), collapse = ", "))

  df <- dplyr::select(df, all_of(needed_cols)) %>%
    dplyr::filter(!Condition %in% exclude_cond)

  for (new_nm in names(rename_map)) {
    old_nm <- rename_map[[new_nm]]
    if (old_nm %in% names(df))
      df <- rename(df, !!new_nm := !!sym(old_nm))
  }

  # Batch must be a clean character key (works regardless of whether the
  # raw Batch column was numeric TestArticle IDs or text lot codes).
  df <- df %>% mutate(Batch = as.character(trimws(Batch)))

  # Derive Vessel from "Tests" (e.g. "30-min-7" -> 7). Required by the
  # downstream stage-failure logic, which orders replicate results by
  # vessel number.
  if ("Vessel" %in% names(df)) {
    df$Vessel <- as.numeric(df$Vessel)
  } else if ("Tests" %in% names(df)) {
    df$Vessel <- as.numeric(str_extract(df$Tests, "\\d+$"))
  } else {
    stop("Could not find or derive a Vessel column. Add one to needed_cols/",
         "rename_map, or adjust the Vessel-derivation logic above.")
  }

  # ── Baseline redistribution: split shared Time=0 "Initial" data into its
  #    own independent copy under each stability condition (see SECTION 0B).
  df <- redistribute_baseline(df)

  df
}

build_group_keys <- function(df, packaging, condition) {
  # Builds ONE "ALL" (pooled-strength) key PLUS one key per distinct
  # Strength value actually present for this Packaging × Condition, so
  # prep_model_lookup() fits a pooled model and a separate model per
  # strength side by side. (Note: with only 3 batches per strength, the
  # per-strength batch-to-batch variance component will be estimated from
  # very little data — treat those models' uncertainty bands with caution
  # relative to the pooled one.)
  df_grp <- df %>% filter(Packaging == packaging, Condition == condition)
  strengths <- sort(unique(df_grp$Strength))

  pooled_row <- data.frame(
    Packaging = packaging, Condition = condition, Strength = "ALL",
    key       = paste(packaging, condition, "ALL", sep = "|"),
    stringsAsFactors = FALSE
  )

  if (!length(strengths)) return(pooled_row)

  strength_rows <- data.frame(
    Packaging = packaging, Condition = condition, Strength = strengths,
    key       = paste(packaging, condition, strengths, sep = "|"),
    stringsAsFactors = FALSE
  )

  rbind(pooled_row, strength_rows)
}

# ============================================================================
# SECTION 5: MODEL FITTING
# ============================================================================

fit_bayesian_weibull_hierarchical <- function(df_sub) {
  mu    <- mean(df_sub$Dissolution, na.rm = TRUE)
  sigma <- sd(df_sub$Dissolution,   na.rm = TRUE)

  priors <- c(
    set_prior(paste0("normal(", round(mu, 4), ",", round(sigma, 4), ")"),
              class = "Intercept"),
    set_prior("normal(0, 1)",       class = "b",  coef = "Time"),
    set_prior("student_t(3, 0, 1)", class = "sd", group = "Batch"),
    set_prior("normal(0, 0.5)",     class = "sd", group = "Batch", coef = "Time"),
    set_prior("lognormal(0,1)",     class = "shape")
  )

  brm(
    Dissolution ~ 1 + Time + (Time | Batch),
    data    = df_sub,
    family  = weibull(),
    prior   = priors,
    chains  = 4, iter = 2400, warmup = 500, cores = 5,
    seed    = CONFIG$seed,
    control = list(adapt_delta = 0.99)
  )
}

fit_bayesian_gaussian_hierarchical <- function(df_sub) {
  mu       <- mean(df_sub$Dissolution, na.rm = TRUE)
  sigma    <- sd(df_sub$Dissolution,   na.rm = TRUE)

  priors <- c(
    set_prior(paste0("normal(", round(mu, 4), ",", round(sigma, 4), ")"),
              class = "Intercept"),
    set_prior("normal(0, 1)",       class = "b",  coef = "Time"),
    set_prior("student_t(3, 0, 1)", class = "sd", group = "Batch"),
    set_prior("normal(0, 0.5)",     class = "sd", group = "Batch", coef = "Time")
  )

  brm(
    Dissolution ~ 1 + Time + (Time | Batch),
    data    = df_sub,
    family  = gaussian(),
    prior   = priors,
    chains  = 4, iter = 2400, warmup = 500, cores = 5,
    seed    = CONFIG$seed,
    control = list(adapt_delta = 0.99)
  )
}

# Dispatcher — routes to the correct fitting function based on model_family.
# Extend this if further families are added in future.
fit_bayesian_hierarchical <- function(df_sub, model_family) {
  switch(
    tolower(model_family),
    weibull  = fit_bayesian_weibull_hierarchical(df_sub),
    gaussian = fit_bayesian_gaussian_hierarchical(df_sub),
    stop("Unknown model_family: '", model_family,
         "'. Supported values: 'weibull', 'gaussian'.")
  )
}

prep_model_lookup <- function(df, keys, rates_folder, model_family) {
  ensure_dir(rates_folder)
  model_lookup <- list()
  batch_lookup <- list()

  for (i in seq_len(nrow(keys))) {
    pkg <- keys$Packaging[i]
    cnd <- keys$Condition[i]
    str <- keys$Strength[i]

    df_sub <- df %>% filter(Packaging == pkg, Condition == cnd)
    if (str != "ALL") df_sub <- df_sub %>% filter(Strength == str)
    if (!nrow(df_sub)) next

    cat("\nFitting", model_family, "model:", pkg, cnd, str, "\n")
    fit <- fit_bayesian_hierarchical(df_sub, model_family)
    key <- keys$key[i]

    sf <- file.path(rates_folder,
                    create_filename(pkg, cnd, str, "summary", ext = ".txt"))
    if (!file.exists(sf)) capture.output(summary(fit), file = sf)

    model_lookup[[key]] <- list(mod_bayes_weibull = fit, df_used = df_sub)
    batch_lookup[[key]] <- unique(df_sub$Batch)
  }

  list(models = model_lookup, batches = batch_lookup)
}

# ============================================================================
# SECTION 5A: PRE-GENERATION
# ============================================================================

generate_all_predictions_once <- function(mod_bayes,
                                          time_targets,
                                          N_sim   = CONFIG$N_sim,
                                          N_units = CONFIG$N_units,
                                          seed    = CONFIG$seed) {
  set.seed(seed)
  cat("  Pre-generating for timepoints:",
      paste(time_targets, collapse = ", "), "\n")

  preds <- lapply(time_targets, function(tp) {
    cat("    Time =", tp, "...\n")
    posterior_predict(
      mod_bayes,
      newdata          = data.frame(Batch = rep("newbatch", N_units),
                                    Time  = rep(tp, N_units)),
      draws            = N_sim,
      allow_new_levels = TRUE
    )
  })
  names(preds) <- as.character(time_targets)
  cat("  Pre-generation complete!\n")
  preds
}

# ============================================================================
# SECTION 6: GENERAL RISK CALCULATION (pre-generated only)
# ============================================================================

calculate_general_risk_overall_pregenerated <- function(
    pregenerated_predictions,
    time_targets,
    Q_vec            = CONFIG$Q_vec,
    N_sim            = CONFIG$N_sim,
    N_units          = CONFIG$N_units,
    packaging, condition, strength,
    n_resamples      = CONFIG$n_resamples,
    actual_n_batches = NULL,
    actual_data      = NULL
) {
  if (is.null(pregenerated_predictions)) {
    warning("No predictions provided."); return(NULL)
  }

  actual_n_batches <- actual_n_batches %||%
    if (!is.null(actual_data)) length(unique(actual_data$Batch)) else {
      cat("  Fallback actual_n_batches = 10\n"); 10L
    }

  missing_tp <- setdiff(as.character(time_targets),
                        names(pregenerated_predictions))
  if (length(missing_tp))
    stop("Missing pre-generated predictions for: ",
         paste(missing_tp, collapse = ", "))

  all_preds    <- pregenerated_predictions[as.character(time_targets)]
  results_list <- vector("list", length(Q_vec))

  for (q_idx in seq_along(Q_vec)) {
    Q <- Q_vec[q_idx]
    cat("  Q =", Q, "\n")

    ef_s1 <- ef_s2 <- ef_s3 <- ef_ov <- logical(N_sim)

    for (sim_idx in seq_len(N_sim))
      for (tp in time_targets) {
        r <- check_stage_failures(all_preds[[as.character(tp)]][sim_idx, ], Q)
        if (isTRUE(r$stage1_fail))  ef_s1[sim_idx] <- TRUE
        if (isTRUE(r$stage2_fail))  ef_s2[sim_idx] <- TRUE
        if (isTRUE(r$stage3_fail))  ef_s3[sim_idx] <- TRUE
        if (isTRUE(r$overall_fail)) ef_ov[sim_idx] <- TRUE
      }

    s1o <- calc_overall_stats(ef_s1, N_sim)
    s2o <- calc_overall_stats(ef_s2, N_sim)
    s3o <- calc_overall_stats(ef_s3, N_sim)
    ovo <- calc_overall_stats(ef_ov, N_sim)

    cat("  Sampling variability for", actual_n_batches, "batches...\n")
    s1v <- calc_sampling_variability(ef_s1, N_sim, actual_n_batches, n_resamples)
    s2v <- calc_sampling_variability(ef_s2, N_sim, actual_n_batches, n_resamples)
    s3v <- calc_sampling_variability(ef_s3, N_sim, actual_n_batches, n_resamples)
    ovv <- calc_sampling_variability(ef_ov, N_sim, actual_n_batches, n_resamples)

    fmt_ci <- function(s) paste0("[", s$ci_lower, "%, ", s$ci_upper, "%]")
    fmt_mm <- function(s) paste0("(", format(round(s$min, 4), nsmall = 4),
                                 ", ", format(round(s$max, 4), nsmall = 4), ")")

    results_list[[q_idx]] <- data.frame(
      Model = "Bayesian", Q = Q,
      N_Simulations            = N_sim,
      N_Resamples              = n_resamples,
      Sample_Size_Simulated    = actual_n_batches,
      Stage1_Population_Mean   = s1o$mean,
      Stage1_Population_SE     = s1o$se,
      Stage1_Population_CI_95  = fmt_ci(s1o),
      Stage2_Population_Mean   = s2o$mean,
      Stage2_Population_SE     = s2o$se,
      Stage2_Population_CI_95  = fmt_ci(s2o),
      Stage3_Population_Mean   = s3o$mean,
      Stage3_Population_SE     = s3o$se,
      Stage3_Population_CI_95  = fmt_ci(s3o),
      Overall_Population_Mean  = ovo$mean,
      Overall_Population_SE    = ovo$se,
      Overall_Population_CI_95 = fmt_ci(ovo),
      Stage1_SmallSample_MinMax = fmt_mm(s1v),
      Stage2_SmallSample_MinMax = fmt_mm(s2v),
      Stage3_SmallSample_MinMax = fmt_mm(s3v),
      Stage1_Fail_Overall_Gen  = s1o$mean,
      Stage2_Fail_Overall_Gen  = s2o$mean,
      Stage3_Fail_Overall_Gen  = s3o$mean,
      Overall_Fail_Gen         = ovo$mean,
      N_Timepoints = length(time_targets),
      Timepoints   = paste(time_targets, collapse = ", "),
      Packaging = packaging, Condition = condition, Strength = strength,
      Type = "General_Overall",
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, results_list)
}

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ============================================================================
# SECTION 7: ACTUAL DATA ANALYSIS
# ============================================================================

calculate_actual_failure_rates_unified <- function(df_sub,
                                                   Q_vec   = CONFIG$Q_vec,
                                                   stage_n = CONFIG$stage_n,
                                                   strength = "ALL") {
  if (!nrow(df_sub)) {
    warning("Empty data frame.")
    return(list(timepoint_specific = data.frame(), overall = data.frame()))
  }

  unique_batches <- unique(df_sub$Batch)
  packaging      <- unique(df_sub$Packaging)[1]
  condition      <- unique(df_sub$Condition)[1]
  all_tp         <- sort(unique(df_sub$Time))

  safe_rate <- function(x, denom) {
    r <- sum(x, na.rm = TRUE) / denom * 100
    if (!is.finite(r)) NA_real_ else round(r, 4)
  }
  fail_str <- function(ids, flags) {
    idx <- which(flags == TRUE & !is.na(flags))
    if (!length(idx)) "" else paste(ids[idx], collapse = ", ")
  }

  res_tp <- list()
  res_ov <- list()

  for (Q in Q_vec) {
    ever <- data.frame(Batch = unique_batches,
                       Ov = FALSE, S1 = FALSE, S2 = FALSE, S3 = FALSE,
                       N_tp = 0L, stringsAsFactors = FALSE)

    for (tp in all_tp) {
      btp <- data.frame(Batch   = unique_batches,
                        S1f = NA, S2f = NA, S3f = NA, Ovf = NA,
                        stringsAsFactors = FALSE)
      for (i in seq_along(unique_batches)) {
        dat <- df_sub %>%
          filter(Batch == unique_batches[i], Time == tp) %>%
          mutate(Vessel = as.numeric(Vessel)) %>% arrange(Vessel)
        if (!nrow(dat)) next
        ever$N_tp[i] <- ever$N_tp[i] + 1L
        r <- check_stage_failures(dat$Dissolution, Q, stage_n)
        btp$S1f[i] <- r$stage1_fail;  btp$S2f[i] <- r$stage2_fail
        btp$S3f[i] <- r$stage3_fail;  btp$Ovf[i] <- r$overall_fail
        if (isTRUE(r$overall_fail)) ever$Ov[i] <- TRUE
        if (isTRUE(r$stage1_fail))  ever$S1[i] <- TRUE
        if (isTRUE(r$stage2_fail))  ever$S2[i] <- TRUE
        if (isTRUE(r$stage3_fail))  ever$S3[i] <- TRUE
      }
      nb <- nrow(btp)
      res_tp[[length(res_tp) + 1]] <- data.frame(
        Packaging = packaging, Condition = condition, Strength = strength,
        Time = tp, Q = Q,
        Type = "Actual", N_Batches = nb,
        N_Stage1_Eval = sum(!is.na(btp$S1f)),
        N_Stage1_Fail = sum(btp$S1f, na.rm = TRUE),
        Rate_Stage1_Fail = safe_rate(btp$S1f, nb),
        Batches_Stage1_Fail = fail_str(btp$Batch, btp$S1f),
        N_Stage2_Eval = sum(!is.na(btp$S2f)),
        N_Stage2_Fail = sum(btp$S2f, na.rm = TRUE),
        Rate_Stage2_Fail = safe_rate(btp$S2f, nb),
        Batches_Stage2_Fail = fail_str(btp$Batch, btp$S2f),
        N_Stage3_Eval = sum(!is.na(btp$S3f)),
        N_Stage3_Fail = sum(btp$S3f, na.rm = TRUE),
        Rate_Stage3_Fail = safe_rate(btp$S3f, nb),
        Batches_Stage3_Fail = fail_str(btp$Batch, btp$S3f),
        N_Overall_Eval = sum(!is.na(btp$Ovf)),
        N_Overall_Fail = sum(btp$Ovf, na.rm = TRUE),
        Rate_Overall_Fail = safe_rate(btp$Ovf, nb),
        Batches_Overall_Fail = fail_str(btp$Batch, btp$Ovf),
        stringsAsFactors = FALSE)
    }

    nb_tot  <- length(unique_batches)
    mean_tp <- mean(ever$N_tp); if (is.nan(mean_tp)) mean_tp <- NA_real_
    res_ov[[length(res_ov) + 1]] <- data.frame(
      Packaging = packaging, Condition = condition, Strength = strength,
      Time = "Overall", Q = Q, Type = "Actual_Overall",
      N_Batches = nb_tot,
      N_Batches_Evaluated = sum(ever$N_tp > 0),
      Mean_Timepoints_Per_Batch = round(mean_tp, 2),
      Timepoints_Assessed = paste(all_tp, collapse = ", "),
      N_Overall_Ever_Fail  = sum(ever$Ov),
      Rate_Overall_Fail    = safe_rate(ever$Ov, nb_tot),
      Batches_Overall_Ever_Fail = fail_str(ever$Batch, ever$Ov),
      N_Stage1_Ever_Fail   = sum(ever$S1),
      Rate_Stage1_Fail_Overall = safe_rate(ever$S1, nb_tot),
      Batches_Stage1_Ever_Fail = fail_str(ever$Batch, ever$S1),
      N_Stage2_Ever_Fail   = sum(ever$S2),
      Rate_Stage2_Fail_Overall = safe_rate(ever$S2, nb_tot),
      Batches_Stage2_Ever_Fail = fail_str(ever$Batch, ever$S2),
      N_Stage3_Ever_Fail   = sum(ever$S3),
      Rate_Stage3_Fail_Overall = safe_rate(ever$S3, nb_tot),
      Batches_Stage3_Ever_Fail = fail_str(ever$Batch, ever$S3),
      stringsAsFactors = FALSE)
  }
  list(timepoint_specific = do.call(rbind, res_tp),
       overall            = do.call(rbind, res_ov))
}

# ============================================================================
# SECTION 8: SIMULATION ANALYSIS (single timepoint × single group)
# ============================================================================

simulate_batch_dissolution_bayes <- function(mod_bayes, batch, target_time,
                                             N_sim   = CONFIG$N_sim,
                                             N_units = CONFIG$N_units) {
  if (is.null(mod_bayes)) return(NULL)
  mat <- posterior_predict(
    mod_bayes,
    newdata          = data.frame(Batch = rep(batch,       N_units),
                                  Time  = rep(target_time, N_units)),
    draws            = N_sim, allow_new_levels = TRUE)
  list(sim_matrix = mat, pred_mean = mean(mat), pred_sd = sd(as.vector(mat)))
}

run_sim_analysis_optimized <- function(
    df_sub, packaging, condition, strength, target_time,
    rates_folder, sim_folder, mod_bayes,
    N_sim = CONFIG$N_sim, N_units = CONFIG$N_units, Q_vec = CONFIG$Q_vec,
    generate_plots = CONFIG$generate_plots,
    save_simulations = CONFIG$save_simulations,
    plots_folder = NULL
) {
  cat("\n--- Analyzing:", packaging, condition, strength,
      "| Time =", target_time, "---\n")

  batch_ids        <- unique(df_sub$Batch)
  set.seed(CONFIG$seed)
  batch_rates_list <- list()
  all_sim_data     <- list()
  plot_sim_data    <- list()

  for (batch in batch_ids) {
    sim_out <- simulate_batch_dissolution_bayes(mod_bayes, batch,
                                                target_time, N_sim, N_units)
    if (is.null(sim_out)) next

    if (save_simulations) {
      idx <- sample(N_sim, min(1000, N_sim))
      all_sim_data[[batch]] <- data.frame(
        Simulated_Dissolution = as.vector(sim_out$sim_matrix[idx, ]),
        Batch = batch, stringsAsFactors = FALSE)
    }
    if (generate_plots) {
      idx <- sample(N_sim, min(1000, N_sim))
      plot_sim_data[[batch]] <- data.frame(
        Simulated_Dissolution = as.vector(sim_out$sim_matrix[idx, ]),
        Batch = batch, stringsAsFactors = FALSE)
    }

    for (Q in Q_vec) {
      pr <- calculate_stage_probabilities_vectorized_robust(sim_out$sim_matrix, Q)
      batch_rates_list[[length(batch_rates_list) + 1]] <- data.frame(
        Model = "Bayesian", Batch = batch, Q = Q,
        Stage1_Fail_uncond         = pr$Stage1_Fail_uncond,
        Stage2_Fail_uncond         = pr$Stage2_Fail_uncond,
        Stage3_Fail_uncond         = pr$Stage3_Fail_uncond,
        S2_Fail_cond_s1            = pr$S2_Fail_cond_S1,
        S3_Fail_cond_S2            = pr$S3_Fail_cond_S2,
        Predicted_Mean_Dissolution = round(sim_out$pred_mean, 6),
        stringsAsFactors = FALSE)
    }
  }

  batch_rates_df <- do.call(rbind, batch_rates_list)
  all_sim_df     <- if (save_simulations) do.call(rbind, all_sim_data) else NULL
  plot_sim_df    <- if (generate_plots)   do.call(rbind, plot_sim_data) else NULL

  # ── General (new-batch) risk ───────────────────────────────────────────────
  general_risk_df <- do.call(rbind, lapply(Q_vec, function(Q) {
    nb <- simulate_batch_dissolution_bayes(mod_bayes, "newbatch",
                                           target_time, N_sim, N_units)
    gp <- calculate_stage_probabilities_vectorized_robust(nb$sim_matrix, Q)
    data.frame(
      Model = "Bayesian", Q = Q,
      Stage1_Fail_uncond_gen             = gp$Stage1_Fail_uncond,
      Stage2_Fail_uncond_gen             = gp$Stage2_Fail_uncond,
      Stage3_Fail_uncond_gen             = gp$Stage3_Fail_uncond,
      Stage2_Fail_Cond_S1_gen            = gp$S2_Fail_cond_S1,
      Stage3_Fail_Cond_S2_gen            = gp$S3_Fail_cond_S2,
      Predicted_Mean_Dissolution_general = round(nb$pred_mean, 6),
      Packaging = packaging, Condition = condition,
      Strength  = strength,  Time = target_time, Type = "General",
      stringsAsFactors = FALSE)
  }))

  # ── Per-batch summary stats ────────────────────────────────────────────────
  summary_stats_df <- do.call(rbind, lapply(Q_vec, function(Q) {
    bq <- batch_rates_df[batch_rates_df$Q == Q, ]
    if (!nrow(bq)) return(NULL)
    data.frame(
      Model = "Bayesian", Q = Q,
      Stage1_Fail_uncond_min_batch = min(bq$Stage1_Fail_uncond, na.rm = TRUE),
      Stage1_Fail_uncond_Max_batch = max(bq$Stage1_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_Min_batch = min(bq$Stage2_Fail_uncond, na.rm = TRUE),
      Stage2_Fail_uncond_Max_batch = max(bq$Stage2_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_Min_batch = min(bq$Stage3_Fail_uncond, na.rm = TRUE),
      Stage3_Fail_uncond_Max_batch = max(bq$Stage3_Fail_uncond, na.rm = TRUE),
      Packaging = packaging, Condition = condition,
      Strength  = strength,  Time = target_time, Type = "Batch",
      stringsAsFactors = FALSE)
  }))

  # ── Actual failure rates ───────────────────────────────────────────────────
  df_tp <- df_sub %>% filter(Time == target_time)
  actual_fail_rates <- if (!nrow(df_tp)) {
    cat("  WARNING: No actual data for Time =", target_time, "\n")
    data.frame()
  } else {
    calculate_actual_failure_rates_unified(df_tp, Q_vec, strength = strength)$timepoint_specific
  }

  # ── Comparison table ───────────────────────────────────────────────────────
  base_j <- general_risk_df %>%
    left_join(summary_stats_df,
              by = c("Model","Q","Packaging","Condition","Strength","Time"))

  comp_summary <- if (!nrow(actual_fail_rates)) {
    base_j %>% mutate(
      Predicted_Stage1 = Stage1_Fail_uncond_gen,
      Min_Stage1 = Stage1_Fail_uncond_min_batch,
      Max_Stage1 = Stage1_Fail_uncond_Max_batch, Actual_Stage1 = NA_real_,
      Predicted_Stage2 = Stage2_Fail_uncond_gen,
      Min_Stage2 = Stage2_Fail_uncond_Min_batch,
      Max_Stage2 = Stage2_Fail_uncond_Max_batch, Actual_Stage2 = NA_real_,
      Predicted_Stage3 = Stage3_Fail_uncond_gen,
      Min_Stage3 = Stage3_Fail_uncond_Min_batch,
      Max_Stage3 = Stage3_Fail_uncond_Max_batch, Actual_Stage3 = NA_real_,
      Cond_Stage2 = Stage2_Fail_Cond_S1_gen,
      Cond_Stage3 = Stage3_Fail_Cond_S2_gen)
  } else {
    base_j %>%
      left_join(actual_fail_rates,
                by = c("Packaging","Condition","Strength","Time","Q")) %>%
      rename(
        Predicted_Stage1 = Stage1_Fail_uncond_gen,
        Min_Stage1 = Stage1_Fail_uncond_min_batch,
        Max_Stage1 = Stage1_Fail_uncond_Max_batch,
        Actual_Stage1    = Rate_Stage1_Fail,
        Predicted_Stage2 = Stage2_Fail_uncond_gen,
        Min_Stage2 = Stage2_Fail_uncond_Min_batch,
        Max_Stage2 = Stage2_Fail_uncond_Max_batch,
        Actual_Stage2    = Rate_Stage2_Fail,
        Predicted_Stage3 = Stage3_Fail_uncond_gen,
        Min_Stage3 = Stage3_Fail_uncond_Min_batch,
        Max_Stage3 = Stage3_Fail_uncond_Max_batch,
        Actual_Stage3    = Rate_Stage3_Fail,
        Cond_Stage2 = Stage2_Fail_Cond_S1_gen,
        Cond_Stage3 = Stage3_Fail_Cond_S2_gen)
  }

  comp_summary <- comp_summary %>%
    select(Model, Q,
           Predicted_Stage1, Min_Stage1, Max_Stage1, Actual_Stage1,
           Predicted_Stage2, Min_Stage2, Max_Stage2, Actual_Stage2,
           Predicted_Stage3, Min_Stage3, Max_Stage3, Actual_Stage3,
           Cond_Stage2, Cond_Stage3, everything())

  # ── Conditional / unconditional split ─────────────────────────────────────
  comp_dt <- as.data.table(comp_summary)
  uncond  <- copy(comp_dt)[, Result_Type := "Unconditional"]
  uncond[, c("Cond_Stage2","Cond_Stage3") := NULL]

  cond <- comp_dt[, .(
    Result_Type = "Conditional", Model = Model, Q = Q,
    Predicted_Stage1 = NA_real_, Min_Stage1 = NA_real_,
    Max_Stage1       = NA_real_, Actual_Stage1 = NA_real_,
    Predicted_Stage2 = Cond_Stage2, Min_Stage2 = NA_real_,
    Max_Stage2       = NA_real_,    Actual_Stage2 = NA_real_,
    Predicted_Stage3 = Cond_Stage3, Min_Stage3 = NA_real_,
    Max_Stage3       = NA_real_,    Actual_Stage3 = NA_real_)]

  for (col in setdiff(names(uncond),
                      c("Result_Type","Model","Q",
                        grep("Stage", names(uncond), value = TRUE))))
    if (col %in% names(comp_dt)) cond[, (col) := comp_dt[[col]]]

  comp_cond <- as.data.frame(
    rbindlist(list(uncond, cond), fill = TRUE, use.names = TRUE))[
      , intersect(c("Result_Type", names(comp_summary)),
                  names(rbindlist(list(uncond, cond),
                                  fill = TRUE, use.names = TRUE)))]

  # ── Write CSVs ─────────────────────────────────────────────────────────────
  ensure_dir(rates_folder)
  base <- create_filename(packaging, condition, strength,
                          paste0("Time", target_time))
  write.csv(comp_summary,
            file.path(rates_folder, sub("\\.csv$", "_fail_comp.csv",     base)),
            row.names = FALSE)
  write.csv(comp_cond,
            file.path(rates_folder, sub("\\.csv$", "_fail_comp_cond.csv", base)),
            row.names = FALSE)

  # ── Plots ──────────────────────────────────────────────────────────────────
  if (generate_plots && !is.null(plot_sim_df) && nrow(plot_sim_df) > 0)
    create_diagnostic_plots(
      sim_data    = plot_sim_df,
      actual_data = if (nrow(df_tp) > 0) df_tp else NULL,
      Q_vec       = Q_vec,
      save_folder = if (!is.null(plots_folder)) plots_folder else
        file.path(sim_folder, "plots"),
      file_prefix = gsub("[^A-Za-z0-9_]", "_",
                         paste(packaging, condition, strength,
                               paste0("Time", target_time), sep = "_")),
      packaging   = packaging, condition  = condition,
      strength    = strength,  target_time = target_time)

  list(batch_rates     = batch_rates_df,
       general_risk    = general_risk_df,
       batch_stats     = summary_stats_df,
       actual_rates    = actual_fail_rates,
       comparison      = comp_summary,
       comparison_cond = comp_cond,
       simulated_data  = all_sim_df)
}

# ============================================================================
# SECTION 8A: DIAGNOSTIC PLOTS
# ============================================================================

create_diagnostic_plots <- function(sim_data, actual_data, Q_vec,
                                    save_folder, file_prefix,
                                    packaging, condition, strength,
                                    target_time) {
  ensure_dir(save_folder)
  thm    <- theme_bw(base_size = 7, base_family = "Segoe UI") +
    theme(panel.grid.major.x = element_blank())
  cols_q <- rep(c("#0072B2","#E69F00","#56B4E9"),
                length.out = length(Q_vec))
  ttl    <- paste0(packaging, " | ", condition, " | ",
                   strength, " | Time=", target_time)

  p1 <- ggplot(sim_data, aes(x = factor(1), y = Simulated_Dissolution)) +
    geom_jitter(width = 0.25, alpha = 0.3, size = 1.1, color = "#0072B2") +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = cols_q) +
    annotate("text", x = 1.08, y = Q_vec, label = paste0("Q=", Q_vec),
             hjust = 0, color = cols_q, family = "Segoe UI", size = 2.5) +
    labs(x = NULL, y = "Dissolution (%)",
         title = paste0("Simulated Dissolution\n", ttl)) +
    thm + theme(axis.text.x = element_blank())
  ggsave(file.path(save_folder, paste0(file_prefix, "_SampleDist.png")),
         p1, width = 1800, height = 900, dpi = 300, units = "px")

  p2 <- ggplot(sim_data, aes(x = Batch, y = Simulated_Dissolution)) +
    geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
    geom_hline(yintercept = Q_vec, linetype = "dashed", color = cols_q) +
    annotate("text", x = 1, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
             color = cols_q, size = 2.5, hjust = 0, vjust = -0.3,
             family = "Segoe UI") +
    labs(x = "Batch", y = "Dissolution (%)",
         title = paste0("Simulated Dissolution per Batch\n", ttl)) + thm
  ggsave(file.path(save_folder, paste0(file_prefix, "_BatchViolin.png")),
         p2, width = 1800, height = 900, dpi = 300, units = "px")

  if (!is.null(actual_data) && nrow(actual_data) > 0) {
    p3 <- ggplot(sim_data, aes(x = Batch, y = Simulated_Dissolution)) +
      geom_violin(fill = "#A6CEE3", alpha = 0.7, scale = "width", width = 0.8) +
      geom_jitter(data = actual_data, aes(x = Batch, y = Dissolution),
                  width = 0.07, alpha = 1, size = 1.5, color = "#D55E00") +
      geom_hline(yintercept = Q_vec, linetype = "dashed", color = cols_q) +
      annotate("text", x = 0.5, y = Q_vec, label = paste0("Q=", Q_vec, "%"),
               color = cols_q, size = 2.5, hjust = 0, vjust = -0.3,
               family = "Segoe UI") +
      labs(x = "Batch", y = "Dissolution (%)",
           title = paste0("Actual vs Simulated\n", ttl)) + thm
    ggsave(file.path(save_folder, paste0(file_prefix, "_BatchVsActual.png")),
           p3, width = 1800, height = 900, dpi = 300, units = "px")
  }
  cat("  Plots saved →", save_folder, "\n")
}

# ============================================================================
# SECTION 9: ORCHESTRATION (single projected-timepoint run)
# ============================================================================

run_all_simulations_optimized <- function(
    model_lookup, batch_lookup, time_targets,
    rates_folder, sim_folder,
    N_sim = CONFIG$N_sim, N_units = CONFIG$N_units, Q_vec = CONFIG$Q_vec,
    generate_plots   = CONFIG$generate_plots,
    save_simulations = CONFIG$save_simulations,
    pregenerated_predictions,
    plots_folder = NULL,
    # Which timepoint(s) get a FULL detail run (comparison sheet + plots).
    # time_targets is still used in full for the cumulative "ever fail"
    # calculations below — this only controls how many individual detail
    # sheets/plots get generated. Defaults to time_targets for backward
    # compatibility (old behavior: one detail sheet per timepoint).
    detail_timepoints = NULL
) {
  detail_timepoints <- detail_timepoints %||% time_targets
  set.seed(CONFIG$seed)
  ensure_dir(rates_folder); ensure_dir(sim_folder)

  results              <- list()
  general_overall_list <- list()
  actual_overall_list  <- list()

  for (key in names(model_lookup)) {
    parsed    <- parse_key(key)
    packaging <- parsed$packaging
    condition <- parsed$condition
    strength  <- parsed$strength
    mod_bayes <- model_lookup[[key]]$mod_bayes_weibull
    df_sub    <- model_lookup[[key]]$df_used

    cat("\n\n", rep("=", 70), "\n")
    cat("GROUP:", key, "\n", rep("=", 70), "\n")

    general_overall_list[[key]] <-
      calculate_general_risk_overall_pregenerated(
        pregenerated_predictions = pregenerated_predictions[[key]],
        time_targets = time_targets, Q_vec = Q_vec,
        N_sim = N_sim, N_units = N_units,
        packaging = packaging, condition = condition, strength = strength,
        n_resamples = CONFIG$n_resamples, actual_data = df_sub)

    actual_overall_list[[key]] <-
      calculate_actual_failure_rates_unified(df_sub, Q_vec, strength = strength)$overall

    for (tp in detail_timepoints)
      results[[paste(key, "Time", tp, sep = "_")]] <-
      run_sim_analysis_optimized(
        df_sub = df_sub, packaging = packaging,
        condition = condition, strength = strength,
        target_time = tp, rates_folder = rates_folder,
        sim_folder = sim_folder, mod_bayes = mod_bayes,
        N_sim = N_sim, N_units = N_units, Q_vec = Q_vec,
        generate_plots = generate_plots,
        save_simulations = save_simulations,
        plots_folder = plots_folder)
  }

  gen_comb <- bind_rows(general_overall_list)
  act_comb <- bind_rows(actual_overall_list)

  overall_comparison <- gen_comb %>%
    left_join(act_comb, by = c("Q","Packaging","Condition","Strength")) %>%
    mutate(
      Diff_Stage1     = Rate_Stage1_Fail_Overall - Stage1_Fail_Overall_Gen,
      Diff_Stage2     = Rate_Stage2_Fail_Overall - Stage2_Fail_Overall_Gen,
      Diff_Stage3     = Rate_Stage3_Fail_Overall - Stage3_Fail_Overall_Gen,
      Diff_Overall    = Rate_Overall_Fail        - Overall_Fail_Gen,
      AbsDiff_Stage1  = abs(Diff_Stage1),
      AbsDiff_Stage2  = abs(Diff_Stage2),
      AbsDiff_Stage3  = abs(Diff_Stage3),
      AbsDiff_Overall = abs(Diff_Overall)) %>%
    select(
      Packaging, Condition, Strength, Q, Model,
      N_Simulations, N_Timepoints, Timepoints,
      N_Batches, N_Batches_Evaluated, Mean_Timepoints_Per_Batch,
      Timepoints_Assessed,
      Predicted_Stage1 = Stage1_Fail_Overall_Gen,
      Actual_Stage1    = Rate_Stage1_Fail_Overall,
      Diff_Stage1, AbsDiff_Stage1,
      Predicted_Stage2 = Stage2_Fail_Overall_Gen,
      Actual_Stage2    = Rate_Stage2_Fail_Overall,
      Diff_Stage2, AbsDiff_Stage2,
      Predicted_Stage3 = Stage3_Fail_Overall_Gen,
      Actual_Stage3    = Rate_Stage3_Fail_Overall,
      Diff_Stage3, AbsDiff_Stage3,
      Predicted_Overall = Overall_Fail_Gen,
      Actual_Overall    = Rate_Overall_Fail,
      Diff_Overall, AbsDiff_Overall, everything())

  list(results            = results,
       general_overall    = gen_comb,
       actual_overall     = act_comb,
       overall_comparison = overall_comparison)
}

# ============================================================================
# SECTION 10: EXCEL OUTPUT
# ============================================================================

create_comprehensive_excel_output <- function(
    results_list, general_overall, actual_overall,
    overall_comparison, rates_folder, filename
) {
  for (s in c("1","2","3")) {
    ac <- paste0("Actual_Stage", s)
    mm <- paste0("Stage", s, "_SmallSample_MinMax")
    if (all(c(ac, mm) %in% names(overall_comparison)))
      overall_comparison[[ac]] <- ifelse(
        !is.na(overall_comparison[[ac]]) & !is.na(overall_comparison[[mm]]),
        paste0(format(round(overall_comparison[[ac]], 4), nsmall = 4),
               ", ", overall_comparison[[mm]]),
        as.character(overall_comparison[[ac]]))
  }

  wb <- createWorkbook()

  addWorksheet(wb, "Overall_Comparison")
  writeData(wb, "Overall_Comparison",
            overall_comparison %>%
              select(all_of(intersect(
                c("Packaging","Condition","Strength","Q",
                  "N_Simulations","N_Timepoints","Timepoints",
                  "N_Batches","N_Batches_Evaluated",
                  "Mean_Timepoints_Per_Batch","Timepoints_Assessed",
                  "Predicted_Stage1","Actual_Stage1",
                  "Predicted_Stage2","Actual_Stage2",
                  "Predicted_Stage3","Actual_Stage3",
                  "Stage1_Population_CI_95","Stage2_Population_CI_95",
                  "Stage3_Population_CI_95","Sample_Size_Simulated",
                  "Stage1_SmallSample_MinMax","Stage2_SmallSample_MinMax",
                  "Stage3_SmallSample_MinMax"),
                names(overall_comparison)))))

  addWorksheet(wb, "Simulated_Overall")
  writeData(wb, "Simulated_Overall", general_overall)

  addWorksheet(wb, "Actual_Overall")
  writeData(wb, "Actual_Overall", actual_overall)

  build_tp_sheet <- function(field) {
    rows <- bind_rows(lapply(names(results_list), function(nm) {
      comp <- results_list[[nm]][[field]]
      if (!is.null(comp) && nrow(comp) > 0) { comp$key_time <- nm; comp }
    }))
    if (!nrow(rows)) return(NULL)

    rows <- rows %>%
      separate(key_time,
               into = c("Packaging","Condition","StrengthTime"), sep = "\\|") %>%
      separate(StrengthTime, into = c("Strength","TimeRaw"), sep = "_Time_") %>%
      mutate(Time = as.numeric(TimeRaw)) %>% select(-TimeRaw)

    for (s in c("1","2","3")) {
      p <- paste0("Predicted_Stage", s)
      mn <- paste0("Min_Stage", s); mx <- paste0("Max_Stage", s)
      rng <- paste0("Stage", s, "_Predicted_Range")
      if (all(c(p, mn, mx) %in% names(rows)))
        rows[[rng]] <- ifelse(
          !is.na(rows[[p]]) & !is.na(rows[[mn]]) & !is.na(rows[[mx]]),
          paste0(format(round(rows[[p]],  4), nsmall = 4), " (",
                 format(round(rows[[mn]], 4), nsmall = 4), ", ",
                 format(round(rows[[mx]], 4), nsmall = 4), ")"),
          as.character(rows[[p]]))
    }

    for (col in c("Cond_Stage2","Actual_Cond_Stage2",
                  "Cond_Stage3","Actual_Cond_Stage3"))
      if (!col %in% names(rows)) rows[[col]] <- NA_real_

    id_cols <- if (field == "comparison_cond")
      c("Packaging","Condition","Strength","Time","Result_Type","Model","Q")
    else
      c("Packaging","Condition","Strength","Time","Model","Q")

    rows %>%
      select(all_of(id_cols),
             any_of(c("Stage1_Predicted_Range","Actual_Stage1",
                      "Stage2_Predicted_Range","Actual_Stage2",
                      "Stage3_Predicted_Range","Actual_Stage3",
                      "Cond_Stage2","Actual_Cond_Stage2",
                      "Cond_Stage3","Actual_Cond_Stage3")),
             everything(),
             -any_of(c("Predicted_Stage1","Min_Stage1","Max_Stage1",
                       "Predicted_Stage2","Min_Stage2","Max_Stage2",
                       "Predicted_Stage3","Min_Stage3","Max_Stage3")))
  }

  tp_df <- build_tp_sheet("comparison")
  if (!is.null(tp_df)) { addWorksheet(wb,"Timepoint_Specific");
    writeData(wb,"Timepoint_Specific", tp_df) }

  tp_cond_df <- build_tp_sheet("comparison_cond")
  if (!is.null(tp_cond_df)) { addWorksheet(wb,"Timepoint_Specific_Cond");
    writeData(wb,"Timepoint_Specific_Cond", tp_cond_df) }

  sc <- 0
  for (nm in names(results_list)) {
    if (sc >= 40) break
    comp <- results_list[[nm]]$comparison
    if (!is.null(comp) && nrow(comp) > 0) {
      sn <- substr(gsub("[^A-Za-z0-9_]","_", nm), 1, 31)
      addWorksheet(wb, sn); writeData(wb, sn, comp); sc <- sc + 1
    }
  }

  ensure_dir(rates_folder)
  saveWorkbook(wb, file.path(rates_folder, filename), overwrite = TRUE)
  cat("Excel saved:", file.path(rates_folder, filename), "\n")
}

# ============================================================================
# SECTION 11: MAIN EXECUTION  (loops over CONFIG$pack_conditions only)
# ============================================================================

cat("Loading data...\n")
df_all <- load_and_prepare_data()
df_all$Dissolution <- as.numeric(df_all$Dissolution)

df_study <- df_all %>% filter(!!CONFIG$subset_filter)
cat("Rows after subset filter:", nrow(df_study), "\n")


ensure_dir(file.path(CONFIG$output_root, "models"))

all_run_outputs <- list()   # keyed by run$meta$name

for (grp_cfg in CONFIG$pack_conditions) {

  pkg <- grp_cfg$Packaging
  cnd <- grp_cfg$Condition
  gp  <- group_paths(pkg, cnd)

  cat("\n\n", rep("█", 70), "\n")
  cat("GROUP:", pkg, "|", cnd, "\n")
  cat("  all_timepoints      :", paste(grp_cfg$all_timepoints,       collapse=", "), "\n")
  cat("  projected_timepoints:", paste(grp_cfg$projected_timepoints, collapse=", "), "\n")
  cat(rep("█", 70), "\n")

  df_grp <- df_study %>% filter(Packaging == pkg, Condition == cnd)
  cat("Rows:", nrow(df_grp), "| Batches:", length(unique(df_grp$Batch)), "\n")
  if (!nrow(df_grp)) { cat("  No data — skipping.\n"); next }

  keys_grp <- build_group_keys(df_grp, pkg, cnd)

  # ── Model: load or fit ─────────────────────────────────────────────────────
  model_family <- grp_cfg$model_family %||% "weibull"   # safe default

  if (file.exists(gp$model_file)) {
    cat("Loading model →", gp$model_file, "\n")
    e <- new.env(parent = emptyenv())
    load(gp$model_file, envir = e)
    model_lookup <- e$model_lookup
  } else {
    cat("Fitting", model_family, "model for", pkg, cnd, "...\n")
    model_lookup <- prep_model_lookup(df_grp, keys_grp,
                                      gp$rates_folder,
                                      model_family)   # ← only addition
    save(model_lookup, file = gp$model_file)
    cat("Model saved →", gp$model_file, "\n")
  }

  # ── Pre-generation: load or generate ──────────────────────────────────────
  if (file.exists(gp$predictions_file)) {
    cat("Loading predictions →", gp$predictions_file, "\n")
    e2 <- new.env(parent = emptyenv())
    load(gp$predictions_file, envir = e2)
    pregenerated_predictions <- e2$pregenerated_predictions
  } else {
    cat("Pre-generating predictions for", pkg, cnd, "...\n")
    pregenerated_predictions <- list()
    for (key in names(model_lookup$models)) {
      cat("  Key:", key, "\n")
      pregenerated_predictions[[key]] <- generate_all_predictions_once(
        mod_bayes    = model_lookup$models[[key]]$mod_bayes_weibull,
        time_targets = grp_cfg$all_timepoints   # ← group-specific
      )
    }
    save(pregenerated_predictions, file = gp$predictions_file)
    cat("Predictions saved →", gp$predictions_file, "\n")
  }

  # ── One run per projected timepoint (auto-built from config) ──────────────
  runs <- expand_group_runs(grp_cfg)

  for (run in runs) {
    cat("\n--- Run:", run$meta$name,
        "| time_targets:", paste(run$time_targets, collapse = ", "), "---\n")

    out <- run_all_simulations_optimized(
      model_lookup = model_lookup$models,
      batch_lookup = model_lookup$batches,
      time_targets = run$time_targets,
      rates_folder = run$paths$rates_folder,
      sim_folder   = run$paths$sim_folder,
      plots_folder = run$paths$plots_folder,
      pregenerated_predictions = pregenerated_predictions,
      # Only produce a detail sheet/plot for this run's own endpoint
      # (e.g. the 24mo run -> only Time_24 sheets; the 36mo run -> only
      # Time_36 sheets), not for every intermediate observed timepoint
      # that time_targets pulls in for the cumulative "ever fail" math.
      detail_timepoints = run$proj_tp
    )

    create_comprehensive_excel_output(
      results_list       = out$results,
      general_overall    = out$general_overall,
      actual_overall     = out$actual_overall,
      overall_comparison = out$overall_comparison,
      rates_folder       = run$paths$rates_folder,
      filename           = run$meta$excel_file
    )

    all_run_outputs[[run$meta$name]] <- out
  }
}

# ============================================================================
# SECTION 12: MONOTONIC CUMULATIVE RISK VERIFICATION
# ============================================================================

cat("\n\n", rep("=", 70), "\n")
cat("MONOTONIC CUMULATIVE RISK VERIFICATION\n")
cat(rep("=", 70), "\n")

for (grp_cfg in CONFIG$pack_conditions) {
  pkg  <- grp_cfg$Packaging
  cnd  <- grp_cfg$Condition
  runs <- expand_group_runs(grp_cfg)

  cat("\n--- Group:", pkg, "|", cnd, "---\n")

  vals <- vapply(runs, function(run) {
    out <- all_run_outputs[[run$meta$name]]
    if (is.null(out)) return(NA_real_)
    out$general_overall %>%
      filter(Q == CONFIG$mono_Q, Packaging == pkg, Strength == "ALL") %>%
      pull(Stage2_Fail_Overall_Gen) %>%
      { if (length(.) == 0) NA_real_ else .[1] }
  }, numeric(1))

  mono_df <- data.frame(
    Projected_Month  = grp_cfg$projected_timepoints,
    Time_Targets     = vapply(runs, function(r)
      paste(r$time_targets, collapse = "-"), character(1)),
    Stage2_Predicted = vals
  )
  print(mono_df)

  nv <- vals[!is.na(vals)]
  if (length(nv) >= 2 && all(diff(nv) >= 0))
    cat("✓ Monotonic for", pkg, "|", cnd, "\n")
  else
    cat("✗ WARNING: Non-monotonic or missing for", pkg, "|", cnd, "\n")
}