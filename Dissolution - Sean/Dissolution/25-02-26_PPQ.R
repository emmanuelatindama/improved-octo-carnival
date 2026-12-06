# ----------------------------------------------------------------------------
# LTSS vs PPQ COMPARISON ANALYSIS
# ----------------------------------------------------------------------------
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(ggplot2)
library(car)
library(readr)
library(MASS)
library(boot)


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
    Mean    = mean(Result,   na.rm = TRUE),
    Median  = median(Result, na.rm = TRUE),
    Minimum = min(Result,    na.rm = TRUE)
  )

summary_stats %>%
  mutate(Mean   = sprintf("%.2f", Mean)) %>%
  mutate(Median = sprintf("%.2f", Median)) %>%
  print()

# ----------------------------------------------------------------------------
# 1. DYNAMIC TIMEPOINT FILTERING
# ----------------------------------------------------------------------------

ppq_timepoints <- df %>%
  filter(Group == "PPQ") %>%
  distinct(Condition, Packaging, Time)

ltss_timepoints <- df %>%
  filter(Group == "LTSS") %>%
  distinct(Condition, Packaging, Time)

common_timepoints <- inner_join(
  ppq_timepoints,
  ltss_timepoints,
  by = c("Condition", "Packaging", "Time")
)

cat("=== COMMON TIMEPOINTS (PPQ ∩ LTSS) per Condition-Packaging ===\n")
common_timepoints %>%
  group_by(Condition, Packaging) %>%
  summarise(
    Timepoints = paste(sort(unique(Time)), collapse = ", "),
    .groups    = "drop"
  ) %>%
  print(n = Inf)
cat("\n")

df_filtered <- df %>%
  filter(Group %in% c("LTSS", "PPQ")) %>%
  inner_join(common_timepoints, by = c("Condition", "Packaging", "Time")) %>%
  filter(!Condition %in% c("Initial", "5C"))

cat("=== DATA SUMMARY ===\n")
cat("Total observations:", nrow(df_filtered), "\n")
cat("LTSS observations:", sum(df_filtered$Group == "LTSS"), "\n")
cat("PPQ observations:",  sum(df_filtered$Group == "PPQ"),  "\n")
cat("\nTimepoint breakdown by Condition/Packaging:\n")

df_filtered %>%
  group_by(Condition, Packaging) %>%
  summarise(
    Timepoints = paste(sort(unique(Time)), collapse = ", "),
    N          = n(),
    .groups    = "drop"
  ) %>%
  print(n = Inf)
cat("\n")

# ----------------------------------------------------------------------------
# 2. BUILD DYNAMIC TIMEPOINT LABELS LOOKUP
# ----------------------------------------------------------------------------

timepoint_labels <- common_timepoints %>%
  group_by(Condition, Packaging) %>%
  summarise(
    timepoint_label = paste0("Timepoints: ", paste(sort(unique(Time)), collapse = ", ")),
    .groups = "drop"
  )

# ----------------------------------------------------------------------------
# 3. BATCH-LEVEL SUMMARIES
# ----------------------------------------------------------------------------

batch_summaries <- df_filtered %>%
  group_by(Condition, Packaging, Group, Batch) %>%
  summarise(
    batch_median = median(Result, na.rm = TRUE),
    batch_mean   = mean(Result,   na.rm = TRUE),
    batch_sd     = sd(Result,     na.rm = TRUE),
    batch_var    = var(Result,    na.rm = TRUE),
    n_obs        = n(),
    .groups      = "drop"
  )

# ----------------------------------------------------------------------------
# 4. KS TEST HELPER FUNCTIONS
# ----------------------------------------------------------------------------

# Standard permutation KS (used for residuals-based supplementary check)
permutation_ks_test <- function(ltss_vals, ppq_vals, n_perm = 10000) {
  
  observed_ks <- ks.test(ltss_vals, ppq_vals)$statistic
  combined    <- c(ltss_vals, ppq_vals)
  n_ltss      <- length(ltss_vals)
  
  set.seed(123)
  perm_ks <- replicate(n_perm, {
    shuffled <- sample(combined)
    ks.test(
      shuffled[1:n_ltss],
      shuffled[(n_ltss + 1):length(shuffled)]
    )$statistic
  })
  
  p_value <- mean(perm_ks >= observed_ks)
  
  list(
    ks_statistic = round(as.numeric(observed_ks), 4),
    ks_p         = round(p_value, 4)
  )
}

# Cluster permutation KS — permutes whole batches to preserve within-batch
# correlation; KS statistic is still computed on all raw observations
cluster_permutation_ks_test <- function(ltss_data, ppq_data, n_perm = 10000) {
  # ltss_data / ppq_data: data frames with columns Batch, Result
  
  # Observed KS on full raw data
  observed_ks <- ks.test(ltss_data$Result, ppq_data$Result)$statistic
  
  # Pool all data at the batch level, preserving batch identity
  all_data <- bind_rows(
    ltss_data %>% mutate(Group = "LTSS"),
    ppq_data  %>% mutate(Group = "PPQ")
  )
  
  all_batch_ids  <- unique(all_data$Batch)
  n_ltss_batches <- n_distinct(ltss_data$Batch)
  
  set.seed(123)
  perm_ks <- replicate(n_perm, {
    
    # Permute at the BATCH level — preserves within-batch structure
    shuffled        <- sample(all_batch_ids)
    perm_ltss_batch <- shuffled[1:n_ltss_batches]
    perm_ppq_batch  <- shuffled[(n_ltss_batches + 1):length(shuffled)]
    
    perm_ltss_vals <- all_data %>%
      filter(Batch %in% perm_ltss_batch) %>%
      pull(Result)
    
    perm_ppq_vals <- all_data %>%
      filter(Batch %in% perm_ppq_batch) %>%
      pull(Result)
    
    ks.test(perm_ltss_vals, perm_ppq_vals)$statistic
  })
  
  p_value <- mean(perm_ks >= observed_ks)
  
  list(
    ks_statistic = round(as.numeric(observed_ks), 4),
    ks_p         = round(p_value, 4),
    method       = paste0(
      "Cluster permutation (", n_ltss_batches, " LTSS / ",
      n_distinct(ppq_data$Batch), " PPQ batches; ",
      n_perm, " permutations)"
    )
  )
}

# ----------------------------------------------------------------------------
# 5. ANALYSIS FUNCTION
# ----------------------------------------------------------------------------

analyze_comparison <- function(batch_data, raw_data, cond, pack) {
  
  ltss_batches <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "LTSS") %>%
    pull(batch_median)
  
  ppq_batches <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "PPQ") %>%
    pull(batch_median)
  
  if (length(ltss_batches) < 3 | length(ppq_batches) < 3) {
    return(tibble(
      Condition = cond,
      Packaging = pack,
      Status    = "Insufficient data"
    ))
  }
  
  n_ltss_batches <- length(ltss_batches)
  n_ppq_batches  <- length(ppq_batches)
  
  raw_ltss <- raw_data %>%
    filter(Condition == cond, Packaging == pack, Group == "LTSS")
  
  raw_ppq <- raw_data %>%
    filter(Condition == cond, Packaging == pack, Group == "PPQ")
  
  n_ltss_obs <- nrow(raw_ltss)
  n_ppq_obs  <- nrow(raw_ppq)
  
  # ==========================================================================
  # A. DESCRIPTIVE STATISTICS
  # ==========================================================================
  
  median_ltss <- median(ltss_batches)
  median_ppq  <- median(ppq_batches)
  mean_ltss   <- mean(ltss_batches)
  mean_ppq    <- mean(ppq_batches)
  mad_ltss    <- mad(ltss_batches)
  mad_ppq     <- mad(ppq_batches)
  iqr_ltss    <- IQR(ltss_batches)
  iqr_ppq     <- IQR(ppq_batches)
  
  min_ltss <- min(raw_ltss$Result, na.rm = TRUE)
  max_ltss <- max(raw_ltss$Result, na.rm = TRUE)
  min_ppq  <- min(raw_ppq$Result,  na.rm = TRUE)
  max_ppq  <- max(raw_ppq$Result,  na.rm = TRUE)
  
  # ==========================================================================
  # B. TEST FOR CENTER (Mann-Whitney on batch medians)
  # ==========================================================================
  
  mw_test <- wilcox.test(ltss_batches, ppq_batches, exact = FALSE)
  
  observed_diff    <- median_ltss - median_ppq
  combined_batches <- c(ltss_batches, ppq_batches)
  
  set.seed(123)
  perm_diffs <- replicate(10000, {
    shuffled <- sample(combined_batches)
    median(shuffled[1:n_ltss_batches]) -
      median(shuffled[(n_ltss_batches + 1):(n_ltss_batches + n_ppq_batches)])
  })
  
  perm_p <- mean(abs(perm_diffs) >= abs(observed_diff))
  
  # ==========================================================================
  # C. VARIANCE COMPARISON (Using RAW DATA)
  # ==========================================================================
  
  raw_combined <- bind_rows(
    raw_ltss %>% mutate(Group_label = "LTSS"),
    raw_ppq  %>% mutate(Group_label = "PPQ")
  )
  
  fk_test <- tryCatch(
    fligner.test(Result ~ Group_label, data = raw_combined),
    error = function(e) list(p.value = NA)
  )
  
  levene_test <- tryCatch(
    leveneTest(Result ~ factor(Group_label), data = raw_combined, center = median),
    error = function(e) data.frame(`Pr(>F)` = NA, check.names = FALSE)
  )
  levene_p <- levene_test$`Pr(>F)`[1]
  
  ltss_batch_vars <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "LTSS") %>%
    pull(batch_var) %>%
    na.omit()
  
  ppq_batch_vars <- batch_data %>%
    filter(Condition == cond, Packaging == pack, Group == "PPQ") %>%
    pull(batch_var) %>%
    na.omit()
  
  avg_within_var_ltss <- mean(ltss_batch_vars)
  avg_within_var_ppq  <- mean(ppq_batch_vars)
  
  if (length(ltss_batch_vars) >= 3 & length(ppq_batch_vars) >= 3) {
    within_var_test <- tryCatch(
      wilcox.test(ltss_batch_vars, ppq_batch_vars),
      error = function(e) list(p.value = NA)
    )
  } else {
    within_var_test <- list(p.value = NA)
  }
  
  overall_var_ltss <- var(raw_ltss$Result, na.rm = TRUE)
  overall_var_ppq  <- var(raw_ppq$Result,  na.rm = TRUE)
  
  # LTSS / PPQ ratio
  overall_var_ratio <- if (!is.na(overall_var_ppq) && overall_var_ppq > 0) {
    overall_var_ltss / overall_var_ppq
  } else {
    NA
  }
  
  within_var_ratio <- if (!is.na(avg_within_var_ppq) && avg_within_var_ppq > 0) {
    avg_within_var_ltss / avg_within_var_ppq
  } else {
    NA
  }
  
  # ==========================================================================
  # D. BOOTSTRAP SUBSAMPLING VARIANCE TEST
  # Subsamples from the larger group to match the smaller group's n
  # ==========================================================================
  
  observed_var_ratio_batches <- if (!is.na(var(ppq_batches)) && var(ppq_batches) > 0) {
    var(ltss_batches) / var(ppq_batches)
  } else {
    NA
  }
  
  boot_var_p <- tryCatch({
    
    if (is.na(observed_var_ratio_batches)) {
      
      NA
      
    } else if (n_ltss_batches == n_ppq_batches) {
      
      # Equal n: bootstrap with replacement
      set.seed(123)
      boot_var_ratios <- replicate(10000, {
        ltss_sample <- sample(ltss_batches, size = n_ltss_batches, replace = TRUE)
        ppq_sample  <- sample(ppq_batches,  size = n_ppq_batches,  replace = TRUE)
        if (var(ppq_sample) > 0) var(ltss_sample) / var(ppq_sample) else NA
      })
      
      boot_var_ratios <- na.omit(boot_var_ratios)
      mean(abs(log(boot_var_ratios)) >= abs(log(observed_var_ratio_batches)))
      
    } else {
      
      # Subsample from the larger group to match the smaller group's n
      smaller_n <- min(n_ltss_batches, n_ppq_batches)
      
      set.seed(123)
      boot_var_ratios <- replicate(10000, {
        if (n_ltss_batches > n_ppq_batches) {
          ltss_sample <- sample(ltss_batches, size = smaller_n, replace = FALSE)
          if (var(ppq_batches) > 0) var(ltss_sample) / var(ppq_batches) else NA
        } else {
          ppq_sample <- sample(ppq_batches, size = smaller_n, replace = FALSE)
          if (var(ppq_sample) > 0) var(ltss_batches) / var(ppq_sample) else NA
        }
      })
      
      boot_var_ratios <- na.omit(boot_var_ratios)
      mean(abs(log(boot_var_ratios)) >= abs(log(observed_var_ratio_batches)))
      
    }
    
  }, error = function(e) NA)
  
  boot_method <- case_when(
    is.na(observed_var_ratio_batches) ~ "Not calculated",
    n_ltss_batches == n_ppq_batches   ~ "Bootstrap with replacement (equal n)",
    n_ltss_batches > n_ppq_batches    ~ paste0("Subsample LTSS (", n_ltss_batches,
                                               " → ", n_ppq_batches, ") without replacement"),
    n_ppq_batches  > n_ltss_batches   ~ paste0("Subsample PPQ (", n_ppq_batches,
                                               " → ", n_ltss_batches, ") without replacement")
  )
  
  # Bootstrap CI for overall variance ratio (raw data)
  boot_ci_lower <- NA
  boot_ci_upper <- NA
  
  tryCatch({
    
    combined_raw <- c(raw_ltss$Result, raw_ppq$Result)
    n_ltss_raw   <- nrow(raw_ltss)
    
    set.seed(123)
    boot_raw_ratios <- replicate(10000, {
      shuffled <- sample(combined_raw, replace = TRUE)
      ltss_s   <- shuffled[1:n_ltss_raw]
      ppq_s    <- shuffled[(n_ltss_raw + 1):length(shuffled)]
      if (var(ppq_s) > 0) var(ltss_s) / var(ppq_s) else NA
    })
    
    boot_raw_ratios <- na.omit(boot_raw_ratios)
    boot_ci_lower   <- quantile(boot_raw_ratios, 0.025)
    boot_ci_upper   <- quantile(boot_raw_ratios, 0.975)
    
  }, error = function(e) {
    boot_ci_lower <<- NA
    boot_ci_upper <<- NA
  })
  
  # ==========================================================================
  # E. WEIBULL PLAUSIBILITY TEST
  # ==========================================================================
  
  weibull_p_min_ppq <- tryCatch({
    weibull_fit <- fitdistr(raw_ltss$Result, "weibull")
    shape_param <- weibull_fit$estimate["shape"]
    scale_param <- weibull_fit$estimate["scale"]
    pweibull(min_ppq, shape = shape_param, scale = scale_param)
  }, error = function(e) NA)
  
  # ==========================================================================
  # F. CLUSTER PERMUTATION KS TEST (Batch-aware distributional comparison)
  #
  # Primary test: permutes whole batches so that within-batch correlation is
  # fully preserved.  The KS statistic is still computed on all raw
  # observations — answering "could PPQ tablets come from the same population
  # as LTSS tablets?" — but the null distribution now reflects real
  # batch-level variability rather than treating every tablet as i.i.d.
  #
  # Supplementary: residuals-based KS isolates within-batch spread/shape,
  # removing each batch's location effect before comparing.
  # ==========================================================================
  
  # --- Primary: cluster permutation KS ---
  ltss_for_ks <- raw_ltss %>% dplyr::select(Batch, Result)
  ppq_for_ks  <- raw_ppq  %>% dplyr::select(Batch, Result)
  
  perm_ks_result <- tryCatch(
    cluster_permutation_ks_test(ltss_for_ks, ppq_for_ks),
    error = function(e) list(
      ks_statistic = NA,
      ks_p         = NA,
      method       = "Failed"
    )
  )
  
  # --- Supplementary: residuals-based KS (observation-level permutation) ---
  ltss_resid <- raw_ltss %>%
    group_by(Batch) %>%
    mutate(Result_resid = Result - median(Result)) %>%
    ungroup()
  
  ppq_resid <- raw_ppq %>%
    group_by(Batch) %>%
    mutate(Result_resid = Result - median(Result)) %>%
    ungroup()
  
  perm_ks_resid_result <- tryCatch(
    permutation_ks_test(ltss_resid$Result_resid,
                        ppq_resid$Result_resid),
    error = function(e) list(ks_statistic = NA, ks_p = NA)
  )
  
  # --- Interpretation (driven by cluster KS) ---
  ks_interpretation <- if (is.na(perm_ks_result$ks_p)) {
    "⚠️ Insufficient data for KS test"
  } else if (perm_ks_result$ks_p >= 0.05) {
    "✅ No significant distributional difference (cluster permutation KS)"
  } else {
    "❌ Distributions significantly different (cluster permutation KS)"
  }
  
  # ==========================================================================
  # G. BATCH OVERLAP
  # ==========================================================================
  
  ltss_range <- range(ltss_batches)
  ppq_range  <- range(ppq_batches)
  
  ppq_in_ltss <- sum(ppq_batches >= ltss_range[1] & ppq_batches <= ltss_range[2])
  ltss_in_ppq <- sum(ltss_batches >= ppq_range[1] & ltss_batches <= ppq_range[2])
  
  overlap_pct <- mean(c(
    ppq_in_ltss / n_ppq_batches  * 100,
    ltss_in_ppq / n_ltss_batches * 100
  ))
  
  # ==========================================================================
  # H. USP 711 COMPLIANCE
  # ==========================================================================
  
  ltss_q80 <- sum(ltss_batches >= 80) / n_ltss_batches * 100
  ppq_q80  <- sum(ppq_batches  >= 80) / n_ppq_batches  * 100
  
  # ==========================================================================
  # I. INTERPRETATION
  # ==========================================================================
  
  center_different <- (!is.na(mw_test$p.value) && mw_test$p.value < 0.05) &
    (!is.na(perm_p) && perm_p < 0.05)
  
  if (!center_different) {
    center_interpretation <- "✅ No significant difference in center"
  } else if (abs(observed_diff) < 5) {
    center_interpretation <- "⚠️ Statistically different but small effect"
  } else {
    center_interpretation <- "❌ Significantly different"
  }
  
  variance_different   <- (!is.na(fk_test$p.value) && fk_test$p.value < 0.05) &
    (!is.na(levene_p) && levene_p < 0.05)
  
  boot_supports_chance <- !is.na(boot_var_p) && boot_var_p > 0.05
  ci_includes_one      <- !is.na(boot_ci_lower) && boot_ci_lower <= 1 && boot_ci_upper >= 1
  ratio_acceptable     <- !is.na(overall_var_ratio) &&
    overall_var_ratio > 0.5 && overall_var_ratio < 2.0
  
  if (!variance_different) {
    if (boot_supports_chance & ci_includes_one) {
      variance_interpretation <- "✅ No significant difference in variance (bootstrap confirms)"
    } else {
      variance_interpretation <- "✅ No significant difference in variance"
    }
  } else if (ratio_acceptable) {
    if (boot_supports_chance) {
      variance_interpretation <- "⚠️ Statistically different but ratio acceptable & bootstrap non-significant"
    } else {
      variance_interpretation <- "⚠️ Statistically different but ratio acceptable (0.5-2.0)"
    }
  } else {
    variance_interpretation <- "❌ Variance significantly different"
  }
  
  if (!is.na(within_var_test$p.value) && within_var_test$p.value > 0.05) {
    within_var_interpretation <- "✅ Within-batch variances similar"
  } else if (!is.na(within_var_test$p.value)) {
    within_var_interpretation <- "⚠️ Within-batch variances differ"
  } else {
    within_var_interpretation <- "⚠️ Insufficient data for within-batch comparison"
  }
  
  ks_different <- !is.na(perm_ks_result$ks_p) && perm_ks_result$ks_p < 0.05
  
  if (!center_different & !variance_different & !ks_different) {
    overall <- "✅ COMPARABLE - No significant differences"
  } else if (!center_different & !variance_different & ks_different) {
    overall <- "⚠️ REVIEW - Center & variance comparable but distributions differ"
  } else if (!center_different & variance_different & !ks_different) {
    overall <- "⚠️ REVIEW - Same center but different variance"
  } else if (!center_different & variance_different & ks_different) {
    overall <- "⚠️ REVIEW - Same center but variance & distribution differ"
  } else if (center_different & !variance_different & !ks_different) {
    overall <- "⚠️ REVIEW - Different center but same variance"
  } else {
    overall <- "❌ DIFFERENT - Multiple significant differences detected"
  }
  
  # ==========================================================================
  # J. RETURN RESULTS
  # ==========================================================================
  
  tibble(
    Condition = cond,
    Packaging = pack,
    
    n_batches_LTSS = n_ltss_batches,
    n_batches_PPQ  = n_ppq_batches,
    n_obs_LTSS     = n_ltss_obs,
    n_obs_PPQ      = n_ppq_obs,
    
    median_LTSS       = round(median_ltss,    2),
    median_PPQ        = round(median_ppq,     2),
    median_difference = round(observed_diff,  2),
    mean_LTSS         = round(mean_ltss,      2),
    mean_PPQ          = round(mean_ppq,       2),
    
    min_LTSS_raw = round(min_ltss, 2),
    max_LTSS_raw = round(max_ltss, 2),
    min_PPQ_raw  = round(min_ppq,  2),
    max_PPQ_raw  = round(max_ppq,  2),
    
    MAD_LTSS = round(mad_ltss,  2),
    MAD_PPQ  = round(mad_ppq,   2),
    IQR_LTSS = round(iqr_ltss,  2),
    IQR_PPQ  = round(iqr_ppq,   2),
    
    overall_variance_LTSS         = round(overall_var_ltss, 2),
    overall_variance_PPQ          = round(overall_var_ppq,  2),
    overall_var_ratio_LTSS_vs_PPQ = if (!is.na(overall_var_ratio)) round(overall_var_ratio, 2) else NA,
    boot_ci_lower                 = if (!is.na(boot_ci_lower)) round(boot_ci_lower, 3) else NA,
    boot_ci_upper                 = if (!is.na(boot_ci_upper)) round(boot_ci_upper, 3) else NA,
    
    avg_within_batch_var_LTSS = round(avg_within_var_ltss, 2),
    avg_within_batch_var_PPQ  = round(avg_within_var_ppq,  2),
    within_batch_var_ratio    = if (!is.na(within_var_ratio)) round(within_var_ratio, 2) else NA,
    
    mann_whitney_p = round(mw_test$p.value, 4),
    permutation_p  = round(perm_p,          4),
    
    fligner_killeen_p       = if (!is.na(fk_test$p.value))         round(fk_test$p.value,         4) else NA,
    levene_p                = if (!is.na(levene_p))                 round(levene_p,                4) else NA,
    within_batch_var_test_p = if (!is.na(within_var_test$p.value)) round(within_var_test$p.value, 4) else NA,
    
    boot_subsample_var_p = if (!is.na(boot_var_p)) round(boot_var_p, 4) else NA,
    boot_method          = boot_method,
    
    weibull_p_min_ppq = if (!is.na(weibull_p_min_ppq)) round(weibull_p_min_ppq, 6) else NA,
    
    # Primary KS — cluster permutation (batch-aware)
    ks_statistic      = if (!is.na(perm_ks_result$ks_statistic)) perm_ks_result$ks_statistic else NA,
    ks_p              = if (!is.na(perm_ks_result$ks_p))         perm_ks_result$ks_p         else NA,
    ks_method         = perm_ks_result$method,
    
    # Supplementary KS — residuals-based (within-batch shape/spread only)
    ks_resid_statistic = if (!is.na(perm_ks_resid_result$ks_statistic)) perm_ks_resid_result$ks_statistic else NA,
    ks_resid_p         = if (!is.na(perm_ks_resid_result$ks_p))         perm_ks_resid_result$ks_p         else NA,
    
    ks_interpretation = ks_interpretation,
    
    batch_overlap_pct = round(overlap_pct, 1),
    
    LTSS_Q80_pct = round(ltss_q80, 1),
    PPQ_Q80_pct  = round(ppq_q80,  1),
    
    center_interpretation     = center_interpretation,
    variance_interpretation   = variance_interpretation,
    within_var_interpretation = within_var_interpretation,
    overall                   = overall
  )
}

# ----------------------------------------------------------------------------
# 6. RUN ANALYSIS
# ----------------------------------------------------------------------------

combinations <- batch_summaries %>%
  distinct(Condition, Packaging)

results <- combinations %>%
  pmap_dfr(~ analyze_comparison(batch_summaries, df_filtered, ..1, ..2))

results <- results %>%
  left_join(timepoint_labels, by = c("Condition", "Packaging"))

# Benjamini-Hochberg multiple testing correction
results <- results %>%
  mutate(
    fk_p_adjusted     = p.adjust(fligner_killeen_p, method = "BH"),
    levene_p_adjusted = p.adjust(levene_p,          method = "BH"),
    ks_p_adjusted     = p.adjust(ks_p,              method = "BH"),
    ks_resid_p_adjusted = p.adjust(ks_resid_p,      method = "BH")
  )

# ----------------------------------------------------------------------------
# 7. DISPLAY RESULTS
# ----------------------------------------------------------------------------

cat("\n\n")
cat("============================================================\n")
cat("  LTSS vs PPQ COMPARISON (Batch-Level, Non-Parametric)\n")
cat("============================================================\n\n")

cat("=== CENTER COMPARISON (Using Batch Medians) ===\n\n")
results %>%
  dplyr::select(Condition, Packaging, n_batches_LTSS, n_batches_PPQ,
                median_LTSS, median_PPQ, median_difference,
                min_LTSS_raw, max_LTSS_raw, min_PPQ_raw, max_PPQ_raw,
                mann_whitney_p, permutation_p, center_interpretation) %>%
  print()

cat("\n\n=== VARIANCE COMPARISON (Using Raw Data) ===\n\n")
results %>%
  dplyr::select(Condition, Packaging,
                overall_variance_LTSS, overall_variance_PPQ,
                overall_var_ratio_LTSS_vs_PPQ,
                boot_ci_lower, boot_ci_upper,
                avg_within_batch_var_LTSS, avg_within_batch_var_PPQ,
                within_batch_var_ratio,
                fligner_killeen_p, fk_p_adjusted,
                levene_p, levene_p_adjusted,
                within_batch_var_test_p,
                variance_interpretation, within_var_interpretation) %>%
  print()

cat("\n\n=== BOOTSTRAP SUBSAMPLING & WEIBULL PLAUSIBILITY ===\n\n")
results %>%
  dplyr::select(Condition, Packaging,
                n_batches_LTSS, n_batches_PPQ,
                overall_var_ratio_LTSS_vs_PPQ,
                boot_ci_lower, boot_ci_upper,
                boot_subsample_var_p,
                boot_method,
                min_PPQ_raw,
                weibull_p_min_ppq) %>%
  mutate(
    boot_ci     = paste0("(", boot_ci_lower, ", ", boot_ci_upper, ")"),
    weibull_pct = paste0(round(weibull_p_min_ppq * 100, 4), "%")
  ) %>%
  dplyr::select(Condition, Packaging, overall_var_ratio_LTSS_vs_PPQ,
                boot_ci, boot_subsample_var_p, boot_method,
                min_PPQ_raw, weibull_pct) %>%
  print()

cat("\n\n=== DISTRIBUTIONAL COMPARISON (Cluster Permutation KS Test) ===\n\n")
results %>%
  dplyr::select(Condition, Packaging,
                ks_statistic, ks_p, ks_p_adjusted,
                ks_resid_statistic, ks_resid_p, ks_resid_p_adjusted,
                ks_method,
                ks_interpretation) %>%
  print()

cat("\n\n=== OVERALL SUMMARY ===\n\n")
results %>%
  dplyr::select(Condition, Packaging,
                center_interpretation, variance_interpretation,
                ks_interpretation, overall) %>%
  print(Inf)

results %>% print(Inf)
write_csv(results, "LTSS_vs_PPQ_simple_comparison.csv")

# ----------------------------------------------------------------------------
# 8. VISUALIZATIONS
# ----------------------------------------------------------------------------

# Plot: Variance Ratio (LTSS/PPQ)
variance_ratio_data <- results %>%
  dplyr::select(Condition, Packaging,
                overall_var_ratio_LTSS_vs_PPQ, within_batch_var_ratio) %>%
  pivot_longer(cols      = -c(Condition, Packaging),
               names_to  = "Ratio_Type",
               values_to = "Ratio") %>%
  mutate(Ratio_Type = factor(Ratio_Type,
                             levels = c("overall_var_ratio_LTSS_vs_PPQ",
                                        "within_batch_var_ratio"),
                             labels = c("Overall Variance", "Within-Batch Variance")))

p_variance <- ggplot(variance_ratio_data,
                     aes(x = Ratio,
                         y = reorder(paste(Condition, Packaging, sep = "/"), Ratio))) +
  geom_vline(xintercept = 1,            linetype = "solid",  color = "black",     linewidth = 1) +
  geom_vline(xintercept = c(0.5, 2.0),  linetype = "dashed", color = "darkgreen", linewidth = 0.8) +
  geom_point(aes(color = Ratio_Type), size = 4) +
  scale_color_manual(values = c("Overall Variance"      = "#e74c3c",
                                "Within-Batch Variance" = "#3498db")) +
  labs(
    title    = "Variance Comparison: LTSS vs PPQ Ratio",
    subtitle = "Green lines = 0.5-2.0 acceptable range | Ratio = 1.0 = equal variance",
    x        = "Variance Ratio (LTSS / PPQ)",
    y        = "Condition / Packaging",
    color    = "Variance Type"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave("variance_comparison.png", p_variance, width = 12, height = 8, dpi = 300)

# Plot: Bootstrap CI for variance ratio
p_boot_ci <- results %>%
  filter(!is.na(boot_ci_lower)) %>%
  ggplot(aes(y = reorder(paste(Condition, Packaging, sep = "/"),
                         overall_var_ratio_LTSS_vs_PPQ))) +
  geom_vline(xintercept = 1,            linetype = "solid",  color = "black",     linewidth = 1) +
  geom_vline(xintercept = c(0.5, 2.0),  linetype = "dashed", color = "darkgreen", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = boot_ci_lower, xmax = boot_ci_upper),
                 height = 0.3, colour = "#3498db", linewidth = 1) +
  geom_point(aes(x = overall_var_ratio_LTSS_vs_PPQ), size = 4, colour = "#e74c3c") +
  labs(
    title    = "Bootstrap 95% CI for Variance Ratio (LTSS / PPQ)",
    subtitle = "Red point = observed ratio | Blue bar = 95% bootstrap CI\nGreen lines = 0.5-2.0 acceptable range | Black line = ratio of 1.0",
    x        = "Variance Ratio (LTSS / PPQ)",
    y        = "Condition / Packaging"
  ) +
  theme_bw() +
  theme(plot.title = element_text(face = "bold"))

ggsave("variance_bootstrap_ci.png", p_boot_ci, width = 12, height = 8, dpi = 300)

# Plot: Overall Summary Heatmap
p_overall <- ggplot(results,
                    aes(x = paste(Condition, Packaging, sep = "/"),
                        y = 1, fill = overall)) +
  geom_tile(color = "white", linewidth = 2) +
  scale_fill_manual(values = c(
    "✅ COMPARABLE - No significant differences"                         = "#2ecc71",
    "⚠️ REVIEW - Center & variance comparable but distributions differ"  = "#f39c12",
    "⚠️ REVIEW - Same center but different variance"                     = "#f39c12",
    "⚠️ REVIEW - Same center but variance & distribution differ"         = "#f39c12",
    "⚠️ REVIEW - Different center but same variance"                     = "#f39c12",
    "❌ DIFFERENT - Multiple significant differences detected"            = "#e74c3c"
  )) +
  coord_flip() +
  labs(
    title = "Overall Comparison: LTSS vs PPQ",
    x     = "Condition / Packaging",
    y     = "",
    fill  = "Overall Assessment"
  ) +
  theme_minimal() +
  theme(
    axis.text.x     = element_blank(),
    axis.ticks.x    = element_blank(),
    legend.position = "bottom"
  )
p_overall
ggsave("overall_summary.png", p_overall, width = 10, height = 8, dpi = 300)

# Plot: USP 711 Compliance
compliance_long <- results %>%
  dplyr::select(Condition, Packaging, LTSS_Q80_pct, PPQ_Q80_pct) %>%
  pivot_longer(cols      = c(LTSS_Q80_pct, PPQ_Q80_pct),
               names_to  = "Group",
               values_to = "Compliance_pct") %>%
  mutate(Group = str_remove(Group, "_Q80_pct"))

p_compliance <- ggplot(compliance_long,
                       aes(x = paste(Condition, Packaging, sep = "/"),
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
    x     = "Condition / Packaging",
    y     = "% Batches ≥80%",
    fill  = "Group"
  ) +
  theme_bw()

ggsave("usp711_compliance.png", p_compliance, width = 10, height = 8, dpi = 300)

# ----------------------------------------------------------------------------
# VIOLIN PLOTS: Prepare shared data
# ----------------------------------------------------------------------------

violin_data <- df_filtered %>%
  mutate(
    Group     = factor(Group,     levels = c("LTSS", "PPQ")),
    Condition = factor(Condition, levels = c("25C60RH", "30C75RH", "40C75RH"))
  )

violin_summary <- violin_data %>%
  group_by(Condition, Packaging, Group) %>%
  summarise(
    median_val = median(Result, na.rm = TRUE),
    mean_val   = mean(Result,   na.rm = TRUE),
    n_obs      = n(),
    n_batches  = n_distinct(Batch),
    .groups    = "drop"
  ) %>%
  left_join(timepoint_labels, by = c("Condition", "Packaging"))

# pvalue_labels now references cluster KS p-value
pvalue_labels <- results %>%
  mutate(
    mw_label       = paste0("Mann-Whitney p = ",        format(mann_whitney_p,    digits = 3)),
    fk_label       = paste0("Fligner-Killeen p = ",     format(fligner_killeen_p, digits = 3)),
    ks_label       = paste0("Cluster KS p = ",          format(ks_p,              digits = 3)),
    ks_resid_label = paste0("Residuals KS p = ",        format(ks_resid_p,        digits = 3)),
    combined_label = paste0(mw_label, "\n", fk_label, "\n", ks_label, "\n", ks_resid_label)
  ) %>%
  dplyr::select(Condition, Packaging, combined_label, mann_whitney_p,
                fligner_killeen_p, ks_p, ks_resid_p,
                boot_subsample_var_p, timepoint_label)

# ----------------------------------------------------------------------------
# PLOT: BLISTERS ONLY
# ----------------------------------------------------------------------------

violin_data_blister    <- violin_data    %>% filter(Packaging == "Blister")
violin_summary_blister <- violin_summary %>% filter(Packaging == "Blister")
pvalue_labels_blister  <- pvalue_labels  %>% filter(Packaging == "Blister")

blister_subtitle <- pvalue_labels_blister %>%
  distinct(Condition, timepoint_label) %>%
  mutate(label = paste0(Condition, ": ", timepoint_label)) %>%
  pull(label) %>%
  paste(collapse = " | ")

p_blister <- ggplot(violin_data_blister, aes(x = Group, y = Result, fill = Group)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.3, size = 2) +
  geom_segment(data = violin_summary_blister %>% filter(Group == "LTSS"),
               aes(x = 0.7, xend = 1.3, y = median_val, yend = median_val),
               color = "#2C5AA0", linewidth = 1.2) +
  geom_segment(data = violin_summary_blister %>% filter(Group == "PPQ"),
               aes(x = 1.7, xend = 2.3, y = median_val, yend = median_val),
               color = "#D35400", linewidth = 1.2) +
  geom_text(data = violin_summary_blister,
            aes(x = Group, y = Inf,
                label = paste0("N=", n_obs, " (", n_batches, " batches)")),
            vjust = 1.5, size = 3.5, fontface = "bold") +
  geom_hline(yintercept = 80, linetype = "dashed", color = "red", linewidth = 0.8) +
  scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  facet_grid(. ~ Condition, scales = "free_y") +
  labs(
    title    = "Distribution Comparison: LTSS vs PPQ - BLISTERS ONLY",
    subtitle = paste0("Thick lines = median | Red dashed = 80% threshold\n",
                      blister_subtitle),
    x = "Group", y = "Dissolution Result (%)", fill = "Group"
  ) +
  theme_bw() +
  theme(
    legend.position  = "bottom",
    strip.text       = element_text(face = "bold", size = 11),
    strip.background = element_rect(fill = "lightblue"),
    panel.grid.minor = element_blank(),
    panel.spacing    = unit(1, "lines"),
    plot.margin      = margin(10, 10, 40, 10)
  )
p_blister
ggsave("violin_plot_BLISTERS.png", p_blister, width = 12, height = 7, dpi = 300)

# ----------------------------------------------------------------------------
# PLOT: BOTTLES ONLY
# ----------------------------------------------------------------------------

violin_data_bottles    <- violin_data    %>% filter(Packaging == "Bottle")
violin_summary_bottles <- violin_summary %>% filter(Packaging == "Bottle")
pvalue_labels_bottles  <- pvalue_labels  %>% filter(Packaging == "Bottle")

bottles_subtitle <- pvalue_labels_bottles %>%
  distinct(Condition, timepoint_label) %>%
  mutate(label = paste0(Condition, ": ", timepoint_label)) %>%
  pull(label) %>%
  paste(collapse = " | ")

p_bottles <- ggplot(violin_data_bottles, aes(x = Group, y = Result, fill = Group)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(width = 0.1, alpha = 0.3, size = 2) +
  geom_segment(data = violin_summary_bottles %>% filter(Group == "LTSS"),
               aes(x = 0.7, xend = 1.3, y = median_val, yend = median_val),
               color = "#2C5AA0", linewidth = 1.2) +
  geom_segment(data = violin_summary_bottles %>% filter(Group == "PPQ"),
               aes(x = 1.7, xend = 2.3, y = median_val, yend = median_val),
               color = "#D35400", linewidth = 1.2) +
  geom_text(data = violin_summary_bottles,
            aes(x = Group, y = Inf,
                label = paste0("N=", n_obs, " (", n_batches, " batches)")),
            vjust = 1.5, size = 3.5, fontface = "bold") +
  geom_hline(yintercept = 80, linetype = "dashed", color = "red", linewidth = 0.8) +
  scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  facet_grid(. ~ Condition, scales = "free_y") +
  labs(
    title    = "Distribution Comparison: LTSS vs PPQ - BOTTLES ONLY",
    subtitle = paste0("Thick lines = median | Red dashed = 80% threshold\n",
                      bottles_subtitle),
    x = "Group", y = "Dissolution Result (%)", fill = "Group"
  ) +
  theme_bw() +
  theme(
    legend.position  = "bottom",
    strip.text       = element_text(face = "bold", size = 11),
    strip.background = element_rect(fill = "lightgreen"),
    panel.grid.minor = element_blank(),
    panel.spacing    = unit(1, "lines"),
    plot.margin      = margin(10, 10, 40, 10)
  )

ggsave("violin_plot_BOTTLES.png", p_bottles, width = 12, height = 7, dpi = 300)

p_blister
p_bottles

# ----------------------------------------------------------------------------
# PLOT: EMPIRICAL CDFs - BLISTERS
# ----------------------------------------------------------------------------

cdf_data <- df_filtered %>%
  mutate(Group = factor(Group, levels = c("LTSS", "PPQ")))

# CDF annotation now shows both cluster KS and residuals KS p-values
cdf_labels <- results %>%
  mutate(ks_label = paste0(
    "Cluster KS p = ",   ks_p, "\n",
    "Residuals KS p = ", ks_resid_p
  )) %>%
  dplyr::select(Condition, Packaging, ks_label)

p_cdf_blister <- cdf_data %>%
  filter(Packaging == "Blister") %>%
  left_join(cdf_labels, by = c("Condition", "Packaging")) %>%
  ggplot(aes(x = Result, colour = Group)) +
  stat_ecdf(linewidth = 1, pad = FALSE) +
  geom_text(
    data = cdf_labels %>% filter(Packaging == "Blister"),
    aes(label = ks_label, x = -Inf, y = Inf),
    hjust = -0.1, vjust = 1.5, size = 3.5,
    fontface = "bold", colour = "darkblue", inherit.aes = FALSE
  ) +
  geom_vline(xintercept = 80, linetype = "dashed",
             colour = "red", linewidth = 0.8) +
  scale_colour_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  facet_wrap(~ Condition) +
  labs(
    title    = "Empirical CDFs: LTSS vs PPQ - BLISTERS",
    subtitle = paste0("Closer curves = more similar distributions | Red line = 80% threshold\n",
                      "KS statistic = maximum vertical distance between curves\n",
                      "Cluster KS = batch-aware primary test | Residuals KS = within-batch shape only"),
    x      = "Dissolution Result (%)",
    y      = "Cumulative Proportion",
    colour = "Group"
  ) +
  theme_bw() +
  theme(
    strip.text       = element_text(face = "bold"),
    strip.background = element_rect(fill = "lightblue"),
    legend.position  = "bottom"
  )

ggsave("ecdf_blister.png", p_cdf_blister, width = 12, height = 6, dpi = 300)

# ----------------------------------------------------------------------------
# PLOT: EMPIRICAL CDFs - BOTTLES
# ----------------------------------------------------------------------------

p_cdf_bottles <- cdf_data %>%
  filter(Packaging == "Bottle") %>%
  left_join(cdf_labels, by = c("Condition", "Packaging")) %>%
  ggplot(aes(x = Result, colour = Group)) +
  stat_ecdf(linewidth = 1, pad = FALSE) +
  geom_text(
    data = cdf_labels %>% filter(Packaging == "Bottle"),
    aes(label = ks_label, x = -Inf, y = Inf),
    hjust = -0.1, vjust = 1.5, size = 3.5,
    fontface = "bold", colour = "darkblue", inherit.aes = FALSE
  ) +
  geom_vline(xintercept = 80, linetype = "dashed",
             colour = "red", linewidth = 0.8) +
  scale_colour_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
  facet_wrap(~ Condition) +
  labs(
    title    = "Empirical CDFs: LTSS vs PPQ - BOTTLES",
    subtitle = paste0("Closer curves = more similar distributions | Red line = 80% threshold\n",
                      "KS statistic = maximum vertical distance between curves\n",
                      "Cluster KS = batch-aware primary test | Residuals KS = within-batch shape only"),
    x      = "Dissolution Result (%)",
    y      = "Cumulative Proportion",
    colour = "Group"
  ) +
  theme_bw() +
  theme(
    strip.text       = element_text(face = "bold"),
    strip.background = element_rect(fill = "lightgreen"),
    legend.position  = "bottom"
  )

ggsave("ecdf_bottles.png", p_cdf_bottles, width = 12, height = 6, dpi = 300)

p_cdf_blister
p_cdf_bottles

# ----------------------------------------------------------------------------
# INDIVIDUAL VIOLIN PLOTS
# ----------------------------------------------------------------------------

combinations_list <- violin_data %>%
  distinct(Condition, Packaging) %>%
  arrange(Condition, Packaging)

for (i in 1:nrow(combinations_list)) {
  
  cond <- as.character(combinations_list$Condition[i])
  pack <- as.character(combinations_list$Packaging[i])
  
  combo_data    <- violin_data    %>% filter(Condition == cond, Packaging == pack)
  combo_summary <- violin_summary %>% filter(Condition == cond, Packaging == pack)
  combo_pvalues <- pvalue_labels  %>% filter(Condition == cond, Packaging == pack)
  
  combo_label    <- paste(cond, pack, sep = " / ")
  timepoint_note <- combo_pvalues$timepoint_label
  
  p_individual <- ggplot(combo_data, aes(x = Group, y = Result, fill = Group)) +
    geom_violin(alpha = 0.6, trim = FALSE, linewidth = 1) +
    geom_boxplot(width = 0.3, alpha = 0.8, outlier.shape = NA) +
    geom_jitter(width = 0.15, alpha = 0.5, size = 2) +
    geom_segment(data = combo_summary %>% filter(Group == "LTSS"),
                 aes(x = 0.65, xend = 1.35, y = median_val, yend = median_val),
                 color = "#2C5AA0", linewidth = 1.5) +
    geom_segment(data = combo_summary %>% filter(Group == "PPQ"),
                 aes(x = 1.65, xend = 2.35, y = median_val, yend = median_val),
                 color = "#D35400", linewidth = 1.5) +
    geom_text(data = combo_summary,
              aes(x = Group, y = median_val,
                  label = paste0("Median: ", round(median_val, 1), "%")),
              vjust = -1, size = 4, fontface = "bold", color = "black") +
    geom_text(data = combo_summary,
              aes(x = Group, y = Inf,
                  label = paste0("N = ", n_obs, " (", n_batches, " batches)")),
              vjust = 2, size = 4.5, fontface = "bold") +
    annotate("text", x = 1.5, y = Inf,
             label    = combo_pvalues$combined_label,
             vjust    = 5, size = 3.5,
             fontface = "bold", color = "darkblue") +
    geom_hline(yintercept = 80, linetype = "dashed",
               color = "red", linewidth = 1) +
    scale_fill_manual(values = c("LTSS" = "#3498db", "PPQ" = "#e67e22")) +
    labs(
      title    = paste("LTSS vs PPQ:", combo_label),
      subtitle = paste0("Thick lines = median | Points = raw data | ",
                        "Red line = 80% threshold | ", timepoint_note),
      x    = "Group",
      y    = "Dissolution Result (%)",
      fill = "Group"
    ) +
    theme_bw() +
    theme(
      legend.position = "right",
      plot.title      = element_text(face = "bold", size = 14),
      axis.title      = element_text(size = 12)
    )
  
  ggsave(paste0("violin_", cond, "_", pack, ".png"),
         p_individual, width = 8, height = 6, dpi = 300)
}

# ----------------------------------------------------------------------------
# 9. FINAL SUMMARY
# ----------------------------------------------------------------------------

cat("\n\n============================================================\n")
cat("  SUMMARY\n")
cat("============================================================\n\n")

cat("✅ COMPARABLE:\n")
results %>%
  filter(str_detect(overall, "COMPARABLE")) %>%
  dplyr::select(Condition, Packaging, overall) %>%
  print()

cat("\n\n⚠️ REVIEW:\n")
results %>%
  filter(str_detect(overall, "REVIEW")) %>%
  dplyr::select(Condition, Packaging, overall) %>%
  print()

cat("\n\n❌ DIFFERENT:\n")
results %>%
  filter(str_detect(overall, "DIFFERENT") & !str_detect(overall, "No")) %>%
  dplyr::select(Condition, Packaging, overall) %>%
  print()

cat("\n\nKey Points:\n")
cat("- Center comparison uses batch medians (Mann-Whitney + permutation test)\n")
cat("- Variance comparison uses RAW DATA (Fligner-Killeen & Levene — both must agree)\n")
cat("- Variance p-values corrected for multiple testing (Benjamini-Hochberg)\n")
cat("- Bootstrap 95% CI reported for overall variance ratio (LTSS/PPQ)\n")
cat("- Bootstrap subsampling p-value accounts for unequal batch sample sizes\n")
cat("- Weibull plausibility: P(X <= min PPQ) fitted to LTSS distribution\n")
cat("- PRIMARY KS: Cluster permutation — whole batches permuted, preserving\n")
cat("    within-batch correlation; KS statistic computed on all raw observations\n")
cat("- SUPPLEMENTARY KS: Residuals-based — batch location removed before testing;\n")
cat("    isolates within-batch spread and shape differences\n")
cat("- KS statistic = maximum distance between empirical CDFs\n")
cat("- KS p-values corrected for multiple testing (Benjamini-Hochberg)\n")
cat("- Unique batch permutations = C(n_LTSS + n_PPQ, n_LTSS); min p-value bounded\n")
cat("- Timepoints dynamically selected as common PPQ ∩ LTSS per Condition-Packaging\n")
cat("- Excluded conditions: Initial, 5C\n\n")

cat("\nFiles generated:\n")
cat("  - LTSS_vs_PPQ_simple_comparison.csv\n")
cat("  - variance_comparison.png\n")
cat("  - variance_bootstrap_ci.png\n")
cat("  - overall_summary.png\n")
cat("  - usp711_compliance.png\n")
cat("  - violin_plot_BLISTERS.png\n")
cat("  - violin_plot_BOTTLES.png\n")
cat("  - ecdf_blister.png\n")
cat("  - ecdf_bottles.png\n")
cat("  - violin_[Condition]_[Packaging].png (individual plots)\n\n")

cat("============================================================\n")
cat("  ANALYSIS COMPLETE\n")
cat("============================================================\n")




