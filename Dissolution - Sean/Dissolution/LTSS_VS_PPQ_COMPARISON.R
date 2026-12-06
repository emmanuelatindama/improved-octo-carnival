# ============================================================================
# USP 711 DISSOLUTION: LTSS vs PPQ COMPARISON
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

df <- read_excel("Final_Data_13_02_26.xlsx")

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
