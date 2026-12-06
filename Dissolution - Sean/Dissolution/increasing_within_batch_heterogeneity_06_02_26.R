library(dplyr)
library(ggplot2)
library(lme4)
library(car)

# ============================================
# ANALYSIS: WITHIN-BATCH VARIANCE OVER TIME
# ============================================

data_40C <- data %>% filter(Condition == "40C75RH" & Packaging == "Blister")

# Step 1: Calculate within-batch variance for each batch at each timepoint
within_batch_stats <- data_40C %>%
  group_by(Time, Batch) %>%
  summarise(
    within_var = var(Dissolution, na.rm = TRUE),
    within_sd = sd(Dissolution, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 3)  # Need minimum 3 units per batch

print(within_batch_stats)


# Calculate average within-batch variance at each timepoint
avg_within_var <- within_batch_stats %>%
  group_by(Time) %>%
  summarise(
    avg_within_var = mean(within_var),
    avg_within_sd = mean(within_sd),
    median_within_var = median(within_var),
    n_batches = n(),
    .groups = "drop"
  )

print(avg_within_var)

# Test trend
trend_avg_within <- lm(log(avg_within_var) ~ Time, data = avg_within_var)
summary(trend_avg_within)

# Extract results
slope_avg <- coef(trend_avg_within)[2]
p_avg <- summary(trend_avg_within)$coefficients[2, 4]
conf_int_avg <- confint(trend_avg_within, "Time", level = 0.95)

cat(sprintf("\n========================================\n"))
cat(sprintf("AVERAGE WITHIN-BATCH VARIANCE TREND\n"))
cat(sprintf("========================================\n"))
cat(sprintf("Slope (log scale): %.4f\n", slope_avg))
cat(sprintf("95%% CI: [%.4f, %.4f]\n", conf_int_avg[1], conf_int_avg[2]))
cat(sprintf("p-value: %.4f\n", p_avg))
cat(sprintf("\n"))

if (p_avg < 0.05 & conf_int_avg[1] > 0) {
  pct_increase_avg <- (exp(slope_avg) - 1) * 100
  cat(sprintf("✓ CONCLUSION: Within-batch variance INCREASES significantly\n"))
  cat(sprintf("  Units within batches become ~%.1f%% more variable per month\n", 
              pct_increase_avg))
} else {
  cat(sprintf("✗ CONCLUSION: Within-batch variance does NOT increase significantly\n"))
  cat(sprintf("  Units within batches maintain similar variability over time\n"))
}
cat(sprintf("========================================\n\n"))



# Calculate heterogeneity of within-batch variances at each timepoint
heterogeneity <- within_batch_stats %>%
  group_by(Time) %>%
  summarise(
    var_of_within_vars = var(within_var),        # Variance of the variances
    sd_of_within_sds = sd(within_sd),            # SD of the SDs
    cv_of_within_sds = sd(within_sd) / mean(within_sd) * 100,  # Coefficient of variation
    range_within_sd = max(within_sd) - min(within_sd),
    n_batches = n(),
    .groups = "drop"
  )

print(heterogeneity)

# Test trend in heterogeneity
trend_heterogeneity <- lm(log(var_of_within_vars + 0.001) ~ Time, 
                          data = heterogeneity)
summary(trend_heterogeneity)

# Extract results
slope_hetero <- coef(trend_heterogeneity)[2]
p_hetero <- summary(trend_heterogeneity)$coefficients[2, 4]
conf_int_hetero <- confint(trend_heterogeneity, "Time", level = 0.95)

cat(sprintf("========================================\n"))
cat(sprintf("HETEROGENEITY OF WITHIN-BATCH VARIANCES\n"))
cat(sprintf("========================================\n"))
cat(sprintf("Slope (log scale): %.4f\n", slope_hetero))
cat(sprintf("95%% CI: [%.4f, %.4f]\n", conf_int_hetero[1], conf_int_hetero[2]))
cat(sprintf("p-value: %.4f\n", p_hetero))
cat(sprintf("\n"))

if (p_hetero < 0.05 & conf_int_hetero[1] > 0) {
  cat(sprintf("✓ CONCLUSION: Batches become MORE HETEROGENEOUS\n"))
  cat(sprintf("  Some batches maintain tight control, others become erratic\n"))
} else {
  cat(sprintf("✗ CONCLUSION: Batches do NOT become more heterogeneous\n"))
  cat(sprintf("  All batches change similarly in variability\n"))
}
cat(sprintf("========================================\n\n"))


# Plot 1: Average within-batch variance trend
ggplot(avg_within_var, aes(x = Time, y = avg_within_var)) +
  geom_point(size = 4, color = "darkblue") +
  geom_smooth(method = "lm", se = TRUE, color = "blue", fill = "lightblue") +
  labs(x = "Time (Months)",
       y = "Average Within-Batch Variance",
       title = "Average Within-Batch Variance Over Time (40°C/75% RH)",
       subtitle = sprintf("p = %.4f", p_avg)) +
  theme_bw(base_family = "Segoe UI", base_size = 11) +
  theme(text = element_text(face = "plain"),
        panel.grid.minor = element_blank(),
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

ggsave("avg_within_batch_variance_40C.png", width = 8, height = 6, dpi = 300)


# Plot 2: Within-batch SD for each batch
ggplot(within_batch_stats, aes(x = Time, y = within_sd, 
                               color = Batch, group = Batch)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  labs(x = "Time (Months)",
       y = "Within-Batch Standard Deviation",
       color = "Batch",
       title = "Within-Batch Variability by Batch (40°C/75% RH)",
       subtitle = "Are some batches becoming more erratic than others?") +
  theme_minimal(base_family = "Segoe UI", base_size = 11) +
  theme(text = element_text(face = "plain"),
        panel.grid.minor = element_blank(),
        legend.position = "right")

ggsave("within_batch_sd_by_batch_40C.png", width = 10, height = 6, dpi = 300)



# Plot 3: SD of within-batch SDs (measure of heterogeneity)
ggplot(heterogeneity, aes(x = Time, y = sd_of_within_sds)) +
  geom_point(size = 4, color = "darkred") +
  geom_smooth(method = "lm", se = TRUE, color = "red", fill = "pink") +
  labs(x = "Time (Months)",
       y = "SD of Within-Batch SDs",
       title = "Heterogeneity of Within-Batch Variances (40°C/75% RH)",
       subtitle = sprintf("Higher = more different | p = %.4f", p_hetero)) +
  theme_minimal(base_family = "Segoe UI", base_size = 11) +
  theme(text = element_text(face = "plain"),
        panel.grid.minor = element_blank(),
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

ggsave("heterogeneity_within_batch_40C.png", width = 8, height = 6, dpi = 300)



library(tidyr)

# Combine both metrics for comparison
combined_metrics <- avg_within_var %>%
  select(Time, avg_within_var) %>%
  mutate(Metric = "Average Within-Batch Variance") %>%
  rename(Value = avg_within_var) %>%
  bind_rows(
    heterogeneity %>%
      select(Time, var_of_within_vars) %>%
      mutate(Metric = "Heterogeneity (Variance of Variances)") %>%
      rename(Value = var_of_within_vars)
  ) %>%
  group_by(Metric) %>%
  mutate(Value_scaled = scale(Value)[,1])  # Standardize for comparison

# Plot both trends
ggplot(combined_metrics, aes(x = Time, y = Value_scaled, color = Metric)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Time (Months)",
       y = "Standardized Value",
       color = "",
       title = "Within-Batch Variance Changes (40°C/75% RH)",
       subtitle = "Average level vs. Heterogeneity across batches") +
  theme_minimal(base_family = "Segoe UI", base_size = 11) +
  theme(text = element_text(face = "plain"),
        panel.grid.minor = element_blank(),
        legend.position = "top")





