library(readxl)
library(dplyr)
library(fitdistrplus)
library(MASS)
library(nortest)
library(ggplot2)


data = read_excel("/mnt/PPQ_and_LTSS_Combined_05_02_26.xlsx")

# Composite grouping key
df_raw <- df_raw %>%
  mutate(PackCond = paste(Packaging, Condition, sep = " / "))

df_raw_3 = df_raw[df_raw$Time <3,]

packcond_groups <- unique(df_raw_3$PackCond)
groups <- unique(df_raw_3$Group)

summary_all <- list()


for (pc in packcond_groups) {
  qq_plot_data <- data.frame()
  summary_list <- list()
  
  for (grp in groups) {
    df_sub <- df_raw_3 %>% filter(PackCond == pc, Group == grp)
    if (nrow(df_sub) < 3) next
    
    data <- na.omit(df_sub$Dissolution)
    if (length(data) < 3) next
    
    # Distribution fits (NO gamma)
    fit_norm    <- fitdist(data, "norm")
    fit_ln      <- fitdist(data, "lnorm")
    fit_weibull <- fitdist(data, "weibull")
    fit_t       <- MASS::fitdistr(data, "t")
    
    # AICs
    aic_norm    <- fit_norm$aic
    aic_ln      <- fit_ln$aic
    aic_weibull <- fit_weibull$aic
    m     <- fit_t$estimate["m"]
    s     <- fit_t$estimate["s"]
    df_t  <- fit_t$estimate["df"]
    ll_each <- dt((data - m) / s, df = df_t, log = TRUE) - log(s)
    ll_t <- sum(ll_each)
    aic_t <- 2 * 3 - 2 * ll_t
    
    summary_df <- data.frame(
      Packaging_Condition = pc,
      Group        = grp,
      Distribution = c("Normal", "Lognormal", "Weibull", "t"),
      AIC          = c(aic_norm, aic_ln, aic_weibull, aic_t)
    )
    summary_list[[grp]] <- summary_df
    
    # QQ plot data
    data_sorted <- sort(data)
    n <- length(data_sorted)
    p <- (1:n - 0.5) / n
    
    theo_q_norm    <- qnorm(p, mean = fit_norm$estimate["mean"], sd = fit_norm$estimate["sd"])
    theo_q_lnorm   <- qlnorm(p, meanlog = fit_ln$estimate["meanlog"], sdlog = fit_ln$estimate["sdlog"])
    theo_q_weibull <- qweibull(p, shape = fit_weibull$estimate["shape"], scale = fit_weibull$estimate["scale"])
    theo_q_t       <- fit_t$estimate["m"] + fit_t$estimate["s"] * qt(p, df = fit_t$estimate["df"])
    
    qq_plot_data <- rbind(
      qq_plot_data,
      data.frame(Group = grp, Distribution = "Normal",    x = theo_q_norm,    y = data_sorted),
      data.frame(Group = grp, Distribution = "Lognormal", x = theo_q_lnorm,   y = data_sorted),
      data.frame(Group = grp, Distribution = "Weibull",   x = theo_q_weibull, y = data_sorted),
      data.frame(Group = grp, Distribution = "t",         x = theo_q_t,       y = data_sorted)
    )
  }
  
  if (length(summary_list) > 0) summary_all[[pc]] <- do.call(rbind, summary_list)
  
  # Create and save the QQ plot for this Packaging-Condition combination
  if (nrow(qq_plot_data) > 0) {
    ggp_qq <- ggplot(qq_plot_data, aes(x = x, y = y)) +
      geom_point(alpha = 0.7, size = 2) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
      facet_grid(Group ~ Distribution, scales = "free_x") +  # Fixes y-axis across rows
      labs(
        title = paste0("QQ Plots by Distribution Fit\nPackaging-Condition: ", pc),
        x = "Theoretical Quantiles",
        y = "Observed Quantiles"
      ) +
      theme_bw() +
      theme(
        text = element_text(family = "Segoe UI", size = 12),
        strip.background = element_rect(fill = "grey90"),
        strip.text = element_text(size = 12)
      )
    ggsave(filename = paste0("QQ_Group_Dist_PC_", gsub("/", "-", pc), ".png"),
           plot = ggp_qq, width = 12, height = 6, dpi = 120)
  }
}

#### the emergent Normal 3-Mixture behaviour

library(lme4)
library(ggplot2)
library(dplyr)

data_25c

library(lme4)
library(dplyr)
library(ggplot2)
library(emmeans)

# Calculate batch variance for each combination
batch_variances <- data %>%
  group_by(Time, Condition, Packaging) %>%
  summarise(
    # Fit random effects model
    model = list(tryCatch(
      lmer(Dissolution ~ 1 + (1|Batch), data = cur_data()),
      error = function(e) NULL
    )),
    # Extract variance components
    batch_var = ifelse(!is.null(model[[1]]), 
                       as.numeric(VarCorr(model[[1]])$Batch[1]), 
                       NA_real_),
    within_var = ifelse(!is.null(model[[1]]), 
                        sigma(model[[1]])^2, 
                        NA_real_),
    total_var = batch_var + within_var,
    pct_batch = batch_var / total_var * 100,
    # Sample sizes
    n_batches = n_distinct(Batch),
    n_units = n(),
    .groups = "drop"
  ) %>%
  filter(!is.na(batch_var), n_batches >= 3)  # Need at least 3 batches

# View structure
print(batch_variances)


# Log-transform variance for normality
batch_variances <- batch_variances %>%
  mutate(log_batch_var = log(batch_var + 0.001))  # Add small constant if zeros

# Full factorial ANOVA
variance_model <- lm(
  log_batch_var ~ Time * Condition * Packaging,
  data = batch_variances
)

# Summary
anova_results <- anova(variance_model)
print(anova_results)

# Test packaging effect across all conditions
packaging_test <- batch_variances %>%
  group_by(Packaging) %>%
  summarise(
    mean_var = mean(batch_var, na.rm = TRUE),
    median_var = median(batch_var, na.rm = TRUE),
    sd_var = sd(batch_var, na.rm = TRUE),
    n = n()
  )

print(packaging_test)

# Formal test
t.test(log_batch_var ~ Packaging, data = batch_variances)

# Or use emmeans for adjusted means
emm_packaging <- emmeans::emmeans(variance_model, ~ Packaging)
pairs(emm_packaging, adjust = "tukey")


# Test condition effect
condition_test <- batch_variances %>%
  group_by(Condition) %>%
  summarise(
    mean_var = mean(batch_var, na.rm = TRUE),
    median_var = median(batch_var, na.rm = TRUE),
    sd_var = sd(batch_var, na.rm = TRUE),
    n = n()
  )

print(condition_test)

# Pairwise comparisons
emm_condition <- emmeans::emmeans(variance_model, ~ Condition)
pairs(emm_condition, adjust = "tukey")

library(emmeans)

# Test Packaging:Condition interaction
emm_pack_cond <- emmeans(variance_model, ~ Packaging | Condition)
pairs(emm_pack_cond, adjust = "tukey")

# Contrast: difference of differences
contrast(emmeans(variance_model, ~ Packaging * Condition),
         interaction = c("pairwise", "pairwise"),
         by = NULL)

# Line plot showing variance trajectory
ggplot(batch_variances, aes(x = Time, y = batch_var, 
                            color = Packaging)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  facet_wrap(~Condition, ncol = 3) +
  labs(x = "Time (Months)", 
       y = "Between-Batch Variance",
       color = "Packaging",
       title = "Between-Batch Variance by Condition and Packaging") +
  theme_bw(base_family = "Segoe UI", base_size = 11) +
  theme(legend.position = "bottom",
        text = element_text(face = "plain"),
        panel.grid.minor = element_blank())



# Classic interaction plot
interaction.plot(
  x.factor = batch_variances$Packaging,
  trace.factor = batch_variances$Condition,
  response = batch_variances$batch_var,
  fun = mean,
  type = "b",
  legend = TRUE,
  xlab = "Packaging Time",
  ylab = "Mean Between-Batch Variance",
  col = c("blue", "red", "green"),
  pch = c(16, 17, 18),
  lwd = 2,
  main = "Packaging × Condition Interaction"
)

# Create heatmap
ggplot(batch_variances, aes(x = factor(Time), 
                            y = interaction(Condition, Packaging),
                            fill = batch_var)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "red") +
  labs(x = "Time (Months)", 
       y = "Condition:Packaging",
       fill = "Batch\nVariance",
       title = "Between-Batch Variance Heatmap") +
  theme_minimal(base_family = "Segoe UI", base_size = 11) +
  theme(text = element_text(face = "plain"))


# Create comprehensive summary
variance_summary <- batch_variances %>%
  group_by(Condition, Packaging) %>%
  summarise(
    mean_batch_var = mean(batch_var, na.rm = TRUE),
    sd_batch_var = sd(batch_var, na.rm = TRUE),
    min_batch_var = min(batch_var, na.rm = TRUE),
    max_batch_var = max(batch_var, na.rm = TRUE),
    cv_batch_var = sd_batch_var / mean_batch_var * 100,
    n_timepoints = n(),
    .groups = "drop"
  ) %>%
  arrange(Condition, Packaging)

print(variance_summary)



# Extract and summarize all key tests
test_summary <- data.frame(
  Hypothesis = c(
    "Time (linear trend)",
    "Condition main effect", 
    "Packaging main effect",
    "Time:Condition interaction",
    "Time:Packaging interaction",
    "Condition:Packaging interaction",
    "Three-way interaction"
  ),
  F_statistic = c(
    anova_results$`F value`[1],
    anova_results$`F value`[2],
    anova_results$`F value`[3],
    anova_results$`F value`[4],
    anova_results$`F value`[5],
    anova_results$`F value`[6],
    anova_results$`F value`[7]
  ),
  p_value = c(
    anova_results$`Pr(>F)`[1],
    anova_results$`Pr(>F)`[2],
    anova_results$`Pr(>F)`[3],
    anova_results$`Pr(>F)`[4],
    anova_results$`Pr(>F)`[5],
    anova_results$`Pr(>F)`[6],
    anova_results$`Pr(>F)`[7]
  )
) %>%
  mutate(
    Significant = p_value < 0.05,
    Interpretation = case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01 ~ "**",
      p_value < 0.05 ~ "*",
      TRUE ~ "ns"
    )
  )

print(test_summary)



library(dplyr)
library(ggplot2)
library(car)

# Calculate batch statistics
batch_stats <- data %>%
  filter(Condition == "40C75RH") %>%
  group_by(Time, Batch) %>%
  summarise(
    batch_mean = mean(Dissolution, na.rm = TRUE),
    batch_sd = sd(Dissolution, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 3)

# Test 1: Variance of means
variance_of_means <- batch_stats %>%
  group_by(Time) %>%
  summarise(var_of_means = var(batch_mean), .groups = "drop")

trend_means <- lm(log(var_of_means) ~ Time, data = variance_of_means)

# Test 2: Variance of SDs
variance_of_sds <- batch_stats %>%
  group_by(Time) %>%
  summarise(var_of_sds = var(batch_sd), .groups = "drop")

trend_sds <- lm(log(var_of_sds + 0.001) ~ Time, data = variance_of_sds)

# Results
cat(sprintf("\n========================================\n"))
cat(sprintf("BATCH HETEROGENEITY ANALYSIS: 40C/75RH\n"))
cat(sprintf("========================================\n"))
cat(sprintf("Batch MEANS diverging: p = %.4f %s\n", 
            summary(trend_means)$coefficients[2, 4],
            ifelse(summary(trend_means)$coefficients[2, 4] < 0.05, "✓", "✗")))
cat(sprintf("Batch SDs diverging: p = %.4f %s\n", 
            summary(trend_sds)$coefficients[2, 4],
            ifelse(summary(trend_sds)$coefficients[2, 4] < 0.05, "✓", "✗")))
cat(sprintf("========================================\n"))


