visualize_resampled_rates_by_stage_discrete <- function(
    general_overall_with_rates, 
    group_key, 
    save_folder = "rates",
    filename_prefix = "Resampled_Rates"
) {
  
  ensure_dir(save_folder)
  
  # Extract rates list for specified group
  if (!group_key %in% names(general_overall_with_rates)) {
    stop(paste("Group key", group_key, "not found in results."))
  }
  
  rates_list <- general_overall_with_rates[[group_key]]
  
  # Parse group info
  parsed <- parse_key(group_key)
  packaging <- parsed$packaging
  condition <- parsed$condition
  strength <- parsed$strength
  
  # Build separate data frames for each stage
  stage1_data <- list()
  stage2_data <- list()
  stage3_data <- list()
  
  for (q_idx in seq_along(rates_list)) {
    q_data <- rates_list[[q_idx]]
    Q_value <- q_data$stats$Q[1]
    
    stage1_data[[q_idx]] <- data.frame(
      Rate = q_data$stage1_rates,
      Q = paste0("Q = ", Q_value),
      stringsAsFactors = FALSE
    )
    
    stage2_data[[q_idx]] <- data.frame(
      Rate = q_data$stage2_rates,
      Q = paste0("Q = ", Q_value),
      stringsAsFactors = FALSE
    )
    
    stage3_data[[q_idx]] <- data.frame(
      Rate = q_data$stage3_rates,
      Q = paste0("Q = ", Q_value),
      stringsAsFactors = FALSE
    )
  }
  
  df_stage1 <- bind_rows(stage1_data)
  df_stage2 <- bind_rows(stage2_data)
  df_stage3 <- bind_rows(stage3_data)
  
  # Set factor levels for proper ordering
  df_stage1$Q <- factor(df_stage1$Q, levels = sort(unique(df_stage1$Q)))
  df_stage2$Q <- factor(df_stage2$Q, levels = sort(unique(df_stage2$Q)))
  df_stage3$Q <- factor(df_stage3$Q, levels = sort(unique(df_stage3$Q)))
  
  # Function to create discrete bar plot for a single stage
  create_stage_plot_discrete <- function(df, stage_name) {
    
    # Calculate frequency table (discrete PMF)
    freq_table <- df %>%
      group_by(Q, Rate) %>%
      summarize(Count = n(), .groups = "drop") %>%
      group_by(Q) %>%
      mutate(
        Probability = Count / sum(Count) * 100,
        Total = sum(Count)
      ) %>%
      ungroup()
    
    # Calculate summary statistics
    summary_stats <- df %>%
      group_by(Q) %>%
      summarize(
        Mean = mean(Rate),
        Median = median(Rate),
        SD = sd(Rate),
        Min = min(Rate),
        Max = max(Rate),
        .groups = "drop"
      )
    
    # Create bar plot
    p <- ggplot(freq_table, aes(x = Rate, y = Probability)) +
      geom_col(fill = "#0072B2", alpha = 0.7, width = 8, color = "white") +
      geom_text(aes(label = paste0(round(Probability, 1), "%")),
                vjust = -0.5, size = 2.5, family = "Segoe UI") +
      facet_wrap(~ Q, ncol = 3, scales = "free_y") +
      scale_x_continuous(breaks = seq(0, 100, by = 10)) +
      labs(
        title = paste0(stage_name, " Failure Rate Distribution (Discrete PMF)\n",
                       packaging, " | ", condition, " | ", strength),
        subtitle = paste0("Based on ", unique(freq_table$Total), 
                          " resamples per Q value"),
        x = "Failure Rate (%)",
        y = "Probability (%)"
      ) +
      theme_bw(base_size = 10, base_family = "Segoe UI") +
      theme(
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(color = "grey90"),
        strip.background = element_rect(fill = "grey95"),
        strip.text = element_text(face = "bold", size = 10),
        plot.title = element_text(size = 11, face = "bold"),
        plot.subtitle = element_text(size = 9)
      )
    
    return(list(plot = p, summary = summary_stats, freq_table = freq_table))
  }
  
  # Create plots for each stage
  plot_s1 <- create_stage_plot_discrete(df_stage1, "Stage 1")
  plot_s2 <- create_stage_plot_discrete(df_stage2, "Stage 2")
  plot_s3 <- create_stage_plot_discrete(df_stage3, "Stage 3")
  
  # Save plots
  group_suffix <- gsub("[^A-Za-z0-9]", "_", group_key)
  
  ggsave(file.path(save_folder, paste0(filename_prefix, "_Stage1_", group_suffix, ".png")), 
         plot_s1$plot, width = 2400, height = 900, dpi = 300, units = "px")
  
  ggsave(file.path(save_folder, paste0(filename_prefix, "_Stage2_", group_suffix, ".png")), 
         plot_s2$plot, width = 2400, height = 900, dpi = 300, units = "px")
  
  ggsave(file.path(save_folder, paste0(filename_prefix, "_Stage3_", group_suffix, ".png")), 
         plot_s3$plot, width = 2400, height = 900, dpi = 300, units = "px")
  
  cat("Saved 3 stage-specific discrete plots for:", group_key, "\n")
  
  # Create combined summary table
  summary_combined <- bind_rows(
    plot_s1$summary %>% mutate(Stage = "Stage 1", .before = 1),
    plot_s2$summary %>% mutate(Stage = "Stage 2", .before = 1),
    plot_s3$summary %>% mutate(Stage = "Stage 3", .before = 1)
  )
  
  # Save summary
  write.csv(summary_combined, 
            file.path(save_folder, paste0("Summary_", filename_prefix, "_", group_suffix, ".csv")), 
            row.names = FALSE)
  
  # Save detailed frequency tables
  freq_combined <- bind_rows(
    plot_s1$freq_table %>% mutate(Stage = "Stage 1", .before = 1),
    plot_s2$freq_table %>% mutate(Stage = "Stage 2", .before = 1),
    plot_s3$freq_table %>% mutate(Stage = "Stage 3", .before = 1)
  )
  
  write.csv(freq_combined, 
            file.path(save_folder, paste0("FreqTable_", filename_prefix, "_", group_suffix, ".csv")), 
            row.names = FALSE)
  
  return(list(
    stage1 = plot_s1,
    stage2 = plot_s2,
    stage3 = plot_s3,
    summary = summary_combined,
    freq_table = freq_combined
  ))
}

# Alternative: Lollipop chart (cleaner for sparse discrete data)
create_stage_plot_lollipop <- function(df, stage_name, packaging, condition, strength) {
  
  # Calculate frequency table
  freq_table <- df %>%
    group_by(Q, Rate) %>%
    summarize(Count = n(), .groups = "drop") %>%
    group_by(Q) %>%
    mutate(
      Probability = Count / sum(Count) * 100,
      Total = sum(Count)
    ) %>%
    ungroup()
  
  # Calculate summary statistics
  summary_stats <- df %>%
    group_by(Q) %>%
    summarize(Mean = mean(Rate), .groups = "drop")
  
  # Lollipop plot
  p <- ggplot(freq_table, aes(x = Rate, y = Probability)) +
    geom_segment(aes(x = Rate, xend = Rate, y = 0, yend = Probability),
                 color = "#0072B2", size = 1) +
    geom_point(color = "#0072B2", size = 3, alpha = 0.8) +
    geom_text(aes(label = paste0(round(Probability, 1), "%")),
              vjust = -1, size = 2.5, family = "Segoe UI") +
    facet_wrap(~ Q, ncol = 3, scales = "free_y") +
    scale_x_continuous(breaks = seq(0, 100, by = 10)) +
    labs(
      title = paste0(stage_name, " Failure Rate Distribution (Discrete PMF)\n",
                     packaging, " | ", condition, " | ", strength),
      x = "Failure Rate (%)",
      y = "Probability (%)"
    ) +
    theme_bw(base_size = 10, base_family = "Segoe UI") +
    theme(
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(color = "grey90"),
      strip.background = element_rect(fill = "grey95"),
      strip.text = element_text(face = "bold", size = 10)
    )
  
  return(p)
}

# ============================================================================
# USAGE EXAMPLES
# ============================================================================

cat("\n=== Generating discrete stage-specific visualizations ===\n")

# Generate separate discrete bar plots for each stage
results_by_stage <- visualize_resampled_rates_by_stage_discrete(
  general_overall_with_rates = main_outputs_40_6Months$general_overall_with_rates,
  group_key = "Bottle|40C75RH|ALL",
  save_folder = "rates/40C",
  filename_prefix = "Rates_Discrete"
)

results_by_stage$stage3


# Print summary statistics
cat("\nSummary Statistics:\n")
print(results_by_stage$summary)

cat("\nFrequency Distribution (first few rows):\n")
print(head(results_by_stage$freq_table, 20))

# Detailed probability analysis with discrete values
cat("\n=== Discrete Probability Analysis by Stage ===\n")
for (key in names(main_outputs_40_6Months$general_overall_with_rates)) {
  cat("\n", rep("=", 60), "\n")
  cat("Group:", key, "\n")
  cat(rep("=", 60), "\n")
  
  rates_list <- main_outputs_40_6Months$general_overall_with_rates[[key]]
  
  for (q_idx in seq_along(rates_list)) {
    Q <- rates_list[[q_idx]]$stats$Q[1]
    cat("\n--- Q =", Q, "---\n")
    
    # Stage 1
    s1_rates <- rates_list[[q_idx]]$stage1_rates
    s1_unique <- sort(unique(s1_rates))
    cat("Stage 1:\n")
    cat("  Possible values:", paste(s1_unique, collapse = ", "), "%\n")
    cat("  Mean:", round(mean(s1_rates), 2), "%, Median:", median(s1_rates), "%\n")
    cat("  Mode:", names(which.max(table(s1_rates))), "%\n")
    cat("  P(=0%):", round(mean(s1_rates == 0) * 100, 1), "%\n")
    cat("  P(≥10%):", round(mean(s1_rates >= 10) * 100, 1), "%\n")
    cat("  P(≥20%):", round(mean(s1_rates >= 20) * 100, 1), "%\n")
    
    # Stage 2
    s2_rates <- rates_list[[q_idx]]$stage2_rates
    s2_unique <- sort(unique(s2_rates))
    cat("Stage 2:\n")
    cat("  Possible values:", paste(s2_unique, collapse = ", "), "%\n")
    cat("  Mean:", round(mean(s2_rates), 2), "%, Median:", median(s2_rates), "%\n")
    cat("  Mode:", names(which.max(table(s2_rates))), "%\n")
    cat("  P(=0%):", round(mean(s2_rates == 0) * 100, 1), "%\n")
    cat("  P(≥10%):", round(mean(s2_rates >= 10) * 100, 1), "%\n")
    cat("  P(≥20%):", round(mean(s2_rates >= 20) * 100, 1), "%\n")
    
    # Stage 3
    s3_rates <- rates_list[[q_idx]]$stage3_rates
    s3_unique <- sort(unique(s3_rates))
    cat("Stage 3:\n")
    cat("  Possible values:", paste(s3_unique, collapse = ", "), "%\n")
    cat("  Mean:", round(mean(s3_rates), 2), "%, Median:", median(s3_rates), "%\n")
    cat("  Mode:", names(which.max(table(s3_rates))), "%\n")
    cat("  P(=0%):", round(mean(s3_rates == 0) * 100, 1), "%\n")
    cat("  P(≥10%):", round(mean(s3_rates >= 10) * 100, 1), "%\n")
    cat("  P(≥20%):", round(mean(s3_rates >= 20) * 100, 1), "%\n")
  }
}
