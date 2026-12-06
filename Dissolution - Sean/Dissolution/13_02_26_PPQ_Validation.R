# ============================================================================
# SIMPLIFIED PPQ VALIDATION - USES MAIN WORKFLOW
# ============================================================================
unloadNamespace('tidyr')


cat("Loading data...\n")
needed_cols <- c("Analysis", "Tests", "Batch", "Strength", "Time", 
                 "Result", "Packaging", "Group", "Condition", "Vessel")

df <- load_and_prepare_data("/mnt/LTSS_&amp;_PPQ_25_02_26.xlsx",  needed_cols)

ppq_data_25c <- df %>% dplyr::filter(Condition == "25C60RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Result),  # Rename to match LTSS format
    Strength = "ALL",
    Batch = as.character(trimws(Batch))
  ) %>%
  dplyr::select(Batch, Strength, Time, Dissolution, Packaging, Condition, Group, Vessel)

ppq_data_25c

# Create a NEW model_lookup that points to PPQ data but uses LTSS models
ppq_lookup_25 <- list()
for (key in names(lookup_25$models)) {
  parsed <- parse_key(key)
  packaging <- parsed$packaging
  condition <- parsed$condition
  strength <- parsed$strength
  
  # Get PPQ data for this combination
  ppq_sub <- ppq_data_25c %>%
    filter(Packaging == packaging, Condition == condition)
  if (strength != "ALL") ppq_sub <- ppq_sub %>% filter(Strength == strength)
  
  if (nrow(ppq_sub) > 0) {
    ppq_lookup_25[[key]] <- list(
      mod_bayes_weibull = lookup_25$models[[key]]$mod_bayes_weibull,  # USE LTSS MODEL
      df_used = ppq_sub  # BUT PPQ DATA
    )
  }
}

# Run the SAME workflow with PPQ data
ppq_results_25c <- run_all_simulations_optimized(
  model_lookup = ppq_lookup_25,  # Models from LTSS, data from PPQ
  batch_lookup = lapply(ppq_lookup_25, function(x) unique(x$df_used$Batch)),
  time_targets = c(0, 3, 6),  # Or whatever timepoints PPQ has
  rates_folder = "rates/PPQ_25C/Updated_PPQ",
  sim_folder = "simulated/PPQ_25C/Updated_PPQ",
  seed_val = 123,
  generate_plots = FALSE,
  save_simulations = FALSE
)

# Save results using the SAME function
create_comprehensive_excel_output(
  results_list = ppq_results_25c$results,
  general_overall = ppq_results_25c$general_overall,
  actual_overall = ppq_results_25c$actual_overall,
  overall_comparison = ppq_results_25c$overall_comparison,
  rates_folder = "rates",
  filename = "PPQ_25C_Validation_updated.xlsx"
)


# ============================================================================
# REPEAT FOR 30°C AND 40°C
# ============================================================================

cat("\n\n========== PPQ VALIDATION - 30°C ==========\n")

ppq_data_30c <- df %>% dplyr::filter(Condition == "30C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Result),  # Rename to match LTSS format
    Strength = "ALL",
    Batch = as.character(trimws(Batch))
  ) %>%
  select(Batch, Strength, Time, Dissolution, Packaging, Condition, Group, Vessel)

ppq_lookup_30 <- list()
for (key in names(lookup_30$models)) {
  parsed <- parse_key(key)
  ppq_sub <- ppq_data_30c %>%
    filter(Packaging == parsed$packaging, Condition == parsed$condition)
  if (parsed$strength != "ALL") ppq_sub <- ppq_sub %>% filter(Strength == parsed$strength)
  
  if (nrow(ppq_sub) > 0) {
    ppq_lookup_30[[key]] <- list(
      mod_bayes_weibull = lookup_30$models[[key]]$mod_bayes_weibull,
      df_used = ppq_sub
    )
  }
}

ppq_results_30c <- run_all_simulations_optimized(
  model_lookup = ppq_lookup_30,
  batch_lookup = lapply(ppq_lookup_30, function(x) unique(x$df_used$Batch)),
  time_targets = c(0, 3, 6),
  rates_folder = "rates/PPQ_30C/Updated_PPQ",
  sim_folder = "simulated/PPQ_30C/Updated_PPQ",
  seed_val = 123
)

create_comprehensive_excel_output(
  results_list = ppq_results_30c$results,
  general_overall = ppq_results_30c$general_overall,
  actual_overall = ppq_results_30c$actual_overall,
  overall_comparison = ppq_results_30c$overall_comparison,
  rates_folder = "rates",
  filename = "PPQ_30C_Validation_updated.xlsx"
)


cat("\n\n========== PPQ VALIDATION - 40°C ==========\n")

ppq_data_40c <- df %>% dplyr::filter(Condition == "40C75RH", Group == "PPQ") %>%
  dplyr::mutate(
    Time = as.numeric(Time),
    Dissolution = as.numeric(Result),  # Rename to match LTSS format
    Strength = "ALL",
    Batch = as.character(trimws(Batch))
  ) %>%
  select(Batch, Strength, Time, Dissolution, Packaging, Condition, Group, Vessel)

ppq_lookup_40 <- list()
for (key in names(lookup_40$models)) {
  parsed <- parse_key(key)
  ppq_sub <- ppq_data_40c %>%
    filter(Packaging == parsed$packaging, Condition == parsed$condition)
  if (parsed$strength != "ALL") ppq_sub <- ppq_sub %>% filter(Strength == parsed$strength)
  
  if (nrow(ppq_sub) > 0) {
    ppq_lookup_40[[key]] <- list(
      mod_bayes_weibull = lookup_40$models[[key]]$mod_bayes_weibull,
      df_used = ppq_sub
    )
  }
}

ppq_results_40c <- run_all_simulations_optimized(
  model_lookup = ppq_lookup_40,
  batch_lookup = lapply(ppq_lookup_40, function(x) unique(x$df_used$Batch)),
  time_targets = c(0, 1, 3, 6),
  rates_folder = "rates/PPQ_40C/Updated_PPQ",
  sim_folder = "simulated/PPQ_40C/Updated_PPQ",
  seed_val = 123
)

create_comprehensive_excel_output(
  results_list = ppq_results_40c$results,
  general_overall = ppq_results_40c$general_overall,
  actual_overall = ppq_results_40c$actual_overall,
  overall_comparison = ppq_results_40c$overall_comparison,
  rates_folder = "rates",
  filename = "PPQ_40C_Validation_updated.xlsx"
)

cat("\n========== ALL ANALYSES COMPLETE ==========\n")
