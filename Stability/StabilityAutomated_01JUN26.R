################################################################################
# AUTOMATED STABILITY ANALYSIS
#
# Purpose:
#   Build a reusable CSV-driven workflow for stability analysis using the
#   long-format example dataset in this folder.
#
# Input:
#   - stability_parameter_long.csv
#
# Current outputs:
#   - stability_analysis_outputs/stability_parameter_long_cleaned.csv
#   - stability_analysis_outputs/batch_timepoint_table.csv
#   - stability_analysis_outputs/batch_summary_table.csv
#   - stability_analysis_outputs/poolability_results/strength_poolability_summary.csv
#   - stability_analysis_outputs/poolability_results/final_trending_results.csv
#   - stability_analysis_outputs/section4_crossing_time/earliest_crossing_time.csv
#   - stability_analysis_outputs/section5_internal_release_limits/internal_release_limits_summary.csv
#   - stability_analysis_outputs/section6_shelf_life_specification/shelf_life_specification.csv
#   - stability_analysis_outputs/section7_plots/...png
#
# Current decision flow:
#   1. Clean and standardize the long-format CSV data.
#   2. Summarize time coverage by batch and batch membership by condition /
#      packaging / strength.
#   3. Test strength poolability within each condition / packaging / parameter
#      group using a strength-by-time interaction test at alpha = 0.05.
#   4. For the final model within each analysis group, test batch_strength-by-
#      time interaction using the ICH Q1E power-matched poolability alpha.
#   5. If slopes are poolable, test intercept poolability by comparing
#      value ~ time against value ~ batch_strength + time.
#   6. If both slope and intercept are poolable, use value ~ time.
#      If only slopes are poolable, use value ~ batch_strength + time.
#      If slopes are not poolable, keep the interaction model and select the
#      worst batch_strength using slope confidence limits rather than slope
#      estimate alone.
#
# Section 1: Data import and cleaning
#   1. Import the sample long-format CSV data
#   2. Clean column names and core data types
#   3. Create a table with all time points combined in one cell per batch
#   4. Create a table with all batches combined in one cell per condition,
#      packaging, and strength
# Section 2: Strength poolability check by condition, packaging, and parameter
# Section 3: Final slope trending with batch poolability and CI-based worst slope
# Section 4: Earliest crossing month from worst confidence limit versus spec
# Section 5: Internal release limits calculation
# Section 6: Shelf-life specification calculation
# Section 7: Plots
################################################################################

options(stringsAsFactors = FALSE, scipen = 999)

# Helper: determine the folder containing the running script when available.
# The script then uses a fixed project path below so the workflow is stable when
# run from VS Code, PowerShell, or RStudio.
get_script_dir <- function() {
	file_flag <- "--file="
	matched_args <- commandArgs(trailingOnly = FALSE)
	script_arg <- matched_args[grepl(file_flag, matched_args)]

	if (length(script_arg) > 0) {
		return(dirname(normalizePath(sub(file_flag, "", script_arg[1]))))
	}

	if (!is.null(sys.frames()[[1]]$ofile)) {
		return(dirname(normalizePath(sys.frames()[[1]]$ofile)))
	}

	normalizePath(getwd())
}

project_path <- "C:/Users/mengq3/OneDrive - Bristol Myers Squibb/Desktop/Scripts/StabilityAnalysis"

if (!dir.exists(project_path)) {
	stop("Project path was not found: ", project_path)
}

setwd(project_path)

message("Working directory set to: ", getwd())

required_packages <- c("dplyr", "tibble")

install_missing_packages <- function(packages) {
	missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]

	if (length(missing_packages) > 0) {
		install.packages(missing_packages, repos = "https://cloud.r-project.org")
	}
}

install_missing_packages(required_packages)

suppressPackageStartupMessages({
	library(dplyr)
})

collapse_unique_values <- function(x, numeric_sort = FALSE) {
	values <- unique(as.character(x))
	values <- values[!is.na(values) & nzchar(values)]

	if (length(values) == 0) {
		return(NA_character_)
	}

	if (numeric_sort) {
		numeric_values <- suppressWarnings(as.numeric(values))

		if (all(!is.na(numeric_values))) {
			values <- as.character(sort(unique(numeric_values)))
		} else {
			values <- sort(values)
		}
	} else {
		values <- sort(values)
	}

	paste(values, collapse = ", ")
}

# Helper: write CSV outputs without stopping the full workflow when a target
# file is open in Excel or otherwise locked.
safe_write_csv <- function(data, path) {
	tryCatch(
		{
			write.csv(data, path, row.names = FALSE, na = "")
			TRUE
		},
		error = function(e) {
			warning(
				"Could not write CSV file: ",
				path,
				" (",
				conditionMessage(e),
				")"
			)
			FALSE
		}
	)
}

################################################################################
# Section 1: Data Import and Cleaning
# Reads the long-format CSV example already prepared from the source workbook.
# This section standardizes types, removes incomplete rows needed for modeling,
# and creates two quick-reference summary tables that are useful for checking
# study coverage before poolability testing begins.
################################################################################

data_file <- file.path(project_path, "stability_parameter_long.csv")

if (!file.exists(data_file)) {
	stop("CSV input file was not found: ", data_file)
}

stability_data <- read.csv(
	data_file,
	stringsAsFactors = FALSE,
	check.names = FALSE
)

names(stability_data) <- tolower(names(stability_data))

required_columns <- c(
	"condition",
	"packaging",
	"strength",
	"batch",
	"time",
	"parameter",
	"value"
)

missing_columns <- setdiff(required_columns, names(stability_data))

if (length(missing_columns) > 0) {
	stop(
		"The following required columns were not found in the CSV data: ",
		paste(missing_columns, collapse = ", ")
	)
}

if (!"batch_strength" %in% names(stability_data)) {
	stability_data$batch_strength <- paste(stability_data$batch, stability_data$strength, sep = "_")
}

stability_clean <- stability_data %>%
	mutate(
		condition = trimws(as.character(condition)),
		packaging = trimws(as.character(packaging)),
		strength = trimws(as.character(strength)),
		batch = trimws(as.character(batch)),
		parameter = trimws(as.character(parameter)),
		batch_strength = trimws(as.character(batch_strength)),
		time = suppressWarnings(as.numeric(time)),
		value = suppressWarnings(as.numeric(value))
	) %>%
	filter(
		!is.na(condition),
		condition != "",
		!is.na(packaging),
		packaging != "",
		!is.na(strength),
		strength != "",
		!is.na(batch),
		batch != "",
		!is.na(time),
		!is.na(parameter),
		parameter != "",
		!is.na(value)
	) %>%
	distinct() %>%
	arrange(condition, packaging, strength, batch, time, parameter)

message("CSV data loaded: ", basename(data_file))
message("Rows retained after cleaning: ", nrow(stability_clean))
message("Columns available: ", paste(names(stability_clean), collapse = ", "))

batch_timepoint_table <- stability_clean %>%
	distinct(condition, packaging, strength, batch, time) %>%
	group_by(condition, packaging, strength, batch) %>%
	summarise(
		time = collapse_unique_values(time, numeric_sort = TRUE),
		.groups = "drop"
	) %>%
	arrange(condition, packaging, strength, batch)

message("Batch-timepoint table created.")
print(batch_timepoint_table, n = 20)

batch_summary_table <- stability_clean %>%
	distinct(condition, packaging, strength, batch) %>%
	group_by(condition, packaging, strength) %>%
	summarise(
		batch = collapse_unique_values(batch),
		.groups = "drop"
	) %>%
	arrange(condition, packaging, strength)

message("Batch summary table created.")
print(batch_summary_table, n = 20)

output_dir <- file.path(project_path, "stability_analysis_outputs")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

safe_write_csv(
	stability_clean,
	file.path(output_dir, "stability_parameter_long_cleaned.csv")
)

safe_write_csv(
	batch_timepoint_table,
	file.path(output_dir, "batch_timepoint_table.csv")
)

safe_write_csv(
	batch_summary_table,
	file.path(output_dir, "batch_summary_table.csv")
)

message("Section 1 outputs written to: ", output_dir)

################################################################################
# Section 2: Strength Poolability Check
# Tests whether strengths can share a common slope within each
# condition / packaging / parameter analysis group.
#
# Model comparison:
#   - additive model:    value ~ strength + time
#   - interaction model: value ~ strength * time
#
# Interpretation:
#   - p > 0.05  -> strength slopes are poolable, so later batch-level modeling
#                  can combine strengths within that analysis group.
#   - p <= 0.05 -> strengths are not poolable, so later batch-level modeling is
#                  performed separately within each strength.
################################################################################

# One reusable helper runs the same strength-by-time interaction test for every
# condition / packaging / parameter slice in the cleaned long dataset.
analyze_strength_poolability <- function(data) {
	grouped_data <- split(
		data,
		interaction(data$condition, data$packaging, data$parameter, drop = TRUE),
		drop = TRUE
	)

	results <- lapply(grouped_data, function(subset_data) {
		subset_data <- subset_data %>%
			mutate(
				strength = factor(strength),
				time = as.numeric(time),
				value = as.numeric(value)
			) %>%
			filter(!is.na(strength), !is.na(time), !is.na(value))

		condition_label <- dplyr::first(subset_data$condition)
		packaging_label <- dplyr::first(subset_data$packaging)
		parameter_label <- dplyr::first(subset_data$parameter)
		strength_count <- dplyr::n_distinct(subset_data$strength)
		time_count <- dplyr::n_distinct(subset_data$time)
		batch_count <- dplyr::n_distinct(subset_data$batch)
		analysis_group <- paste(condition_label, packaging_label, parameter_label, sep = " | ")

		if (nrow(subset_data) == 0 || strength_count < 2 || time_count < 2) {
			return(
				tibble::tibble(
					analysis_group = analysis_group,
					condition = condition_label,
					packaging = packaging_label,
					parameter = parameter_label,
					n_rows = nrow(subset_data),
					batch_count = batch_count,
					strength_levels = strength_count,
					time_levels = time_count,
					interaction_p_value = NA_real_,
					strength_poolable = NA,
					note = "Insufficient data for strength-by-time test"
				)
			)
		}

		model_result <- tryCatch(
			{
				additive_model <- stats::lm(value ~ strength + time, data = subset_data)
				interaction_model <- stats::lm(value ~ strength * time, data = subset_data)
				interaction_test <- stats::anova(additive_model, interaction_model)
				interaction_p_value <- interaction_test$`Pr(>F)`[2]
				strength_poolable <- !is.na(interaction_p_value) && interaction_p_value > 0.05

				tibble::tibble(
					analysis_group = analysis_group,
					condition = condition_label,
					packaging = packaging_label,
					parameter = parameter_label,
					n_rows = nrow(subset_data),
					batch_count = batch_count,
					strength_levels = strength_count,
					time_levels = time_count,
					interaction_p_value = interaction_p_value,
					strength_poolable = strength_poolable,
					note = dplyr::case_when(
						strength_poolable ~ "No significant strength-by-time interaction; pooled strength trending is acceptable",
						TRUE ~ "Strength-by-time interaction is significant; keep strength-specific trending"
					)
				)
			},
			error = function(e) {
				tibble::tibble(
					analysis_group = analysis_group,
					condition = condition_label,
					packaging = packaging_label,
					parameter = parameter_label,
					n_rows = nrow(subset_data),
					batch_count = batch_count,
					strength_levels = strength_count,
					time_levels = time_count,
					interaction_p_value = NA_real_,
					strength_poolable = NA,
					note = paste("Model fit failed:", conditionMessage(e))
				)
			}
		)

		model_result
	})

	dplyr::bind_rows(results) %>%
		dplyr::arrange(condition, packaging, parameter)
}

strength_poolability_summary <- analyze_strength_poolability(stability_clean)

message("Strength poolability summary created by condition, packaging, and parameter.")
print(strength_poolability_summary, n = nrow(strength_poolability_summary))

poolability_output_dir <- file.path(output_dir, "poolability_results")
dir.create(poolability_output_dir, recursive = TRUE, showWarnings = FALSE)

safe_write_csv(
	strength_poolability_summary,
	file.path(poolability_output_dir, "strength_poolability_summary.csv")
)

message("Section 2 outputs written to: ", poolability_output_dir)

################################################################################
# Section 3: Final Slope Trending Analysis
# Applies the final model-selection logic after the Section 2 strength decision.
#
# For each condition / packaging / parameter analysis group:
#   1. If strengths were poolable, carry all strengths together using the
#      existing batch_strength identifier.
#   2. If strengths were not poolable, analyze each strength separately.
#   3. Test batch_strength-by-time interaction using the ICH Q1E power-matched
#      alpha derived from the number of batch_strength levels and time points.
#   4. If slopes are poolable, test intercept poolability:
#        value ~ time  versus  value ~ batch_strength + time
#   5. Select the final model:
#        value ~ time
#        value ~ batch_strength + time
#        value ~ batch_strength + time + batch_strength:time
#   6. If the interaction model is needed, select the worst batch_strength by
#      confidence limits, not by raw slope estimate.
#   7. Section 4 uses the selected model output to calculate the earliest month
#      where the worst confidence-limit trend reaches a spec limit.
################################################################################

# Specification limits are used to decide whether the worst confidence limit is
# the most positive, most negative, or simply the largest magnitude.
spec_limits <- tibble::tribble(
	~parameter, ~lower_limit, ~upper_limit,
	"tcl_assay", 92, 108,
	"xt_assay", 93, 107,
	"water_content", NA_real_, 6.0
)

calculate_poolability_alpha <- function(n_batches, time_points) {
	F_critical_3 <- stats::qf(
		p = 0.25,
		df1 = 2,
		df2 = (length(time_points) - 2) * 3,
		lower.tail = FALSE
	)

	power_critical_3 <- stats::pf(
		q = F_critical_3,
		df1 = 2,
		df2 = (length(time_points) - 2) * 3,
		ncp = (F_critical_3 - 1) * 2,
		lower.tail = FALSE
	)

	F_critical_n <- stats::qf(
		p = power_critical_3,
		df1 = n_batches - 1,
		df2 = (length(time_points) - 2) * n_batches,
		ncp = (F_critical_3 - 1) * (n_batches - 1),
		lower.tail = FALSE
	)

	alpha_n <- stats::pf(
		q = F_critical_n,
		df1 = n_batches - 1,
		df2 = (length(time_points) - 2) * n_batches,
		lower.tail = FALSE
	)

	list(
		alpha = alpha_n,
		F_critical = F_critical_n,
		power = power_critical_3,
		n_batches = n_batches,
		n_timepoints = length(time_points)
	)
}

calculate_slope_margin_of_error <- function(parameter_name, degrees_freedom, slope_se) {
	limit_row <- spec_limits %>%
		filter(parameter == parameter_name)

	if (nrow(limit_row) == 0) {
		return(stats::qt(0.975, df = degrees_freedom) * slope_se)
	}

	lower_limit <- limit_row$lower_limit[[1]]
	upper_limit <- limit_row$upper_limit[[1]]
	is_two_sided_spec <- !is.na(lower_limit) && !is.na(upper_limit)

	if (is_two_sided_spec) {
		return(stats::qt(0.975, df = degrees_freedom) * slope_se)
	}

	stats::qt(0.95, df = degrees_freedom) * slope_se
}

# Helper: recover the time-zero fitted value for each batch_strength level.
extract_batch_strength_intercepts <- function(model) {
	coefficient_estimates <- stats::coef(model)
	coefficient_names <- names(coefficient_estimates)

	if (!"(Intercept)" %in% coefficient_names) {
		return(
			tibble::tibble(
				batch_strength_scope = NA_character_,
				intercept_value = NA_real_
			)
		)
	}

	if (!"batch_strength" %in% names(model$model)) {
		return(
			tibble::tibble(
				batch_strength_scope = "pooled",
				intercept_value = unname(coefficient_estimates["(Intercept)"])
			)
		)
	}

	batch_levels <- levels(model$model$batch_strength)

	lapply(batch_levels, function(batch_level) {
		contrast_vector <- rep(0, length(coefficient_estimates))
		names(contrast_vector) <- coefficient_names
		contrast_vector["(Intercept)"] <- 1

		expected_main_effect <- paste0("batch_strength", batch_level)
		main_effect_term <- coefficient_names[coefficient_names == expected_main_effect]

		if (length(main_effect_term) > 0) {
			contrast_vector[main_effect_term[1]] <- 1
		}

		tibble::tibble(
			batch_strength_scope = batch_level,
			intercept_value = sum(contrast_vector * coefficient_estimates)
		)
	}) %>%
		dplyr::bind_rows()
}

# Keep both high and low start values so upper and lower specs can be checked
# independently in Section 4 for two-sided parameters.
summarize_model_start_values <- function(model) {
	intercept_table <- extract_batch_strength_intercepts(model) %>%
		filter(!is.na(intercept_value))

	if (nrow(intercept_table) == 0) {
		return(list(
			upper_start_value = NA_real_,
			upper_start_batch_strength_scope = NA_character_,
			lower_start_value = NA_real_,
			lower_start_batch_strength_scope = NA_character_
		))
	}

	upper_row <- intercept_table %>%
		slice_max(order_by = intercept_value, n = 1, with_ties = FALSE)
	lower_row <- intercept_table %>%
		slice_min(order_by = intercept_value, n = 1, with_ties = FALSE)

	list(
		upper_start_value = upper_row$intercept_value[[1]],
		upper_start_batch_strength_scope = upper_row$batch_strength_scope[[1]],
		lower_start_value = lower_row$intercept_value[[1]],
		lower_start_batch_strength_scope = lower_row$batch_strength_scope[[1]]
	)
}

# Helper: standardize the result row returned from whichever final model was
# selected for a given analysis group.
extract_slope_result <- function(model, condition_name, packaging_name, parameter_name, strength_scope, batch_strength_scope, final_model_label, final_slope_poolable, final_intercept_poolable, final_interaction_p_value, final_batch_p_value, poolability_alpha) {
	coefficient_summary <- summary(model)$coefficients
	time_row_name <- "time"
	final_model_df <- stats::df.residual(model)
	start_value_summary <- summarize_model_start_values(model)

	if (!time_row_name %in% rownames(coefficient_summary)) {
		return(
			tibble::tibble(
				condition = condition_name,
				packaging = packaging_name,
				parameter = parameter_name,
				strength_scope = strength_scope,
				batch_strength_scope = batch_strength_scope,
				final_model = final_model_label,
				final_slope_poolable = final_slope_poolable,
				final_intercept_poolable = final_intercept_poolable,
				final_interaction_p_value = final_interaction_p_value,
				final_batch_p_value = final_batch_p_value,
				poolability_alpha = poolability_alpha,
				final_model_df = final_model_df,
				upper_start_value = start_value_summary$upper_start_value,
				upper_start_batch_strength_scope = start_value_summary$upper_start_batch_strength_scope,
				lower_start_value = start_value_summary$lower_start_value,
				lower_start_batch_strength_scope = start_value_summary$lower_start_batch_strength_scope,
				slope = NA_real_,
				slope_se = NA_real_,
				slope_p_value = NA_real_,
				slope_lower_cl = NA_real_,
				slope_upper_cl = NA_real_,
				rmse = NA_real_
			)
		)
	}

	margin_of_error <- calculate_slope_margin_of_error(
		parameter_name = parameter_name,
		degrees_freedom = final_model_df,
		slope_se = unname(coefficient_summary[time_row_name, "Std. Error"])
	)
	slope_estimate <- unname(coefficient_summary[time_row_name, "Estimate"])

	tibble::tibble(
		condition = condition_name,
		packaging = packaging_name,
		parameter = parameter_name,
		strength_scope = strength_scope,
		batch_strength_scope = batch_strength_scope,
		final_model = final_model_label,
		final_slope_poolable = final_slope_poolable,
		final_intercept_poolable = final_intercept_poolable,
		final_interaction_p_value = final_interaction_p_value,
		final_batch_p_value = final_batch_p_value,
		poolability_alpha = poolability_alpha,
		final_model_df = final_model_df,
		upper_start_value = start_value_summary$upper_start_value,
		upper_start_batch_strength_scope = start_value_summary$upper_start_batch_strength_scope,
		lower_start_value = start_value_summary$lower_start_value,
		lower_start_batch_strength_scope = start_value_summary$lower_start_batch_strength_scope,
		slope = slope_estimate,
		slope_se = unname(coefficient_summary[time_row_name, "Std. Error"]),
		slope_p_value = unname(coefficient_summary[time_row_name, "Pr(>|t|)"]),
		slope_lower_cl = slope_estimate - margin_of_error,
		slope_upper_cl = slope_estimate + margin_of_error,
		rmse = summary(model)$sigma
	)
}

# Helper: when slopes are not poolable, compute the slope and slope confidence
# interval for each batch_strength from the interaction model so the script can
# choose the worst-case series for downstream use.
extract_batch_strength_slopes <- function(model, condition_name, packaging_name, parameter_name, strength_scope, final_interaction_p_value, poolability_alpha) {
	coefficient_estimates <- stats::coef(model)
	coefficient_names <- names(coefficient_estimates)
	variance_covariance <- stats::vcov(model)
	degrees_freedom <- stats::df.residual(model)
	batch_levels <- levels(model$model$batch_strength)
	intercept_table <- extract_batch_strength_intercepts(model)

	lapply(batch_levels, function(batch_level) {
		contrast_vector <- rep(0, length(coefficient_estimates))
		names(contrast_vector) <- coefficient_names
		contrast_vector["time"] <- 1

		expected_interaction_terms <- c(
			paste0("batch_strength", batch_level, ":time"),
			paste0("time:batch_strength", batch_level)
		)
		interaction_term <- coefficient_names[coefficient_names %in% expected_interaction_terms]

		if (length(interaction_term) > 0) {
			contrast_vector[interaction_term[1]] <- 1
		}

		slope_estimate <- sum(contrast_vector * coefficient_estimates)
		slope_se <- as.numeric(sqrt(t(contrast_vector) %*% variance_covariance %*% contrast_vector))
		t_statistic <- slope_estimate / slope_se
		slope_p_value <- 2 * stats::pt(-abs(t_statistic), df = degrees_freedom)
		margin_of_error <- calculate_slope_margin_of_error(
			parameter_name = parameter_name,
			degrees_freedom = degrees_freedom,
			slope_se = slope_se
		)
		intercept_value <- intercept_table %>%
			filter(batch_strength_scope == batch_level) %>%
			pull(intercept_value)

		if (length(intercept_value) == 0) {
			intercept_value <- NA_real_
		} else {
			intercept_value <- intercept_value[[1]]
		}

		tibble::tibble(
			condition = condition_name,
			packaging = packaging_name,
			parameter = parameter_name,
			strength_scope = strength_scope,
			batch_strength_scope = batch_level,
			final_model = "value ~ batch_strength + time + batch_strength:time",
			final_slope_poolable = FALSE,
			final_intercept_poolable = NA,
			final_interaction_p_value = final_interaction_p_value,
			final_batch_p_value = NA_real_,
			poolability_alpha = poolability_alpha,
			final_model_df = degrees_freedom,
			upper_start_value = intercept_value,
			upper_start_batch_strength_scope = batch_level,
			lower_start_value = intercept_value,
			lower_start_batch_strength_scope = batch_level,
			slope = slope_estimate,
			slope_se = slope_se,
			slope_p_value = slope_p_value,
			slope_lower_cl = slope_estimate - margin_of_error,
			slope_upper_cl = slope_estimate + margin_of_error,
			rmse = summary(model)$sigma
		)
	}) %>%
		dplyr::bind_rows()
}

# Worst-case selection uses confidence limits rather than the point estimate.
# For upper-only specs, the most positive upper confidence limit is worst.
# For lower-only specs, the most negative lower confidence limit is worst.
# For two-sided specs, the largest absolute confidence-limit magnitude is worst.
select_worst_slope_by_confidence_limits <- function(slope_table, parameter_name) {
	candidate_slopes <- slope_table %>%
		filter(!is.na(slope_lower_cl), !is.na(slope_upper_cl))

	significant_slopes <- candidate_slopes %>%
		filter(!is.na(slope_p_value), slope_p_value <= 0.05)

	if (nrow(significant_slopes) > 0) {
		candidate_slopes <- significant_slopes
	}

	limit_row <- spec_limits %>%
		filter(parameter == parameter_name)

	if (nrow(limit_row) == 0) {
		return(
			candidate_slopes %>%
				mutate(worst_ci_score = pmax(abs(slope_lower_cl), abs(slope_upper_cl))) %>%
				slice_max(order_by = worst_ci_score, n = 1, with_ties = FALSE) %>%
				select(-worst_ci_score)
		)
	}

	lower_limit <- limit_row$lower_limit[[1]]
	upper_limit <- limit_row$upper_limit[[1]]

	if (!is.na(lower_limit) && is.na(upper_limit)) {
		return(candidate_slopes %>% slice_min(order_by = slope_lower_cl, n = 1, with_ties = FALSE))
	}

	if (is.na(lower_limit) && !is.na(upper_limit)) {
		return(candidate_slopes %>% slice_max(order_by = slope_upper_cl, n = 1, with_ties = FALSE))
	}

	candidate_slopes %>%
		mutate(worst_ci_score = pmax(abs(slope_lower_cl), abs(slope_upper_cl))) %>%
		slice_max(order_by = worst_ci_score, n = 1, with_ties = FALSE) %>%
		select(-worst_ci_score)
}

# This is the core Section 3 decision engine for one analysis slice.
# It handles three model outcomes:
#   - common slope and common intercept: value ~ time
#   - common slope and batch-specific intercepts: value ~ batch_strength + time
#   - batch-specific slopes and intercepts:
#       value ~ batch_strength + time + batch_strength:time
fit_final_batch_strength_trend <- function(data, condition_name, packaging_name, parameter_name, strength_scope) {
	analysis_data <- data %>%
		mutate(
			batch_strength = factor(batch_strength),
			time = as.numeric(time),
			value = as.numeric(value)
		) %>%
		filter(!is.na(batch_strength), !is.na(time), !is.na(value))

	if (nrow(analysis_data) == 0 || dplyr::n_distinct(analysis_data$time) < 2) {
		return(
			tibble::tibble(
				condition = condition_name,
				packaging = packaging_name,
				parameter = parameter_name,
				strength_scope = strength_scope,
				batch_strength_scope = NA_character_,
				final_model = NA_character_,
				final_slope_poolable = NA,
				final_intercept_poolable = NA,
				final_interaction_p_value = NA_real_,
				final_batch_p_value = NA_real_,
				poolability_alpha = NA_real_,
				final_model_df = NA_real_,
				upper_start_value = NA_real_,
				upper_start_batch_strength_scope = NA_character_,
				lower_start_value = NA_real_,
				lower_start_batch_strength_scope = NA_character_,
				slope = NA_real_,
				slope_se = NA_real_,
				slope_p_value = NA_real_,
				slope_lower_cl = NA_real_,
				slope_upper_cl = NA_real_,
				rmse = NA_real_
			)
		)
	}

	if (dplyr::n_distinct(analysis_data$batch_strength) < 2) {
		single_batch_model <- stats::lm(value ~ time, data = analysis_data)

		return(
			extract_slope_result(
				single_batch_model,
				condition_name = condition_name,
				packaging_name = packaging_name,
				parameter_name = parameter_name,
				strength_scope = strength_scope,
				batch_strength_scope = as.character(unique(analysis_data$batch_strength)),
				final_model_label = "value ~ time",
				final_slope_poolable = TRUE,
				final_intercept_poolable = NA,
				final_interaction_p_value = NA_real_,
				final_batch_p_value = NA_real_,
				poolability_alpha = NA_real_
			)
		)
	}

	poolability_alpha_result <- calculate_poolability_alpha(
		n_batches = dplyr::n_distinct(analysis_data$batch_strength),
		time_points = sort(unique(analysis_data$time))
	)
	poolability_alpha <- poolability_alpha_result$alpha

	additive_model <- stats::lm(value ~ batch_strength + time, data = analysis_data)
	interaction_model <- stats::lm(value ~ batch_strength + time + batch_strength:time, data = analysis_data)
	interaction_test <- stats::anova(additive_model, interaction_model)
	final_interaction_p_value <- interaction_test$`Pr(>F)`[2]
	final_slope_poolable <- !is.na(final_interaction_p_value) && final_interaction_p_value > poolability_alpha

	if (isTRUE(final_slope_poolable)) {
		# Intercept poolability is tested only after slope poolability succeeds.
		# This step asks whether the batch_strength main effect is still needed
		# once a common slope has been accepted.
		common_intercept_model <- stats::lm(value ~ time, data = analysis_data)
		batch_effect_test <- stats::anova(common_intercept_model, additive_model)
		final_batch_p_value <- batch_effect_test$`Pr(>F)`[2]
		final_intercept_poolable <- !is.na(final_batch_p_value) && final_batch_p_value > poolability_alpha

		if (isTRUE(final_intercept_poolable)) {
			return(
				extract_slope_result(
					common_intercept_model,
					condition_name = condition_name,
					packaging_name = packaging_name,
					parameter_name = parameter_name,
					strength_scope = strength_scope,
					batch_strength_scope = "pooled",
					final_model_label = "value ~ time",
					final_slope_poolable = TRUE,
					final_intercept_poolable = TRUE,
					final_interaction_p_value = final_interaction_p_value,
					final_batch_p_value = final_batch_p_value,
					poolability_alpha = poolability_alpha
				)
			)
		}

		return(
			extract_slope_result(
				additive_model,
				condition_name = condition_name,
				packaging_name = packaging_name,
				parameter_name = parameter_name,
				strength_scope = strength_scope,
				batch_strength_scope = "pooled",
				final_model_label = "value ~ batch_strength + time",
				final_slope_poolable = TRUE,
				final_intercept_poolable = FALSE,
				final_interaction_p_value = final_interaction_p_value,
				final_batch_p_value = final_batch_p_value,
				poolability_alpha = poolability_alpha
			)
		)
	}

	batch_strength_slopes <- extract_batch_strength_slopes(
		interaction_model,
		condition_name = condition_name,
		packaging_name = packaging_name,
		parameter_name = parameter_name,
		strength_scope = strength_scope,
		final_interaction_p_value = final_interaction_p_value,
		poolability_alpha = poolability_alpha
	)

	select_worst_slope_by_confidence_limits(batch_strength_slopes, parameter_name)
}

# Apply the Section 3 logic to the correct source rows for each condition /
# packaging / parameter combination coming out of Section 2.
fit_condition_packaging_parameter_trend <- function(poolability_row, source_data) {
	parameter_subset <- source_data %>%
		filter(
			condition == poolability_row$condition,
			packaging == poolability_row$packaging,
			parameter == poolability_row$parameter
		)

	if (nrow(parameter_subset) == 0) {
		return(NULL)
	}

	if (isTRUE(poolability_row$strength_poolable)) {
		return(
			fit_final_batch_strength_trend(
				data = parameter_subset,
				condition_name = poolability_row$condition,
				packaging_name = poolability_row$packaging,
				parameter_name = poolability_row$parameter,
				strength_scope = "pooled"
			)
		)
	}

	strength_results <- lapply(split(parameter_subset, parameter_subset$strength), function(strength_data) {
		strength_label <- as.character(unique(strength_data$strength))

		fit_final_batch_strength_trend(
			data = strength_data,
			condition_name = poolability_row$condition,
			packaging_name = poolability_row$packaging,
			parameter_name = poolability_row$parameter,
			strength_scope = strength_label
		)
	})

	dplyr::bind_rows(strength_results)
}

final_trending_results_list <- lapply(seq_len(nrow(strength_poolability_summary)), function(row_index) {
	fit_condition_packaging_parameter_trend(
		poolability_row = strength_poolability_summary[row_index, , drop = FALSE],
		source_data = stability_clean
	)
})

final_trending_results <- dplyr::bind_rows(final_trending_results_list) %>%
	left_join(
		strength_poolability_summary %>%
			select(condition, packaging, parameter, interaction_p_value, strength_poolable),
		by = c("condition", "packaging", "parameter")
	) %>%
	left_join(spec_limits, by = "parameter") %>%
	arrange(parameter, condition, packaging, strength_scope)

message("Section 3 final trending results created.")
print(final_trending_results, n = nrow(final_trending_results))

final_trending_results_path <- file.path(poolability_output_dir, "final_trending_results.csv")
final_trending_results_saved <- safe_write_csv(final_trending_results, final_trending_results_path)

if (!isTRUE(final_trending_results_saved)) {
	stop(
		"Final trending results CSV could not be saved. ",
		"The target file may be open or locked: ",
		final_trending_results_path
	)
}

message("Section 3 outputs written to: ", final_trending_results_path)

################################################################################
# Section 4: Earliest Crossing Time by Worst Confidence Limit
# Uses the Section 3 start values and slope confidence limits to calculate the
# earliest month at which the worst-case trend reaches a specification limit.
# Two-sided specifications are checked on both the upper and lower sides.
################################################################################

calculate_crossing_month <- function(start_value, slope_value, spec_limit, direction) {
	if (is.na(start_value) || is.na(slope_value) || is.na(spec_limit)) {
		return(NA_real_)
	}

	if (direction == "upper") {
		if (start_value >= spec_limit) {
			return(0)
		}

		if (slope_value <= 0) {
			return(NA_real_)
		}
	}

	if (direction == "lower") {
		if (start_value <= spec_limit) {
			return(0)
		}

		if (slope_value >= 0) {
			return(NA_real_)
		}
	}

	crossing_month <- (spec_limit - start_value) / slope_value

	if (!is.finite(crossing_month) || crossing_month < 0) {
		return(NA_real_)
	}

	crossing_month
}

build_earliest_crossing_table <- function(trending_results) {
	trending_results %>%
		mutate(
			upper_crossing_month = vapply(
				seq_len(n()),
				function(row_index) {
					calculate_crossing_month(
						start_value = upper_start_value[[row_index]],
						slope_value = slope_upper_cl[[row_index]],
						spec_limit = upper_limit[[row_index]],
						direction = "upper"
					)
				},
				numeric(1)
			),
			lower_crossing_month = vapply(
				seq_len(n()),
				function(row_index) {
					calculate_crossing_month(
						start_value = lower_start_value[[row_index]],
						slope_value = slope_lower_cl[[row_index]],
						spec_limit = lower_limit[[row_index]],
						direction = "lower"
					)
				},
				numeric(1)
			),
			earliest_crossing_month = dplyr::case_when(
				!is.na(upper_crossing_month) & !is.na(lower_crossing_month) ~ pmin(upper_crossing_month, lower_crossing_month),
				!is.na(upper_crossing_month) ~ upper_crossing_month,
				!is.na(lower_crossing_month) ~ lower_crossing_month,
				TRUE ~ NA_real_
			),
			crossing_side = dplyr::case_when(
				!is.na(upper_crossing_month) & !is.na(lower_crossing_month) & abs(upper_crossing_month - lower_crossing_month) < 1e-08 ~ "upper and lower",
				!is.na(upper_crossing_month) & !is.na(lower_crossing_month) & upper_crossing_month < lower_crossing_month ~ "upper",
				!is.na(upper_crossing_month) & !is.na(lower_crossing_month) & lower_crossing_month < upper_crossing_month ~ "lower",
				!is.na(upper_crossing_month) ~ "upper",
				!is.na(lower_crossing_month) ~ "lower",
				TRUE ~ "none"
			),
			spec_type = dplyr::case_when(
				!is.na(lower_limit) & !is.na(upper_limit) ~ "two-sided",
				is.na(lower_limit) & !is.na(upper_limit) ~ "upper-only",
				!is.na(lower_limit) & is.na(upper_limit) ~ "lower-only",
				TRUE ~ "none"
			),
			note = dplyr::case_when(
				crossing_side == "none" ~ "Worst confidence-limit trend does not cross a spec limit in the projected direction",
				crossing_side == "upper and lower" ~ "Upper and lower worst confidence-limit trends cross at the same month",
				crossing_side == "upper" ~ "Earliest crossing is driven by the upper confidence-limit trend",
				crossing_side == "lower" ~ "Earliest crossing is driven by the lower confidence-limit trend",
				TRUE ~ NA_character_
			)
		) %>%
		arrange(parameter, condition, packaging, strength_scope)
}

section4_output_dir <- file.path(output_dir, "section4_crossing_time")
dir.create(section4_output_dir, recursive = TRUE, showWarnings = FALSE)

earliest_crossing_results <- build_earliest_crossing_table(final_trending_results)

message("Section 4 earliest crossing table created.")
print(earliest_crossing_results, n = nrow(earliest_crossing_results))

earliest_crossing_results_path <- file.path(section4_output_dir, "earliest_crossing_time.csv")
earliest_crossing_results_saved <- safe_write_csv(
	earliest_crossing_results,
	earliest_crossing_results_path
)

if (!isTRUE(earliest_crossing_results_saved)) {
	stop(
		"Earliest crossing CSV could not be saved. ",
		"The target file may be open or locked: ",
		earliest_crossing_results_path
	)
}

message("Section 4 outputs written to: ", earliest_crossing_results_path)

################################################################################
# Section 5: Internal Release Limits Calculation
# Uses the final trend estimate, slope uncertainty, residual error, and the
# specification limits to back-calculate example internal release limits for a
# 36-month shelf life target.
################################################################################

SECTION5_SHELF_LIFE <- 36

build_internal_release_limits <- function(trending_results, shelf_life_months) {
	trending_results %>%
		mutate(
			critical_limit = dplyr::case_when(
				!is.na(lower_limit) & !is.na(upper_limit) ~ "two-sided",
				xor(!is.na(lower_limit), !is.na(upper_limit)) ~ "one-sided",
				TRUE ~ "none"
			),
			z_score_prediction = dplyr::case_when(
				critical_limit == "two-sided" ~ 1.96,
				critical_limit == "one-sided" ~ 1.645,
				TRUE ~ NA_real_
			),
			confidence_level = dplyr::case_when(
				critical_limit == "two-sided" ~ 0.95,
				critical_limit == "one-sided" ~ 0.90,
				TRUE ~ 0.95
			),
			t_critical = dplyr::case_when(
				critical_limit == "one-sided" ~ stats::qt(0.95, df = final_model_df),
				critical_limit == "two-sided" ~ stats::qt(0.975, df = final_model_df),
				TRUE ~ stats::qt(0.975, df = final_model_df)
			),
			slope_cl_lower_section5 = slope - t_critical * slope_se,
			slope_cl_upper_section5 = slope + t_critical * slope_se,
			predicted_change = slope * shelf_life_months,
			se_change = slope_se * shelf_life_months,
			safety_margin = z_score_prediction * sqrt(rmse^2 + se_change^2),
			release_limit_lower = dplyr::case_when(
				!is.na(lower_limit) & slope < 0 ~ lower_limit - predicted_change + safety_margin,
				!is.na(lower_limit) & slope >= 0 ~ lower_limit + safety_margin,
				TRUE ~ NA_real_
			),
			release_limit_upper = dplyr::case_when(
				!is.na(upper_limit) & slope > 0 ~ upper_limit - predicted_change - safety_margin,
				!is.na(upper_limit) & slope <= 0 ~ upper_limit - safety_margin,
				TRUE ~ NA_real_
			),
			release_limit_recommended = dplyr::case_when(
				slope < 0 & !is.na(release_limit_lower) ~ release_limit_lower,
				slope > 0 & !is.na(release_limit_upper) ~ release_limit_upper,
				abs(slope) <= 0.001 & !is.na(lower_limit) ~ release_limit_lower,
				abs(slope) <= 0.001 & !is.na(upper_limit) ~ release_limit_upper,
				TRUE ~ NA_real_
			),
			degradation_direction = dplyr::case_when(
				slope < -0.001 ~ "Decreasing",
				slope > 0.001 ~ "Increasing",
				TRUE ~ "Stable"
			),
			cl_label = dplyr::case_when(
				critical_limit == "one-sided" ~ "90%",
				critical_limit == "two-sided" ~ "95%",
				TRUE ~ "95%"
			)
		) %>%
		arrange(parameter, condition, packaging, strength_scope)
}

section5_output_dir <- file.path(output_dir, "section5_internal_release_limits")
dir.create(section5_output_dir, recursive = TRUE, showWarnings = FALSE)

internal_release_limits <- build_internal_release_limits(
	trending_results = final_trending_results,
	shelf_life_months = SECTION5_SHELF_LIFE
)

internal_release_limits_summary <- internal_release_limits %>%
	select(
		condition,
		packaging,
		parameter,
		strength_scope,
		batch_strength_scope,
		final_model,
		slope,
		slope_cl_lower = slope_cl_lower_section5,
		slope_cl_upper = slope_cl_upper_section5,
		cl_label,
		rmse,
		lower_limit,
		upper_limit,
		critical_limit,
		degradation_direction,
		predicted_change,
		safety_margin,
		release_limit_lower,
		release_limit_upper,
		release_limit_recommended
	)

message("Section 5 internal release limits created.")
message(sprintf("Section 5 shelf life target: %d months", SECTION5_SHELF_LIFE))
print(internal_release_limits_summary, n = nrow(internal_release_limits_summary))

internal_release_limits_path <- file.path(section5_output_dir, "internal_release_limits.csv")
internal_release_limits_summary_path <- file.path(section5_output_dir, "internal_release_limits_summary.csv")

internal_release_limits_saved <- safe_write_csv(
	internal_release_limits,
	internal_release_limits_path
)

internal_release_limits_summary_saved <- safe_write_csv(
	internal_release_limits_summary,
	internal_release_limits_summary_path
)

if (!isTRUE(internal_release_limits_saved) || !isTRUE(internal_release_limits_summary_saved)) {
	stop(
		"Internal release limit CSV files could not be saved. ",
		"The target files may be open or locked: ",
		section5_output_dir
	)
}

message("Section 5 outputs written to: ", section5_output_dir)

################################################################################
# Section 6: Shelf-Life Specification Calculation
# Projects specification limits at example shelf-life targets using the Section
# 3 trend results. Release inputs are derived from time-zero rows in the sample
# CSV so the section can run without an external release specification file.
################################################################################

SECTION6_SHELF_LIFE_MONTHS <- c(24, 36, 48)

section6_release_inputs <- stability_clean %>%
	filter(time == 0) %>%
	group_by(condition, packaging, parameter) %>%
	summarise(
		release_min = min(value, na.rm = TRUE),
		release_max = max(value, na.rm = TRUE),
		release_n = dplyr::n(),
		.groups = "drop"
	)

build_shelf_life_specification <- function(trending_results, release_inputs, shelf_life_months) {
	trending_rows <- trending_results %>%
		left_join(release_inputs, by = c("condition", "packaging", "parameter"))

	if (nrow(trending_rows) == 0) {
		stop("No final trending rows were available for Section 6 shelf-life calculation.")
	}

	if (any(is.na(trending_rows$release_min) | is.na(trending_rows$release_max))) {
		missing_release_rows <- trending_rows %>%
			filter(is.na(release_min) | is.na(release_max)) %>%
			distinct(condition, packaging, parameter)

		stop(
			"Section 6 release inputs are missing for one or more condition / packaging / parameter groups. Missing groups: ",
			paste(
				apply(missing_release_rows, 1, paste, collapse = " | "),
				collapse = "; "
			)
		)
	}

	dplyr::bind_rows(lapply(shelf_life_months, function(shelf_life_month) {
		trending_rows %>%
			mutate(
				shelf_life_months = shelf_life_month,
				adjusted_slope = dplyr::if_else(
					!is.na(slope_p_value) & slope_p_value >= 0.05,
					0,
					slope
				),
				adjusted_slope_lower_cl = dplyr::if_else(
					!is.na(slope_p_value) & slope_p_value >= 0.05,
					0,
					slope_lower_cl
				),
				adjusted_slope_upper_cl = dplyr::if_else(
					!is.na(slope_p_value) & slope_p_value >= 0.05,
					0,
					slope_upper_cl
				),
				spec_sidedness = dplyr::case_when(
					!is.na(lower_limit) & !is.na(upper_limit) ~ "two-sided",
					is.na(lower_limit) & !is.na(upper_limit) ~ "upper-only",
					!is.na(lower_limit) & is.na(upper_limit) ~ "lower-only",
					TRUE ~ "other"
				),
				z_value = dplyr::if_else(spec_sidedness == "two-sided", 1.96, 1.645),
				bounded_slope_upper_cl = dplyr::if_else(
					is.na(adjusted_slope_upper_cl),
					NA_real_,
					pmax(0, adjusted_slope_upper_cl)
				),
				bounded_slope_lower_cl = dplyr::if_else(
					is.na(adjusted_slope_lower_cl),
					NA_real_,
					pmin(0, adjusted_slope_lower_cl)
				),
				calculated_usl = dplyr::if_else(
					spec_sidedness %in% c("two-sided", "upper-only"),
					release_max + bounded_slope_upper_cl * shelf_life_months + z_value * rmse,
					NA_real_
				),
				calculated_lsl = dplyr::if_else(
					spec_sidedness %in% c("two-sided", "lower-only"),
					release_min + bounded_slope_lower_cl * shelf_life_months - z_value * rmse,
					NA_real_
				)
			)
	})) %>%
		arrange(parameter, condition, packaging, strength_scope, shelf_life_months)
}

section6_output_dir <- file.path(output_dir, "section6_shelf_life_specification")
dir.create(section6_output_dir, recursive = TRUE, showWarnings = FALSE)

section6_shelf_life_specification <- build_shelf_life_specification(
	trending_results = final_trending_results,
	release_inputs = section6_release_inputs,
	shelf_life_months = SECTION6_SHELF_LIFE_MONTHS
)

section6_release_inputs_path <- file.path(section6_output_dir, "release_inputs_example.csv")
section6_shelf_life_path <- file.path(section6_output_dir, "shelf_life_specification.csv")

section6_release_inputs_saved <- safe_write_csv(
	section6_release_inputs,
	section6_release_inputs_path
)

section6_shelf_life_saved <- safe_write_csv(
	section6_shelf_life_specification,
	section6_shelf_life_path
)

if (!isTRUE(section6_release_inputs_saved) || !isTRUE(section6_shelf_life_saved)) {
	stop(
		"Section 6 shelf-life CSV files could not be saved. ",
		"The target files may be open or locked: ",
		section6_output_dir
	)
}

message("Section 6 shelf-life specification created.")
print(section6_shelf_life_specification, n = nrow(section6_shelf_life_specification))
message("Section 6 outputs written to: ", section6_output_dir)

################################################################################
# Section 7: Plots
# Creates base-R trend plots by condition / packaging / parameter with one line
# per batch_strength and confidence ribbons from simple value ~ time fits.
# Plot sets are created for 12, 24, and 36 month windows to mirror the plotting
# pattern used in the reference plotting script.
################################################################################

section7_output_dir <- file.path(output_dir, "section7_plots")
dir.create(section7_output_dir, recursive = TRUE, showWarnings = FALSE)

parameter_labels <- c(
	tcl_assay = "TCL Assay %LC",
	xt_assay = "XT Assay %LC",
	water_content = "Water Content (%w/w)"
)

parameter_y_limits <- list(
	tcl_assay = c(90, 110),
	xt_assay = c(90, 110),
	water_content = c(0, 6)
)

preferred_strength_order <- c("50/20", "100/20", "125/30")

sanitize_filename <- function(x) {
	gsub("[^A-Za-z0-9_-]", "_", x)
}

order_strength_levels <- function(strength_values) {
	available_strengths <- unique(as.character(strength_values))
	ordered_strengths <- preferred_strength_order[preferred_strength_order %in% available_strengths]
	remaining_strengths <- sort(setdiff(available_strengths, ordered_strengths))
	c(ordered_strengths, remaining_strengths)
}

format_spec_limit_value <- function(value) {
	sprintf("%.1f", value)
}

fit_batch_strength_models <- function(data, regression_end_month = max(data$time, na.rm = TRUE)) {
	batch_groups <- split(data, data$batch_strength, drop = TRUE)

	model_results <- lapply(names(batch_groups), function(batch_strength_name) {
		batch_data <- batch_groups[[batch_strength_name]] %>%
			arrange(time)

		if (nrow(batch_data) < 2 || dplyr::n_distinct(batch_data$time) < 2) {
			return(list(
				summary = tibble::tibble(
					condition = dplyr::first(batch_data$condition),
					packaging = dplyr::first(batch_data$packaging),
					parameter = dplyr::first(batch_data$parameter),
					strength = dplyr::first(batch_data$strength),
					batch_strength = batch_strength_name,
					n_rows = nrow(batch_data),
					time_levels = dplyr::n_distinct(batch_data$time),
					intercept = NA_real_,
					slope = NA_real_,
					slope_p_value = NA_real_,
					r_squared = NA_real_,
					rmse = NA_real_,
					note = "Insufficient data for linear regression"
				),
				lines = NULL
			))
		}

		model <- stats::lm(value ~ time, data = batch_data)
		coefficient_summary <- summary(model)$coefficients
		line_time <- seq(min(batch_data$time), max(regression_end_month, max(batch_data$time)), by = 1)
		prediction_frame <- stats::predict(
			model,
			newdata = data.frame(time = line_time),
			interval = "confidence"
		)
		line_data <- tibble::tibble(
			condition = dplyr::first(batch_data$condition),
			packaging = dplyr::first(batch_data$packaging),
			parameter = dplyr::first(batch_data$parameter),
			strength = dplyr::first(batch_data$strength),
			batch_strength = batch_strength_name,
			time = line_time,
			predicted_value = as.numeric(prediction_frame[, "fit"]),
			confidence_lower = as.numeric(prediction_frame[, "lwr"]),
			confidence_upper = as.numeric(prediction_frame[, "upr"])
		)

		list(
			summary = tibble::tibble(
				condition = dplyr::first(batch_data$condition),
				packaging = dplyr::first(batch_data$packaging),
				parameter = dplyr::first(batch_data$parameter),
				strength = dplyr::first(batch_data$strength),
				batch_strength = batch_strength_name,
				n_rows = nrow(batch_data),
				time_levels = dplyr::n_distinct(batch_data$time),
				intercept = unname(stats::coef(model)[[1]]),
				slope = unname(stats::coef(model)[[2]]),
				slope_p_value = unname(coefficient_summary["time", "Pr(>|t|)"]),
				r_squared = summary(model)$r.squared,
				rmse = summary(model)$sigma,
				note = "OK"
			),
			lines = line_data
		)
	})

	list(
		summary = dplyr::bind_rows(lapply(model_results, `[[`, "summary")),
		lines = dplyr::bind_rows(lapply(model_results, `[[`, "lines"))
	)
}

plot_condition_packaging_parameter <- function(target_parameter, plot_source_data, line_source_data, plot_output_dir, plot_end_month, plot_file_suffix, target_condition, target_packaging) {
	plot_data <- plot_source_data %>%
		filter(parameter == target_parameter, time <= plot_end_month)
	line_data <- line_source_data %>%
		filter(parameter == target_parameter, time <= plot_end_month)

	if (nrow(plot_data) == 0) {
		return(invisible(NULL))
	}

	parameter_label <- if (target_parameter %in% names(parameter_labels)) {
		unname(parameter_labels[[target_parameter]])
	} else {
		target_parameter
	}
	strength_levels <- order_strength_levels(plot_data$strength)
	strength_colours <- grDevices::hcl.colors(max(length(strength_levels), 1), palette = "Dark 3")
	names(strength_colours) <- strength_levels
	spec_row <- spec_limits %>%
		filter(parameter == target_parameter)
	x_breaks <- if (plot_end_month <= 12) {
		seq(0, plot_end_month, by = 3)
	} else {
		seq(0, plot_end_month, by = 6)
	}
	x_limits <- c(0, plot_end_month)
	y_values <- c(
		plot_data$value,
		line_data$predicted_value,
		line_data$confidence_lower,
		line_data$confidence_upper,
		spec_row$lower_limit,
		spec_row$upper_limit
	)
	y_values <- y_values[!is.na(y_values)]

	if (length(y_values) == 0) {
		y_values <- c(0, 1)
	}

	y_limits <- if (target_parameter %in% names(parameter_y_limits)) {
		parameter_y_limits[[target_parameter]]
	} else {
		range(y_values)
	}
	y_axis_breaks <- pretty(y_limits)
	plot_path <- file.path(
		plot_output_dir,
		paste0(sanitize_filename(target_condition), "_", sanitize_filename(target_packaging), "_", target_parameter, plot_file_suffix, "_value_vs_time.png")
	)
	batch_strength_labels <- plot_data %>%
		distinct(batch_strength) %>%
		arrange(batch_strength) %>%
		pull(batch_strength)

	grDevices::png(plot_path, width = 1400, height = 650, res = 150)
	graphics::layout(matrix(c(1, 2), nrow = 1), widths = c(6.8, 2.0))
	graphics::par(mar = c(4, 4, 3, 1))
	graphics::plot(
		x_limits,
		y_limits,
		type = "n",
		xlab = "Time (months)",
		ylab = parameter_label,
		main = paste0(target_condition, " - ", target_packaging, " - ", parameter_label),
		xaxt = "n",
		yaxt = "n",
		xlim = x_limits,
		ylim = y_limits
	)
	graphics::axis(side = 1, at = x_breaks)
	graphics::axis(side = 2, at = y_axis_breaks, labels = sprintf("%.1f", y_axis_breaks), las = 1)

	if (nrow(spec_row) > 0 && !is.na(spec_row$upper_limit[[1]])) {
		graphics::abline(h = spec_row$upper_limit[[1]], col = "firebrick", lty = 3, lwd = 1.5)
	}

	if (nrow(spec_row) > 0 && !is.na(spec_row$lower_limit[[1]])) {
		graphics::abline(h = spec_row$lower_limit[[1]], col = "firebrick", lty = 3, lwd = 1.5)
	}

	for (batch_strength_name in batch_strength_labels) {
		batch_points <- plot_data %>%
			filter(batch_strength == batch_strength_name) %>%
			arrange(time)
		batch_lines <- line_data %>%
			filter(batch_strength == batch_strength_name) %>%
			arrange(time)
		strength_name <- dplyr::first(batch_points$strength)
		series_colour <- strength_colours[[strength_name]]
		series_fill <- grDevices::adjustcolor(series_colour, alpha.f = 0.18)

		if (nrow(batch_lines) > 1 && all(!is.na(batch_lines$confidence_lower)) && all(!is.na(batch_lines$confidence_upper))) {
			graphics::polygon(
				x = c(batch_lines$time, rev(batch_lines$time)),
				y = c(batch_lines$confidence_lower, rev(batch_lines$confidence_upper)),
				border = NA,
				col = series_fill
			)
		}

		if (nrow(batch_points) > 1) {
			graphics::lines(
				batch_points$time,
				batch_points$value,
				col = series_colour,
				lwd = 2.5
			)
		}

		graphics::points(
			batch_points$time,
			batch_points$value,
			pch = 19,
			col = series_colour
		)

		if (nrow(batch_lines) > 0) {
			graphics::lines(
				batch_lines$time,
				batch_lines$predicted_value,
				col = series_colour,
				lwd = 1.2
			)
		}
	}

	legend_labels <- strength_levels
	legend_colours <- unname(strength_colours[strength_levels])
	legend_lty <- rep(1, length(strength_levels))
	legend_pch <- rep(19, length(strength_levels))
	legend_lwd <- rep(2.5, length(strength_levels))

	if (nrow(spec_row) > 0 && any(!is.na(c(spec_row$lower_limit[[1]], spec_row$upper_limit[[1]])))) {
		spec_limit_labels <- character(0)

		if (!is.na(spec_row$lower_limit[[1]])) {
			spec_limit_labels <- c(spec_limit_labels, paste0("LSL = ", format_spec_limit_value(spec_row$lower_limit[[1]])))
		}

		if (!is.na(spec_row$upper_limit[[1]])) {
			spec_limit_labels <- c(spec_limit_labels, paste0("USL = ", format_spec_limit_value(spec_row$upper_limit[[1]])))
		}

		legend_labels <- c(legend_labels, spec_limit_labels)
		legend_colours <- c(legend_colours, rep("firebrick", length(spec_limit_labels)))
		legend_lty <- c(legend_lty, rep(3, length(spec_limit_labels)))
		legend_pch <- c(legend_pch, rep(NA, length(spec_limit_labels)))
		legend_lwd <- c(legend_lwd, rep(1.5, length(spec_limit_labels)))
	}

	graphics::par(mar = c(4, 0.5, 3, 1))
	graphics::plot.new()
	graphics::legend(
		"topleft",
		inset = c(0, 0),
		legend = legend_labels,
		col = legend_colours,
		lty = legend_lty,
		pch = legend_pch,
		lwd = legend_lwd,
		bty = "n",
		cex = 0.8,
		title = "Strength"
	)

	grDevices::dev.off()
	message("Plot written to: ", plot_path)
}

section7_plot_sets <- list(
	list(label = "12m", regression_end_month = 12, plot_end_month = 12, output_dir_name = "set_1_12m", file_suffix = "_12m"),
	list(label = "24m", regression_end_month = 24, plot_end_month = 24, output_dir_name = "set_2_24m", file_suffix = "_24m"),
	list(label = "36m", regression_end_month = 36, plot_end_month = 36, output_dir_name = "set_3_36m", file_suffix = "_36m")
)

section7_groups <- stability_clean %>%
	distinct(condition, packaging) %>%
	arrange(condition, packaging)

for (group_index in seq_len(nrow(section7_groups))) {
	target_condition <- section7_groups$condition[[group_index]]
	target_packaging <- section7_groups$packaging[[group_index]]
	target_plot_input <- stability_clean %>%
		filter(condition == target_condition, packaging == target_packaging)

	if (nrow(target_plot_input) == 0) {
		next
	}

	target_group_dir <- file.path(
		section7_output_dir,
		paste0(sanitize_filename(target_condition), "_", sanitize_filename(target_packaging))
	)
	dir.create(target_group_dir, recursive = TRUE, showWarnings = FALSE)

	grouped_plot_data <- split(
		target_plot_input,
		interaction(target_plot_input$parameter, drop = TRUE),
		drop = TRUE
	)

	plot_targets <- target_plot_input %>%
		distinct(parameter) %>%
		arrange(parameter) %>%
		pull(parameter)

	for (plot_set in section7_plot_sets) {
		plot_set_output_dir <- file.path(target_group_dir, plot_set$output_dir_name)
		dir.create(plot_set_output_dir, recursive = TRUE, showWarnings = FALSE)

		model_results <- lapply(
			grouped_plot_data,
			function(dataset) fit_batch_strength_models(dataset, regression_end_month = plot_set$regression_end_month)
		)
		regression_summary <- dplyr::bind_rows(lapply(model_results, `[[`, "summary")) %>%
			arrange(parameter, strength, batch_strength)
		regression_lines <- dplyr::bind_rows(lapply(model_results, `[[`, "lines")) %>%
			arrange(parameter, strength, batch_strength, time)

		safe_write_csv(target_plot_input, file.path(plot_set_output_dir, "plot_input_data.csv"))
		safe_write_csv(regression_summary, file.path(plot_set_output_dir, "batch_strength_regression_summary.csv"))
		safe_write_csv(regression_lines, file.path(plot_set_output_dir, "batch_strength_regression_lines.csv"))

		for (target_parameter in plot_targets) {
			plot_condition_packaging_parameter(
				target_parameter = target_parameter,
				plot_source_data = target_plot_input,
				line_source_data = regression_lines,
				plot_output_dir = plot_set_output_dir,
				plot_end_month = plot_set$plot_end_month,
				plot_file_suffix = plot_set$file_suffix,
				target_condition = target_condition,
				target_packaging = target_packaging
			)
		}

		message(target_condition, " / ", target_packaging, " plot set written to: ", plot_set_output_dir)
	}
}

message("Section 7 plot outputs written to: ", section7_output_dir)
