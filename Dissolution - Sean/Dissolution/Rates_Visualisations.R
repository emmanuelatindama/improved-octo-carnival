####### Plotting Rates #########################################################

# Example: Assume 'batch_rates_bayes' is your dataframe
dat <- main_outputs_40$results$`Bottle|40C75RH|ALL_Time1`$batch_rates_bayes$Probability_of_Final_Progression_Conditional



dat

# Gather relevant probability columns
long_dat <- dat %>%
  select(Batch, Q,
         Probability_of_Progressing_to_Stage2_Unconditional,
         Probability_of_Progressing_to_Stage3_Unconditional,
         Probability_of_Final_Progression_Unconditional, 
         Probability_of_Progressing_to_Stage3_Conditional, 
         Probability_of_Final_Progression_Conditional) %>%
  pivot_longer(
    cols = starts_with("Probability_"),
    names_to = "Stage",
    values_to = "Rate"
  )

long_dat

# Optional: Clean stage names for axis/legend
long_dat <- long_dat %>%
  mutate(Stage = recode(Stage,
                        Probability_of_Progressing_to_Stage2_Unconditional = "S1 Failure",
                        Probability_of_Progressing_to_Stage3_Unconditional = "S2 Failure",
                        Probability_of_Final_Progression_Unconditional     = "S3 Failure",
                        Probability_of_Progressing_to_Stage3_Conditional = "S2 Failure Given S1 Failure", 
                        Probability_of_Final_Progression_Conditional = "S3 Failure Given S2 & S1 Failure"
  ))



# Is it possible to set automatic bin widths (and different bin widths per Stage) as my S2 and S3 failure rates are at much different scales to the S1 Failure rate

plot_data = long_dat[long_dat$Stage %in% c("S1 Failure", "S2 Failure", "S3 Failure"),]

plot_data_80 = long_dat %>% filter(Q == 80)

ggplot(plot_data_80, aes(x = Rate)) +
  geom_histogram(binwidth = 1.5, boundary = 0, color = "white", fill = "#0072B2") +
  facet_grid(Q ~ Stage, labeller = label_both, scales = "free_x") +
  labs(
    title = "Distribution of Progression Probabilities by Stage and Q Value",
    x = "Probability of Progression (%)",
    y = "Number of Batches"
  ) +
  theme_bw(base_size = 11, base_family = "Segoe UI")



##### stage failures, automatic bin widths ##################################


library(ggplot2)
library(dplyr)

# This function will create a list of stage-specific histograms with auto binwidth
auto_binwidth_histograms <- function(df, rate_col = "Rate", stage_col = "Stage", 
                                     min_bins = 8, max_bins = 24,
                                     title_base = "Distribution of Progression \nProbabilities by Stage at Q=80") {
  # Output: list of ggplot objects, one per stage
  
  stages <- unique(df[[stage_col]])
  plots <- vector("list", length(stages))
  names(plots) <- stages
  
  for (s in stages) {
    sub_df <- df[df[[stage_col]] == s, ]
    x <- sub_df[[rate_col]]
    
    # Freedman-Diaconis rule (default in ggplot): binwidth = 2 * IQR(x) / length(x)^(1/3)
    n <- length(x)
    iqr <- IQR(x, na.rm = TRUE)
    bw_fd <- if (iqr > 0) 2 * iqr / (n^(1/3)) else (max(x, na.rm=TRUE) - min(x, na.rm=TRUE)) / min_bins
    
    # Clamp the binwidth if data are tightly clustered or too sparse
    bw <- pmax(bw_fd, (max(x, na.rm=TRUE) - min(x, na.rm=TRUE)) / max_bins, na.rm = TRUE)
    
    # Use bw_fd or range/max_bins if IQR is zero, and don't allow zero or negative binwidths
    if (bw <= 0) bw <- 1
    
    plots[[s]] <- ggplot(sub_df, aes_string(x = rate_col)) +
      geom_histogram(binwidth = bw, color = "white", fill = "#0072B2", boundary = 0) +
      labs(
        title = paste0(title_base, ": ", s),
        x = "Probability of Progression (%)",
        y = "Number of Batches"
      ) +
      theme_bw(base_size = 11, base_family = "Segoe UI") +
      theme(plot.title = element_text(size = 13, family = "Segoe UI"))
  }
  return(plots)
}

# Usage example with your plot_data_80
plots <- auto_binwidth_histograms(plot_data_80, rate_col = "Rate", stage_col = "Stage")

# To display one:
print(plots[[1]])   # For S1 Failure
print(plots[[2]])   # For S2 Failure
print(plots[[3]])
print(plots[[4]])
print(plots[[5]]) # For S3 Failure

# Or all in a grid using patchwork, if installed:
library(patchwork)
wrap_plots(plots)

######## Intuitive conditional rates, Sankey Diagram ###########################################

#install.packages('networkD3')
library(networkD3)

# Example: Assume 'batch_rates_bayes' is your dataframe
dat = main_outputs_40$results$`Bottle|40C75RH|ALL_Time1`$general_risk



# Gather relevant probability columns
long_dat <- dat %>%
  select(Q,
         Probability_of_Progressing_to_Stage2_Unconditional_general,
         Probability_of_Progressing_to_Stage3_Unconditional_general,
         Probability_of_Final_Progression_Unconditional_general, 
         Probability_of_Progressing_to_Stage3_Conditional_general, 
         Probability_of_Final_Progression_Conditional_general) %>%
  pivot_longer(
    cols = starts_with("Probability_"),
    names_to = "Stage",
    values_to = "Rate"
  )

# Optional: Clean stage names for axis/legend
long_dat <- long_dat %>%
  mutate(Stage = recode(Stage,
                        Probability_of_Progressing_to_Stage2_Unconditional_general = "S1 Failure",
                        Probability_of_Progressing_to_Stage3_Unconditional_general = "S2 Failure",
                        Probability_of_Final_Progression_Unconditional_general     = "S3 Failure",
                        Probability_of_Progressing_to_Stage3_Conditional_general = "S2 Failure Given S1 Failure", 
                        Probability_of_Final_Progression_Conditional_general = "S3 Failure Given S2 & S1 Failure"
  ))


long_dat

library(dplyr)

rates_80 <- long_dat %>% filter(Q == 80)
r_s1_fail <- rates_80 %>% filter(Stage == "S1 Failure") %>% pull(Rate) / 100         # 25.5 -> 0.255
r_s2_fail_given_s1 <- rates_80 %>% filter(Stage == "S2 Failure Given S1 Failure") %>% pull(Rate) / 100  # 0.721 -> 0.00721
r_s3_fail_given_s2_s1 <- rates_80 %>% filter(Stage == "S3 Failure Given S2 & S1 Failure") %>% pull(Rate) / 100 # 0

N <- 7600

n_s1_fail = round(N * r_s1_fail, 0)                 # 1938
n_s1_success = N - n_s1_fail                        # 5662

n_s2_fail_given_s1 = round(n_s1_fail * r_s2_fail_given_s1, 0)   # 14
n_s2_success_given_s1 = n_s1_fail - n_s2_fail_given_s1          # 1924

n_s3_fail_given_s2_s1 = round(n_s2_fail_given_s1 * r_s3_fail_given_s2_s1, 0)    # 0
n_s3_success_given_s2_s1 = n_s2_fail_given_s1 - n_s3_fail_given_s2_s1           # 14


#install.packages('ggalluvial')
library(ggalluvial)

# Node names
nodes <- data.frame(name = c("7600 Simulated Batches", 
                             "Fail S1", "Pass S1",
                             "Fail S2 (given S1 Fail)", "Pass S2 (given S1 Fail)"))

links <- data.frame(
  source = c(0, 0,   # Initial to S1 results
             1, 1),  # S1 Fail to S2 results
  target = c(1, 2,
             3, 4),
  value  = c(n_s1_fail, n_s1_success,
             n_s2_fail_given_s1, n_s2_success_given_s1)
)

# Custom colors for groups
my_color <- 'd3.scaleOrdinal()
           .domain(["Fail S1","Pass S1","Fail S2 (given S1 Fail)","Pass S2 (given S1 Fail)"])
           .range(["#f8766d","#7CAE00","#00BFC4","#C77CFF"])'

# Sankey plot
sankeyNetwork(Links = links, Nodes = nodes,
              Source = "source", Target = "target",
              Value = "value", NodeID = "name",
              fontSize = 16, nodeWidth = 40,
              sinksRight = FALSE,
              colourScale = my_color)

