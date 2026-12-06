library(readxl)
library(dplyr)



data = read_excel("/mnt/Aba J Vial Thaw/AbaJ Inoc Expansion LSCC Flasks1.xlsx")


# remove the first 9 rows, as these are excluded in the original JMP file
data = data[-c(1:9),]

colnames(data)

passage1 <- data %>%
  filter(
    `Passage Count` == 1,
    `Culture Volume (mL)` == 34,
    `Passage Duration (h)` == 72
  ) %>%
  mutate(`M17IB-T Media.Final Check.Final pH Check` = as.factor(`M17IB-T Media.Final Check.Final pH Check`))

passage1

summary_stats <- passage1  %>%
  group_by(`M17IB-T Media.Final Check.Final pH Check`) %>%
  summarise(
    Mean_Final_Cell_Viability = mean(`Final Cell Viability`, na.rm = TRUE),
    SD_Final_Cell_Viability   = sd(`Final Cell Viability`, na.rm = TRUE),
    Mean_Final_VCD            = mean(`Final VCD`, na.rm = TRUE),
    SD_Final_VCD              = sd(`Final VCD`, na.rm = TRUE),
    Mean_Initial_VCD          = mean(`Initial VCD`, na.rm = TRUE),
    SD_Initial_VCD            = sd(`Initial VCD`, na.rm = TRUE),
    Mean_Doubling_Time        = mean(`Doubling Time`, na.rm = TRUE),
    SD_Doubling_Time          = sd(`Doubling Time`, na.rm = TRUE),
    N                         = n()
  )
print(summary_stats)


overall_stats <- passage1 %>%
  summarise(
    SD_Final_Cell_Viability = sd(`Final Cell Viability`, na.rm = TRUE),
    SD_Final_VCD            = sd(`Final VCD`, na.rm = TRUE),
    SD_Initial_VCD          = sd(`Initial VCD`, na.rm = TRUE),
    SD_Doubling_Time        = sd(`Doubling Time`, na.rm = TRUE),
    N                       = n()
  )
print(overall_stats)

names(passage1)

# Remove levels with only one observation
media_counts <- table(passage1$`M17IB-T Media.Final Check.Final pH Check`)
valid_media_lots <- names(media_counts[media_counts > 1])
filtered_passage <- subset(passage1, `M17IB-T Media.Final Check.Final pH Check` %in% valid_media_lots)


# Use make.names to ensure all column names are valid for formulas
names(filtered_passage) <- make.names(names(filtered_passage))

# Refit the model using the new column names
anova_viability_filtered <- aov(Final.Cell.Viability ~ M17IB.T.Media.Final.Check.Final.pH.Check, data = filtered_passage)

# Check summary to confirm
summary(anova_viability_filtered)

# Now try TukeyHSD again
TukeyHSD(anova_viability_filtered)



# Final VCD
anova_final_vcd <- aov(Final.VCD ~ M17IB.T.Media.Final.Check.Final.pH.Check, data = filtered_passage)
summary(anova_final_vcd)
TukeyHSD(anova_viability_filtered)

# Initial VCD
anova_initial_vcd <- aov(Initial.VCD ~ M17IB.T.Media.Final.Check.Final.pH.Check, data = filtered_passage)
summary(anova_initial_vcd)

# Doubling Time
anova_doubling_time <- aov(Doubling.Time ~ M17IB.T.Media.Final.Check.Final.pH.Check, data = filtered_passage)
summary(anova_doubling_time)


# Calculate SD for Final.VCD and Final.Cell.Viability by media lot
library(dplyr)
sd_summary <- filtered_passage %>%
  group_by(M17IB.T.Media.Final.Check.Final.pH.Check) %>%
  summarise(
    n = n(),
    SD_Final_VCD = sd(Final.VCD, na.rm = TRUE),
    SD_Final_Viability = sd(Final.Cell.Viability, na.rm = TRUE)
  )

print(sd_summary)

# Calculate the mean of these standard deviations (across all lots)
mean_SD_Final_VCD <- mean(sd_summary$SD_Final_VCD, na.rm = TRUE)
mean_SD_Final_Viability <- mean(sd_summary$SD_Final_Viability, na.rm = TRUE)

cat("\nMean SD of Final VCD across lots:", mean_SD_Final_VCD, "\n")
cat("Mean SD of Final Cell Viability across lots:", mean_SD_Final_Viability, "\n")


