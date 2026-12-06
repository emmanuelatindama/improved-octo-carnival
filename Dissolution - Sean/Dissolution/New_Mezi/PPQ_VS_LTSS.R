library(ggplot2)


#### Is the PPQ data similar/comparable/equivalent to the LTSS data? ###########

PPQ = read_excel("/mnt/New_Mezi/PPQ_Blister_and_Bottle_03_02_26.xlsx") 
LTSS = read_excel("Bottle_&amp;_Blister_Dissolution_SO (2).xlsx")

colnames(PPQ) <- c("Batch", 'Time', 'Condition', 'Strength', 'Packaging', 'Analysis', "Dissolution")

PPQ$Packaging[PPQ$Packaging == "Bottle 21ct"] <- "Bottle"

PPQ$Group = "PPQ"
LTSS$Group = "LTSS"

LTSS = LTSS %>% select(!Vessel)

combined = rbind(LTSS, PPQ)

combined = combined %>% 
  filter(Condition %in% c("25C60RH", "30C75RH", "40C75RH"))

writexl::write_xlsx(combined, "/mnt/New_Mezi/PPQ_and_LTSS_Combined.xlsx")



# Scatter plot -- overlay groups, facet wrap Condition
ggplot(combined, aes(x = Time, y = Dissolution, color = Group, shape = Group)) +
  geom_point(position = position_jitter(width = 0.1, height = 0), alpha = 0.7) +
  facet_grid(Condition ~ Packaging) +
  labs(
    title = "Dissolution Results: LTSS vs PPQ",
    subtitle = "Overlay by Group, Facet-wrapped by Condition and Packaging",
    x = "Timepoint (months)",
    y = "Dissolution (%)"
  ) +
  scale_color_manual(values = c("LTSS" = "#0072B2", "PPQ" = "#E69F00")) +
  scale_shape_manual(values = c("LTSS" = 16, "PPQ" = 17)) +
  theme_minimal(base_family = "Segoe UI") +
  theme(
    strip.text = element_text(size = 12, face = "plain"),  # Not bold
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 12),
    plot.title = element_text(size = 13, margin = margin(b = 6)),
    plot.subtitle = element_text(size = 11, margin = margin(b = 9))
  )

#### Visualising overall trends per condition
# For Bottle
data_bottle <- subset(combined, Packaging == "Bottle")

# For Blister
data_blister <- subset(combined, Packaging == "Blister")

p_bottle <- ggplot(data_bottle, aes(x = Time, y = Dissolution, color = Group, shape = Group)) +
  geom_point(position = position_jitter(width = 0.1), alpha = 0.7) +
  facet_wrap(~Condition) +
  labs(
    title = "Dissolution Results (Bottle Packaging)",
    x = "Timepoint (months)",
    y = "Dissolution (%)"
  ) +
  scale_color_manual(values = c("LTSS" = "#0072B2", "PPQ" = "#E69F00")) +
  scale_shape_manual(values = c("LTSS" = 16, "PPQ" = 17)) +
  theme_bw(base_family = "Segoe UI") +
  theme(strip.text = element_text(size = 12, face = "plain"))

p_bottle

p_blister <- ggplot(data_blister, aes(x = Time, y = Dissolution, color = Group, shape = Group)) +
  geom_point(position = position_jitter(width = 0.1), alpha = 0.7) +
  stat_summary(fun = mean, geom = "line", aes(group = interaction(Group, Batch)), size = 0.8) +
  facet_wrap(~Condition) +
  labs(
    title = "Dissolution Results (Blister Packaging)",
    x = "Timepoint (months)",
    y = "Dissolution (%)"
  ) +
  scale_color_manual(values = c("LTSS" = "#0072B2", "PPQ" = "#E69F00")) +
  scale_shape_manual(values = c("LTSS" = 16, "PPQ" = 17)) +
  theme_minimal(base_family = "Segoe UI") +
  theme(strip.text = element_text(size = 12, face = "plain"))

p_blister





#### For the Bottle at 40C75RH, is the current PPQ data comparable to the LTSS #####

subset_data <- subset(combined, Packaging == "Blister" & Condition == "40C75RH")

# Convert Dissolution and Time to numeric
subset_data$Dissolution <- as.numeric(subset_data$Dissolution)
subset_data$Time <- as.numeric(subset_data$Time)


# limit to max PPQ time points: 
subset_data <- subset_data[subset_data$Time <= 3, ]



summary_stats <- subset_data %>%
  group_by(Group, Time) %>%
  summarise(
    n = n(),
    Mean = mean(Dissolution, na.rm = TRUE),
    SD = sd(Dissolution, na.rm = TRUE)
  )

print(summary_stats)

wilcox_results <- subset_data %>%
  group_by(Time) %>%
  summarise(
    p_value = wilcox.test(Dissolution ~ Group)$p.value
  )
print(wilcox_results)




ggplot(subset_data, aes(x = Group, y = Dissolution)) +
  geom_violin() + 
  geom_jitter(aes(color = Group), width = 0.4, alpha = 0.7) +
  facet_wrap(~Time) +
  labs(
    title = "Dissolution Distribution at 40°C/75%RH (Bottle)",
    x = "Group",
    y = "Dissolution (%)"
  ) +
  scale_fill_manual(values = c("LTSS" = "#0072B2", "PPQ" = "#E69F00")) +
  theme_bw(base_family = "Segoe UI")
