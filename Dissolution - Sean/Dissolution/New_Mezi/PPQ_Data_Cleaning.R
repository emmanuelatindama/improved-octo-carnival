library(dplyr)
library(dplyr)
library(tidyr)

data = read_excel("/mnt/Celabs export_05_02_26.xlsx", sheet = "PPQ stab results")

data_sub <- data %>%
  select(BATCH, TIMEPOINT, CONDITION, STRENGTH, PACKAGING, ANALYSIS, `%dissolved`)

Bottle21ct <- data_sub %>%
  filter(PACKAGING == "Bottle 21ct")

Bottle14ct <- data_sub %>%
  filter(PACKAGING == "Bottle 14ct")

Blister <- data_sub %>%
  filter(PACKAGING == "Blister")

unique(Blister$CONDITION)


############ Bottle 14ct ######################################################


########### Bottle 21ct ########################################################


Bottle21ct <- data_sub %>%
  filter(PACKAGING == "Bottle 21ct")


# Find non-Initial CONDITION values
other_conditions <- setdiff(unique(Bottle21ct$CONDITION), "Initial")

# Get Initial rows
initial_rows <- Bottle21ct %>% filter(CONDITION == "Initial")

# Repeat Initial rows for all other CONDITIONS
repeated_initials <- initial_rows %>%
  slice(rep(1:n(), each = length(other_conditions))) %>%
  mutate(CONDITION = rep(other_conditions, times = nrow(initial_rows)))


#Bottle21ct_final <- Bottle21ct %>% filter(CONDITION != "Initial")

Bottle21ct_final <- Bottle21ct %>%
  filter(CONDITION != "Initial") %>%
  bind_rows(repeated_initials)

unique(Bottle21ct_final$CONDITION)






##### Blister ##################################################################

Blister <- data_sub %>%
  filter(PACKAGING == "Blister")

# Find non-Initial CONDITION values
other_conditions <- setdiff(unique(Blister$CONDITION), "Initial")

# Get Initial rows
initial_rows <- Blister %>% filter(CONDITION == "Initial")

# Repeat Initial rows for all other CONDITIONS
repeated_initials <- initial_rows %>%
  slice(rep(1:n(), each = length(other_conditions))) %>%
  mutate(CONDITION = rep(other_conditions, times = nrow(initial_rows)))

#Blister_final <- Blister %>% filter(CONDITION != "Initial")

Blister_final <- Blister %>%
  filter(CONDITION != "Initial") %>%
  bind_rows(repeated_initials)

unique(Blister_final$CONDITION)

##### Combined ################################################################


PPQ_Blister_and_Bottle = rbind(Blister_final, Bottle21ct_final)

unique(PPQ_Blister_and_Bottle$CONDITION)


writexl::write_xlsx(PPQ_Blister_and_Bottle, "/mnt/New_Mezi/PPQ_Blister_and_Bottle_05_02_26.xlsx")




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

writexl::write_xlsx(combined, "/mnt/PPQ_and_LTSS_Combined_05_02_26.xlsx")







