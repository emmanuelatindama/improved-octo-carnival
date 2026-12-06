############################
LTSS_PPQ_Combined_13_02_25 <- read_excel("LTSS_PPQ_Combined_13_02_25.xlsx")
library(dplyr)
library(stringr)

LTSS_PPQ_Combined_13_02_25 <- LTSS_PPQ_Combined_13_02_25 %>%
  mutate(
    Strength = str_extract(Strength, "\\d+\\.\\d+-mg")
  )


unique(LTSS_PPQ_Combined_13_02_25$Strength)

# Step 1: Extract Initial rows
initial_rows <- LTSS_PPQ_Combined_13_02_25 %>% 
  filter(Condition == "Initial")

# Step 2: Identify other conditions, within each Group
other_conditions <- LTSS_PPQ_Combined_13_02_25 %>%
  filter(Condition != "Initial") %>%
  distinct(Group, Condition)

# Step 3: For each Group/Condition, replicate initial_rows
new_initial_rows <- initial_rows %>%
  # Cross join with other conditions by Group
  inner_join(other_conditions, by = "Group") %>%
  # Replace Condition and Time (Time=0)
  mutate(
    Condition = Condition.y, # take Condition from other_conditions
    Time = 0
  ) %>%
  select(names(LTSS_PPQ_Combined_13_02_25))     # match original columns

# Step 4: Bind and deduplicate
LTSS_PPQ_Combined_13_02_25_expanded <- LTSS_PPQ_Combined_13_02_25 %>%
  bind_rows(new_initial_rows) %>%
  distinct()     # optional: removes exact duplicates

LTSS_PPQ_Combined_13_02_25_expanded = LTSS_PPQ_Combined_13_02_25_expanded %>% filter(Condition != "Initial")


LTSS_PPQ_Combined_13_02_25 <- LTSS_PPQ_Combined_13_02_25_expanded %>%
  mutate(
    Vessel = str_extract(Tests, "\\d+$") # Extracts numbers at end of string
  )

write.xlsx(LTSS_PPQ_Combined_13_02_25, "Final_Data_13_02_26.xlsx")


