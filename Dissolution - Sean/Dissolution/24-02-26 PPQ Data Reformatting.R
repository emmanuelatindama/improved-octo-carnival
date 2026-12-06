#### PPQ DATA (20-02-26) Formatting 
library(readxl)
library(dplyr)
library(stringr)

PPQ <- read_excel("Mezigdomide - CELabs extract - 20-Feb-2026.xlsx")

PPQ_sub = PPQ %>% select(BATCH_DESCRIPTION, PRODUCT, TIMEPOINT, CONDITION, PACKAGING_DESC, FORMATTED_ENTRY)

colnames(PPQ_sub) <- c('Batch', 'Strength', 'Time', 'Condition', 'Packaging', 'Result')

PPQ_sub <- PPQ_sub %>%
  # Remove underscores from Condition
  mutate(Condition = str_remove(Condition, "_")) %>%
  # Simplify Packaging and filter to only Blister and Bottles
  mutate(Packaging = case_when(
    str_detect(Packaging, "Blister Formpack Dessiflex") ~ "Blister",
    str_detect(Packaging, "HDPE square bottle") ~ "Bottles",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(Packaging)) %>%
  # Convert Time to numeric (handle both TP0 and M## formats)
  mutate(Time = case_when(
    str_detect(Time, "^TP") ~ as.numeric(str_remove(Time, "TP")),
    str_detect(Time, "^M") ~ as.numeric(str_remove(Time, "M")),
    TRUE ~ as.numeric(Time)
  )) %>%
  # Extract strength after underscore, convert to lowercase, then reformat
  mutate(Strength = tolower(str_extract(Strength, "(?<=_).*"))) %>%
  mutate(Strength = str_replace(Strength, "(\\d+)(mg)", "\\1.0-\\2")) %>%
  # Replace NA in Condition with "Initial"
  mutate(Condition = if_else(is.na(Condition), "Initial", Condition))

# Get Initial rows
initial_rows <- PPQ_sub %>% filter(Condition == "Initial")

# Get unique conditions for each packaging type (excluding Initial)
other_conditions_by_packaging <- PPQ_sub %>%
  filter(Condition != "Initial") %>%
  distinct(Packaging, Condition)

# Replicate initial rows: for each packaging type, replicate across its conditions
replicated <- initial_rows %>%
  left_join(
    other_conditions_by_packaging %>% select(Packaging, Condition),
    by = "Packaging",
    relationship = "many-to-many"
  ) %>%
  select(-Condition.x) %>%
  rename(Condition = Condition.y)

# Bind the replicated rows to the original dataframe
PPQ_sub <- bind_rows(PPQ_sub, replicated) %>%
  # Recalculate Vessel numbers after adding new rows
  group_by(Batch, Strength, Time, Condition, Packaging) %>%
  mutate(Vessel = row_number()) %>%
  ungroup()

# View the result
PPQ_sub


writexl::write_xlsx(PPQ_sub, "20-Feb-26-PPQ-formatted.xlsx")











