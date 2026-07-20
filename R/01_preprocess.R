###############################################################
# Diabetes Readmission Prediction
# File: 01_preprocess.R
###############################################################

#############################
# Load Libraries
#############################

library(tidyverse)
library(here)
library(janitor)

#############################
# Create Output Directories
#############################

dir.create(here("data"), showWarnings = FALSE)
dir.create(here("results"), showWarnings = FALSE)
dir.create(here("results", "tables"), showWarnings = FALSE)

#############################
# Load Dataset
#############################

diabetes <- read_csv(
  here("data", "diabetic_data.csv"),
  show_col_types = FALSE
)

cat("Dataset Loaded Successfully\n")

#############################
# Clean Column Names
#############################

diabetes <- diabetes %>%
  clean_names()

#############################
# Replace '?' with NA
#############################

diabetes <- diabetes %>%
  mutate(
    across(
      where(is.character),
      ~na_if(.x, "?")
    )
  )

#############################
# Missing Value Summary
#############################

missing_summary <- tibble(
  Variable = names(diabetes),
  Missing = colSums(is.na(diabetes)),
  MissingPercent = round(
    colMeans(is.na(diabetes)) * 100,
    2
  )
)

write_csv(
  missing_summary,
  here(
    "results",
    "tables",
    "missing_summary.csv"
  )
)

#############################
# Remove Weight Column
#############################

if("weight" %in% names(diabetes)){
  
  diabetes <- diabetes %>%
    select(-weight)
  
}

#############################
# Duplicate Check
#############################

duplicate_patients <-
  sum(duplicated(diabetes$patient_nbr))

duplicate_encounters <-
  sum(duplicated(diabetes$encounter_id))

cat(
  "Duplicate Patients:",
  duplicate_patients,
  "\n"
)

cat(
  "Duplicate Encounters:",
  duplicate_encounters,
  "\n"
)

#############################
# Create Binary Target
#############################

diabetes <- diabetes %>%
  mutate(
    
    readmitted_binary = if_else(
      
      readmitted == "<30",
      
      "Yes",
      
      "No"
      
    )
    
  )

#############################
# Reorder Columns
#############################

diabetes <- diabetes %>%
  relocate(
    readmitted_binary,
    .after = readmitted
  )

#############################
# Dataset Summary
#############################

capture.output(
  
  summary(diabetes),
  
  file = here(
    
    "results",
    "tables",
    "dataset_summary.txt"
    
  )
  
)

#############################
# Save Clean Dataset
#############################

saveRDS(
  
  diabetes,
  
  here(
    "data",
    "diabetes_clean.rds"
  )
  
)

write_csv(
  
  diabetes,
  
  here(
    "data",
    "diabetes_clean.csv"
  )
  
)

#############################
# Finished
#############################

cat("\n=========================================\n")
cat("Preprocessing Completed Successfully\n")
cat("=========================================\n")

cat("\nFiles Created:\n")

cat("✔ diabetes_clean.rds\n")
cat("✔ diabetes_clean.csv\n")
cat("✔ missing_summary.csv\n")
cat("✔ dataset_summary.txt\n")