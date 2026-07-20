###############################################################
# Diabetes Readmission Prediction
# File: 02_feature_engineering.R
###############################################################

library(tidyverse)
library(here)
library(caret)
library(forcats)

set.seed(123)

###############################################################
# Create folders
###############################################################

dir.create(here("data"), showWarnings = FALSE)
dir.create(here("results"), showWarnings = FALSE)
dir.create(here("results","tables"), showWarnings = FALSE)

###############################################################
# Load cleaned data
###############################################################

diabetes <- readRDS(
  here("data","diabetes_clean.rds")
)

###############################################################
# Remove identifiers
###############################################################

diabetes <- diabetes %>%
  select(
    -encounter_id,
    -patient_nbr,
    -readmitted
  )

###############################################################
# Replace missing character values
###############################################################

char_cols <- names(diabetes)[sapply(diabetes,is.character)]

for(col in char_cols){
  
  diabetes[[col]][is.na(diabetes[[col]])] <- "Unknown"
  
}

###############################################################
# Convert to factors
###############################################################

diabetes <- diabetes %>%
  mutate(across(where(is.character),as.factor))

###############################################################
# Reduce high-cardinality diagnosis variables
###############################################################

diabetes <- diabetes %>%
  
  mutate(
    
    diag_1 = fct_lump_n(diag_1,n=20),
    
    diag_2 = fct_lump_n(diag_2,n=20),
    
    diag_3 = fct_lump_n(diag_3,n=20),
    
    medical_specialty =
      fct_lump_n(
        medical_specialty,
        n=25
      )
    
  )

###############################################################
# Reduce other categorical variables
###############################################################

factor_cols <-
  names(diabetes)[sapply(diabetes,is.factor)]

factor_cols <-
  setdiff(
    factor_cols,
    c(
      "diag_1",
      "diag_2",
      "diag_3",
      "medical_specialty",
      "readmitted_binary"
    )
  )

for(col in factor_cols){
  
  diabetes[[col]] <-
    fct_lump_min(
      diabetes[[col]],
      min=100
    )
  
}

###############################################################
# Target
###############################################################

diabetes$readmitted_binary <-
  factor(
    diabetes$readmitted_binary,
    levels=c("No","Yes")
  )

###############################################################
# Near Zero Variance
###############################################################

nzv <-
  nearZeroVar(
    diabetes,
    saveMetrics=TRUE
  )

remove_cols <-
  rownames(
    nzv[nzv$nzv,]
  )

if(length(remove_cols)>0){
  
  diabetes <-
    diabetes %>%
    select(
      -all_of(remove_cols)
    )
  
}

write_csv(
  
  nzv,
  
  here(
    "results",
    "tables",
    "near_zero_variance.csv"
  )
  
)

###############################################################
# Split
###############################################################

index <-
  createDataPartition(
    diabetes$readmitted_binary,
    p=.80,
    list=FALSE
  )

train <- diabetes[index,]

test <- diabetes[-index,]

###############################################################
# Ensure identical factor levels
###############################################################

factor_cols <-
  names(train)[
    sapply(train,is.factor)
  ]

for(col in factor_cols){
  
  test[[col]] <-
    factor(
      
      test[[col]],
      
      levels=
        levels(
          train[[col]]
        )
      
    )
  
}

###############################################################
# Save datasets
###############################################################

saveRDS(
  
  train,
  
  here(
    "data",
    "training.rds"
  )
  
)

saveRDS(
  
  test,
  
  here(
    "data",
    "testing.rds"
  )
  
)

write_csv(
  
  diabetes,
  
  here(
    "data",
    "diabetes_model.csv"
  )
  
)

###############################################################
# Feature summary
###############################################################

feature_summary <-
  
  tibble(
    
    Variable=names(diabetes),
    
    Type=
      sapply(
        diabetes,
        class
      )
    
  )

write_csv(
  
  feature_summary,
  
  here(
    "results",
    "tables",
    "feature_summary.csv"
  )
  
)

###############################################################
# Class distribution
###############################################################

class_distribution <-
  
  diabetes %>%
  
  count(
    readmitted_binary
  )

write_csv(
  
  class_distribution,
  
  here(
    "results",
    "tables",
    "class_distribution.csv"
  )
  
)

###############################################################
# Finished
###############################################################

cat("\n====================================\n")
cat("Feature Engineering Complete\n")
cat("====================================\n")

cat("\nFiles Created\n")

cat("training.rds\n")
cat("testing.rds\n")
cat("diabetes_model.csv\n")