###############################################################
# Diabetes Readmission Prediction
# File: 03_EDA.R
###############################################################

#############################
# Load Libraries
#############################

library(tidyverse)
library(here)
library(corrplot)

#############################
# Create Output Folders
#############################

dir.create(here("results"), showWarnings = FALSE)
dir.create(here("results", "tables"), showWarnings = FALSE)
dir.create(here("results", "figures"), showWarnings = FALSE)

#############################
# Load Dataset
#############################

diabetes <- read_csv(
  here("data", "diabetes_model.csv"),
  show_col_types = FALSE
)

#############################
# Dataset Overview
#############################

cat("Rows :", nrow(diabetes), "\n")
cat("Columns :", ncol(diabetes), "\n")

overview <- tibble(
  
  Metric = c(
    "Rows",
    "Columns",
    "Missing Values"
  ),
  
  Value = c(
    nrow(diabetes),
    ncol(diabetes),
    sum(is.na(diabetes))
  )
  
)

write_csv(
  overview,
  here(
    "results",
    "tables",
    "dataset_overview.csv"
  )
)

#############################
# Summary Statistics
#############################

numeric_summary <-
  
  diabetes %>%
  
  select(where(is.numeric)) %>%
  
  summarise(
    
    across(
      
      everything(),
      
      list(
        
        Mean = mean,
        
        Median = median,
        
        SD = sd,
        
        Min = min,
        
        Max = max
        
      ),
      
      na.rm = TRUE
      
    )
    
  )

write_csv(
  
  numeric_summary,
  
  here(
    
    "results",
    "tables",
    "summary_statistics.csv"
    
  )
  
)

#############################
# Missing Values
#############################

missing_values <- tibble(
  
  Variable = names(diabetes),
  
  Missing = colSums(is.na(diabetes)),
  
  Percent = round(
    100 * colMeans(is.na(diabetes)),
    2
  )
  
)

write_csv(
  
  missing_values,
  
  here(
    
    "results",
    "tables",
    "missing_values.csv"
    
  )
  
)

#############################
# Class Distribution
#############################

class_dist <-
  
  diabetes %>%
  
  count(readmitted_binary)

write_csv(
  
  class_dist,
  
  here(
    
    "results",
    "tables",
    "class_distribution.csv"
    
  )
  
)

ggplot(
  
  class_dist,
  
  aes(
    
    readmitted_binary,
    
    n,
    
    fill = readmitted_binary
    
  )
  
)+
  
  geom_col()+
  
  labs(
    
    title = "Readmission Distribution",
    
    x = "Readmitted within 30 Days",
    
    y = "Count"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "class_distribution.png"
    
  ),
  
  width = 7,
  
  height = 5
  
)

#############################
# Age Distribution
#############################

ggplot(
  
  diabetes,
  
  aes(age)
  
)+
  
  geom_bar(
    
    fill = "steelblue"
    
  )+
  
  theme(
    
    axis.text.x = element_text(
      
      angle = 45,
      
      hjust = 1
      
    )
    
  )+
  
  labs(
    
    title = "Age Distribution",
    
    x = "Age Group",
    
    y = "Count"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "age_distribution.png"
    
  ),
  
  width = 8,
  
  height = 5
  
)

#############################
# Gender Distribution
#############################

ggplot(
  
  diabetes,
  
  aes(gender)
  
)+
  
  geom_bar(
    
    fill = "darkgreen"
    
  )+
  
  labs(
    
    title = "Gender Distribution",
    
    x = "Gender",
    
    y = "Count"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "gender_distribution.png"
    
  ),
  
  width = 6,
  
  height = 5
  
)

#############################
# Race Distribution
#############################

ggplot(
  
  diabetes,
  
  aes(race)
  
)+
  
  geom_bar(
    
    fill = "purple"
    
  )+
  
  theme(
    
    axis.text.x = element_text(
      
      angle = 45,
      
      hjust = 1
      
    )
    
  )+
  
  labs(
    
    title = "Race Distribution",
    
    x = "Race",
    
    y = "Count"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "race_distribution.png"
    
  ),
  
  width = 8,
  
  height = 5
  
)

#############################
# Time in Hospital
#############################

ggplot(
  
  diabetes,
  
  aes(time_in_hospital)
  
)+
  
  geom_histogram(
    
    bins = 14,
    
    fill = "orange"
    
  )+
  
  labs(
    
    title = "Time in Hospital",
    
    x = "Days",
    
    y = "Frequency"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "time_in_hospital.png"
    
  ),
  
  width = 7,
  
  height = 5
  
)

#############################
# Number of Medications
#############################

ggplot(
  
  diabetes,
  
  aes(num_medications)
  
)+
  
  geom_histogram(
    
    bins = 30,
    
    fill = "tomato"
    
  )+
  
  labs(
    
    title = "Number of Medications",
    
    x = "Medications",
    
    y = "Frequency"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "num_medications.png"
    
  ),
  
  width = 7,
  
  height = 5
  
)

#############################
# Lab Procedures
#############################

ggplot(
  
  diabetes,
  
  aes(num_lab_procedures)
  
)+
  
  geom_histogram(
    
    bins = 30,
    
    fill = "gold"
    
  )+
  
  labs(
    
    title = "Lab Procedures",
    
    x = "Procedures",
    
    y = "Frequency"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "lab_procedures.png"
    
  ),
  
  width = 7,
  
  height = 5
  
)

#############################
# Correlation Matrix
#############################

numeric_data <-
  
  diabetes %>%
  
  select(where(is.numeric))

cor_matrix <-
  
  cor(
    
    numeric_data,
    
    use = "complete.obs"
    
  )

png(
  
  here(
    
    "results",
    "figures",
    "correlation_matrix.png"
    
  ),
  
  width = 900,
  
  height = 900
  
)

corrplot(
  
  cor_matrix,
  
  method = "color",
  
  tl.cex = 0.7,
  
  number.cex = 0.5
  
)

dev.off()

#############################
# Boxplots
#############################

numeric_cols <- names(numeric_data)

for(col in numeric_cols){
  
  p <-
    
    ggplot(
      
      diabetes,
      
      aes(
        
        y = .data[[col]]
        
      )
      
    )+
    
    geom_boxplot(
      
      fill = "skyblue"
      
    )+
    
    labs(
      
      title = paste(
        
        "Boxplot of",
        
        col
        
      ),
      
      y = col
      
    )
  
  ggsave(
    
    filename = here(
      
      "results",
      "figures",
      paste0(
        
        "boxplot_",
        
        col,
        
        ".png"
        
      )
      
    ),
    
    plot = p,
    
    width = 6,
    
    height = 5
    
  )
  
}

#############################
# Completed
#############################

cat("\n====================================\n")
cat("Exploratory Data Analysis Complete\n")
cat("====================================\n")

cat("\nOutputs saved to:\n")
cat("results/tables/\n")
cat("results/figures/\n")