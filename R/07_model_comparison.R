###############################################################
# Diabetes Readmission Prediction
# File: 07_model_comparison.R
###############################################################

#############################
# Load Libraries
#############################

library(tidyverse)
library(here)

#############################
# Create Output Folders
#############################

dir.create(here("results"), showWarnings = FALSE)
dir.create(here("results", "tables"), showWarnings = FALSE)
dir.create(here("results", "figures"), showWarnings = FALSE)

#############################
# Load Metrics
#############################

logistic <- read_csv(
  here("results", "tables", "logistic_metrics.csv"),
  show_col_types = FALSE
) %>%
  mutate(Model = "Logistic Regression")

decision_tree <- read_csv(
  here("results", "tables", "decision_tree_metrics.csv"),
  show_col_types = FALSE
) %>%
  mutate(Model = "Decision Tree")

random_forest <- read_csv(
  here("results", "tables", "random_forest_metrics.csv"),
  show_col_types = FALSE
) %>%
  mutate(Model = "Random Forest")

#############################
# Combine Metrics
#############################

comparison <- bind_rows(
  
  logistic,
  
  decision_tree,
  
  random_forest
  
)

write_csv(
  
  comparison,
  
  here(
    "results",
    "tables",
    "model_comparison.csv"
  )
  
)

#############################
# Wide Comparison Table
#############################

comparison_table <- comparison %>%
  select(Model, Metric, Value) %>%
  pivot_wider(
    
    names_from = Metric,
    
    values_from = Value
    
  )

write_csv(
  
  comparison_table,
  
  here(
    "results",
    "tables",
    "model_comparison_table.csv"
  )
  
)

#############################
# Best Model
#############################

best_model <- comparison_table %>%
  arrange(desc(Accuracy)) %>%
  slice(1)

write_csv(
  
  best_model,
  
  here(
    "results",
    "tables",
    "best_model.csv"
  )
  
)

#############################
# Accuracy Plot
#############################

accuracy_plot <- ggplot(
  
  comparison %>%
    filter(Metric == "Accuracy"),
  
  aes(
    
    Model,
    
    Value,
    
    fill = Model
    
  )
  
) +
  
  geom_col() +
  
  geom_text(
    
    aes(label = round(Value, 3)),
    
    vjust = -0.4,
    
    size = 4
    
  ) +
  
  labs(
    
    title = "Accuracy Comparison",
    
    x = "",
    
    y = "Accuracy"
    
  ) +
  
  theme_minimal() +
  
  theme(
    
    legend.position = "none"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "accuracy_comparison.png"
    
  ),
  
  accuracy_plot,
  
  width = 8,
  
  height = 6
  
)

#############################
# AUC Plot
#############################

auc_plot <- ggplot(
  
  comparison %>%
    filter(Metric == "AUC"),
  
  aes(
    
    Model,
    
    Value,
    
    fill = Model
    
  )
  
) +
  
  geom_col() +
  
  geom_text(
    
    aes(label = round(Value, 3)),
    
    vjust = -0.4,
    
    size = 4
    
  ) +
  
  labs(
    
    title = "AUC Comparison",
    
    x = "",
    
    y = "AUC"
    
  ) +
  
  theme_minimal() +
  
  theme(
    
    legend.position = "none"
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "auc_comparison.png"
    
  ),
  
  auc_plot,
  
  width = 8,
  
  height = 6
  
)

#############################
# All Metrics Plot
#############################

metrics_plot <- ggplot(
  
  comparison,
  
  aes(
    
    Metric,
    
    Value,
    
    fill = Model
    
  )
  
) +
  
  geom_col(
    
    position = "dodge"
    
  ) +
  
  labs(
    
    title = "Model Performance Comparison",
    
    x = "Evaluation Metric",
    
    y = "Value"
    
  ) +
  
  theme_minimal() +
  
  theme(
    
    axis.text.x = element_text(
      
      angle = 45,
      
      hjust = 1
      
    )
    
  )

ggsave(
  
  here(
    
    "results",
    "figures",
    "all_metrics_comparison.png"
    
  ),
  
  metrics_plot,
  
  width = 11,
  
  height = 6
  
)

#############################
# Save Summary
#############################

sink(
  
  here(
    "results",
    "tables",
    "comparison_summary.txt"
  )
  
)

cat("=================================================\n")
cat("MODEL COMPARISON SUMMARY\n")
cat("=================================================\n\n")

print(comparison_table)

cat("\n")

cat("Best Performing Model:\n\n")

print(best_model)

sink()

#############################
# Print Results
#############################

cat("\n========================================\n")
cat("Model Comparison Complete\n")
cat("========================================\n")

cat("\nBest Model:\n")

print(best_model)

cat("\nOutputs Generated:\n")

cat("✔ model_comparison.csv\n")
cat("✔ model_comparison_table.csv\n")
cat("✔ best_model.csv\n")
cat("✔ comparison_summary.txt\n")
cat("✔ accuracy_comparison.png\n")
cat("✔ auc_comparison.png\n")
cat("✔ all_metrics_comparison.png\n")