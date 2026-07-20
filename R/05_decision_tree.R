###############################################################
# Diabetes Readmission Prediction
# File: 05_decision_tree.R
###############################################################

#############################
# Load Libraries
#############################

library(tidyverse)
library(here)
library(caret)
library(rpart)
library(rpart.plot)
library(pROC)

#############################
# Create Output Folders
#############################

dir.create(here("results"), showWarnings = FALSE)
dir.create(here("results", "models"), showWarnings = FALSE)
dir.create(here("results", "tables"), showWarnings = FALSE)
dir.create(here("results", "figures"), showWarnings = FALSE)

#############################
# Load Data
#############################

train <- readRDS(
  here("data", "training.rds")
)

test <- readRDS(
  here("data", "testing.rds")
)

#############################
# Train Decision Tree
#############################

tree_model <- rpart(
  
  readmitted_binary ~ .,
  
  data = train,
  
  method = "class",
  
  control = rpart.control(
    
    cp = 0.01,
    minsplit = 20,
    maxdepth = 10
    
  )
  
)

#############################
# Save Model
#############################

saveRDS(
  
  tree_model,
  
  here(
    "results",
    "models",
    "decision_tree.rds"
  )
  
)

#############################
# Tree Plot
#############################

png(
  
  here(
    "results",
    "figures",
    "decision_tree.png"
  ),
  
  width = 1400,
  height = 900
  
)

rpart.plot(
  
  tree_model,
  
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  box.palette = "Blues"
  
)

dev.off()

#############################
# Predict Probabilities
#############################

probabilities <- predict(
  
  tree_model,
  
  newdata = test,
  
  type = "prob"
  
)[, "Yes"]

#############################
# Predict Classes
#############################

predictions <- predict(
  
  tree_model,
  
  newdata = test,
  
  type = "class"
  
)

#############################
# Confusion Matrix
#############################

cm <- confusionMatrix(
  
  predictions,
  
  test$readmitted_binary,
  
  positive = "Yes"
  
)

capture.output(
  
  cm,
  
  file = here(
    "results",
    "tables",
    "decision_tree_confusion_matrix.txt"
  )
  
)

#############################
# Metrics
#############################

precision <- cm$byClass["Pos Pred Value"]

recall <- cm$byClass["Sensitivity"]

f1 <- 2 * precision * recall /
  (precision + recall)

metrics <- tibble(
  
  Metric = c(
    
    "Accuracy",
    "Kappa",
    "Sensitivity",
    "Specificity",
    "Precision",
    "Recall",
    "F1"
    
  ),
  
  Value = c(
    
    cm$overall["Accuracy"],
    cm$overall["Kappa"],
    cm$byClass["Sensitivity"],
    cm$byClass["Specificity"],
    precision,
    recall,
    f1
    
  )
  
)

#############################
# ROC Curve
#############################

roc_curve <- roc(
  
  test$readmitted_binary,
  
  probabilities,
  
  levels = c("No", "Yes")
  
)

auc_value <- auc(roc_curve)

metrics <- bind_rows(
  
  metrics,
  
  tibble(
    
    Metric = "AUC",
    
    Value = as.numeric(auc_value)
    
  )
  
)

write_csv(
  
  metrics,
  
  here(
    "results",
    "tables",
    "decision_tree_metrics.csv"
  )
  
)

png(
  
  here(
    "results",
    "figures",
    "decision_tree_ROC.png"
  ),
  
  width = 700,
  height = 600
  
)

plot(
  
  roc_curve,
  
  main = "ROC Curve - Decision Tree",
  
  col = "darkgreen",
  
  lwd = 2
  
)

abline(
  
  a = 0,
  b = 1,
  lty = 2,
  col = "red"
  
)

dev.off()

#############################
# Variable Importance
#############################

importance <- tree_model$variable.importance

importance_df <- tibble(
  
  Variable = names(importance),
  
  Importance = as.numeric(importance)
  
) %>%
  
  arrange(desc(Importance))

write_csv(
  
  importance_df,
  
  here(
    "results",
    "tables",
    "decision_tree_importance.csv"
  )
  
)

#############################
# Finished
#############################

cat("\n====================================\n")
cat("Decision Tree Complete\n")
cat("====================================\n")

cat("\nOutputs Generated:\n")

cat("✔ decision_tree.rds\n")
cat("✔ decision_tree.png\n")
cat("✔ decision_tree_confusion_matrix.txt\n")
cat("✔ decision_tree_metrics.csv\n")
cat("✔ decision_tree_importance.csv\n")
cat("✔ decision_tree_ROC.png\n")