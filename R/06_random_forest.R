###############################################################
# Diabetes Readmission Prediction
# File: 06_random_forest_ranger.R
###############################################################

#############################
# Load Libraries
#############################

library(tidyverse)
library(here)
library(caret)
library(ranger)
library(pROC)

#############################
# Create Output Folders
#############################

dir.create(here("results"), showWarnings = FALSE)
dir.create(here("results","models"), showWarnings = FALSE)
dir.create(here("results","tables"), showWarnings = FALSE)
dir.create(here("results","figures"), showWarnings = FALSE)

#############################
# Load Data
#############################

train <- readRDS(
  here("data","training.rds")
)

test <- readRDS(
  here("data","testing.rds")
)

#############################
# Train Random Forest
#############################

rf_model <- ranger(
  
  readmitted_binary ~ .,
  
  data = train,
  
  probability = TRUE,
  
  importance = "impurity",
  
  num.trees = 500,
  
  mtry = floor(sqrt(ncol(train)-1)),
  
  seed = 123
  
)

#############################
# Save Model
#############################

saveRDS(
  
  rf_model,
  
  here(
    "results",
    "models",
    "random_forest_ranger.rds"
  )
  
)

#############################
# Predict
#############################

pred <- predict(
  
  rf_model,
  
  data = test
  
)

probabilities <- pred$predictions[, "Yes"]

predictions <- ifelse(
  
  probabilities > 0.5,
  
  "Yes",
  
  "No"
  
)

predictions <- factor(
  
  predictions,
  
  levels = c("No","Yes")
  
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
    "random_forest_confusion_matrix.txt"
    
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
# ROC
#############################

roc_curve <- roc(
  
  test$readmitted_binary,
  
  probabilities,
  
  levels = c("No","Yes")
  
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
    "random_forest_metrics.csv"
    
  )
  
)

png(
  
  here(
    
    "results",
    "figures",
    "random_forest_ROC.png"
    
  ),
  
  width = 700,
  
  height = 600
  
)

plot(
  
  roc_curve,
  
  main = "ROC Curve - Random Forest",
  
  col = "darkorange",
  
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

importance_df <- tibble(
  
  Variable = names(rf_model$variable.importance),
  
  Importance = rf_model$variable.importance
  
) %>%
  
  arrange(desc(Importance))

write_csv(
  
  importance_df,
  
  here(
    
    "results",
    "tables",
    "random_forest_importance.csv"
    
  )
  
)

#############################
# Importance Plot
#############################

top20 <- importance_df %>%
  
  slice_max(
    
    Importance,
    
    n = 20
    
  )

p <- ggplot(
  
  top20,
  
  aes(
    
    reorder(Variable, Importance),
    
    Importance
    
  )
  
) +
  
  geom_col(fill = "steelblue") +
  
  coord_flip() +
  
  labs(
    
    title = "Top 20 Important Features",
    
    x = "",
    
    y = "Importance"
    
  )

ggsave(
  
  here(
    
    "results",
    
    "figures",
    
    "random_forest_importance.png"
    
  ),
  
  p,
  
  width = 8,
  
  height = 6
  
)

#############################
# Finished
#############################

cat("\n====================================\n")
cat("Random Forest Complete\n")
cat("====================================\n")

cat("\nOutputs Generated:\n")

cat("✔ random_forest_ranger.rds\n")
cat("✔ random_forest_metrics.csv\n")
cat("✔ random_forest_importance.csv\n")
cat("✔ random_forest_ROC.png\n")
cat("✔ random_forest_importance.png\n")