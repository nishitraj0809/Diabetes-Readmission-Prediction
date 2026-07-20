###############################################################
# Diabetes Readmission Prediction
# File: 04_logistic_regression.R
###############################################################

#############################
# Load Libraries
#############################

library(tidyverse)
library(here)
library(caret)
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
# Train Logistic Regression
#############################

model <- glm(
  
  readmitted_binary ~ .,
  
  data = train,
  
  family = binomial()
  
)

#############################
# Save Model
#############################

saveRDS(
  
  model,
  
  here(
    "results",
    "models",
    "logistic_regression.rds"
  )
  
)

#############################
# Predict Probabilities
#############################

probabilities <- predict(
  
  model,
  
  newdata = test,
  
  type = "response"
  
)

#############################
# Predict Classes
#############################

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
    "logistic_confusion_matrix.txt"
  )
  
)

#############################
# Metrics
#############################

precision <-
  cm$byClass["Pos Pred Value"]

recall <-
  cm$byClass["Sensitivity"]

f1 <-
  2 * precision * recall /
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
    "logistic_metrics.csv"
  )
  
)

png(
  
  here(
    "results",
    "figures",
    "logistic_ROC.png"
  ),
  
  width = 700,
  
  height = 600
  
)

plot(
  
  roc_curve,
  
  main = "ROC Curve - Logistic Regression",
  
  col = "blue",
  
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

coef_table <- summary(model)$coefficients

coef_df <- as.data.frame(coef_table)

coef_df$Variable <- rownames(coef_df)

coef_df <- coef_df %>%
  arrange(desc(abs(Estimate)))

write_csv(
  
  coef_df,
  
  here(
    "results",
    "tables",
    "logistic_coefficients.csv"
  )
  
)

#############################
# Finished
#############################

cat("\n====================================\n")
cat("Logistic Regression Complete\n")
cat("====================================\n")

cat("\nOutputs Generated:\n")

cat("✔ logistic_regression.rds\n")
cat("✔ logistic_confusion_matrix.txt\n")
cat("✔ logistic_metrics.csv\n")
cat("✔ logistic_coefficients.csv\n")
cat("✔ logistic_ROC.png\n")