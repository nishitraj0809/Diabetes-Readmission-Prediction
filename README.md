# Diabetes Readmission Prediction

## Project Overview

This project predicts whether a patient will be readmitted to the hospital within 30 days using the UCI Diabetes 130-US Hospitals dataset. The project demonstrates a complete machine learning workflow in R, including data preprocessing, feature engineering, exploratory data analysis, predictive modeling, and model comparison.

---

## Dataset

**Source**

UCI Machine Learning Repository

Dataset:
Diabetes 130-US Hospitals for Years 1999–2008

Approximately 101,766 hospital encounters with demographic, diagnostic, laboratory, and medication information.

---

## Objectives

- Clean and preprocess hospital records
- Engineer useful predictive features
- Explore the dataset using visualizations
- Train multiple machine learning models
- Compare model performance using common evaluation metrics
- Identify the best-performing model

---

## Project Structure

```
Diabetes-Readmission-Prediction/
│
├── data/
├── R/
├── results/
│   ├── figures/
│   ├── models/
│   └── tables/
├── report/
├── README.md
└── .gitignore
```

---

## Workflow

### 01_preprocess.R

- Load dataset
- Clean column names
- Handle missing values
- Remove unnecessary variables
- Create binary target variable

### 02_feature_engineering.R

- Remove identifiers
- Convert categorical variables
- Reduce high-cardinality features
- Split training and testing datasets

### 03_EDA.R

- Summary statistics
- Distribution plots
- Correlation matrix
- Boxplots

### 04_logistic_regression.R

- Train Logistic Regression
- Evaluate performance
- ROC curve

### 05_decision_tree.R

- Train Decision Tree
- Variable importance
- ROC curve

### 06_random_forest_ranger.R

- Train Random Forest using ranger
- Feature importance
- ROC curve

### 07_model_comparison.R

- Compare all models
- Generate performance tables
- Identify best model

---

## Models Used

- Logistic Regression
- Decision Tree
- Random Forest (ranger)

---

## Evaluation Metrics

- Accuracy
- Precision
- Recall
- F1-score
- Sensitivity
- Specificity
- Kappa
- ROC-AUC

---

## Required Packages

```r
install.packages(c(
  "tidyverse",
  "here",
  "janitor",
  "caret",
  "forcats",
  "corrplot",
  "pROC",
  "rpart",
  "rpart.plot",
  "ranger"
))
```

---

## Running the Project

Run the scripts in the following order:

1. 01_preprocess.R
2. 02_feature_engineering.R
3. 03_EDA.R
4. 04_logistic_regression.R
5. 05_decision_tree.R
6. 06_random_forest_ranger.R
7. 07_model_comparison.R

---

## Outputs

The project generates:

- Clean datasets
- Trained models
- Evaluation metrics
- ROC curves
- Feature importance plots
- EDA visualizations
- Model comparison charts

---

## Author

Nishit
Sharan

Illinois Institute of Technology
