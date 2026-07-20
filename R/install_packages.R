###############################################################
# Diabetes Readmission Prediction
# File: install_packages.R
###############################################################

required_packages <- c(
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
)

installed_packages <- rownames(installed.packages())

packages_to_install <- setdiff(
  required_packages,
  installed_packages
)

if(length(packages_to_install) > 0){
  
  install.packages(
    packages_to_install,
    dependencies = TRUE
  )
  
}else{
  
  cat("All required packages are already installed.\n")
  
}

# Load all packages

invisible(
  lapply(
    required_packages,
    library,
    character.only = TRUE
  )
)

cat("\n=====================================\n")
cat("Environment Ready\n")
cat("=====================================\n")

cat("\nInstalled Packages:\n")
print(required_packages)