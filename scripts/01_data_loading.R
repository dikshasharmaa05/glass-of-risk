# =============================================================================
# Script 01: Data Loading & Understanding
# =============================================================================
# Project: Esophageal Cancer Analysis
# Dataset: Built-in R 'esoph' dataset
# Author: Capstone Project
# Date: Created
#
# Purpose:
# This script loads the esoph dataset and provides an initial exploration
# of its structure, dimensions, data types, and basic summary statistics.
# The goal is to understand the data before proceeding with cleaning and analysis.
#
# Packages Used:
# - tidyverse: For data manipulation and visualization (dplyr, ggplot2, tidyr)
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Load Required Packages
# -----------------------------------------------------------------------------

# Load the tidyverse suite of packages
library(tidyverse)

# Check if packages are loaded successfully
cat("Packages loaded successfully.\n\n")

# -----------------------------------------------------------------------------
# 2. Load the Dataset
# -----------------------------------------------------------------------------

# The 'esoph' dataset is built into R, so we can load it directly
# It contains data on esophageal cancer cases from Ille-et-Vilaine, France
data(esoph)

# Assign to a variable for easier reference
df <- esoph

# Display a message confirming data load
cat("Dataset 'esoph' loaded successfully.\n\n")

# -----------------------------------------------------------------------------
# 3. Dataset Overview and Dimensions
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("DATASET OVERVIEW\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Display dimensions (number of rows and columns)
cat("Dimensions:\n")
cat("  Rows (observations):", nrow(df), "\n")
cat("  Columns (variables):", ncol(df), "\n\n")

# Display column names
cat("Column Names:\n")
cat("  ", paste(names(df), collapse = ", "), "\n\n")

# -----------------------------------------------------------------------------
# 4. Data Structure and Types
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("DATA STRUCTURE\n")
cat("=", rep("=", 60), "\n\n")

# Display the structure of the dataset
cat("Structure Summary:\n")
str(df)

cat("\n\n")

# -----------------------------------------------------------------------------
# 5. Variable Descriptions
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("VARIABLE DESCRIPTIONS\n")
cat("=", rep("=", 60), "\n\n")

cat("Based on the esoph dataset documentation:\n\n")
cat("  agegp: Age groups (ordered factor)\n")
cat("         - Levels: 25-34, 35-44, 45-54, 55-64, 65-74, 75+\n\n")
cat("  alcgp: Alcohol consumption groups (ordered factor)\n")
cat("         - Levels: 0-39g/day, 40-79, 80-119, 120+\n\n")
cat("  tobgp: Tobacco consumption groups (ordered factor)\n")
cat("         - Levels: 0-9g/day, 10-19, 20-29, 30+\n\n")
cat("  ncases: Number of cases (esophageal cancer cases)\n")
cat("          - Numeric: integer values\n\n")
cat("  ncontrols: Number of controls (non-cancer cases)\n")
cat("             - Numeric: integer values\n\n")

# -----------------------------------------------------------------------------
# 6. Sample Data View
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("SAMPLE DATA (First 10 rows)\n")
cat("=", rep("=", 60), "\n\n")

# Display first 10 rows
print(head(df, 10))

cat("\n")

# Display last 5 rows to see different combinations
cat("Sample Data (Last 5 rows):\n")
print(tail(df, 5))

cat("\n\n")

# -----------------------------------------------------------------------------
# 7. Basic Summary Statistics
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("BASIC SUMMARY STATISTICS\n")
cat("=", rep("=", 60), "\n\n")

# Summary of the entire dataset
cat("Overall Summary:\n")
print(summary(df))

cat("\n\n")

# -----------------------------------------------------------------------------
# 8. Unique Values for Categorical Variables
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("CATEGORICAL VARIABLE LEVELS\n")
cat("=", rep("=", 60), "\n\n")

# Check unique age groups
cat("Age Groups:\n")
cat("  ", paste(levels(df$agegp), collapse = ", "), "\n\n")

# Check unique alcohol consumption groups
cat("Alcohol Consumption Groups:\n")
cat("  ", paste(levels(df$alcgp), collapse = ", "), "\n\n")

# Check unique tobacco consumption groups
cat("Tobacco Consumption Groups:\n")
cat("  ", paste(levels(df$tobgp), collapse = ", "), "\n\n")

# -----------------------------------------------------------------------------
# 9. Numeric Variable Statistics
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("NUMERIC VARIABLE STATISTICS\n")
cat("=", rep("=", 60), "\n\n")

# Summary for numeric variables
cat("Cases (ncases):\n")
cat("  Min:", min(df$ncases), "\n")
cat("  Max:", max(df$ncases), "\n")
cat("  Mean:", round(mean(df$ncases), 2), "\n")
cat("  Median:", median(df$ncases), "\n")
cat("  Total:", sum(df$ncases), "\n\n")

cat("Controls (ncontrols):\n")
cat("  Min:", min(df$ncontrols), "\n")
cat("  Max:", max(df$ncontrols), "\n")
cat("  Mean:", round(mean(df$ncontrols), 2), "\n")
cat("  Median:", median(df$ncontrols), "\n")
cat("  Total:", sum(df$ncontrols), "\n\n")

# -----------------------------------------------------------------------------
# 10. Data Completeness Check
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("DATA COMPLETENESS CHECK\n")
cat("=", rep("=", 60), "\n\n")

# Check for missing values
missing_check <- df %>%
  summarise_all(~ sum(is.na(.)))

cat("Missing Values:\n")
print(missing_check)

if (sum(missing_check) == 0) {
  cat("\n✓ No missing values found in the dataset.\n")
} else {
  cat("\n⚠ Missing values detected. Review required in data cleaning step.\n")
}

cat("\n\n")

# -----------------------------------------------------------------------------
# 11. Cross-tabulation Overview
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("DATA STRUCTURE BY CATEGORIES\n")
cat("=", rep("=", 60), "\n\n")

# Count combinations of age, alcohol, and tobacco groups
cat("Total unique combinations of age, alcohol, and tobacco groups:\n")
cat("  ", nrow(df), "\n\n")

# Check distribution across age groups
cat("Distribution by Age Group:\n")
age_dist <- df %>%
  group_by(agegp) %>%
  summarise(
    n_combinations = n(),
    total_cases = sum(ncases),
    total_controls = sum(ncontrols),
    .groups = 'drop'
  )
print(age_dist)

cat("\n")

# -----------------------------------------------------------------------------
# 12. Save Dataset to Data Folder
# -----------------------------------------------------------------------------

# Create data folder if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data", showWarnings = FALSE)
  cat("Created data/ folder\n")
}

# Save the raw dataset to the data folder for reference
write.csv(df, 
          file = "data/esoph_raw.csv", 
          row.names = FALSE)

cat("=", rep("=", 60), "\n", sep = "")
cat("DATASET SAVED\n")
cat("=", rep("=", 60), "\n\n")
cat("Raw dataset saved to: data/esoph_raw.csv\n\n")

# -----------------------------------------------------------------------------
# 13. Script Summary
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("SCRIPT SUMMARY\n")
cat("=", rep("=", 60), "\n\n")
cat("✓ Dataset loaded successfully\n")
cat("✓ Dataset structure explored\n")
cat("✓ Basic statistics computed\n")
cat("✓ Missing values checked (none found)\n")
cat("✓ Raw data saved to data folder\n\n")
cat("Next Steps:\n")
cat("  1. Review the output above\n")
cat("  2. Proceed to script 02_data_cleaning.R for data preprocessing\n\n")

cat("=", rep("=", 60), "\n", sep = "")

