# =============================================================================
# Script 02: Data Cleaning & Preprocessing
# =============================================================================
# Project: Esophageal Cancer Analysis
# Dataset: Built-in R 'esoph' dataset
# Author: Capstone Project
# Date: Created
#
# Purpose:
# This script performs data cleaning and preprocessing on the esoph dataset.
# It checks for missing values, identifies outliers, validates data types,
# creates new analytical features, and removes duplicates. The cleaned dataset
# is saved for subsequent analysis steps.
#
# Packages Used:
# - tidyverse: For data manipulation and visualization (dplyr, ggplot2, tidyr)
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Load Required Packages
# -----------------------------------------------------------------------------

# Load the tidyverse suite of packages for data manipulation
library(tidyverse)

# Display message confirming package load
cat("Packages loaded successfully.\n\n")

# -----------------------------------------------------------------------------
# 2. Load the Dataset
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("LOADING DATASET\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Load the built-in esoph dataset
# This dataset contains information about esophageal cancer cases
data(esoph)

# Assign to a working variable
df <- esoph

cat("Dataset 'esoph' loaded successfully.\n")
cat("Initial dimensions:", nrow(df), "rows,", ncol(df), "columns\n\n")

# -----------------------------------------------------------------------------
# 3. Check for Missing Values
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("MISSING VALUES CHECK\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Check for missing values (NA) in each column
# Missing values can indicate data collection issues or incomplete records
missing_summary <- df %>%
  summarise_all(~ sum(is.na(.))) %>%
  gather(key = "variable", value = "missing_count")

# Display missing value summary
cat("Missing values per column:\n")
print(missing_summary)

# Check total missing values
total_missing <- sum(missing_summary$missing_count)

# Comment on findings
if (total_missing == 0) {
  cat("\n✓ FINDING: No missing values detected in any column.\n")
  cat("  This is expected for the esoph dataset as it's a well-documented\n")
  cat("  epidemiological study dataset. No imputation or removal needed.\n\n")
} else {
  cat("\n⚠ FINDING: Missing values detected!\n")
  cat("  Total missing values:", total_missing, "\n")
  cat("  Action required: Consider imputation or removal strategies.\n\n")
}

# Additional check for other types of missing data (empty strings, etc.)
# Check for empty strings in character columns (if any)
if (any(sapply(df, is.character))) {
  char_cols <- names(df)[sapply(df, is.character)]
  cat("Checking character columns for empty strings:\n")
  for (col in char_cols) {
    empty_count <- sum(df[[col]] == "" | is.na(df[[col]]))
    if (empty_count > 0) {
      cat("  ", col, ":", empty_count, "empty strings found\n")
    }
  }
  cat("\n")
}

# -----------------------------------------------------------------------------
# 4. Identify Outliers in Numerical Columns
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("OUTLIER DETECTION\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Identify outliers in numerical columns using IQR (Interquartile Range) method
# Outliers are values that fall more than 1.5*IQR above Q3 or below Q1

# Function to detect outliers using IQR method
detect_outliers_iqr <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  outliers <- which(x < lower_bound | x > upper_bound)
  return(list(
    outliers = outliers,
    values = x[outliers],
    lower_bound = lower_bound,
    upper_bound = upper_bound,
    Q1 = Q1,
    Q3 = Q3,
    IQR = IQR
  ))
}

# Check outliers in 'ncases' column
cat("Analyzing 'ncases' column for outliers:\n")
ncases_outliers <- detect_outliers_iqr(df$ncases)

if (length(ncases_outliers$outliers) == 0) {
  cat("  ✓ No outliers detected in 'ncases'\n")
  cat("    Q1:", ncases_outliers$Q1, ", Q3:", ncases_outliers$Q3, 
      ", IQR:", ncases_outliers$IQR, "\n")
  cat("    Bounds: [", ncases_outliers$lower_bound, ", ", 
      ncases_outliers$upper_bound, "]\n\n")
} else {
  cat("  ⚠ Outliers detected in 'ncases':\n")
  cat("    Number of outliers:", length(ncases_outliers$outliers), "\n")
  cat("    Outlier values:", paste(ncases_outliers$values, collapse = ", "), "\n")
  cat("    Row indices:", paste(ncases_outliers$outliers, collapse = ", "), "\n")
  cat("    Q1:", ncases_outliers$Q1, ", Q3:", ncases_outliers$Q3, 
      ", IQR:", ncases_outliers$IQR, "\n")
  cat("    Bounds: [", ncases_outliers$lower_bound, ", ", 
      ncases_outliers$upper_bound, "]\n")
  cat("    NOTE: These outliers may represent legitimate high-risk groups\n")
  cat("          with higher case counts. Review context before removal.\n\n")
}

# Check outliers in 'ncontrols' column
cat("Analyzing 'ncontrols' column for outliers:\n")
ncontrols_outliers <- detect_outliers_iqr(df$ncontrols)

if (length(ncontrols_outliers$outliers) == 0) {
  cat("  ✓ No outliers detected in 'ncontrols'\n")
  cat("    Q1:", ncontrols_outliers$Q1, ", Q3:", ncontrols_outliers$Q3, 
      ", IQR:", ncontrols_outliers$IQR, "\n")
  cat("    Bounds: [", ncontrols_outliers$lower_bound, ", ", 
      ncontrols_outliers$upper_bound, "]\n\n")
} else {
  cat("  ⚠ Outliers detected in 'ncontrols':\n")
  cat("    Number of outliers:", length(ncontrols_outliers$outliers), "\n")
  cat("    Outlier values:", paste(ncontrols_outliers$values, collapse = ", "), "\n")
  cat("    Row indices:", paste(ncontrols_outliers$outliers, collapse = ", "), "\n")
  cat("    Q1:", ncontrols_outliers$Q1, ", Q3:", ncontrols_outliers$Q3, 
      ", IQR:", ncontrols_outliers$IQR, "\n")
  cat("    Bounds: [", ncontrols_outliers$lower_bound, ", ", 
      ncontrols_outliers$upper_bound, "]\n")
  cat("    NOTE: These outliers may represent legitimate high-risk groups\n")
  cat("          with higher control counts. Review context before removal.\n\n")
}

# Create boxplots to visualize outliers
# Save boxplot to outputs folder
cat("Creating boxplots for outlier visualization...\n")

# Boxplot for ncases
png("outputs/boxplot_ncases_outliers.png", width = 800, height = 600, res = 100)
boxplot(df$ncases, 
        main = "Boxplot: Number of Cases (ncases)",
        ylab = "Number of Cases",
        col = "lightblue",
        border = "darkblue")
# Add horizontal lines showing outlier bounds
abline(h = c(ncases_outliers$lower_bound, ncases_outliers$upper_bound), 
       col = "red", lty = 2, lwd = 2)
dev.off()
cat("  Saved: outputs/boxplot_ncases_outliers.png\n")

# Boxplot for ncontrols
png("outputs/boxplot_ncontrols_outliers.png", width = 800, height = 600, res = 100)
boxplot(df$ncontrols, 
        main = "Boxplot: Number of Controls (ncontrols)",
        ylab = "Number of Controls",
        col = "lightgreen",
        border = "darkgreen")
# Add horizontal lines showing outlier bounds
abline(h = c(ncontrols_outliers$lower_bound, ncontrols_outliers$upper_bound), 
       col = "red", lty = 2, lwd = 2)
dev.off()
cat("  Saved: outputs/boxplot_ncontrols_outliers.png\n\n")

# COMMENT: In epidemiological studies like this, outliers often represent
# legitimate high-risk population groups rather than errors. We will flag
# them but typically do not remove them without domain expert consultation.

# -----------------------------------------------------------------------------
# 5. Confirm and Correct Data Types
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("DATA TYPE VALIDATION\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Display current data types
cat("Current data types:\n")
str(df)
cat("\n")

# Verify data types are correct
# Expected:
# - agegp: ordered factor (categorical with order)
# - alcgp: ordered factor (categorical with order)
# - tobgp: ordered factor (categorical with order)
# - ncases: integer/numeric (count data)
# - ncontrols: integer/numeric (count data)

# Check if agegp is an ordered factor
if (is.ordered(df$agegp)) {
  cat("✓ agegp: Correctly formatted as ordered factor\n")
} else {
  cat("⚠ agegp: Not an ordered factor, converting...\n")
  df$agegp <- factor(df$agegp, 
                     levels = levels(df$agegp), 
                     ordered = TRUE)
  cat("  Converted to ordered factor\n")
}

# Check if alcgp is an ordered factor
if (is.ordered(df$alcgp)) {
  cat("✓ alcgp: Correctly formatted as ordered factor\n")
} else {
  cat("⚠ alcgp: Not an ordered factor, converting...\n")
  df$alcgp <- factor(df$alcgp, 
                     levels = levels(df$alcgp), 
                     ordered = TRUE)
  cat("  Converted to ordered factor\n")
}

# Check if tobgp is an ordered factor
if (is.ordered(df$tobgp)) {
  cat("✓ tobgp: Correctly formatted as ordered factor\n")
} else {
  cat("⚠ tobgp: Not an ordered factor, converting...\n")
  df$tobgp <- factor(df$tobgp, 
                     levels = levels(df$tobgp), 
                     ordered = TRUE)
  cat("  Converted to ordered factor\n")
}

# Ensure ncases is integer (since it's count data)
if (is.integer(df$ncases)) {
  cat("✓ ncases: Correctly formatted as integer\n")
} else if (is.numeric(df$ncases)) {
  # Check if all values are whole numbers
  if (all(df$ncases == floor(df$ncases))) {
    cat("✓ ncases: Numeric with integer values, converting to integer...\n")
    df$ncases <- as.integer(df$ncases)
  } else {
    cat("⚠ ncases: Contains non-integer values - unusual for count data\n")
  }
} else {
  cat("⚠ ncases: Unexpected type, attempting conversion...\n")
  df$ncases <- as.integer(df$ncases)
}

# Ensure ncontrols is integer (since it's count data)
if (is.integer(df$ncontrols)) {
  cat("✓ ncontrols: Correctly formatted as integer\n")
} else if (is.numeric(df$ncontrols)) {
  # Check if all values are whole numbers
  if (all(df$ncontrols == floor(df$ncontrols))) {
    cat("✓ ncontrols: Numeric with integer values, converting to integer...\n")
    df$ncontrols <- as.integer(df$ncontrols)
  } else {
    cat("⚠ ncontrols: Contains non-integer values - unusual for count data\n")
  }
} else {
  cat("⚠ ncontrols: Unexpected type, attempting conversion...\n")
  df$ncontrols <- as.integer(df$ncontrols)
}

cat("\nFinal data types:\n")
str(df)
cat("\n")

# -----------------------------------------------------------------------------
# 6. Create New Analytical Features
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("CREATING NEW FEATURES\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Create new columns that will be useful for analysis

# Feature 1: Total participants in each group
# This represents the total sample size (cases + controls) for each
# combination of age, alcohol, and tobacco groups
cat("Creating feature: 'total_participants' (ncases + ncontrols)...\n")
df <- df %>%
  mutate(total_participants = ncases + ncontrols)

cat("  ✓ Added column: total_participants\n")
cat("  Summary: Min =", min(df$total_participants), 
    ", Max =", max(df$total_participants),
    ", Mean =", round(mean(df$total_participants), 2), "\n\n")

# Feature 2: Ratio of cases to controls
# This provides a measure of risk - higher ratios indicate higher
# proportion of cases relative to controls in that group
cat("Creating feature: 'cases_to_controls_ratio' (ncases / ncontrols)...\n")
# Handle division by zero (though unlikely in this dataset)
df <- df %>%
  mutate(cases_to_controls_ratio = ifelse(ncontrols > 0, 
                                          round(ncases / ncontrols, 4),
                                          NA))  # NA if no controls

cat("  ✓ Added column: cases_to_controls_ratio\n")
cat("  Summary: Min =", min(df$cases_to_controls_ratio, na.rm = TRUE), 
    ", Max =", max(df$cases_to_controls_ratio, na.rm = TRUE),
    ", Mean =", round(mean(df$cases_to_controls_ratio, na.rm = TRUE), 4), "\n\n")

# Feature 3: Case rate (cases per total participants)
# This represents the proportion of cases in each group
cat("Creating feature: 'case_rate' (ncases / total_participants)...\n")
df <- df %>%
  mutate(case_rate = ifelse(total_participants > 0,
                            round(ncases / total_participants, 4),
                            NA))

cat("  ✓ Added column: case_rate\n")
cat("  Summary: Min =", min(df$case_rate, na.rm = TRUE), 
    ", Max =", max(df$case_rate, na.rm = TRUE),
    ", Mean =", round(mean(df$case_rate, na.rm = TRUE), 4), "\n\n")

# Feature 4: High-risk indicator
# Flag groups with case rate above median (potential high-risk groups)
cat("Creating feature: 'high_risk' (boolean indicator for high case rate)...\n")
median_case_rate <- median(df$case_rate, na.rm = TRUE)
df <- df %>%
  mutate(high_risk = case_rate > median_case_rate)

cat("  ✓ Added column: high_risk (logical)\n")
cat("  High-risk threshold (median case rate):", round(median_case_rate, 4), "\n")
cat("  High-risk groups:", sum(df$high_risk, na.rm = TRUE), 
    "out of", nrow(df), "\n\n")

cat("All new features created successfully.\n\n")

# -----------------------------------------------------------------------------
# 7. Remove Duplicate Rows
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("DUPLICATE ROW CHECK\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Check for duplicate rows
# In epidemiological data, duplicates might indicate data entry errors
# However, legitimate duplicate combinations are possible if they represent
# different time periods or studies

# Count duplicates before removal
initial_rows <- nrow(df)
duplicate_rows <- sum(duplicated(df))

cat("Checking for duplicate rows...\n")
cat("  Initial number of rows:", initial_rows, "\n")
cat("  Number of duplicate rows found:", duplicate_rows, "\n")

if (duplicate_rows == 0) {
  cat("\n✓ FINDING: No duplicate rows detected.\n")
  cat("  All rows are unique. No removal needed.\n\n")
} else {
  cat("\n⚠ FINDING: Duplicate rows detected!\n")
  
  # Show which rows are duplicates
  duplicate_indices <- which(duplicated(df))
  cat("  Duplicate row indices:", paste(duplicate_indices, collapse = ", "), "\n")
  cat("\n  Preview of duplicate rows:\n")
  print(df[duplicate_indices, ])
  
  # Remove duplicates (keeping first occurrence)
  df <- df %>%
    distinct()
  
  rows_removed <- initial_rows - nrow(df)
  cat("\n  ✓ Removed", rows_removed, "duplicate row(s)\n")
  cat("  Remaining rows:", nrow(df), "\n\n")
}

# -----------------------------------------------------------------------------
# 8. Final Dataset Summary
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("CLEANED DATASET SUMMARY\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Display final structure
cat("Final dimensions:\n")
cat("  Rows:", nrow(df), "\n")
cat("  Columns:", ncol(df), "\n\n")

# Display column names and types
cat("Column structure:\n")
cat("  Original columns:", paste(c("agegp", "alcgp", "tobgp", "ncases", "ncontrols"), 
                                 collapse = ", "), "\n")
cat("  New columns:", paste(c("total_participants", "cases_to_controls_ratio", 
                              "case_rate", "high_risk"), 
                            collapse = ", "), "\n\n")

# Display data types
cat("Data types:\n")
print(sapply(df, class))
cat("\n")

# Display summary statistics
cat("Summary statistics:\n")
print(summary(df))
cat("\n")

# -----------------------------------------------------------------------------
# 9. Preview Cleaned Dataset
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("PREVIEW OF CLEANED DATASET\n")
cat("=", rep("=", 60), "\n\n", sep = "")

cat("First 10 rows:\n")
print(head(df, 10))
cat("\n")

cat("Last 5 rows:\n")
print(tail(df, 5))
cat("\n")

# -----------------------------------------------------------------------------
# 10. Display Full Cleaned Dataset
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("FULL CLEANED DATASET\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Print the complete cleaned dataset to console
print(df)

cat("\n\n")

# -----------------------------------------------------------------------------
# 11. Save Cleaned Dataset
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("SAVING CLEANED DATASET\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Create data folder if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data", showWarnings = FALSE)
  cat("Created data/ folder\n")
}

# Save the cleaned dataset to CSV file
# This will be used in subsequent analysis scripts
write.csv(df, 
          file = "data/esoph_cleaned.csv", 
          row.names = FALSE)

cat("✓ Cleaned dataset saved successfully to: data/esoph_cleaned.csv\n\n")

# Verify file was created
if (file.exists("data/esoph_cleaned.csv")) {
  file_size <- file.info("data/esoph_cleaned.csv")$size
  cat("  File size:", round(file_size / 1024, 2), "KB\n")
  cat("  Rows saved:", nrow(df), "\n")
  cat("  Columns saved:", ncol(df), "\n\n")
} else {
  cat("  ⚠ Warning: File may not have been created. Please verify.\n\n")
}

# -----------------------------------------------------------------------------
# 12. Script Summary
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("SCRIPT SUMMARY\n")
cat("=", rep("=", 60), "\n\n", sep = "")

cat("✓ Data loading completed\n")
cat("✓ Missing values checked (none found)\n")
cat("✓ Outliers identified and flagged\n")
cat("✓ Data types validated and corrected if needed\n")
cat("✓ New analytical features created:\n")
cat("    - total_participants\n")
cat("    - cases_to_controls_ratio\n")
cat("    - case_rate\n")
cat("    - high_risk\n")
cat("✓ Duplicate rows checked (none found)\n")
cat("✓ Cleaned dataset saved to data/esoph_cleaned.csv\n\n")

cat("Dataset ready for exploratory data analysis!\n\n")
cat("Next Steps:\n")
cat("  1. Review the cleaned dataset output above\n")
cat("  2. Check the boxplot visualizations in outputs/ folder\n")
cat("  3. Proceed to script 03_eda.R for exploratory data analysis\n\n")

cat("=", rep("=", 60), "\n", sep = "")

