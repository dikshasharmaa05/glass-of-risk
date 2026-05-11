# =============================================================================
# Master Script: Run All Analysis Scripts
# =============================================================================
# This script runs all analysis scripts in sequence to generate complete outputs
# 
# Usage: source("run_all_scripts.R")
# =============================================================================

# Set working directory (adjust path if needed)
if (basename(getwd()) != "Capstone Project") {
  setwd("D:/Capstone Project")
}

cat("\n")
cat("=", rep("=", 70), "\n", sep = "")
cat("ESOPHAGEAL CANCER ANALYSIS - COMPLETE PIPELINE\n")
cat("=", rep("=", 70), "\n\n", sep = "")

# Create output directory if it doesn't exist
if (!dir.exists("outputs")) {
  dir.create("outputs")
  cat("Created outputs/ directory\n\n")
}

# Create data directory if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data")
  cat("Created data/ directory\n\n")
}

# -----------------------------------------------------------------------------
# Step 1: Data Loading
# -----------------------------------------------------------------------------
cat("\n")
cat("=", rep("-", 70), "\n", sep = "")
cat("STEP 1: DATA LOADING & UNDERSTANDING\n")
cat("=", rep("-", 70), "\n\n", sep = "")
tryCatch({
  source("scripts/01_data_loading.R")
  cat("\n✓ Step 1 completed successfully\n")
}, error = function(e) {
  cat("\n✗ Error in Step 1:", e$message, "\n")
})

# -----------------------------------------------------------------------------
# Step 2: Data Cleaning
# -----------------------------------------------------------------------------
cat("\n")
cat("=", rep("-", 70), "\n", sep = "")
cat("STEP 2: DATA CLEANING & PREPROCESSING\n")
cat("=", rep("-", 70), "\n\n", sep = "")
tryCatch({
  source("scripts/02_data_cleaning_preprocessing.R")
  cat("\n✓ Step 2 completed successfully\n")
}, error = function(e) {
  cat("\n✗ Error in Step 2:", e$message, "\n")
})

# -----------------------------------------------------------------------------
# Step 3: Exploratory Data Analysis
# -----------------------------------------------------------------------------
cat("\n")
cat("=", rep("-", 70), "\n", sep = "")
cat("STEP 3: EXPLORATORY DATA ANALYSIS\n")
cat("=", rep("-", 70), "\n\n", sep = "")
tryCatch({
  source("scripts/03_eda.R")
  cat("\n✓ Step 3 completed successfully\n")
}, error = function(e) {
  cat("\n✗ Error in Step 3:", e$message, "\n")
})

# -----------------------------------------------------------------------------
# Step 4: Statistical Analysis
# -----------------------------------------------------------------------------
cat("\n")
cat("=", rep("-", 70), "\n", sep = "")
cat("STEP 4: STATISTICAL ANALYSIS & MODELING\n")
cat("=", rep("-", 70), "\n\n", sep = "")
tryCatch({
  source("scripts/04_statistical_analysis.R")
  cat("\n✓ Step 4 completed successfully\n")
}, error = function(e) {
  cat("\n✗ Error in Step 4:", e$message, "\n")
})

# -----------------------------------------------------------------------------
# Summary
# -----------------------------------------------------------------------------
cat("\n")
cat("=", rep("=", 70), "\n", sep = "")
cat("ANALYSIS PIPELINE COMPLETE!\n")
cat("=", rep("=", 70), "\n\n", sep = "")

# Check outputs
output_files <- list.files("outputs", full.names = TRUE)
data_files <- list.files("data", full.names = TRUE)

cat("Output Summary:\n")
cat("  - Visualization files:", length(output_files), "\n")
cat("  - Data files:", length(data_files), "\n\n")

cat("Next Steps:\n")
cat("  1. Review outputs in outputs/ folder\n")
cat("  2. Run Shiny dashboard:\n")
cat("     source('scripts/05_rshiny_dashboard.R')\n")
cat("     shinyApp(ui = ui, server = server)\n")
cat("  3. Generate final report:\n")
cat("     rmarkdown::render('scripts/06_insights_conclusion.Rmd')\n\n")

cat("=", rep("=", 70), "\n", sep = "")

