# =============================================================================
# Script 03: Exploratory Data Analysis (EDA)
# =============================================================================
# Project: Esophageal Cancer Analysis
# Dataset: Cleaned 'esoph' dataset
# Author: Capstone Project
# Date: Created
#
# Purpose:
# This script performs comprehensive exploratory data analysis on the cleaned
# esoph dataset. It generates univariate and bivariate visualizations,
# calculates summary statistics, and identifies patterns and relationships
# between variables. All plots are saved to the outputs/ folder.
#
# Packages Used:
# - tidyverse: For data manipulation and visualization (dplyr, ggplot2, tidyr)
# - RColorBrewer: For color palettes in visualizations (optional)
# =============================================================================

# -----------------------------------------------------------------------------
# 0. Set Working Directory
# -----------------------------------------------------------------------------

# Ensure we're in the project root directory
# This allows the script to run from any location
if (basename(getwd()) == "scripts") {
  setwd("..")  # Go up one level to project root
  cat("Changed working directory to project root\n")
} else if (basename(getwd()) != "Capstone Project") {
  # Try to set to project root if we can detect it
  if (dir.exists("scripts") && dir.exists("data")) {
    # Already in project root
  } else if (dir.exists("../scripts") && dir.exists("../data")) {
    setwd("..")
    cat("Changed working directory to project root\n")
  } else {
    # Try setting to common location
    if (dir.exists("D:/Capstone Project")) {
      setwd("D:/Capstone Project")
      cat("Set working directory to: D:/Capstone Project\n")
    }
  }
}

cat("Current working directory:", getwd(), "\n\n")

# -----------------------------------------------------------------------------
# 1. Load Required Packages
# -----------------------------------------------------------------------------

# Load the tidyverse suite for data manipulation and visualization
library(tidyverse)

# Load RColorBrewer for attractive color palettes (if available)
if (!require(RColorBrewer)) {
  install.packages("RColorBrewer")
  library(RColorBrewer)
}

cat("Packages loaded successfully.\n\n")

# -----------------------------------------------------------------------------
# 1.5. Create Output Folders
# -----------------------------------------------------------------------------

# Create outputs folder if it doesn't exist
if (!dir.exists("outputs")) {
  dir.create("outputs", showWarnings = FALSE)
  cat("Created outputs/ folder\n")
}

# Create data folder if it doesn't exist
if (!dir.exists("data")) {
  dir.create("data", showWarnings = FALSE)
  cat("Created data/ folder\n")
}

# -----------------------------------------------------------------------------
# 2. Load the Cleaned Dataset
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("LOADING CLEANED DATASET\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Load the cleaned dataset using read_csv from readr (part of tidyverse)
# This ensures proper data type handling
df <- read_csv("data/esoph_cleaned.csv", 
               col_types = cols(
                 agegp = col_factor(ordered = TRUE),
                 alcgp = col_factor(ordered = TRUE),
                 tobgp = col_factor(ordered = TRUE),
                 ncases = col_integer(),
                 ncontrols = col_integer(),
                 total_participants = col_integer(),
                 cases_to_controls_ratio = col_double(),
                 case_rate = col_double(),
                 high_risk = col_logical()
               ))

cat("Dataset loaded successfully.\n")
cat("Dimensions:", nrow(df), "rows,", ncol(df), "columns\n\n")

# Display a preview of the data
cat("Data preview:\n")
print(head(df, 5))
cat("\n\n")

# -----------------------------------------------------------------------------
# 3. Summary Statistics for Numeric Columns
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("SUMMARY STATISTICS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Calculate comprehensive summary statistics for key numeric variables
# This provides a numerical overview before visual exploration

cat("Summary Statistics for 'ncases' (Number of Cases):\n")
ncases_stats <- df %>%
  summarise(
    Mean = round(mean(ncases, na.rm = TRUE), 2),
    Median = median(ncases, na.rm = TRUE),
    SD = round(sd(ncases, na.rm = TRUE), 2),
    Min = min(ncases, na.rm = TRUE),
    Max = max(ncases, na.rm = TRUE),
    Range = max(ncases, na.rm = TRUE) - min(ncases, na.rm = TRUE),
    Q1 = quantile(ncases, 0.25, na.rm = TRUE),
    Q3 = quantile(ncases, 0.75, na.rm = TRUE),
    IQR = IQR(ncases, na.rm = TRUE)
  )
print(ncases_stats)
cat("\n")

cat("Summary Statistics for 'ncontrols' (Number of Controls):\n")
ncontrols_stats <- df %>%
  summarise(
    Mean = round(mean(ncontrols, na.rm = TRUE), 2),
    Median = median(ncontrols, na.rm = TRUE),
    SD = round(sd(ncontrols, na.rm = TRUE), 2),
    Min = min(ncontrols, na.rm = TRUE),
    Max = max(ncontrols, na.rm = TRUE),
    Range = max(ncontrols, na.rm = TRUE) - min(ncontrols, na.rm = TRUE),
    Q1 = quantile(ncontrols, 0.25, na.rm = TRUE),
    Q3 = quantile(ncontrols, 0.75, na.rm = TRUE),
    IQR = IQR(ncontrols, na.rm = TRUE)
  )
print(ncontrols_stats)
cat("\n")

cat("Summary Statistics for 'case_rate' (Proportion of Cases):\n")
case_rate_stats <- df %>%
  summarise(
    Mean = round(mean(case_rate, na.rm = TRUE), 4),
    Median = round(median(case_rate, na.rm = TRUE), 4),
    SD = round(sd(case_rate, na.rm = TRUE), 4),
    Min = round(min(case_rate, na.rm = TRUE), 4),
    Max = round(max(case_rate, na.rm = TRUE), 4),
    Range = round(max(case_rate, na.rm = TRUE) - min(case_rate, na.rm = TRUE), 4)
  )
print(case_rate_stats)
cat("\n\n")

# -----------------------------------------------------------------------------
# 4. UNIVARIATE ANALYSIS - Categorical Variables
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("UNIVARIATE ANALYSIS: CATEGORICAL VARIABLES\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# -----------------------------------------------------------------------------
# 4.1 Bar Plot: Age Groups Distribution
# -----------------------------------------------------------------------------

cat("Creating bar plot for age groups distribution...\n")

# Count occurrences of each age group
# This shows how many groups (combinations) fall into each age category
age_counts <- df %>%
  count(agegp, name = "count")

# INTERPRETATION: This bar plot shows the distribution of age groups in the dataset.
# Each bar represents the number of group combinations (alcohol + tobacco)
# for each age category. This helps understand the age structure of the study.

age_barplot <- ggplot(age_counts, aes(x = agegp, y = count, fill = agegp)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.8) +
  labs(
    title = "Distribution of Age Groups",
    subtitle = "Number of group combinations per age category",
    x = "Age Group",
    y = "Number of Combinations",
    fill = "Age Group"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  scale_fill_brewer(palette = "Blues") +
  geom_text(aes(label = count), vjust = -0.3, size = 3.5)

# Save the plot
ggsave("outputs/univariate_agegp_barplot.png", 
       plot = age_barplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/univariate_agegp_barplot.png\n")
print(age_barplot)  # Display in console
cat("\n")

# Display the data
cat("Age groups distribution:\n")
print(age_counts)
cat("\n\n")

# -----------------------------------------------------------------------------
# 4.2 Bar Plot: Alcohol Consumption Groups Distribution
# -----------------------------------------------------------------------------

cat("Creating bar plot for alcohol consumption groups distribution...\n")

# Count occurrences of each alcohol consumption group
alcgp_counts <- df %>%
  count(alcgp, name = "count")

# INTERPRETATION: This visualization shows how many group combinations exist
# for each alcohol consumption level. Higher bars indicate more data points
# at that consumption level, which helps understand the study design.

alcgp_barplot <- ggplot(alcgp_counts, aes(x = alcgp, y = count, fill = alcgp)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.8) +
  labs(
    title = "Distribution of Alcohol Consumption Groups",
    subtitle = "Number of group combinations per alcohol consumption category",
    x = "Alcohol Consumption (g/day)",
    y = "Number of Combinations",
    fill = "Alcohol Group"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  scale_fill_brewer(palette = "Reds") +
  geom_text(aes(label = count), vjust = -0.3, size = 3.5)

# Save the plot
ggsave("outputs/univariate_alcgp_barplot.png", 
       plot = alcgp_barplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/univariate_alcgp_barplot.png\n")
print(alcgp_barplot)
cat("\n")

# Display the data
cat("Alcohol consumption groups distribution:\n")
print(alcgp_counts)
cat("\n\n")

# -----------------------------------------------------------------------------
# 4.3 Bar Plot: Tobacco Consumption Groups Distribution
# -----------------------------------------------------------------------------

cat("Creating bar plot for tobacco consumption groups distribution...\n")

# Count occurrences of each tobacco consumption group
tobgp_counts <- df %>%
  count(tobgp, name = "count")

# INTERPRETATION: This bar chart displays the frequency of each tobacco
# consumption category. It reveals whether the study has balanced or
# unbalanced representation across tobacco consumption levels.

tobgp_barplot <- ggplot(tobgp_counts, aes(x = tobgp, y = count, fill = tobgp)) +
  geom_bar(stat = "identity", color = "black", alpha = 0.8) +
  labs(
    title = "Distribution of Tobacco Consumption Groups",
    subtitle = "Number of group combinations per tobacco consumption category",
    x = "Tobacco Consumption (g/day)",
    y = "Number of Combinations",
    fill = "Tobacco Group"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  scale_fill_brewer(palette = "Oranges") +
  geom_text(aes(label = count), vjust = -0.3, size = 3.5)

# Save the plot
ggsave("outputs/univariate_tobgp_barplot.png", 
       plot = tobgp_barplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/univariate_tobgp_barplot.png\n")
print(tobgp_barplot)
cat("\n")

# Display the data
cat("Tobacco consumption groups distribution:\n")
print(tobgp_counts)
cat("\n\n")

# -----------------------------------------------------------------------------
# 5. UNIVARIATE ANALYSIS - Numerical Variables
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("UNIVARIATE ANALYSIS: NUMERICAL VARIABLES\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# -----------------------------------------------------------------------------
# 5.1 Histogram: Number of Cases (ncases)
# -----------------------------------------------------------------------------

cat("Creating histogram for number of cases...\n")

# INTERPRETATION: This histogram shows the distribution of case counts across
# all group combinations. A right-skewed distribution suggests most groups have
# few cases, with fewer groups having many cases. This pattern is common in
# epidemiological studies where most risk groups have low incidence.

ncases_histogram <- ggplot(df, aes(x = ncases)) +
  geom_histogram(bins = 20, fill = "steelblue", color = "black", alpha = 0.7) +
  labs(
    title = "Distribution of Number of Cases (ncases)",
    subtitle = "Histogram showing frequency of case counts across all groups",
    x = "Number of Cases",
    y = "Frequency",
    caption = "Shows distribution of esophageal cancer cases per group"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    plot.caption = element_text(size = 9, hjust = 0.5)
  ) +
  geom_vline(aes(xintercept = mean(ncases)), 
             color = "red", 
             linetype = "dashed", 
             size = 1) +
  annotate("text", 
           x = mean(df$ncases) + 2, 
           y = max(table(df$ncases)) * 0.9, 
           label = paste("Mean =", round(mean(df$ncases), 2)), 
           color = "red",
           size = 3.5)

# Save the plot
ggsave("outputs/univariate_ncases_histogram.png", 
       plot = ncases_histogram, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/univariate_ncases_histogram.png\n")
print(ncases_histogram)
cat("\n")

# PATTERN NOTE: The histogram reveals the distribution shape. If it's right-skewed,
# it indicates that most groups have relatively few cases, which is typical in
# population health studies where high-risk groups are less common.

# -----------------------------------------------------------------------------
# 5.2 Histogram: Number of Controls (ncontrols)
# -----------------------------------------------------------------------------

cat("Creating histogram for number of controls...\n")

# INTERPRETATION: This histogram displays the distribution of control counts.
# Controls represent individuals without esophageal cancer, matched to cases.
# Comparing this distribution to cases can reveal sampling strategies and
# whether controls are evenly distributed across risk groups.

ncontrols_histogram <- ggplot(df, aes(x = ncontrols)) +
  geom_histogram(bins = 20, fill = "darkgreen", color = "black", alpha = 0.7) +
  labs(
    title = "Distribution of Number of Controls (ncontrols)",
    subtitle = "Histogram showing frequency of control counts across all groups",
    x = "Number of Controls",
    y = "Frequency",
    caption = "Shows distribution of control participants per group"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    plot.caption = element_text(size = 9, hjust = 0.5)
  ) +
  geom_vline(aes(xintercept = mean(ncontrols)), 
             color = "red", 
             linetype = "dashed", 
             size = 1) +
  annotate("text", 
           x = mean(df$ncontrols) + 5, 
           y = max(table(df$ncontrols)) * 0.9, 
           label = paste("Mean =", round(mean(df$ncontrols), 2)), 
           color = "red",
           size = 3.5)

# Save the plot
ggsave("outputs/univariate_ncontrols_histogram.png", 
       plot = ncontrols_histogram, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/univariate_ncontrols_histogram.png\n")
print(ncontrols_histogram)
cat("\n\n")

# PATTERN NOTE: Comparing the shapes of ncases and ncontrols histograms can
# reveal whether the study used matched controls or random sampling. If
# ncontrols shows more variability, it might indicate uneven sampling.

# -----------------------------------------------------------------------------
# 6. BIVARIATE ANALYSIS
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("BIVARIATE ANALYSIS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# -----------------------------------------------------------------------------
# 6.1 Grouped Bar Plot: Cases by Alcohol Consumption Groups
# -----------------------------------------------------------------------------

cat("Creating grouped bar plot: Cases by alcohol consumption groups...\n")

# Calculate total cases per alcohol consumption group
alcgp_cases_summary <- df %>%
  group_by(alcgp) %>%
  summarise(
    total_cases = sum(ncases),
    mean_cases = round(mean(ncases), 2),
    n_groups = n(),
    .groups = 'drop'
  )

# INTERPRETATION: This grouped bar chart compares total and mean cases across
# alcohol consumption levels. If bars increase with alcohol consumption, it
# suggests a positive association between alcohol and esophageal cancer risk.
# Higher total cases in higher consumption groups would indicate increased risk.

alcgp_cases_barplot <- ggplot(alcgp_cases_summary, aes(x = alcgp)) +
  geom_bar(aes(y = total_cases), stat = "identity", fill = "coral", alpha = 0.8, color = "black") +
  geom_point(aes(y = mean_cases * max(alcgp_cases_summary$n_groups)), 
             color = "darkred", 
             size = 3) +
  geom_line(aes(y = mean_cases * max(alcgp_cases_summary$n_groups), group = 1), 
            color = "darkred", 
            linetype = "dashed") +
  labs(
    title = "Esophageal Cancer Cases by Alcohol Consumption",
    subtitle = "Total cases (bars) and mean cases per group (line) by alcohol level",
    x = "Alcohol Consumption (g/day)",
    y = "Total Number of Cases",
    caption = "Red line shows mean cases per group combination"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(size = 9, hjust = 0.5)
  ) +
  geom_text(aes(y = total_cases, label = total_cases), 
            vjust = -0.3, 
            size = 3.5, 
            color = "black")

# Save the plot
ggsave("outputs/bivariate_cases_by_alcgp_barplot.png", 
       plot = alcgp_cases_barplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_cases_by_alcgp_barplot.png\n")
print(alcgp_cases_barplot)
cat("\n")

cat("Cases summary by alcohol consumption:\n")
print(alcgp_cases_summary)
cat("\n\n")

# PATTERN ANALYSIS: If total cases increase with alcohol consumption levels,
# this suggests a dose-response relationship - higher alcohol consumption is
# associated with higher cancer risk.

# -----------------------------------------------------------------------------
# 6.2 Grouped Bar Plot: Cases by Tobacco Consumption Groups
# -----------------------------------------------------------------------------

cat("Creating grouped bar plot: Cases by tobacco consumption groups...\n")

# Calculate total cases per tobacco consumption group
tobgp_cases_summary <- df %>%
  group_by(tobgp) %>%
  summarise(
    total_cases = sum(ncases),
    mean_cases = round(mean(ncases), 2),
    n_groups = n(),
    .groups = 'drop'
  )

# INTERPRETATION: This visualization shows how esophageal cancer cases vary
# across tobacco consumption levels. Similar to alcohol, if cases increase
# with tobacco consumption, it indicates a positive association between
# tobacco use and cancer risk.

tobgp_cases_barplot <- ggplot(tobgp_cases_summary, aes(x = tobgp)) +
  geom_bar(aes(y = total_cases), stat = "identity", fill = "orange", alpha = 0.8, color = "black") +
  geom_point(aes(y = mean_cases * max(tobgp_cases_summary$n_groups)), 
             color = "darkorange", 
             size = 3) +
  geom_line(aes(y = mean_cases * max(tobgp_cases_summary$n_groups), group = 1), 
            color = "darkorange", 
            linetype = "dashed") +
  labs(
    title = "Esophageal Cancer Cases by Tobacco Consumption",
    subtitle = "Total cases (bars) and mean cases per group (line) by tobacco level",
    x = "Tobacco Consumption (g/day)",
    y = "Total Number of Cases",
    caption = "Orange line shows mean cases per group combination"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(size = 9, hjust = 0.5)
  ) +
  geom_text(aes(y = total_cases, label = total_cases), 
            vjust = -0.3, 
            size = 3.5, 
            color = "black")

# Save the plot
ggsave("outputs/bivariate_cases_by_tobgp_barplot.png", 
       plot = tobgp_cases_barplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_cases_by_tobgp_barplot.png\n")
print(tobgp_cases_barplot)
cat("\n")

cat("Cases summary by tobacco consumption:\n")
print(tobgp_cases_summary)
cat("\n\n")

# PATTERN ANALYSIS: The relationship between tobacco and cases helps identify
# whether tobacco is a significant risk factor for esophageal cancer.

# -----------------------------------------------------------------------------
# 6.3 Boxplot: Cases by Alcohol Consumption Groups
# -----------------------------------------------------------------------------

cat("Creating boxplot: Distribution of cases by alcohol consumption groups...\n")

# INTERPRETATION: Boxplots show the distribution of case counts within each
# alcohol consumption group. The median line, quartiles, and outliers provide
# a comprehensive view of variability. If medians increase across groups,
# it suggests a dose-response relationship. Wide boxes indicate high variability.

alcgp_cases_boxplot <- ggplot(df, aes(x = alcgp, y = ncases, fill = alcgp)) +
  geom_boxplot(alpha = 0.7, color = "black", outlier.color = "red", outlier.size = 2) +
  geom_jitter(width = 0.2, alpha = 0.4, size = 0.8) +
  labs(
    title = "Distribution of Cases Across Alcohol Consumption Groups",
    subtitle = "Boxplots showing median, quartiles, and outliers for each group",
    x = "Alcohol Consumption (g/day)",
    y = "Number of Cases",
    fill = "Alcohol Group",
    caption = "Points show individual group combinations; outliers in red"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none",
    plot.caption = element_text(size = 9, hjust = 0.5)
  ) +
  scale_fill_brewer(palette = "Reds")

# Save the plot
ggsave("outputs/bivariate_cases_by_alcgp_boxplot.png", 
       plot = alcgp_cases_boxplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_cases_by_alcgp_boxplot.png\n")
print(alcgp_cases_boxplot)
cat("\n\n")

# PATTERN ANALYSIS: Boxplots reveal not just central tendencies but also
# variability. If higher alcohol groups show both higher medians and wider
# distributions, it suggests alcohol may interact with other risk factors.

# -----------------------------------------------------------------------------
# 6.4 Boxplot: Cases by Tobacco Consumption Groups
# -----------------------------------------------------------------------------

cat("Creating boxplot: Distribution of cases by tobacco consumption groups...\n")

# INTERPRETATION: Similar to alcohol, these boxplots display the distribution
# of cases within each tobacco consumption level. Comparing boxplots across
# groups reveals whether tobacco consumption is associated with case variability
# and central tendency.

tobgp_cases_boxplot <- ggplot(df, aes(x = tobgp, y = ncases, fill = tobgp)) +
  geom_boxplot(alpha = 0.7, color = "black", outlier.color = "red", outlier.size = 2) +
  geom_jitter(width = 0.2, alpha = 0.4, size = 0.8) +
  labs(
    title = "Distribution of Cases Across Tobacco Consumption Groups",
    subtitle = "Boxplots showing median, quartiles, and outliers for each group",
    x = "Tobacco Consumption (g/day)",
    y = "Number of Cases",
    fill = "Tobacco Group",
    caption = "Points show individual group combinations; outliers in red"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none",
    plot.caption = element_text(size = 9, hjust = 0.5)
  ) +
  scale_fill_brewer(palette = "Oranges")

# Save the plot
ggsave("outputs/bivariate_cases_by_tobgp_boxplot.png", 
       plot = tobgp_cases_boxplot, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_cases_by_tobgp_boxplot.png\n")
print(tobgp_cases_boxplot)
cat("\n\n")

# -----------------------------------------------------------------------------
# 6.5 Heatmap: Cases by Age and Alcohol Consumption
# -----------------------------------------------------------------------------

cat("Creating heatmap: Cases by age group and alcohol consumption...\n")

# Prepare data for heatmap
# Calculate total cases for each combination of age and alcohol groups
heatmap_data_age_alc <- df %>%
  group_by(agegp, alcgp) %>%
  summarise(total_cases = sum(ncases), .groups = 'drop')

# INTERPRETATION: This heatmap visualizes the interaction between age and alcohol
# consumption. Darker colors indicate higher case counts. Patterns can reveal:
# (1) Whether risk increases with both age and alcohol (diagonal darkening)
# (2) Age-specific effects of alcohol consumption
# (3) Age as a modifier of alcohol-related risk

heatmap_age_alc <- ggplot(heatmap_data_age_alc, aes(x = alcgp, y = agegp, fill = total_cases)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_gradient(low = "lightyellow", high = "darkred", 
                      name = "Total Cases",
                      guide = guide_colorbar(title.position = "top")) +
  labs(
    title = "Heatmap: Cases by Age Group and Alcohol Consumption",
    subtitle = "Color intensity represents total number of cases",
    x = "Alcohol Consumption (g/day)",
    y = "Age Group",
    caption = "Darker colors indicate higher case counts"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(size = 9, hjust = 0.5),
    legend.position = "right"
  ) +
  geom_text(aes(label = total_cases), color = "white", size = 3, fontface = "bold")

# Save the plot
ggsave("outputs/bivariate_heatmap_age_alcohol.png", 
       plot = heatmap_age_alc, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_heatmap_age_alcohol.png\n")
print(heatmap_age_alc)
cat("\n")

cat("Heatmap data (Age × Alcohol):\n")
print(heatmap_data_age_alc)
cat("\n\n")

# PATTERN ANALYSIS: If the heatmap shows darker colors in older age groups
# and higher alcohol consumption, it suggests both factors contribute to risk.
# If patterns are non-uniform, it may indicate interactions between factors.

# -----------------------------------------------------------------------------
# 6.6 Heatmap: Cases by Age and Tobacco Consumption
# -----------------------------------------------------------------------------

cat("Creating heatmap: Cases by age group and tobacco consumption...\n")

# Prepare data for heatmap
heatmap_data_age_tob <- df %>%
  group_by(agegp, tobgp) %>%
  summarise(total_cases = sum(ncases), .groups = 'drop')

# INTERPRETATION: This heatmap shows the relationship between age and tobacco
# consumption in relation to cancer cases. Similar interpretation to the
# age-alcohol heatmap, but specifically for tobacco effects.

heatmap_age_tob <- ggplot(heatmap_data_age_tob, aes(x = tobgp, y = agegp, fill = total_cases)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_gradient(low = "lightyellow", high = "darkorange", 
                      name = "Total Cases",
                      guide = guide_colorbar(title.position = "top")) +
  labs(
    title = "Heatmap: Cases by Age Group and Tobacco Consumption",
    subtitle = "Color intensity represents total number of cases",
    x = "Tobacco Consumption (g/day)",
    y = "Age Group",
    caption = "Darker colors indicate higher case counts"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(size = 9, hjust = 0.5),
    legend.position = "right"
  ) +
  geom_text(aes(label = total_cases), color = "white", size = 3, fontface = "bold")

# Save the plot
ggsave("outputs/bivariate_heatmap_age_tobacco.png", 
       plot = heatmap_age_tob, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_heatmap_age_tobacco.png\n")
print(heatmap_age_tob)
cat("\n")

cat("Heatmap data (Age × Tobacco):\n")
print(heatmap_data_age_tob)
cat("\n\n")

# -----------------------------------------------------------------------------
# 6.7 Heatmap: Cases by Alcohol and Tobacco Consumption
# -----------------------------------------------------------------------------

cat("Creating heatmap: Cases by alcohol and tobacco consumption...\n")

# Prepare data for heatmap showing interaction between alcohol and tobacco
heatmap_data_alc_tob <- df %>%
  group_by(alcgp, tobgp) %>%
  summarise(total_cases = sum(ncases), .groups = 'drop')

# INTERPRETATION: This heatmap explores the interaction between alcohol and
# tobacco consumption. It reveals whether these risk factors act independently
# or synergistically. If high alcohol + high tobacco shows disproportionately
# high cases, it suggests a synergistic effect (more than additive).

heatmap_alc_tob <- ggplot(heatmap_data_alc_tob, aes(x = tobgp, y = alcgp, fill = total_cases)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_gradient(low = "lightyellow", high = "darkred", 
                      name = "Total Cases",
                      guide = guide_colorbar(title.position = "top")) +
  labs(
    title = "Heatmap: Cases by Alcohol and Tobacco Consumption",
    subtitle = "Color intensity represents total number of cases",
    x = "Tobacco Consumption (g/day)",
    y = "Alcohol Consumption (g/day)",
    caption = "Darker colors indicate higher case counts; examines interaction effects"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(size = 9, hjust = 0.5),
    legend.position = "right"
  ) +
  geom_text(aes(label = total_cases), color = "white", size = 3.5, fontface = "bold")

# Save the plot
ggsave("outputs/bivariate_heatmap_alcohol_tobacco.png", 
       plot = heatmap_alc_tob, 
       width = 10, 
       height = 6, 
       dpi = 300)

cat("  Saved: outputs/bivariate_heatmap_alcohol_tobacco.png\n")
print(heatmap_alc_tob)
cat("\n")

cat("Heatmap data (Alcohol × Tobacco):\n")
print(heatmap_data_alc_tob)
cat("\n\n")

# PATTERN ANALYSIS: This is a key visualization for understanding whether
# alcohol and tobacco have synergistic effects. If the top-right corner
# (high alcohol, high tobacco) is much darker than would be expected from
# additive effects, it suggests interaction.

# -----------------------------------------------------------------------------
# 7. Additional Pattern Analysis
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("ADDITIONAL PATTERN ANALYSIS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# Cross-tabulation: Age × Alcohol × Cases
cat("Cases by Age and Alcohol (cross-tabulation):\n")
age_alc_crosstab <- df %>%
  group_by(agegp, alcgp) %>%
  summarise(total_cases = sum(ncases), .groups = 'drop') %>%
  pivot_wider(names_from = alcgp, values_from = total_cases, values_fill = 0)
print(age_alc_crosstab)
cat("\n\n")

# Cross-tabulation: Age × Tobacco × Cases
cat("Cases by Age and Tobacco (cross-tabulation):\n")
age_tob_crosstab <- df %>%
  group_by(agegp, tobgp) %>%
  summarise(total_cases = sum(ncases), .groups = 'drop') %>%
  pivot_wider(names_from = tobgp, values_from = total_cases, values_fill = 0)
print(age_tob_crosstab)
cat("\n\n")

# Summary statistics by risk groups
cat("Cases summary by high-risk flag:\n")
high_risk_summary <- df %>%
  group_by(high_risk) %>%
  summarise(
    n_groups = n(),
    total_cases = sum(ncases),
    mean_cases = round(mean(ncases), 2),
    mean_case_rate = round(mean(case_rate, na.rm = TRUE), 4),
    .groups = 'drop'
  )
print(high_risk_summary)
cat("\n\n")

# -----------------------------------------------------------------------------
# 8. KEY FINDINGS SUMMARY
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("KEY FINDINGS AND PATTERNS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

cat("EXPLORATORY DATA ANALYSIS SUMMARY:\n\n")

cat("1. UNIVARIATE PATTERNS:\n")
cat("   - Age Groups: ", 
    paste(names(table(df$agegp)), "(", table(df$agegp), ")", collapse = ", ", sep = ""), 
    "\n")
cat("   - Alcohol Groups: ", 
    paste(names(table(df$alcgp)), "(", table(df$alcgp), ")", collapse = ", ", sep = ""), 
    "\n")
cat("   - Tobacco Groups: ", 
    paste(names(table(df$tobgp)), "(", table(df$tobgp), ")", collapse = ", ", sep = ""), 
    "\n")
cat("   - Case Distribution: Mean = ", round(mean(df$ncases), 2), 
    ", Median = ", median(df$ncases), ", Range = [", 
    min(df$ncases), ", ", max(df$ncases), "]\n")
cat("   - Control Distribution: Mean = ", round(mean(df$ncontrols), 2), 
    ", Median = ", median(df$ncontrols), ", Range = [", 
    min(df$ncontrols), ", ", max(df$ncontrols), "]\n\n")

cat("2. BIVARIATE RELATIONSHIPS:\n")
cat("   - Review bar plots and boxplots to assess:\n")
cat("     * Dose-response relationships (cases increasing with consumption)\n")
cat("     * Variability within risk groups\n")
cat("     * Potential outliers or unusual patterns\n\n")

cat("3. MULTIVARIATE INTERACTIONS:\n")
cat("   - Heatmaps reveal complex interactions between:\n")
cat("     * Age × Alcohol consumption\n")
cat("     * Age × Tobacco consumption\n")
cat("     * Alcohol × Tobacco consumption\n")
cat("   - Patterns suggest whether risk factors act independently or\n")
cat("     synergistically\n\n")

cat("4. INTERPRETATION GUIDANCE:\n")
cat("   - Higher case counts in higher consumption groups suggest\n")
cat("     positive associations\n")
cat("   - Increasing medians across boxplots indicate dose-response\n")
cat("   - Darker heatmap regions show high-risk combinations\n")
cat("   - Synergistic effects appear when combined risk is greater\n")
cat("     than the sum of individual risks\n\n")

cat("=", rep("=", 60), "\n", sep = "")
cat("EDA COMPLETE - ALL VISUALIZATIONS SAVED TO outputs/ FOLDER\n")
cat("=", rep("=", 60), "\n\n", sep = "")

cat("Next Steps:\n")
cat("  1. Review all saved visualizations in the outputs/ folder\n")
cat("  2. Examine patterns and relationships identified above\n")
cat("  3. Proceed to script 04_statistical_analysis.R for formal\n")
cat("     statistical modeling and hypothesis testing\n\n")




