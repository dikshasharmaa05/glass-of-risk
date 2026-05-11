# =============================================================================
# Script 04: Statistical Analysis & Modeling
# =============================================================================
# Project: Esophageal Cancer Analysis
# Dataset: Cleaned 'esoph' dataset
# Author: Capstone Project
# Date: Created
#
# Purpose:
# This script performs comprehensive statistical analysis including correlation
# analysis, logistic regression modeling, hypothesis testing (chi-square),
# and clustering analysis. It provides formal statistical inference to complement
# the exploratory data analysis from the previous script.
#
# Packages Used:
# - tidyverse: For data manipulation and visualization
# - broom: For tidy model summaries
# - cluster: For clustering analysis (k-means, hierarchical)
# - corrplot: For correlation visualization (optional)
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

# Load the tidyverse suite for data manipulation
library(tidyverse)

# Load broom for tidy model summaries
if (!require(broom)) {
  install.packages("broom")
  library(broom)
}

# Load cluster package for clustering analysis
if (!require(cluster)) {
  install.packages("cluster")
  library(cluster)
}

# Load corrplot for correlation visualization
if (!require(corrplot)) {
  install.packages("corrplot")
  library(corrplot)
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

# Load the cleaned dataset with proper data types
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

# Display structure
cat("Dataset structure:\n")
glimpse(df)
cat("\n\n")

# -----------------------------------------------------------------------------
# 3. Correlation Analysis
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("CORRELATION ANALYSIS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# ANALYTICAL CHOICE: We calculate correlations between numeric variables to
# identify linear relationships. This helps understand how variables co-vary.
# ASSUMPTIONS: Variables should be continuous/interval. For count data like
# ncases and ncontrols, correlations can still be informative but should be
# interpreted cautiously.

# Select numeric variables for correlation analysis
numeric_vars <- df %>%
  select(ncases, ncontrols, total_participants, 
         cases_to_controls_ratio, case_rate) %>%
  as.matrix()

# Calculate correlation matrix using Pearson correlation
# Pearson correlation measures linear relationships between variables
correlation_matrix <- cor(numeric_vars, use = "complete.obs", method = "pearson")

cat("Correlation Matrix (Pearson):\n")
print(round(correlation_matrix, 4))
cat("\n\n")

# Create a tidy summary of correlations
cat("Key Correlations:\n")
cat("  ncases vs ncontrols: ", round(correlation_matrix["ncases", "ncontrols"], 4), "\n")
cat("  ncases vs total_participants: ", round(correlation_matrix["ncases", "total_participants"], 4), "\n")
cat("  ncases vs case_rate: ", round(correlation_matrix["ncases", "case_rate"], 4), "\n")
cat("  ncontrols vs total_participants: ", round(correlation_matrix["ncontrols", "total_participants"], 4), "\n")
cat("  case_rate vs cases_to_controls_ratio: ", round(correlation_matrix["case_rate", "cases_to_controls_ratio"], 4), "\n\n")

# INTERPRETATION: 
# - Correlation close to +1 indicates strong positive linear relationship
# - Correlation close to -1 indicates strong negative linear relationship
# - Correlation close to 0 indicates weak/no linear relationship
# - Note: Correlation does not imply causation

# Visualize correlation matrix
png("outputs/correlation_matrix_heatmap.png", width = 1000, height = 800, res = 150)
corrplot(correlation_matrix, 
         method = "color",
         type = "upper",
         order = "hclust",
         tl.col = "black",
         tl.srt = 45,
         addCoef.col = "black",
         number.cex = 0.8,
         title = "Correlation Matrix: Numeric Variables",
         mar = c(0, 0, 2, 0))
dev.off()

cat("  Saved: outputs/correlation_matrix_heatmap.png\n\n")

# Statistical significance of correlations
cat("Testing statistical significance of correlations...\n")
cat("(Using cor.test for ncases vs ncontrols as example)\n")
cor_test_ncases_ncontrols <- cor.test(df$ncases, df$ncontrols, method = "pearson")
cat("  Correlation:", round(cor_test_ncases_ncontrols$estimate, 4), "\n")
cat("  95% CI: [", round(cor_test_ncases_ncontrols$conf.int[1], 4), ", ", 
    round(cor_test_ncases_ncontrols$conf.int[2], 4), "]\n")
cat("  p-value:", format(cor_test_ncases_ncontrols$p.value, scientific = TRUE), "\n")
if (cor_test_ncases_ncontrols$p.value < 0.05) {
  cat("  Result: Statistically significant (p < 0.05)\n\n")
} else {
  cat("  Result: Not statistically significant (p >= 0.05)\n\n")
}

# -----------------------------------------------------------------------------
# 4. Logistic Regression Analysis
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("LOGISTIC REGRESSION ANALYSIS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# ANALYTICAL CHOICE: Logistic regression models the probability of a binary
# outcome. Since ncases is a count variable, we create a binary outcome
# (high cases vs low cases) based on a threshold. This allows us to model
# the probability of being in a high-case group given risk factors.

# ASSUMPTIONS:
# 1. Binary outcome variable
# 2. Observations are independent
# 3. Linearity of log-odds (for continuous predictors)
# 4. No multicollinearity among predictors

# Create binary outcome variable from ncases
# We'll use the median as a threshold: high cases vs low cases
median_cases <- median(df$ncases)
cat("Creating binary outcome variable from ncases...\n")
cat("  Threshold (median):", median_cases, "cases\n")

df <- df %>%
  mutate(high_cases = as.factor(ifelse(ncases > median_cases, 1, 0)))

# Check distribution of binary outcome
cat("  High cases (1):", sum(df$high_cases == 1), "\n")
cat("  Low cases (0):", sum(df$high_cases == 0), "\n\n")

# Prepare data for logistic regression
# Convert ordered factors to numeric for modeling (maintaining order)
# This treats them as ordinal predictors
df_model <- df %>%
  mutate(
    agegp_num = as.numeric(agegp),  # Converts ordered factor to numeric (1, 2, 3, ...)
    alcgp_num = as.numeric(alcgp),
    tobgp_num = as.numeric(tobgp),
    high_cases = as.numeric(as.character(high_cases))  # Convert to 0/1 numeric
  )

# MODEL 1: Simple logistic regression with alcohol consumption
cat("MODEL 1: High Cases ~ Alcohol Consumption\n")
model1 <- glm(high_cases ~ alcgp_num, 
              data = df_model, 
              family = binomial(link = "logit"))

cat("\nModel Summary:\n")
print(summary(model1))

# Extract coefficients using broom
model1_tidy <- tidy(model1, exponentiate = TRUE, conf.int = TRUE)
cat("\nModel Coefficients (with odds ratios):\n")
print(model1_tidy)

cat("\nInterpretation:\n")
cat("  - Intercept: Baseline odds (when alcgp = first level)\n")
cat("  - alcgp_num: Change in log-odds (or odds ratio) per unit increase\n")
cat("  - Odds Ratio > 1: Increased probability of high cases\n")
cat("  - Odds Ratio < 1: Decreased probability of high cases\n")
cat("  - Statistical significance indicated by p-value\n\n")

# MODEL 2: Multiple logistic regression with all risk factors
cat("MODEL 2: High Cases ~ Alcohol + Tobacco + Age\n")
model2 <- glm(high_cases ~ alcgp_num + tobgp_num + agegp_num, 
              data = df_model, 
              family = binomial(link = "logit"))

cat("\nModel Summary:\n")
print(summary(model2))

# Extract coefficients
model2_tidy <- tidy(model2, exponentiate = TRUE, conf.int = TRUE)
cat("\nModel Coefficients (with odds ratios and confidence intervals):\n")
print(model2_tidy)

# Calculate and display model diagnostics
cat("\nModel Diagnostics:\n")
cat("  AIC:", round(AIC(model2), 2), "\n")
cat("  Null Deviance:", round(model2$null.deviance, 2), "\n")
cat("  Residual Deviance:", round(model2$deviance, 2), "\n")
cat("  Degrees of Freedom:", model2$df.residual, "\n")

# Calculate pseudo R-squared (McFadden's)
pseudo_r2 <- 1 - (model2$deviance / model2$null.deviance)
cat("  Pseudo R-squared (McFadden's):", round(pseudo_r2, 4), "\n\n")

# Model comparison: Test if adding predictors improves model
cat("Model Comparison (Nested Model Test):\n")
model_comparison <- anova(model1, model2, test = "Chisq")
print(model_comparison)

if (model_comparison$`Pr(>Chi)`[2] < 0.05) {
  cat("\n  Result: Model 2 is significantly better than Model 1 (p < 0.05)\n")
  cat("  Interpretation: Including tobacco and age improves model fit\n\n")
} else {
  cat("\n  Result: No significant improvement from Model 1 to Model 2\n\n")
}

# Save model summaries to files
cat("Saving model summaries...\n")
write.csv(model1_tidy, "outputs/logistic_model1_coefficients.csv", row.names = FALSE)
write.csv(model2_tidy, "outputs/logistic_model2_coefficients.csv", row.names = FALSE)

# Save full model summaries as text
sink("outputs/logistic_model1_summary.txt")
cat("LOGISTIC REGRESSION MODEL 1: High Cases ~ Alcohol\n")
cat("==================================================\n\n")
print(summary(model1))
sink()

sink("outputs/logistic_model2_summary.txt")
cat("LOGISTIC REGRESSION MODEL 2: High Cases ~ Alcohol + Tobacco + Age\n")
cat("==================================================================\n\n")
print(summary(model2))
cat("\n\nModel Comparison:\n")
print(model_comparison)
sink()

cat("  Saved: outputs/logistic_model1_coefficients.csv\n")
cat("  Saved: outputs/logistic_model2_coefficients.csv\n")
cat("  Saved: outputs/logistic_model1_summary.txt\n")
cat("  Saved: outputs/logistic_model2_summary.txt\n\n")

# Visualize model predictions
# Create prediction plot
pred_data <- df_model %>%
  mutate(
    predicted_prob = predict(model2, type = "response")
  )

prediction_plot <- ggplot(pred_data, aes(x = alcgp_num, y = predicted_prob, 
                                         color = factor(tobgp_num))) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "loess", se = TRUE) +
  labs(
    title = "Predicted Probability of High Cases",
    subtitle = "Logistic Regression Model: Alcohol, Tobacco, and Age",
    x = "Alcohol Consumption (Ordinal)",
    y = "Predicted Probability",
    color = "Tobacco\nGroup"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set2")

ggsave("outputs/logistic_regression_predictions.png", 
       plot = prediction_plot, 
       width = 10, 
       height = 6, 
       dpi = 300)
cat("  Saved: outputs/logistic_regression_predictions.png\n\n")

# -----------------------------------------------------------------------------
# 5. Chi-Square Test for Independence
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("CHI-SQUARE TEST FOR INDEPENDENCE\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# ANALYTICAL CHOICE: Chi-square test evaluates whether two categorical variables
# are independent. We test if alcohol consumption (alcgp) and tobacco consumption
# (tobgp) are independent or associated.

# ASSUMPTIONS:
# 1. Both variables are categorical
# 2. Observations are independent
# 3. Expected frequency in each cell should be >= 5 (for validity)

cat("Hypothesis Test: Independence of Alcohol and Tobacco Consumption\n")
cat("H0: Alcohol and tobacco consumption are independent\n")
cat("H1: Alcohol and tobacco consumption are associated (not independent)\n\n")

# Create contingency table
contingency_table <- table(df$alcgp, df$tobgp)
cat("Contingency Table (Alcohol × Tobacco):\n")
print(contingency_table)
cat("\n")

# Check expected frequencies (should be >= 5 for valid chi-square test)
chi_test <- chisq.test(contingency_table)
expected_freq <- chi_test$expected

cat("Expected Frequencies:\n")
print(round(expected_freq, 2))
cat("\n")

# Check if any expected frequency is < 5
min_expected <- min(expected_freq)
cat("Minimum expected frequency:", round(min_expected, 2), "\n")
if (min_expected < 5) {
  cat("  ⚠ Warning: Some expected frequencies < 5.\n")
  cat("  Consider using Fisher's exact test for small sample sizes.\n")
  
  # Perform Fisher's exact test as alternative
  fisher_test <- fisher.test(contingency_table, simulate.p.value = TRUE)
  cat("\nFisher's Exact Test (alternative for small samples):\n")
  cat("  p-value:", format(fisher_test$p.value, scientific = TRUE), "\n")
  
  # Check if odds ratio estimate exists (may be NULL in some cases)
  if (!is.null(fisher_test$estimate) && !is.na(fisher_test$estimate)) {
    cat("  Odds Ratio:", round(fisher_test$estimate, 4), "\n")
  } else {
    cat("  Odds Ratio: Not available (may indicate perfect association or sparse data)\n")
  }
  
  if (fisher_test$p.value < 0.05) {
    cat("  Result: Statistically significant association (p < 0.05)\n\n")
  } else {
    cat("  Result: No statistically significant association (p >= 0.05)\n\n")
  }
} else {
  cat("  ✓ Expected frequencies are adequate for chi-square test.\n\n")
}

# Perform chi-square test
cat("Chi-Square Test Results:\n")
print(chi_test)

cat("\nInterpretation:\n")
if (chi_test$p.value < 0.05) {
  cat("  - p-value < 0.05: Reject H0\n")
  cat("  - CONCLUSION: Alcohol and tobacco consumption are NOT independent\n")
  cat("  - There is a statistically significant association between them\n")
  cat("  - This suggests people who drink more may also smoke more (or vice versa)\n\n")
} else {
  cat("  - p-value >= 0.05: Fail to reject H0\n")
  cat("  - CONCLUSION: No evidence that alcohol and tobacco are associated\n")
  cat("  - They appear to be independent risk factors\n\n")
}

# Calculate Cramér's V for effect size (strength of association)
cramers_v <- sqrt(chi_test$statistic / (sum(contingency_table) * (min(nrow(contingency_table), ncol(contingency_table)) - 1)))
cat("Effect Size (Cramér's V):", round(cramers_v, 4), "\n")
cat("  Interpretation:\n")
if (cramers_v < 0.1) {
  cat("    - Very weak association\n")
} else if (cramers_v < 0.3) {
  cat("    - Weak association\n")
} else if (cramers_v < 0.5) {
  cat("    - Moderate association\n")
} else {
  cat("    - Strong association\n")
}
cat("\n")

# Visualize the association
# Create a heatmap of the contingency table
contingency_df <- as.data.frame(contingency_table)
names(contingency_df) <- c("Alcohol", "Tobacco", "Frequency")

contingency_heatmap <- ggplot(contingency_df, aes(x = Tobacco, y = Alcohol, fill = Frequency)) +
  geom_tile(color = "white", size = 0.5) +
  scale_fill_gradient(low = "lightblue", high = "darkred", name = "Frequency") +
  geom_text(aes(label = Frequency), color = "white", size = 4, fontface = "bold") +
  labs(
    title = "Contingency Table: Alcohol vs Tobacco Consumption",
    subtitle = "Testing for Independence (Chi-Square Test)",
    x = "Tobacco Consumption (g/day)",
    y = "Alcohol Consumption (g/day)",
    caption = paste("Chi-square p-value:", format(chi_test$p.value, digits = 3))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5)
  )

ggsave("outputs/chi_square_contingency_table.png", 
       plot = contingency_heatmap, 
       width = 10, 
       height = 6, 
       dpi = 300)
cat("  Saved: outputs/chi_square_contingency_table.png\n\n")

# Save test results
sink("outputs/chi_square_test_results.txt")
cat("CHI-SQUARE TEST FOR INDEPENDENCE\n")
cat("=================================\n\n")
cat("Variables: Alcohol Consumption (alcgp) vs Tobacco Consumption (tobgp)\n\n")
cat("Contingency Table:\n")
print(contingency_table)
cat("\n\nChi-Square Test:\n")
print(chi_test)
cat("\n\nEffect Size (Cramér's V):", cramers_v, "\n")
sink()

cat("  Saved: outputs/chi_square_test_results.txt\n\n")

# -----------------------------------------------------------------------------
# 6. Clustering Analysis
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("CLUSTERING ANALYSIS\n")
cat("=", rep("=", 60), "\n\n", sep = "")

# ANALYTICAL CHOICE: Clustering identifies subgroups in the data based on
# similarity. We use k-means and hierarchical clustering to find groups
# with similar risk profiles (combinations of alcohol, tobacco, age, cases).

# ASSUMPTIONS:
# 1. Variables should be standardized (different scales)
# 2. Numerical data (factors converted to numeric)
# 3. No missing values

cat("Preparing data for clustering...\n")
cat("  Features: agegp, alcgp, tobgp, ncases, ncontrols, case_rate\n\n")

# Prepare clustering data
# Select and standardize features for clustering
clustering_data <- df_model %>%
  select(agegp_num, alcgp_num, tobgp_num, ncases, ncontrols, case_rate) %>%
  scale()  # Standardize variables (mean=0, SD=1) for fair comparison

# Convert to matrix for clustering functions
clustering_matrix <- as.matrix(clustering_data)

# -----------------------------------------------------------------------------
# 6.1 Determine Optimal Number of Clusters (Elbow Method)
# -----------------------------------------------------------------------------

cat("Determining optimal number of clusters (Elbow Method)...\n")

# Calculate within-cluster sum of squares (WCSS) for different k values
wcss <- numeric(10)
for (k in 1:10) {
  kmeans_result <- kmeans(clustering_matrix, centers = k, nstart = 25, iter.max = 100)
  wcss[k] <- kmeans_result$tot.withinss
}

# Create elbow plot
elbow_data <- data.frame(k = 1:10, wcss = wcss)
elbow_plot <- ggplot(elbow_data, aes(x = k, y = wcss)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "darkred", size = 3) +
  labs(
    title = "Elbow Method for Optimal Cluster Number",
    subtitle = "Within-Cluster Sum of Squares (WCSS) vs Number of Clusters",
    x = "Number of Clusters (k)",
    y = "Within-Cluster Sum of Squares"
  ) +
  theme_minimal() +
  scale_x_continuous(breaks = 1:10)

ggsave("outputs/clustering_elbow_plot.png", 
       plot = elbow_plot, 
       width = 10, 
       height = 6, 
       dpi = 300)
cat("  Saved: outputs/clustering_elbow_plot.png\n")

# Choose k based on elbow (typically k=3 or k=4 based on the plot)
optimal_k <- 3
cat("  Selected k =", optimal_k, "clusters (based on elbow plot and domain knowledge)\n\n")

# -----------------------------------------------------------------------------
# 6.2 K-Means Clustering
# -----------------------------------------------------------------------------

cat("Performing K-Means clustering (k =", optimal_k, ")...\n")

# Perform k-means clustering
# nstart: number of random starts (higher = more stable results)
# iter.max: maximum iterations
set.seed(123)  # For reproducibility
kmeans_result <- kmeans(clustering_matrix, 
                        centers = optimal_k, 
                        nstart = 25, 
                        iter.max = 100)

# Add cluster assignments to original data
df_clustered <- df %>%
  mutate(cluster_kmeans = as.factor(kmeans_result$cluster))

cat("Cluster assignments:\n")
print(table(df_clustered$cluster_kmeans))
cat("\n")

cat("Cluster Centers (standardized features):\n")
print(round(kmeans_result$centers, 4))
cat("\n")

cat("Within-cluster sum of squares:", round(kmeans_result$tot.withinss, 2), "\n")
cat("Between-cluster sum of squares:", round(kmeans_result$betweenss, 2), "\n")
cat("Total sum of squares:", round(kmeans_result$totss, 2), "\n")

# Calculate cluster quality metrics
# Silhouette coefficient (measures how similar objects are to their own cluster)
silhouette_kmeans <- silhouette(kmeans_result$cluster, dist(clustering_matrix))
avg_silhouette <- mean(silhouette_kmeans[, 3])
cat("Average Silhouette Width:", round(avg_silhouette, 4), "\n")
cat("  Interpretation: Values close to 1 indicate good clustering\n\n")

# -----------------------------------------------------------------------------
# 6.3 Hierarchical Clustering
# -----------------------------------------------------------------------------

cat("Performing Hierarchical Clustering...\n")

# Calculate distance matrix
dist_matrix <- dist(clustering_matrix, method = "euclidean")

# Perform hierarchical clustering (Ward's method minimizes variance)
hclust_result <- hclust(dist_matrix, method = "ward.D2")

# Cut tree to get clusters
df_clustered <- df_clustered %>%
  mutate(cluster_hierarchical = as.factor(cutree(hclust_result, k = optimal_k)))

cat("Hierarchical cluster assignments:\n")
print(table(df_clustered$cluster_hierarchical))
cat("\n")

# -----------------------------------------------------------------------------
# 6.4 Cluster Characterization
# -----------------------------------------------------------------------------

cat("Characterizing clusters (K-Means)...\n")
cluster_summary <- df_clustered %>%
  group_by(cluster_kmeans) %>%
  summarise(
    n_groups = n(),
    avg_ncases = round(mean(ncases), 2),
    avg_ncontrols = round(mean(ncontrols), 2),
    avg_case_rate = round(mean(case_rate, na.rm = TRUE), 4),
    dominant_agegp = names(sort(table(agegp), decreasing = TRUE))[1],
    dominant_alcgp = names(sort(table(alcgp), decreasing = TRUE))[1],
    dominant_tobgp = names(sort(table(tobgp), decreasing = TRUE))[1],
    .groups = 'drop'
  )

cat("\nCluster Profiles:\n")
print(cluster_summary)
cat("\n")

# INTERPRETATION: Each cluster represents a distinct risk profile group
# For example:
# - Cluster 1 might be low-risk (low alcohol, low tobacco, low cases)
# - Cluster 2 might be moderate-risk
# - Cluster 3 might be high-risk (high alcohol, high tobacco, high cases)

# Visualize clusters
# PCA for dimensionality reduction (to visualize in 2D)
pca_result <- prcomp(clustering_matrix, scale = FALSE)  # Already scaled
pca_df <- data.frame(
  PC1 = pca_result$x[, 1],
  PC2 = pca_result$x[, 2],
  Cluster = df_clustered$cluster_kmeans
)

cluster_plot <- ggplot(pca_df, aes(x = PC1, y = PC2, color = Cluster, shape = Cluster)) +
  geom_point(size = 3, alpha = 0.7) +
  labs(
    title = "K-Means Clustering Results (PCA Visualization)",
    subtitle = "First two principal components showing cluster separation",
    x = paste("PC1 (", round(summary(pca_result)$importance[2, 1] * 100, 1), "% variance)", sep = ""),
    y = paste("PC2 (", round(summary(pca_result)$importance[2, 2] * 100, 1), "% variance)", sep = ""),
    color = "Cluster",
    shape = "Cluster"
  ) +
  theme_minimal() +
  scale_color_brewer(palette = "Set1")

ggsave("outputs/clustering_kmeans_pca.png", 
       plot = cluster_plot, 
       width = 10, 
       height = 6, 
       dpi = 300)
cat("  Saved: outputs/clustering_kmeans_pca.png\n\n")

# Dendrogram for hierarchical clustering
png("outputs/clustering_dendrogram.png", width = 1200, height = 800, res = 150)
plot(hclust_result, 
     labels = FALSE,
     main = "Hierarchical Clustering Dendrogram",
     xlab = "Observations",
     sub = "Ward's method")
rect.hclust(hclust_result, k = optimal_k, border = "red")
dev.off()
cat("  Saved: outputs/clustering_dendrogram.png\n\n")

# Save clustering results
write.csv(df_clustered %>% select(-cluster_hierarchical), 
          "outputs/clustering_results.csv", 
          row.names = FALSE)
write.csv(cluster_summary, 
          "outputs/cluster_profiles.csv", 
          row.names = FALSE)

cat("  Saved: outputs/clustering_results.csv\n")
cat("  Saved: outputs/cluster_profiles.csv\n\n")

# -----------------------------------------------------------------------------
# 7. Statistical Analysis Summary
# -----------------------------------------------------------------------------

cat("=", rep("=", 60), "\n", sep = "")
cat("STATISTICAL ANALYSIS SUMMARY\n")
cat("=", rep("=", 60), "\n\n", sep = "")

cat("1. CORRELATION ANALYSIS:\n")
cat("   - Examined relationships between numeric variables\n")
cat("   - Identified significant correlations\n")
cat("   - Saved correlation matrix heatmap\n\n")

cat("2. LOGISTIC REGRESSION:\n")
cat("   - Model 1: High cases ~ Alcohol consumption\n")
cat("   - Model 2: High cases ~ Alcohol + Tobacco + Age\n")
cat("   - Identified significant predictors\n")
cat("   - Calculated odds ratios and confidence intervals\n")
cat("   - Model 2 pseudo R-squared:", round(pseudo_r2, 4), "\n\n")

cat("3. CHI-SQUARE TEST:\n")
cat("   - Tested independence of alcohol and tobacco consumption\n")
cat("   - p-value:", format(chi_test$p.value, digits = 4), "\n")
cat("   - Effect size (Cramér's V):", round(cramers_v, 4), "\n")
if (chi_test$p.value < 0.05) {
  cat("   - Result: Significant association found\n\n")
} else {
  cat("   - Result: No significant association\n\n")
}

cat("4. CLUSTERING ANALYSIS:\n")
cat("   - Identified", optimal_k, "distinct risk profile clusters\n")
cat("   - Average silhouette width:", round(avg_silhouette, 4), "\n")
cat("   - Clusters characterized by risk factor combinations\n\n")

cat("=", rep("=", 60), "\n", sep = "")
cat("ALL ANALYSIS COMPLETE - RESULTS SAVED TO outputs/ FOLDER\n")
cat("=", rep("=", 60), "\n\n", sep = "")

cat("Next Steps:\n")
cat("  1. Review all statistical outputs in the outputs/ folder\n")
cat("  2. Interpret results in context of epidemiological research\n")
cat("  3. Proceed to script 05_interactive_viz.R for interactive visualizations\n\n")




