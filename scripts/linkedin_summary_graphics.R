# =============================================================================
# LinkedIn-ready summary graphics (Model 2 + clustering)
# =============================================================================
# Reads outputs from the analysis pipeline and saves polished PNGs for posts.
# Run from project root:
#   Rscript scripts/linkedin_summary_graphics.R
# =============================================================================

if (basename(getwd()) == "scripts") {
  setwd("..")
} else if (!dir.exists("outputs") && dir.exists("../outputs")) {
  setwd("..")
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(readr)
  library(cluster)
})

if (!dir.exists("outputs")) {
  dir.create("outputs", showWarnings = FALSE)
}

if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages("patchwork", repos = "https://cloud.r-project.org", quiet = TRUE)
}
library(patchwork)

# --- Shared theme for “slide” look ------------------------------------------
slide_theme <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = rel(1.25), hjust = 0, margin = margin(b = 8)),
      plot.subtitle = element_text(color = "gray35", hjust = 0, margin = margin(b = 12)),
      plot.caption = element_text(color = "gray40", size = rel(0.78), hjust = 0, lineheight = 1.2),
      panel.grid.minor = element_blank(),
      plot.margin = margin(16, 20, 16, 20),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# =============================================================================
# 1) Model 2 highlights (from saved summary + OR table)
# =============================================================================

coef_path <- "outputs/logistic_model2_coefficients.csv"
sum_path <- "outputs/logistic_model2_summary.txt"
stopifnot(file.exists(coef_path), file.exists(sum_path))

coef_tbl <- read_csv(coef_path, show_col_types = FALSE) %>%
  filter(term != "(Intercept)")

sum_txt <- readLines(sum_path, warn = FALSE)

parse_dev <- function(label) {
  line <- sum_txt[grepl(label, sum_txt, fixed = TRUE)][1]
  if (is.na(line)) return(NA_real_)
  m <- regmatches(line, regexpr("[0-9]+\\.[0-9]+", line))
  if (length(m)) as.numeric(m) else NA_real_
}

null_dev <- parse_dev("Null deviance")
resid_dev <- parse_dev("Residual deviance")
aic_line <- sum_txt[grepl("^AIC:", sum_txt)][1]
aic_val <- as.numeric(sub("^AIC:\\s*", "", trimws(aic_line)))

pseudo_r2 <- 1 - (resid_dev / null_dev)

# Nested model test: row "2 ... 107.11  2   13.314 0.001285 **"
cmp_row <- sum_txt[str_detect(sum_txt, "^2\\s+\\d+\\s+[0-9]+\\.[0-9]+\\s+2\\s+[0-9]+\\.[0-9]+\\s+[0-9]+\\.[0-9]+")]
delta_dev <- NA_real_
anova_p <- NA_real_
if (length(cmp_row)) {
  # Groups: (1) full, (2) resid dev model 2, (3) LR deviance, (4) p-value
  m <- str_match(cmp_row[1], "^2\\s+\\d+\\s+([0-9.]+)\\s+2\\s+([0-9.]+)\\s+([0-9.]+)")
  if (!is.na(m[1, 3])) delta_dev <- as.numeric(m[1, 3])
  if (!is.na(m[1, 4])) anova_p <- as.numeric(m[1, 4])
}

fmt_or <- function(or, lo, hi, p) {
  sig <- if (is.na(p)) "" else if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else if (p < 0.1) "." else ""
  sprintf(
    "OR = %.2f   95%% CI [%.2f, %.2f]   p = %s%s",
    or, lo, hi,
    formatC(p, format = "f", digits = 3),
    sig
  )
}

row_age <- coef_tbl %>% filter(term == "agegp_num") %>% slice(1)
row_alc <- coef_tbl %>% filter(term == "alcgp_num") %>% slice(1)
row_tob <- coef_tbl %>% filter(term == "tobgp_num") %>% slice(1)

lines_body <- c(
  "Outcome: high case count vs low (median split on ncases).",
  "Predictors: ordinal scores for age, alcohol, tobacco.",
  "",
  paste0("• Age (per level):     ", fmt_or(row_age$estimate, row_age$conf.low, row_age$conf.high, row_age$p.value)),
  paste0("• Alcohol (per level): ", fmt_or(row_alc$estimate, row_alc$conf.low, row_alc$conf.high, row_alc$p.value), "  (ns at α = 0.05)"),
  paste0("• Tobacco (per level): ", fmt_or(row_tob$estimate, row_tob$conf.low, row_tob$conf.high, row_tob$p.value), "  (ns at α = 0.05)"),
  "",
  sprintf("McFadden pseudo-R² ≈ %.2f   |   AIC = %.1f", pseudo_r2, aic_val),
  sprintf(
    "vs. alcohol-only model: Δ deviance = %.2f, p = %s",
    null_dev - resid_dev,
    if (is.na(anova_p)) "—" else formatC(anova_p, format = "f", digits = 4)
  )
)

p_model <- ggplot() +
  aes(x = 0, y = 0) +
  geom_blank() +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  labs(
    title = "Logistic model highlights",
    subtitle = "High cases ~ alcohol + tobacco + age",
    caption = paste(lines_body, collapse = "\n")
  ) +
  slide_theme() +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    plot.caption = element_text(hjust = 0, size = rel(0.95), color = "gray15", lineheight = 1.35)
  )

ggsave(
  "outputs/linkedin_model2_highlights.png",
  p_model,
  width = 9,
  height = 7,
  dpi = 300,
  bg = "white"
)
message("Wrote outputs/linkedin_model2_highlights.png")

# =============================================================================
# 2) Cluster infographic: case-rate profile + PCA (same spec as script 04)
# =============================================================================

data_path <- "data/esoph_cleaned.csv"
stopifnot(file.exists(data_path))

df <- read_csv(
  data_path,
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
  )
)

median_cases <- median(df$ncases)
df <- df %>%
  mutate(high_cases = as.factor(ifelse(ncases > median_cases, 1, 0)))

df_model <- df %>%
  mutate(
    agegp_num = as.numeric(agegp),
    alcgp_num = as.numeric(alcgp),
    tobgp_num = as.numeric(tobgp),
    high_cases = as.numeric(as.character(high_cases))
  )

clustering_data <- df_model %>%
  select(agegp_num, alcgp_num, tobgp_num, ncases, ncontrols, case_rate) %>%
  scale()
clustering_matrix <- as.matrix(clustering_data)

set.seed(123)
k_opt <- 3
km <- kmeans(clustering_matrix, centers = k_opt, nstart = 25, iter.max = 100)
df_plot <- df %>%
  mutate(cluster_kmeans = factor(km$cluster))

sil <- silhouette(km$cluster, dist(clustering_matrix))
avg_sil <- mean(sil[, 3])

prof <- read_csv("outputs/cluster_profiles.csv", show_col_types = FALSE) %>%
  mutate(
    cluster_kmeans = factor(as.character(cluster_kmeans), levels = as.character(seq_len(k_opt))),
    label = paste0("Cluster ", cluster_kmeans)
  )

p_bars <- prof %>%
  ggplot(aes(x = reorder(label, avg_case_rate), y = avg_case_rate, fill = label)) +
  geom_col(width = 0.72, alpha = 0.92) +
  geom_text(
    aes(label = scales::percent(avg_case_rate, accuracy = 0.1)),
    hjust = -0.05,
    size = 4.2,
    fontface = "bold"
  ) +
  geom_text(
    aes(y = 0.002, label = paste0("n = ", n_groups, " strata")),
    hjust = 0,
    vjust = 0,
    nudge_y = 0,
    size = 3.2,
    color = "gray25",
    inherit.aes = TRUE
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), expand = expansion(mult = c(0.02, 0.18))) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Cluster profiles (k-means)",
    subtitle = "Average case rate within each cluster of (age × alcohol × tobacco) strata",
    x = NULL,
    y = "Average case rate",
    caption = paste0(
      "Dominant patterns (modal strata):  ",
      paste(
        sprintf(
          "C%s → age %s, alcohol %s, tobacco %s",
          prof$cluster_kmeans,
          prof$dominant_agegp,
          prof$dominant_alcgp,
          prof$dominant_tobgp
        ),
        collapse = "  ·  "
      )
    )
  ) +
  slide_theme() +
  theme(legend.position = "none")

pca_result <- prcomp(clustering_matrix, scale. = FALSE)
pca_df <- as_tibble(pca_result$x[, 1:2]) %>%
  mutate(Cluster = df_plot$cluster_kmeans, .before = 1)

vexp <- summary(pca_result)$importance[2, 1:2]

p_pca <- pca_df %>%
  ggplot(aes(PC1, PC2, color = Cluster, shape = Cluster)) +
  geom_point(size = 3, alpha = 0.85) +
  scale_color_brewer(palette = "Set2") +
  scale_shape_manual(values = c(16, 17, 15)) +
  labs(
    title = "Strata in PCA space",
    subtitle = "Same k-means labels; axes = principal components of standardized clustering features",
    x = sprintf("PC1 (%.0f%% variance)", 100 * vexp[1]),
    y = sprintf("PC2 (%.0f%% variance)", 100 * vexp[2]),
    caption = sprintf("Average silhouette width = %.3f (k = %d, nstart = 25)", avg_sil, k_opt)
  ) +
  slide_theme() +
  theme(legend.position = "top")

p_combo <- p_bars / p_pca + plot_layout(heights = c(1, 1.15))

ggsave(
  "outputs/linkedin_cluster_infographic.png",
  p_combo,
  width = 9,
  height = 10,
  dpi = 300,
  bg = "white"
)
message("Wrote outputs/linkedin_cluster_infographic.png")

message("\nDone. Attach these to your post:\n",
        "  - outputs/linkedin_model2_highlights.png\n",
        "  - outputs/linkedin_cluster_infographic.png\n")
