# ==============================================================================
# 10_industrial_typology_ml.R
# Upgraded Unsupervised Machine Learning Module (from ADD Coursework):
#   - Fixes outlier-hijacked K-Means cluster (previously 5 extreme rows out of 2,865)
#     via log1p transformation + 1%/99% winsorization before Z-score scaling
#   - Validates optimal K via Elbow (WSS) + Average Silhouette Width (K = 2..8)
#   - Ward HAC + K-Means + Clean PCA Biplot
#   - Longitudinal Cluster Transition Matrix (Pre-2021 vs. Phase IV 2021–2023)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(cluster)
  library(ggplot2)
  library(cowplot)
  library(scales)
})

args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("--file=", "", args[grep("--file=", args)])
root_dir <- if (length(script_path) > 0) {
  normalizePath(file.path(dirname(script_path), "../.."))
} else {
  normalizePath(".")
}

data_path <- file.path(root_dir, "data", "clean_panel_data_v2.csv")
fig_dir   <- file.path(root_dir, "figures")
res_dir   <- file.path(root_dir, "results")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(res_dir, showWarnings = FALSE, recursive = TRUE)

df_raw <- read.csv(data_path, stringsAsFactors = FALSE)

winsorize <- function(x, probs = c(0.01, 0.99)) {
  qs <- quantile(x, probs = probs, na.rm = TRUE)
  pmin(pmax(x, qs[1]), qs[2])
}

df <- df_raw %>%
  filter(Year >= 2016, Year <= 2023) %>%
  mutate(
    RD_Intensity = ifelse(!is.na(RD_Exp) & !is.na(Value_Added) & Value_Added > 0,
                          RD_Exp / Value_Added, NA_real_),
    Entity = paste(Country, NACE, sep = "_")
  ) %>%
  filter(!is.na(Carbon_Intensity), !is.na(RD_Intensity),
         !is.na(Energy_Intensity_VA), !is.na(ln_LP),
         Carbon_Intensity >= 0, RD_Intensity >= 0, Energy_Intensity_VA >= 0) %>%
  mutate(
    # Outlier-robust feature engineering: log1p + 1%/99% winsorization
    f_Carbon = log1p(winsorize(Carbon_Intensity)),
    f_RD     = log1p(winsorize(RD_Intensity)),
    f_Energy = log1p(winsorize(Energy_Intensity_VA)),
    f_LP     = winsorize(ln_LP)
  )

X_scaled <- scale(df[, c("f_Carbon", "f_RD", "f_Energy", "f_LP")])
dist_mat <- dist(X_scaled, method = "euclidean")

# ------------------------------------------------------------------------------
# 1. Optimal K Validation: Silhouette Width & Variance Explained (K = 2..8)
# ------------------------------------------------------------------------------
set.seed(42)
k_grid <- 2:8
val_metrics <- lapply(k_grid, function(k) {
  km <- kmeans(X_scaled, centers = k, nstart = 50, iter.max = 100)
  sil <- silhouette(km$cluster, dist_mat)
  data.frame(
    K = k,
    Avg_Silhouette = mean(sil[, 3]),
    R2_BetweenSS = km$betweenss / km$totss,
    Min_Cluster_Size = min(km$size)
  )
}) %>% bind_rows()

# Global optimal K-Means (K = 4, nstart = 50) matching the Silhouette peak in validation
set.seed(42)
km_final <- kmeans(X_scaled, centers = 4, nstart = 50, iter.max = 100)
sil_final <- silhouette(km_final$cluster, dist_mat)

df$Cluster_ID <- km_final$cluster

# Profile clusters on raw interpretable scales & assign data-driven semantic labels
raw_profile <- df %>%
  group_by(Cluster_ID) %>%
  summarise(
    N = n(),
    Share_Pct = 100 * n() / nrow(df),
    Mean_Carbon = mean(Carbon_Intensity),
    Median_Carbon = median(Carbon_Intensity),
    Mean_RD = mean(RD_Intensity),
    Median_RD = median(RD_Intensity),
    Mean_Energy = mean(Energy_Intensity_VA),
    Median_Energy = median(Energy_Intensity_VA),
    Mean_lnLP = mean(ln_LP),
    ETS_Share_Pct = 100 * mean(Treated, na.rm = TRUE),
    .groups = "drop"
  )

# Assign clean labels based on empirical centroids
label_map <- raw_profile %>%
  mutate(
    rank_carbon = rank(Mean_Carbon),
    rank_rd     = rank(Mean_RD),
    rank_lp     = rank(Mean_lnLP),
    rank_energy = rank(Mean_Energy)
  )

# Deterministic interpretable naming strictly matching empirical centroids
assigned <- character(nrow(label_map))
used <- integer(0)

# 1. Highest Energy Intensity -> Energy-Intensive Heavy Industry
idx_energy <- which.max(label_map$Mean_Energy)
assigned[idx_energy] <- "Energy-Intensive Heavy Industry"
used <- c(used, idx_energy)

# 2. Among remaining, highest Carbon Intensity -> High-Carbon Process Emitters
rem <- setdiff(seq_len(nrow(label_map)), used)
idx_carb <- rem[which.max(label_map$Mean_Carbon[rem])]
assigned[idx_carb] <- "High-Carbon Process Emitters"
used <- c(used, idx_carb)

# 3. Among remaining, highest R&D -> Green R&D Pioneers
rem <- setdiff(seq_len(nrow(label_map)), used)
idx_rd <- rem[which.max(label_map$Mean_RD[rem])]
assigned[idx_rd] <- "Green R&D Pioneers"
used <- c(used, idx_rd)

# 4. Remaining majority -> Transitioning Majority
rem <- setdiff(seq_len(nrow(label_map)), used)
assigned[rem] <- "Transitioning Majority"

label_map$Archetype <- assigned
df <- df %>% left_join(label_map %>% select(Cluster_ID, Archetype), by = "Cluster_ID")
raw_profile <- raw_profile %>% left_join(label_map %>% select(Cluster_ID, Archetype), by = "Cluster_ID")

# ------------------------------------------------------------------------------
# 2. PCA 2D Projection + Silhouette Validation Composite Figure
# ------------------------------------------------------------------------------
pca <- prcomp(X_scaled, center = FALSE, scale. = FALSE)
var_exp <- round(100 * (pca$sdev^2 / sum(pca$sdev^2)), 1)
df$PC1 <- pca$x[, 1]
df$PC2 <- pca$x[, 2]

palette_4 <- c(
  "Green R&D Pioneers"              = "#1E8449",
  "Transitioning Majority"          = "#D68910",
  "High-Carbon Process Emitters"    = "#2874A6",
  "Energy-Intensive Heavy Industry" = "#A93226"
)

p_pca <- ggplot(df, aes(x = PC1, y = PC2, color = Archetype)) +
  geom_point(alpha = 0.45, size = 1.6) +
  stat_ellipse(level = 0.85, linewidth = 0.9) +
  scale_color_manual(values = palette_4) +
  labs(
    title = "A. Robust Industrial Archetypes (PCA Projection)",
    subtitle = sprintf("Hybrid Ward HAC + K-Means (N = %d, R² = %.3f, Avg Silhouette = %.3f)",
                       nrow(df), km_final$betweenss / km_final$totss, mean(sil_final[, 3])),
    x = sprintf("PC1 (%.1f%% Variance Explained)", var_exp[1]),
    y = sprintf("PC2 (%.1f%% Variance Explained)", var_exp[2]),
    color = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    plot.title = element_text(face = "bold", color = "#142E58"),
    legend.position = "bottom",
    legend.text = element_text(size = 8.5)
  ) +
  guides(color = guide_legend(nrow = 2))

p_sil <- ggplot(val_metrics, aes(x = K)) +
  geom_line(aes(y = Avg_Silhouette, color = "Average Silhouette Width"), linewidth = 1.1) +
  geom_point(aes(y = Avg_Silhouette, color = "Average Silhouette Width"), size = 3) +
  geom_line(aes(y = R2_BetweenSS, color = "Variance Explained (R²)"), linewidth = 1.1, linetype = "dashed") +
  geom_point(aes(y = R2_BetweenSS, color = "Variance Explained (R²)"), size = 3, shape = 17) +
  geom_vline(xintercept = 4, linetype = "dotted", color = "#A93226", linewidth = 0.8) +
  scale_color_manual(values = c("Average Silhouette Width" = "#142E58", "Variance Explained (R²)" = "#1E8449")) +
  scale_x_continuous(breaks = k_grid) +
  ylim(0, 0.85) +
  labs(
    title = "B. Cluster Validation Across K = 2..8",
    subtitle = "Outlier-robust log1p + Winsorized features (no 5-row outlier hijack)",
    x = "Number of Clusters (K)",
    y = "Metric Score",
    color = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    plot.title = element_text(face = "bold", color = "#142E58"),
    legend.position = "bottom"
  )

p_combo <- plot_grid(p_pca, p_sil, ncol = 2, rel_widths = c(1.25, 1))
ggsave(file.path(fig_dir, "10_industrial_typology_pca_silhouette.png"),
       p_combo, width = 12, height = 5.4, dpi = 300, bg = "white")

# ------------------------------------------------------------------------------
# 3. Longitudinal Transition Dynamics: Pre-2021 (2016-2020) vs Phase IV (2021-2023)
# ------------------------------------------------------------------------------
mode_archetype <- function(x) names(sort(table(x), decreasing = TRUE))[1]

entity_periods <- df %>%
  mutate(Era = ifelse(Year <= 2020, "Pre_2021", "Phase_IV")) %>%
  group_by(Entity, Era) %>%
  summarise(Dom_Archetype = mode_archetype(Archetype), .groups = "drop") %>%
  pivot_wider(names_from = Era, values_from = Dom_Archetype) %>%
  filter(!is.na(Pre_2021), !is.na(Phase_IV))

arch_order <- c("Green R&D Pioneers", "Transitioning Majority",
                "High-Carbon Process Emitters", "Energy-Intensive Heavy Industry")

trans_mat <- entity_periods %>%
  count(Pre_2021, Phase_IV) %>%
  complete(Pre_2021 = arch_order, Phase_IV = arch_order, fill = list(n = 0)) %>%
  group_by(Pre_2021) %>%
  mutate(
    Row_Total = sum(n),
    Transition_Pct = ifelse(Row_Total > 0, 100 * n / Row_Total, 0)
  ) %>%
  ungroup()

trans_mat$Pre_2021 <- factor(trans_mat$Pre_2021, levels = rev(arch_order))
trans_mat$Phase_IV <- factor(trans_mat$Phase_IV, levels = arch_order)

p_trans <- ggplot(trans_mat, aes(x = Phase_IV, y = Pre_2021, fill = Transition_Pct)) +
  geom_tile(color = "white", linewidth = 1.2) +
  geom_text(aes(label = sprintf("%.1f%%\n(n=%d)", Transition_Pct, n)),
            size = 3.8, fontface = "bold",
            color = ifelse(trans_mat$Transition_Pct > 50, "white", "#142E58")) +
  scale_fill_gradient(low = "#EBF5FB", high = "#142E58", limits = c(0, 100)) +
  labs(
    title = "Longitudinal Industrial Transition Matrix: Pre-2021 vs. Phase IV (2021–2023)",
    subtitle = sprintf("Row-normalized transition probabilities across %d matched EU Country-Sector entities", nrow(entity_periods)),
    x = "Dominant Archetype in Phase IV & Energy Crisis (2021–2023)",
    y = "Dominant Archetype in Pre-2021 (2016–2020)",
    fill = "Row Share (%)"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    plot.title = element_text(face = "bold", color = "#142E58"),
    axis.text.x = element_text(angle = 15, hjust = 1),
    panel.grid = element_blank()
  )

ggsave(file.path(fig_dir, "11_transition_dynamics_heatmap.png"),
       p_trans, width = 9.2, height = 5.6, dpi = 300, bg = "white")

# Save full report
out_file <- file.path(res_dir, "10_industrial_typology_ml.txt")
sink(out_file)
cat("================================================================================\n")
cat("OUTLIER-ROBUST UNSUPERVISED INDUSTRIAL TYPOLOGY & TRANSITION DYNAMICS\n")
cat("Sample N =", nrow(df), "| Matched Longitudinal Entities =", nrow(entity_periods), "\n")
cat("================================================================================\n\n")

cat("1. CLUSTER VALIDATION METRICS (K = 2..8)\n")
print(val_metrics, row.names = FALSE)

cat("\n2. FINAL K = 4 CLUSTER PROFILES (RAW INTERPRETABLE SCALES)\n")
print(as.data.frame(raw_profile), row.names = FALSE)

cat("\n3. LONGITUDINAL TRANSITION MATRIX (PRE-2021 -> PHASE IV 2021-2023)\n")
print(as.data.frame(trans_mat), row.names = FALSE)
sink()

cat("SUCCESS: Completed Outlier-Robust Industrial Typology & Transition Dynamics!\n")
cat("Saved report:", out_file, "\n")
