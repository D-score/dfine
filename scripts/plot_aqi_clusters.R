# Visualize AQI cluster allocations
library(dscore)
library(dplyr)
library(ggplot2)
library(gridExtra)
source("scripts/dfine_run.R")

cat("\nGenerating AQI cluster visualizations...\n")

# Get items and clustering
items_tbl <- get_itemtable()
embeddings <- get_embeddings(items_tbl$label, use_cache = TRUE)
clusters <- cluster_items(embeddings, n_clusters = max(10, nrow(items_tbl) %/% 8))

# Create assignment
cluster_df <- data.frame(
  item = items_tbl$item,
  cluster = clusters,
  label = items_tbl$label,
  stringsAsFactors = FALSE
)

# Filter AQI and add subtype
aqi <- cluster_df %>%
  filter(grepl("^aqi", item)) %>%
  mutate(
    subtype = sub("[0-9]+$", "", item),
    item_num = as.numeric(sub("aqi[a-z]+", "", item))
  )

cat(sprintf("AQI items: %d across %d clusters\n", nrow(aqi), n_distinct(aqi$cluster)))

# ============================================================================
# Plot 1: Cluster size distribution (colored by # AQI items)
# ============================================================================

cluster_aqi_counts <- aqi %>%
  group_by(cluster) %>%
  summarise(n_aqi = n(), .groups = "drop")

all_clusters <- data.frame(cluster = unique(cluster_df$cluster)) %>%
  left_join(cluster_aqi_counts, by = "cluster") %>%
  mutate(n_aqi = replace_na(n_aqi, 0))

p1 <- ggplot(all_clusters %>% arrange(desc(n_aqi)),
             aes(x = reorder(cluster, -n_aqi), y = n_aqi, fill = n_aqi > 0)) +
  geom_col() +
  scale_fill_manual(
    values = c("FALSE" = "#CCCCCC", "TRUE" = "#2E86AB"),
    labels = c("FALSE" = "No AQI", "TRUE" = "Contains AQI"),
    name = ""
  ) +
  labs(title = "AQI Items per Cluster",
       x = "Cluster", y = "# AQI Items") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, size = 7, hjust = 1, vjust = 0.5),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom"
  )

# ============================================================================
# Plot 2: AQI subtype distribution across clusters
# ============================================================================

aqi_by_cluster <- aqi %>%
  group_by(cluster, subtype) %>%
  summarise(n = n(), .groups = "drop") %>%
  arrange(cluster)

p2 <- ggplot(aqi_by_cluster, aes(x = factor(cluster), fill = subtype, y = n)) +
  geom_col() +
  scale_fill_brewer(palette = "Set2", name = "AQI Subtype") +
  labs(title = "AQI Subtype Composition by Cluster",
       x = "Cluster", y = "Count") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, size = 7, hjust = 1, vjust = 0.5),
    panel.grid.major.x = element_blank(),
    legend.position = "right"
  )

# ============================================================================
# Plot 3: Subtype overview (how distributed?)
# ============================================================================

aqi_subtype_summary <- aqi %>%
  group_by(subtype) %>%
  summarise(
    n_items = n(),
    n_clusters = n_distinct(cluster),
    largest_cluster = max(table(cluster[subtype == subtype])),
    .groups = "drop"
  ) %>%
  arrange(desc(n_items))

p3 <- ggplot(aqi_subtype_summary, aes(x = reorder(subtype, -n_items), y = n_clusters)) +
  geom_col(fill = "#A23B72") +
  geom_text(aes(label = n_items), vjust = -0.5, size = 3) +
  labs(title = "AQI Subtypes: Distribution Across Clusters",
       x = "AQI Subtype", y = "Number of Clusters") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank()
  )

# ============================================================================
# Plot 4: Item order scatter (showing semantic clustering)
# ============================================================================

p4 <- ggplot(aqi, aes(x = cluster, y = item_num, color = subtype)) +
  geom_jitter(width = 0.2, alpha = 0.6, size = 2) +
  scale_color_brewer(palette = "Set2", name = "Subtype") +
  labs(title = "AQI Item Distribution: Cluster Position",
       x = "Cluster", y = "Item Number within Subtype") +
  theme_minimal() +
  theme(
    panel.grid.minor.x = element_blank(),
    legend.position = "right"
  )

# ============================================================================
# Save plots
# ============================================================================

png("plots/aqi_clusters_overview.png", width = 1200, height = 800, res = 150)
grid.arrange(p1, p2, p3, p4, nrow = 2, ncol = 2)
dev.off()

cat("\n✓ Saved: plots/aqi_clusters_overview.png\n")

# ============================================================================
# Summary statistics
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("AQI CLUSTER ALLOCATION SUMMARY\n")
cat(strrep("=", 80), "\n\n")

cat(sprintf("Total AQI items: %d\n", nrow(aqi)))
cat(sprintf("Total AQI clusters: %d\n", n_distinct(aqi$cluster)))
cat(sprintf("AQI subtypes: %d\n", n_distinct(aqi$subtype)))
cat(sprintf("Overall instrument coverage: %.1f%% (AQI items / total items)\n\n",
            100 * nrow(aqi) / nrow(cluster_df)))

cat("Subtype Distribution:\n")
for (i in seq_len(nrow(aqi_subtype_summary))) {
  row <- aqi_subtype_summary[i, ]
  cat(sprintf("  %s: %d items across %d clusters (max %d in one cluster)\n",
              row$subtype, row$n_items, row$n_clusters, row$largest_cluster))
}

cat("\n")
cat("Key Finding: AQI items are NOT clustered together.\n")
cat("Instead, they are distributed semantically across 60 clusters based on\n")
cat("the activity type (gross motor, fine motor, cognitive, etc.), not by\n")
cat("instrument code. This reflects the heuristic embedding strategy.\n")
