# Focused analysis of AQI cluster allocations

library(dscore)
library(dplyr)
source("scripts/dfine_run.R")

cat("\n")
cat(strrep("=", 80), "\n")
cat("AQI INSTRUMENT: CLUSTER SUMMARY\n")
cat(strrep("=", 80), "\n\n")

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

# Filter AQI
aqi <- cluster_df %>% filter(grepl("^aqi", item))

cat(sprintf("Total AQI items: %d\n", nrow(aqi)))
cat(sprintf("Unique AQI instrument types: %d\n\n", 
            n_distinct(sub("[0-9]+$", "", aqi$item))))

# Group by cluster
by_cluster <- aqi %>%
  group_by(cluster) %>%
  summarise(
    n_aqi = n(),
    aqi_items = paste(item, collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(desc(n_aqi))

cat("Clusters containing AQI items:\n")
cat(sprintf("  %d clusters have AQI items\n", nrow(by_cluster)))
cat(sprintf("  Largest cluster: %d AQI items\n", max(by_cluster$n_aqi)))
cat(sprintf("  Smallest cluster: %d AQI item(s)\n\n", min(by_cluster$n_aqi)))

# Detailed breakdown by AQI type
aqi_type <- aqi %>%
  mutate(type = sub("[0-9]+$", "", item)) %>%
  group_by(type) %>%
  summarise(
    n = n(),
    n_clusters = n_distinct(cluster),
    clusters = paste(sort(unique(cluster)), collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(desc(n))

cat("AQI instrument types and their cluster distribution:\n\n")
for (i in seq_len(nrow(aqi_type))) {
  cat(sprintf("%s: %d items across %d clusters\n", 
              aqi_type$type[i], aqi_type$n[i], aqi_type$n_clusters[i]))
  cat(sprintf("  Clusters: %s\n\n", aqi_type$clusters[i]))
}

# Show items that share clusters
cat(strrep("-", 80), "\n")
cat("AQI ITEMS SHARING CLUSTERS\n")
cat(strrep("-", 80), "\n\n")

shared_clusters <- by_cluster %>% filter(n_aqi > 1)

if (nrow(shared_clusters) == 0) {
  cat("No clusters contain multiple AQI items\n")
} else {
  cat(sprintf("Found %d clusters with multiple AQI items:\n\n", nrow(shared_clusters)))
  for (i in seq_len(nrow(shared_clusters))) {
    cat(sprintf("Cluster %d (%d items):\n", 
                shared_clusters$cluster[i], shared_clusters$n_aqi[i]))
    items_list <- strsplit(shared_clusters$aqi_items[i], ", ")[[1]]
    for (item in items_list) {
      label <- aqi$label[aqi$item == item]
      cat(sprintf("  • %s\n    %s\n\n", item, substr(label, 1, 80)))
    }
  }
}
