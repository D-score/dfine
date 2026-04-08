# Explore cluster allocations for AQI instrument items

library(dscore)
library(dplyr)
library(tidyr)
source("scripts/dfine_run.R")

cat("\n")
cat(strrep("=", 80), "\n")
cat("AQI INSTRUMENT: CLUSTER ANALYSIS\n")
cat(strrep("=", 80), "\n\n")

# Get all items
items_tbl <- get_itemtable()

# Filter to AQI items (start with "aqi")
aqi_items <- items_tbl %>%
  filter(grepl("^aqi", item)) %>%
  arrange(item)

cat(sprintf("Total AQI items: %d\n\n", nrow(aqi_items)))

# Show sample
cat("Sample AQI items:\n")
print(head(aqi_items, 20))

cat("\n\n")
cat(strrep("-", 80), "\n")
cat("CLUSTERING ANALYSIS\n")
cat(strrep("-", 80), "\n\n")

# Get embeddings and cluster
embeddings <- get_embeddings(items_tbl$label, use_cache = TRUE)
n_clusters <- max(10, nrow(items_tbl) %/% 8)

cat(sprintf("Total items clustered: %d\n", nrow(items_tbl)))
cat(sprintf("Number of clusters: %d\n\n", n_clusters))

clusters <- cluster_items(embeddings, n_clusters = n_clusters)

# Create assignment dataframe
cluster_df <- data.frame(
  item = items_tbl$item,
  cluster = clusters,
  label = items_tbl$label,
  stringsAsFactors = FALSE
)

# Filter to AQI items
aqi_clusters <- cluster_df %>%
  filter(grepl("^aqi", item)) %>%
  arrange(item)

cat(sprintf("AQI items found in clustering: %d\n", nrow(aqi_clusters)))
cat(sprintf("Unique clusters occupied by AQI items: %d\n\n", 
            n_distinct(aqi_clusters$cluster)))

# Show cluster distribution
cat("Cluster distribution for AQI items:\n")
cluster_counts <- aqi_clusters %>%
  group_by(cluster) %>%
  summarise(
    n_items = n(),
    items = paste(item, collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(desc(n_items))

print(cluster_counts)

cat("\n")
cat(strrep("-", 80), "\n")
cat("DETAILED VIEW: AQI ITEMS WITH LABELS\n")
cat(strrep("-", 80), "\n\n")

# Show each AQI item with its cluster
for (i in seq_len(nrow(aqi_clusters))) {
  cat(sprintf("%s (Cluster %d)\n", aqi_clusters$item[i], aqi_clusters$cluster[i]))
  cat(sprintf("  Label: %s\n\n", aqi_clusters$label[i]))
}

# Summary
cat(strrep("=", 80), "\n")
cat("SUMMARY\n")
cat(strrep("=", 80), "\n\n")

cat(sprintf("Total AQI items: %d\n", nrow(aqi_clusters)))
cat(sprintf("Distributed across %d clusters\n", n_distinct(aqi_clusters$cluster)))
cat(sprintf("Largest cluster: %d items\n", max(cluster_counts$n_items)))
cat(sprintf("Smallest cluster: %d item(s)\n\n", min(cluster_counts$n_items)))

# Check if any AQI items cluster together
multi_aqi_clusters <- cluster_counts %>% filter(n_items > 1)
if (nrow(multi_aqi_clusters) > 0) {
  cat("Clusters with MULTIPLE AQI items:\n")
  print(multi_aqi_clusters)
} else {
  cat("No clusters contain multiple AQI items\n")
  cat("(Each AQI item is in its own cluster or alone with non-AQI items)\n")
}

