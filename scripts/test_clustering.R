library(dscore)
library(dplyr)
source("scripts/dfine_run.R")

items_tbl <- get_itemtable()
items_all <- items_tbl$item
labels_all <- items_tbl$label

cat("Input items:", length(items_all), "\n")
cat("Input labels:", length(labels_all), "\n")

# Get embeddings
embeddings <- get_embeddings(labels_all, use_cache = TRUE)
cat("Embeddings shape:", nrow(embeddings), "x", ncol(embeddings), "\n")

# Try clustering
clusters <- cluster_items(embeddings, n_clusters = max(10, length(items_all) %/% 8))
cat("Clusters length:", length(clusters), "\n")
cat("Unique clusters:", length(unique(clusters)), "\n")
