# Validate semantic clustering against expert equate judgments
# Uses dscore::decompose_itemnames() to parse item structure

library(dscore)
library(dplyr)
library(tidyr)
source("scripts/dfine_run.R")

# ============================================================================
# 1. Load data
# ============================================================================

items_tbl <- get_itemtable()

# Add instrument, domain, mode and number
items_tbl <- bind_cols(items_tbl, decompose_itemnames(items_tbl$item))

cat("Total items:", nrow(items_tbl), "\n")

# ============================================================================
# 2. Equate analysis: which items are considered equivalent by experts?
# ============================================================================

cat("\n" %>% paste0(strrep("=", 80)), "\n")
cat("EXPERT EQUATE ANALYSIS\n")
cat(strrep("=", 80), "\n\n")

# Count non-NA equates
equate_present <- sum(!is.na(items_tbl$equate))
cat(
  "Items with expert equate grouping:",
  equate_present,
  "/",
  nrow(items_tbl),
  "\n"
)

# Show equate groups
equate_groups <- items_tbl %>%
  filter(!is.na(equate)) %>%
  group_by(equate) %>%
  summarise(
    n_items = n(),
    items = paste(item, collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(desc(n_items))

cat("\nTop 20 equate groups (by size):\n")
print(head(equate_groups, 20))

# Show examples of items in same equate group
cat("\n\nExamples of items in same equate group:\n")
for (i in 1:min(5, nrow(equate_groups))) {
  group <- equate_groups$equate[i]
  items_in_group <- items_tbl %>%
    filter(equate == group) %>%
    pull(item)

  cat(sprintf("\nEquate '%s' (%d items):\n", group, length(items_in_group)))
  for (item_id in items_in_group) {
    label <- items_tbl$label[items_tbl$item == item_id]
    label_short <- substr(label, 1, 70)
    if (nchar(label) > 70) {
      label_short <- paste0(label_short, "...")
    }
    cat(sprintf("  %s | %s\n", item_id, label_short))
  }
}

# ============================================================================
# 3. Item characteristics: instrument, domain, mode
# ============================================================================

cat("\n" %>% paste0(strrep("=", 80)), "\n")
cat("ITEM CHARACTERISTICS\n")
cat(strrep("=", 80), "\n\n")

items_tbl <- items_tbl %>%
  mutate(
    instrument = sub('[0-9]+$', '', item), # Remove trailing numbers
    domain_code = sub('^[a-z]{2}([a-z]{2})', '\\1', item), # Extract domain code
  )

cat("Unique instruments:", n_distinct(items_tbl$instrument), "\n")
cat("Unique domains:", n_distinct(items_tbl$domain_code), "\n")

cat("\nInstrument sizes:\n")
print(sort(table(items_tbl$instrument), decreasing = TRUE) %>% head(20))

# ============================================================================
# 4. Clustering quality: do items in same equate group cluster together?
# ============================================================================

cat("\n" %>% paste0(strrep("=", 80)), "\n")
cat("CLUSTERING VALIDATION (small sample with mock embeddings)\n")
cat(strrep("=", 80), "\n\n")

# Sample: items with equate grouping
items_with_equate <- items_tbl %>% filter(!is.na(equate))

# Take random sample
set.seed(123)
sample_size <- min(200, nrow(items_with_equate))
sample_df <- items_with_equate %>% slice_sample(n = sample_size)

cat(sprintf("Sample: %d items with equate grouping\n", nrow(sample_df)))

# Cluster them (using REAL embeddings if API key available, else mock)
use_real <- !is.na(Sys.getenv("ANTHROPIC_API_KEY", NA))
if (use_real) {
  embeddings <- get_embeddings(sample_df$label, use_cache = FALSE)
  cat("Using REAL embeddings\n\n")
} else {
  embeddings <- get_mock_embeddings(sample_df$label)
  cat("Using MOCK embeddings\n\n")
}

# Use dynamic k: ~1 cluster per 5-10 items for better granularity
n_clusters_dynamic <- max(10, nrow(sample_df) %/% 8)
clusters <- cluster_items(embeddings, n_clusters = n_clusters_dynamic)

# Post-processing: merge clusters with max-distance < 0.06
# This preserves Ward.D2's global structure but fixes the local fragmentation issue
norms <- sqrt(rowSums(embeddings^2))
norms[norms == 0] <- 1
embeddings_norm <- embeddings / norms
cos_dist <- 1 - tcrossprod(embeddings_norm)

# Find min distance between each pair of clusters
unique_clusters <- sort(unique(clusters))
cluster_merge_map <- unique_clusters  # Map each cluster ID to itself initially

for (i in seq_along(unique_clusters)) {
  for (j in (i + 1):length(unique_clusters)) {
    cl1 <- unique_clusters[i]
    cl2 <- unique_clusters[j]

    # Find minimum distance between clusters
    idx_c1 <- which(clusters == cl1)
    idx_c2 <- which(clusters == cl2)

    # Skip if either cluster is empty
    if (length(idx_c1) == 0 || length(idx_c2) == 0) next

    min_dist <- min(cos_dist[idx_c1, idx_c2])

    # Merge if min distance < 0.06 (threshold for "should be together")
    if (is.finite(min_dist) && min_dist < 0.06) {
      # Map both to the smaller cluster ID
      merge_to <- min(cluster_merge_map[match(cl1, unique_clusters)],
                      cluster_merge_map[match(cl2, unique_clusters)])
      cluster_merge_map[cluster_merge_map == cluster_merge_map[match(cl1, unique_clusters)]] <- merge_to
      cluster_merge_map[cluster_merge_map == cluster_merge_map[match(cl2, unique_clusters)]] <- merge_to
    }
  }
}

# Apply mapping to create new cluster IDs
clusters_merged <- cluster_merge_map[match(clusters, unique_clusters)]

sample_df$cluster <- clusters_merged

# Check: for items in same equate group, do they cluster together?
cat("\nClustering coherence for items in same equate group:\n")

equate_in_sample <- sample_df %>%
  group_by(equate) %>%
  filter(n() >= 2) %>% # Only groups with 2+ items
  ungroup() %>%
  pull(equate) %>%
  unique()

coherence_results <- list()

for (eq_group in head(equate_in_sample, 10)) {
  items_in_eq <- sample_df %>% filter(equate == eq_group)
  clusters_in_eq <- unique(items_in_eq$cluster)

  coherence <- if (length(clusters_in_eq) == 1) "✓ SAME" else "✗ SPLIT"

  cat(sprintf(
    "\n  Equate '%s' (%d items): clusters %s → %s\n",
    eq_group,
    nrow(items_in_eq),
    paste(sort(clusters_in_eq), collapse = ", "),
    coherence
  ))

  # Show items
  for (j in 1:nrow(items_in_eq)) {
    row <- items_in_eq[j, ]
    label_short <- substr(row$label, 1, 50)
    cat(sprintf("    %s (C%d): %s\n", row$item, row$cluster, label_short))
  }

  coherence_results[[eq_group]] <- list(
    n_items = nrow(items_in_eq),
    n_clusters = length(clusters_in_eq),
    same_cluster = length(clusters_in_eq) == 1
  )
}

# Summary statistics
same_cluster_count <- sum(sapply(coherence_results, function(x) x$same_cluster))
total_groups <- length(coherence_results)

cat(sprintf(
  "\n\nSummary: %d / %d equate groups clustered together (%.1f%%)\n",
  same_cluster_count,
  total_groups,
  100 * same_cluster_count / total_groups
))

cat(
  "\n✓ Validation complete! With real embeddings, this percentage should increase significantly.\n"
)
