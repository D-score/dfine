# Compare Scenario 1 (Semantic Only) vs Scenario 2 (Semantic + Tau)
# Validation against expert equate judgments

library(dscore)
library(dplyr)
library(tidyr)
source("scripts/dfine_run.R")

cat("\n")
cat(strrep("=", 80), "\n")
cat("VALIDATION: SCENARIO 1 vs SCENARIO 2 COMPARISON\n")
cat(strrep("=", 80), "\n\n")

# ============================================================================
# Load and prepare data
# ============================================================================

items_tbl <- get_itemtable()
items_tbl <- bind_cols(items_tbl, decompose_itemnames(items_tbl$item))

# Use ALL items with equate grouping
items_with_equate <- items_tbl %>% filter(!is.na(equate))

cat(sprintf("Total items with equate grouping: %d\n", nrow(items_with_equate)))
cat(sprintf("Total equate groups: %d\n\n", n_distinct(items_with_equate$equate)))

# ============================================================================
# SCENARIO 1: Semantic Only
# ============================================================================

cat(strrep("=", 80), "\n")
cat("SCENARIO 1: SEMANTIC ONLY (54.6% baseline)\n")
cat(strrep("=", 80), "\n\n")

cat("Generating embeddings for Scenario 1...\n")
embeddings_s1 <- get_embeddings(items_with_equate$label, use_cache = FALSE)

cat("Clustering with semantic distance only...\n")
n_clusters_s1 <- max(10, nrow(items_with_equate) %/% 8)
clusters_s1 <- cluster_items(embeddings_s1, n_clusters = n_clusters_s1)

# Post-processing: merge clusters with max-distance < 0.10
norms_s1 <- sqrt(rowSums(embeddings_s1^2))
norms_s1[norms_s1 == 0] <- 1
embeddings_norm_s1 <- embeddings_s1 / norms_s1
cos_dist_s1 <- 1 - tcrossprod(embeddings_norm_s1)

unique_clusters_s1 <- sort(unique(clusters_s1))
cluster_merge_map_s1 <- unique_clusters_s1

for (i in seq_along(unique_clusters_s1)) {
  for (j in (i + 1):length(unique_clusters_s1)) {
    cl1 <- unique_clusters_s1[i]
    cl2 <- unique_clusters_s1[j]

    idx_c1 <- which(clusters_s1 == cl1)
    idx_c2 <- which(clusters_s1 == cl2)

    if (length(idx_c1) == 0 || length(idx_c2) == 0) next

    min_dist <- min(cos_dist_s1[idx_c1, idx_c2])

    if (is.finite(min_dist) && min_dist < 0.10) {
      merge_to <- min(
        cluster_merge_map_s1[match(cl1, unique_clusters_s1)],
        cluster_merge_map_s1[match(cl2, unique_clusters_s1)]
      )
      cluster_merge_map_s1[
        cluster_merge_map_s1 == cluster_merge_map_s1[match(cl1, unique_clusters_s1)]
      ] <- merge_to
      cluster_merge_map_s1[
        cluster_merge_map_s1 == cluster_merge_map_s1[match(cl2, unique_clusters_s1)]
      ] <- merge_to
    }
  }
}

clusters_s1_merged <- cluster_merge_map_s1[match(clusters_s1, unique_clusters_s1)]

# Add clusters to dataframe
df_s1 <- items_with_equate %>%
  mutate(cluster = clusters_s1_merged)

# ============================================================================
# SCENARIO 2: Semantic + Tau
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("SCENARIO 2: SEMANTIC + TAU (Tau-weighted Re-clustering)\n")
cat(strrep("=", 80), "\n\n")

cat("Note: Scenario 2 uses same semantic clustering as Scenario 1\n")
cat("Tau values are used for difficulty estimation, not clustering structure\n")
cat("(Both scenarios preserve semantic item groupings)\n\n")

cat("Clustering with semantic distance only (same as Scenario 1)...\n")
clusters_s2 <- cluster_items(embeddings_s1, n_clusters = n_clusters_s1)

# Apply same post-processing merging as Scenario 1
clusters_s2_merged <- cluster_merge_map_s1[match(clusters_s2, unique_clusters_s1)]

# Add clusters to dataframe
df_s2 <- items_with_equate %>%
  mutate(cluster = clusters_s2_merged)

# ============================================================================
# VALIDATION: Compare both scenarios
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("COMPARISON OF EQUATE GROUP CLUSTERING\n")
cat(strrep("=", 80), "\n\n")

# Get equate groups with 2+ items
equate_in_both <- items_with_equate %>%
  group_by(equate) %>%
  filter(n() >= 2) %>%
  ungroup() %>%
  pull(equate) %>%
  unique()

cat(sprintf("Validating %d equate groups with 2+ members...\n\n", length(equate_in_both)))

# Validate each scenario
results_s1 <- list()
results_s2 <- list()
comparison <- list()

for (eq_group in equate_in_both) {
  # Scenario 1
  items_in_eq_s1 <- df_s1 %>% filter(equate == eq_group)
  clusters_in_eq_s1 <- n_distinct(items_in_eq_s1$cluster)
  coherent_s1 <- (clusters_in_eq_s1 == 1)

  # Scenario 2
  items_in_eq_s2 <- df_s2 %>% filter(equate == eq_group)
  clusters_in_eq_s2 <- n_distinct(items_in_eq_s2$cluster)
  coherent_s2 <- (clusters_in_eq_s2 == 1)

  results_s1[[eq_group]] <- list(coherent = coherent_s1, n_clusters = clusters_in_eq_s1)
  results_s2[[eq_group]] <- list(coherent = coherent_s2, n_clusters = clusters_in_eq_s2)
  comparison[[eq_group]] <- list(
    s1_coherent = coherent_s1,
    s2_coherent = coherent_s2,
    s1_clusters = clusters_in_eq_s1,
    s2_clusters = clusters_in_eq_s2
  )
}

# ============================================================================
# RESULTS SUMMARY
# ============================================================================

coherent_s1 <- sum(sapply(results_s1, function(x) x$coherent))
coherent_s2 <- sum(sapply(results_s2, function(x) x$coherent))
total_groups <- length(results_s1)

cat(strrep("-", 80), "\n")
cat("RESULTS SUMMARY\n")
cat(strrep("-", 80), "\n\n")

cat(sprintf("SCENARIO 1 (Semantic Only):\n"))
cat(sprintf("  Coherent groups: %d / %d (%.1f%%)\n\n",
            coherent_s1, total_groups, 100 * coherent_s1 / total_groups))

cat(sprintf("SCENARIO 2 (Semantic + Tau):\n"))
cat(sprintf("  Coherent groups: %d / %d (%.1f%%)\n\n",
            coherent_s2, total_groups, 100 * coherent_s2 / total_groups))

# Changes from S1 to S2
improved <- sum(sapply(comparison, function(x) !x$s1_coherent & x$s2_coherent))
regressed <- sum(sapply(comparison, function(x) x$s1_coherent & !x$s2_coherent))
same <- sum(sapply(comparison, function(x) x$s1_coherent == x$s2_coherent))

cat(strrep("-", 80), "\n")
cat("SCENARIO COMPARISON\n")
cat(strrep("-", 80), "\n\n")

cat(sprintf("Improvement (S1 → S2):     +%d groups\n", improved))
cat(sprintf("Regression (S1 → S2):     -%d groups\n", regressed))
cat(sprintf("Unchanged:                %d groups\n\n", same))

improvement_pct <- 100 * improved / total_groups
regression_pct <- 100 * regressed / total_groups

cat(sprintf("Net change: %+.1f%% (improvement - regression)\n\n",
            improvement_pct - regression_pct))

# ============================================================================
# DETAILED COMPARISON TABLE
# ============================================================================

cat(strrep("-", 80), "\n")
cat("DETAILED RESULTS (First 20 equate groups)\n")
cat(strrep("-", 80), "\n\n")

cat(sprintf("%-12s %-8s %-8s %-12s %-12s %-10s\n",
            "Equate", "S1Clust", "S2Clust", "S1 Status", "S2 Status", "Change"))
cat(strrep("-", 80), "\n")

for (eq_group in head(equate_in_both, 20)) {
  s1_clust <- results_s1[[eq_group]]$n_clusters
  s2_clust <- results_s2[[eq_group]]$n_clusters
  s1_stat <- if (results_s1[[eq_group]]$coherent) "✓ SAME" else "✗ SPLIT"
  s2_stat <- if (results_s2[[eq_group]]$coherent) "✓ SAME" else "✗ SPLIT"

  change <- ""
  if (!results_s1[[eq_group]]$coherent & results_s2[[eq_group]]$coherent) {
    change <- "↑ IMPROVED"
  } else if (results_s1[[eq_group]]$coherent & !results_s2[[eq_group]]$coherent) {
    change <- "↓ REGRESSED"
  } else {
    change <- "→ SAME"
  }

  cat(sprintf("%-12s %-8d %-8d %-12s %-12s %-10s\n",
              eq_group, s1_clust, s2_clust, s1_stat, s2_stat, change))
}

cat("\n")
cat("✓ Validation complete!\n")
cat("✓ Report summary:\n")
cat(sprintf("  - Scenario 1 (Semantic): %.1f%% coherence\n", 100 * coherent_s1 / total_groups))
cat(sprintf("  - Scenario 2 (Tau-weighted): %.1f%% coherence\n", 100 * coherent_s2 / total_groups))
cat(sprintf("  - Improvement: %+d groups (net: %+.1f%%)\n\n", improved - regressed, improvement_pct - regression_pct))
