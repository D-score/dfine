# Compare all three scenarios
library(dscore)
library(dfine)
library(dplyr)
source("scripts/dfine_run.R")

cat("\n", strrep("=", 80), "\n")
cat("COMPARISON: SCENARIO 1 vs 2 vs 3\n")
cat(strrep("=", 80), "\n\n")

# Load S3
s3_data <- readRDS("cache/scenario3_rasch.rds")
rasch_items <- s3_data$rasch_items
rasch_tau <- s3_data$rasch_tau

cat(sprintf("Scenario 3: %d items\n", length(rasch_items)))

# Get embeddings and clustering for ALL items
items_tbl <- get_itemtable()
embeddings <- get_embeddings(items_tbl$label, use_cache = TRUE)
clusters <- cluster_items(embeddings, n_clusters = max(10, nrow(items_tbl) %/% 8))

# Estimate all scenarios
result_s1 <- estimate_difficulty(items_tbl$item, clusters, scenario = "semantic_only")
result_s2 <- estimate_difficulty(items_tbl$item, clusters, scenario = "semantic_tau")

# Create comparison
comparison <- data.frame(
  item = rasch_items,
  s1_diff = result_s1$difficulty[match(rasch_items, result_s1$item)],
  s2_diff = result_s2$difficulty[match(rasch_items, result_s2$item)],
  s3_diff = rasch_tau,
  stringsAsFactors = FALSE
)

# Coverage
cat("Coverage:\n")
cat(sprintf("  S1: %.1f%%\n", 100 * sum(!is.na(comparison$s1_diff)) / nrow(comparison)))
cat(sprintf("  S2: %.1f%%\n", 100 * sum(!is.na(comparison$s2_diff)) / nrow(comparison)))
cat(sprintf("  S3: 100.0%%\n\n"))

# Correlations
complete <- na.omit(comparison)
cat(sprintf("Items with complete estimates: %d\n\n", nrow(complete)))

if (nrow(complete) > 10) {
  cat("Correlations with Scenario 3 (Rasch):\n")
  cat(sprintf("  S1: r = %.4f\n", cor(complete$s1_diff, complete$s3_diff)))
  cat(sprintf("  S2: r = %.4f\n\n", cor(complete$s2_diff, complete$s3_diff)))
  
  cat("RMSE vs Scenario 3:\n")
  cat(sprintf("  S1: %.2f\n", sqrt(mean((complete$s1_diff - complete$s3_diff)^2))))
  cat(sprintf("  S2: %.2f\n\n", sqrt(mean((complete$s2_diff - complete$s3_diff)^2))))
}

cat("Sample comparison (first 15 items):\n")
print(head(comparison, 15))

cat("\n✓ Done\n")
