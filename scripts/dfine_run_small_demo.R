# Quick demo: D-score Semantic Network met kleine dataset
# Bruikbaar voor testing met echte Claude API embeddings

library(dscore)
library(dplyr)
source("scripts/dfine_run.R")

# ============================================================================
# SETUP: Kleine subset voor snelle testing
# ============================================================================

items_tbl <- get_itemtable()

# Selecteer items per domein: 1-2 per domein voor snelle demo
domains <- sub('[0-9]+$', '', items_tbl$item)
items_subset <- items_tbl %>%
  mutate(domain = domains) %>%
  group_by(domain) %>%
  slice(1:2) %>%
  ungroup() %>%
  pull(item) %>%
  unique()

cat("Demo subset:", length(items_subset), "items uit", n_distinct(domains), "domains\n")

# Get labels
labels_subset <- items_tbl$label[match(items_subset, items_tbl$item)]

# ============================================================================
# SCENARIO 1: Semantic only (mock)
# ============================================================================

cat("\n===== SCENARIO 1: Semantic only =====\n")

result_s1 <- dfine_run(
  items = items_subset,
  labels = labels_subset,
  scenario = "semantic_only",
  n_clusters = 10,
  use_mock_embeddings = TRUE  # Change to FALSE to use real Claude API
)

cat("Result summary:\n")
print(head(result_s1, 15))
cat("\nConfidence distribution:\n")
print(table(result_s1$confidence))

# ============================================================================
# SCENARIO 2: Semantic + tau (mock)
# ============================================================================

cat("\n===== SCENARIO 2: Semantic + tau =====\n")

result_s2 <- dfine_run(
  items = items_subset,
  labels = labels_subset,
  scenario = "semantic_tau",
  n_clusters = 10,
  use_mock_embeddings = TRUE
)

cat("Result summary:\n")
print(head(result_s2, 15))
cat("\nConfidence & status distribution:\n")
print(table(Confidence = result_s2$confidence, Status = result_s2$status))

# ============================================================================
# COMPARISON
# ============================================================================

cat("\n===== COMPARISON S1 vs S2 =====\n")

comparison <- data.frame(
  item = result_s1$item,
  cluster_1 = result_s1$cluster,
  cluster_2 = result_s2$cluster,
  diff_1 = result_s1$difficulty,
  diff_2 = result_s2$difficulty,
  conf_2 = result_s2$confidence,
  status_2 = result_s2$status
)

print(comparison)

cat("\n✓ Demo complete! To use real embeddings, set use_mock_embeddings=FALSE and ensure ANTHROPIC_API_KEY is set.")
