# Compare difficulty estimation quality across scenarios
# Focuses on: coverage (non-NA), confidence levels, and effectiveness of tau

library(dscore)
library(dplyr)
library(tidyr)
source("scripts/dfine_run.R")

cat("\n")
cat(strrep("=", 80), "\n")
cat("COMPARISON: Scenario 1 vs Scenario 2 - Difficulty Estimation Quality\n")
cat(strrep("=", 80), "\n\n")

# Get all items
items_tbl <- get_itemtable()
items_all <- items_tbl$item
labels_all <- items_tbl$label

cat(sprintf("Total items: %d\n\n", length(items_all)))

# Get tau reference data
ib_tau <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
tau_lookup <- setNames(ib_tau$tau, ib_tau$item)
items_with_tau <- names(tau_lookup[!is.na(tau_lookup)])

cat(sprintf("Items with empirical tau (gsed2406): %d\n", length(items_with_tau)))
cat(sprintf("Percentage of all items: %.1f%%\n\n", 100 * length(items_with_tau) / length(items_all)))

# ============================================================================
# SCENARIO 1: Semantic only
# ============================================================================

cat(strrep("=", 80), "\n")
cat("SCENARIO 1: Semantic Only\n")
cat(strrep("=", 80), "\n\n")

cat("Running Scenario 1...\n")
result_s1 <- dfine_run(
  items = items_all,
  labels = labels_all,
  scenario = "semantic_only",
  n_clusters = max(10, length(items_all) %/% 8),
  use_cache = FALSE
)

# Analysis
s1_with_difficulty <- sum(!is.na(result_s1$difficulty))
s1_coverage <- 100 * s1_with_difficulty / nrow(result_s1)

cat(sprintf("\nDifficulty estimates: %d / %d (%.1f%%)\n", 
            s1_with_difficulty, nrow(result_s1), s1_coverage))

cat("\nConfidence distribution:\n")
print(table(result_s1$confidence))

cat("\nStatus distribution:\n")
print(table(result_s1$status))

# ============================================================================
# SCENARIO 2: Semantic + tau
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("SCENARIO 2: Semantic + Tau (gsed2406)\n")
cat(strrep("=", 80), "\n\n")

cat("Running Scenario 2...\n")
result_s2 <- dfine_run(
  items = items_all,
  labels = labels_all,
  scenario = "semantic_tau",
  n_clusters = max(10, length(items_all) %/% 8),
  use_cache = TRUE
)

# Analysis
s2_with_difficulty <- sum(!is.na(result_s2$difficulty))
s2_coverage <- 100 * s2_with_difficulty / nrow(result_s2)

cat(sprintf("\nDifficulty estimates: %d / %d (%.1f%%)\n", 
            s2_with_difficulty, nrow(result_s2), s2_coverage))

cat("\nConfidence distribution:\n")
print(table(result_s2$confidence))

cat("\nStatus distribution:\n")
print(table(result_s2$status))

# ============================================================================
# COMPARISON
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("COMPARISON: Scenario 1 vs Scenario 2\n")
cat(strrep("=", 80), "\n\n")

comparison <- data.frame(
  Metric = c(
    "Total items",
    "Items with difficulty",
    "Coverage %",
    "High confidence",
    "Medium confidence",
    "Low confidence",
    "Empirical status",
    "Semantic status"
  ),
  Scenario_1 = c(
    nrow(result_s1),
    s1_with_difficulty,
    sprintf("%.1f%%", s1_coverage),
    sum(result_s1$confidence == "high"),
    sum(result_s1$confidence == "medium"),
    sum(result_s1$confidence == "low"),
    sum(result_s1$status == "empirical"),
    sum(result_s1$status == "semantic")
  ),
  Scenario_2 = c(
    nrow(result_s2),
    s2_with_difficulty,
    sprintf("%.1f%%", s2_coverage),
    sum(result_s2$confidence == "high"),
    sum(result_s2$confidence == "medium"),
    sum(result_s2$confidence == "low"),
    sum(result_s2$status == "empirical"),
    sum(result_s2$status == "semantic")
  ),
  Improvement = c(
    "—",
    sprintf("%+d", s2_with_difficulty - s1_with_difficulty),
    sprintf("%+.1f%%", s2_coverage - s1_coverage),
    sprintf("%+d", sum(result_s2$confidence == "high") - sum(result_s1$confidence == "high")),
    sprintf("%+d", sum(result_s2$confidence == "medium") - sum(result_s1$confidence == "medium")),
    sprintf("%+d", sum(result_s2$confidence == "low") - sum(result_s1$confidence == "low")),
    sprintf("%+d", sum(result_s2$status == "empirical") - sum(result_s1$status == "empirical")),
    sprintf("%+d", sum(result_s2$status == "semantic") - sum(result_s1$status == "semantic"))
  ),
  stringsAsFactors = FALSE
)

print(comparison)

# ============================================================================
# DETAIL: Items with empirical tau
# ============================================================================

cat("\n")
cat(strrep("-", 80), "\n")
cat("DETAIL: How well do we leverage empirical tau values?\n")
cat(strrep("-", 80), "\n\n")

s1_tau_items <- result_s1 %>% filter(item %in% items_with_tau)
s2_tau_items <- result_s2 %>% filter(item %in% items_with_tau)

s1_tau_cov <- sum(!is.na(s1_tau_items$difficulty)) / nrow(s1_tau_items)
s2_tau_cov <- sum(!is.na(s2_tau_items$difficulty)) / nrow(s2_tau_items)

cat(sprintf("Items WITH tau in itembank (%d total):\n", length(items_with_tau)))
cat(sprintf("  S1: %d/%d (%.1f%%) have difficulty\n",
            sum(!is.na(s1_tau_items$difficulty)), nrow(s1_tau_items), 100*s1_tau_cov))
cat(sprintf("  S2: %d/%d (%.1f%%) have difficulty\n\n",
            sum(!is.na(s2_tau_items$difficulty)), nrow(s2_tau_items), 100*s2_tau_cov))

s1_no_tau <- result_s1 %>% filter(!(item %in% items_with_tau))
s2_no_tau <- result_s2 %>% filter(!(item %in% items_with_tau))

s1_no_tau_cov <- sum(!is.na(s1_no_tau$difficulty)) / nrow(s1_no_tau)
s2_no_tau_cov <- sum(!is.na(s2_no_tau$difficulty)) / nrow(s2_no_tau)

cat(sprintf("Items WITHOUT tau (%d total):\n", nrow(s1_no_tau)))
cat(sprintf("  S1: %d/%d (%.1f%%) have difficulty (cluster-based)\n",
            sum(!is.na(s1_no_tau$difficulty)), nrow(s1_no_tau), 100*s1_no_tau_cov))
cat(sprintf("  S2: %d/%d (%.1f%%) have difficulty (cluster-based)\n\n",
            sum(!is.na(s2_no_tau$difficulty)), nrow(s2_no_tau), 100*s2_no_tau_cov))

# ============================================================================
# SUMMARY
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("KEY FINDINGS\n")
cat(strrep("=", 80), "\n\n")

improvement_difficulty <- s2_with_difficulty - s1_with_difficulty
improvement_high_conf <- sum(result_s2$confidence == "high") - sum(result_s1$confidence == "high")

cat(sprintf("1. Difficulty coverage improvement:\n"))
cat(sprintf("   S1: %d/%d (%.1f%%)\n", s1_with_difficulty, nrow(result_s1), s1_coverage))
cat(sprintf("   S2: %d/%d (%.1f%%)\n", s2_with_difficulty, nrow(result_s2), s2_coverage))
cat(sprintf("   Improvement: +%d items (+%.1f%%)\n\n", improvement_difficulty, s2_coverage - s1_coverage))

cat(sprintf("2. High confidence items (empirical tau):\n"))
cat(sprintf("   S1: %d items\n", sum(result_s1$confidence == "high")))
cat(sprintf("   S2: %d items\n", sum(result_s2$confidence == "high")))
cat(sprintf("   Improvement: +%d items\n\n", improvement_high_conf))

cat("✓ Comparison complete!")
