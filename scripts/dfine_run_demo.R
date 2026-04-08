# Demo: D-score Semantisch Netwerk — alle 3 scenario's
# Voert scenario 1, 2, 3 uit en vergelijkt resultaten

library(dscore)
library(dfine)
library(dplyr)
library(ggplot2)
source("scripts/dfine_run.R")

# ============================================================================
# SETUP: Data voorbereiding
# ============================================================================

# 1. Item labels
items_tbl <- get_itemtable()
cat("Total items in itemtable:", nrow(items_tbl), "\n")

# 2. Tau reference (gsed2406)
ib <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
cat("Items with tau in gsed2406:", nrow(ib), "\n")

# 3. Pass-fail data (childdevdata)
library(childdevdata)
datasets <- list(
  gcdg_chl_1,
  gcdg_chn,
  gcdg_col_lt42m,
  gcdg_col_lt45m,
  gcdg_ecu,
  gcdg_jam_lbw,
  gcdg_jam_stunted,
  gcdg_mdg,
  gcdg_nld_smocc,
  gcdg_zaf
)
meta_cols <- c(
  'ctrycd',
  'cohort',
  'cohortn',
  'subjid',
  'agedays',
  'sex',
  'gagebrth',
  'agem',
  'age'
)

# Combine all datasets
response_data_list <- list()
for (i in seq_along(datasets)) {
  d <- datasets[[i]]
  item_cols <- setdiff(colnames(d), meta_cols)
  if (length(item_cols) > 0) {
    response_data_list[[i]] <- d[, item_cols]
  }
}

# Merge: use all items, fill with NA
all_items <- unique(unlist(lapply(response_data_list, colnames)))
cat("Total unique items in childdevdata:", length(all_items), "\n")

response_matrix <- matrix(NA, nrow = 0, ncol = length(all_items))
colnames(response_matrix) <- all_items

for (d in response_data_list) {
  item_cols <- colnames(d)
  new_rows <- matrix(NA, nrow = nrow(d), ncol = length(all_items))
  colnames(new_rows) <- all_items
  for (col in item_cols) {
    new_rows[, col] <- d[[col]]
  }
  response_matrix <- rbind(response_matrix, new_rows)
}

cat("Response matrix:", nrow(response_matrix), "x", ncol(response_matrix), "\n")
cat(
  "Overlap with itemtable:",
  sum(colnames(response_matrix) %in% items_tbl$item),
  "\n"
)

# ============================================================================
# SCENARIO 1: Semantic only
# ============================================================================

cat("\n===== SCENARIO 1: Semantic only =====\n")
result_s1 <- dfine_run(
  items = items_tbl$item,
  labels = items_tbl$label,
  scenario = "semantic_only",
  n_clusters = 100,
  use_mock_embeddings = TRUE # Use mock for demo
)

cat("Items:", nrow(result_s1), "\n")
cat("Confidence distribution:\n")
print(table(result_s1$confidence))
cat("Difficulty (non-NA):", sum(!is.na(result_s1$difficulty)), "\n")

# ============================================================================
# SCENARIO 2: Semantic + tau
# ============================================================================

cat("\n===== SCENARIO 2: Semantic + tau (gsed2406) =====\n")
result_s2 <- dfine_run(
  items = items_tbl$item,
  labels = items_tbl$label,
  scenario = "semantic_tau",
  n_clusters = 100,
  use_mock_embeddings = TRUE
)

cat("Items:", nrow(result_s2), "\n")
cat("Confidence distribution:\n")
print(table(result_s2$confidence))
cat("Difficulty (non-NA):", sum(!is.na(result_s2$difficulty)), "\n")
cat("Empirical items:", sum(result_s2$status == "empirical"), "\n")

# ============================================================================
# SCENARIO 3: Semantic + pass-fail
# ============================================================================

cat("\n===== SCENARIO 3: Semantic + pass-fail (Rasch) =====\n")

# Only run Rasch on subset of items with data (for speed)
items_with_data <- colnames(response_matrix)
response_subset <- response_matrix[, items_with_data]

# Remove rows with too many NAs
row_na_counts <- rowSums(is.na(response_subset))
response_subset <- response_subset[row_na_counts < ncol(response_subset), ]

cat(
  "Response matrix for Rasch: ",
  nrow(response_subset),
  "x",
  ncol(response_subset),
  "\n"
)

# Subset result to items with data
result_s3 <- dfine_run(
  items = items_with_data,
  labels = items_tbl$label[match(items_with_data, items_tbl$item)],
  scenario = "semantic_passfall",
  n_clusters = 100,
  response_data = response_subset,
  use_mock_embeddings = TRUE
)

cat("Items:", nrow(result_s3), "\n")
cat("Confidence distribution:\n")
print(table(result_s3$confidence))
cat("Difficulty (non-NA):", sum(!is.na(result_s3$difficulty)), "\n")
cat("Empirical items:", sum(result_s3$status == "empirical"), "\n")

# ============================================================================
# COMPARISON
# ============================================================================

cat("\n===== COMPARISON =====\n")

# For items in all scenarios
common_items <- intersect(
  result_s1$item,
  intersect(result_s2$item, result_s3$item)
)
cat("Common items:", length(common_items), "\n")

comparison <- data.frame(
  item = common_items,
  scenario_1 = result_s1$difficulty[match(common_items, result_s1$item)],
  scenario_2 = result_s2$difficulty[match(common_items, result_s2$item)],
  scenario_3 = result_s3$difficulty[match(common_items, result_s3$item)],
  conf_1 = result_s1$confidence[match(common_items, result_s1$item)],
  conf_2 = result_s2$confidence[match(common_items, result_s2$item)],
  conf_3 = result_s3$confidence[match(common_items, result_s3$item)]
)

cat("\nSample comparison:\n")
print(head(
  comparison[, c("item", "scenario_1", "scenario_2", "scenario_3")],
  10
))

# Summary statistics
cat("\nDifficulty ranges:\n")
cat(
  "  Scenario 1: ",
  min(comparison$scenario_1, na.rm = T),
  "-",
  max(comparison$scenario_1, na.rm = T),
  "\n"
)
cat(
  "  Scenario 2: ",
  min(comparison$scenario_2, na.rm = T),
  "-",
  max(comparison$scenario_2, na.rm = T),
  "\n"
)
cat(
  "  Scenario 3: ",
  min(comparison$scenario_3, na.rm = T),
  "-",
  max(comparison$scenario_3, na.rm = T),
  "\n"
)

cat("\nNon-NA difficulties:\n")
cat("  Scenario 1:", sum(!is.na(comparison$scenario_1)), "\n")
cat("  Scenario 2:", sum(!is.na(comparison$scenario_2)), "\n")
cat("  Scenario 3:", sum(!is.na(comparison$scenario_3)), "\n")

cat("\n✓ Demo complete!")
