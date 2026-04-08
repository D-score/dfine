# Analyze clustering: which items end up together?
# Shows labels within each cluster to assess semantic coherence

library(dscore)
library(dplyr)
library(stringi)
source("scripts/dfine_run.R")

# ============================================================================
# Generate clustering (small subset for readability)
# ============================================================================

items_tbl <- get_itemtable()

# Add instrument, domain, mode and number
items_tbl <- bind_cols(items_tbl, decompose_itemnames(items_tbl$item))

# Stratified random sample: sample from each instrument
set.seed(42)
sample_indices <- c()

for (instr in unique(items_tbl$instrument)) {
  instr_idx <- which(items_tbl$instrument == instr)
  n_sample <- min(10, length(instr_idx))
  sample_indices <- c(
    sample_indices,
    sample(instr_idx, n_sample, replace = FALSE)
  )
}

items_subset <- items_tbl$item[sample_indices]
labels_subset <- items_tbl$label[sample_indices]
instruments_subset <- items_tbl$instrument[sample_indices]

cat(
  "Analyzing",
  length(items_subset),
  "items from",
  n_distinct(instruments_subset),
  "instruments...\n"
)
cat(
  "Instruments:",
  paste(sort(unique(instruments_subset)), collapse = ", "),
  "\n\n"
)

# Get embeddings and cluster
# Use real embeddings if API key is set, otherwise mock
use_real <- Sys.getenv("ANTHROPIC_API_KEY") != ""
cat(paste0("\nUsing ", if (use_real) "REAL" else "MOCK", " embeddings\n\n"))

embeddings <- if (use_real) {
  get_embeddings(labels_subset, use_cache = TRUE)
} else {
  get_mock_embeddings(labels_subset)
}

clusters <- cluster_items(embeddings, n_clusters = 15, method = "ward.D2")

# Combine into dataframe
df_clusters <- data.frame(
  item = items_subset,
  label = labels_subset,
  cluster = clusters,
  stringsAsFactors = FALSE
)

# ============================================================================
# ANALYSIS 1: Items per cluster
# ============================================================================

cat("=" %>% stri_dup(80), "\n")
cat("CLUSTER SIZES\n")
cat("=" %>% stri_dup(80), "\n")

cluster_sizes <- table(df_clusters$cluster)
print(cluster_sizes)

cat("\n")

# ============================================================================
# ANALYSIS 2: Show clusters with their items
# ============================================================================

cat("=" %>% stri_dup(80), "\n")
cat("ITEMS PER CLUSTER (with labels)\n")
cat("=" %>% stri_dup(80), "\n\n")

for (c in sort(unique(df_clusters$cluster))) {
  items_in_cluster <- df_clusters %>% filter(cluster == c)

  cat(sprintf("CLUSTER %2d (%d items):\n", c, nrow(items_in_cluster)))
  cat("---\n")

  for (i in seq_len(nrow(items_in_cluster))) {
    row <- items_in_cluster[i, ]
    # Truncate long labels
    label_short <- ifelse(
      is.na(row$label),
      "(no label)",
      substr(row$label, 1, 75)
    )
    if (!is.na(row$label) && nchar(row$label) > 75) {
      label_short <- paste0(label_short, "...")
    }
    cat(sprintf("  %-15s | %s\n", row$item, label_short))
  }
  cat("\n")
}

# ============================================================================
# ANALYSIS 3: Label similarity metrics within clusters
# ============================================================================

cat("=" %>% stri_dup(80), "\n")
cat("LABEL SIMILARITY WITHIN CLUSTERS\n")
cat("=" %>% stri_dup(80), "\n\n")

# Simple metrics: label length, common words, etc.
for (c in sort(unique(df_clusters$cluster))) {
  items_in_cluster <- df_clusters %>% filter(cluster == c)

  if (nrow(items_in_cluster) < 2) {
    next
  }

  labels <- items_in_cluster$label
  # Handle NA labels
  is_na <- is.na(labels)
  labels_clean <- labels[!is_na]

  if (length(labels_clean) == 0) {
    next  # Skip cluster if all labels are NA
  }

  lengths <- nchar(labels_clean)

  # Extract first few words
  first_words <- sub("^([A-Za-z0-9]+).*", "\\1", labels_clean)

  cat(sprintf("Cluster %2d:\n", c))
  cat(sprintf(
    "  Label length range: %d - %d chars (mean: %.1f) [%d/%d items have labels]\n",
    min(lengths),
    max(lengths),
    mean(lengths),
    length(labels_clean),
    nrow(items_in_cluster)
  ))
  cat(sprintf(
    "  Unique first words: %d / %d items\n",
    length(unique(first_words)),
    length(first_words)
  ))

  # Show first words
  first_word_freq <- table(first_words)
  if (length(first_word_freq) <= 5) {
    cat(sprintf(
      "  First words: %s\n",
      paste(names(sort(first_word_freq, decreasing = TRUE)), collapse = " | ")
    ))
  } else {
    cat(sprintf(
      "  Most common first word: '%s' (%d times)\n",
      names(first_word_freq)[which.max(first_word_freq)],
      max(first_word_freq)
    ))
  }
  cat("\n")
}

# ============================================================================
# ANALYSIS 4: Coherence check - are similar-looking items in same cluster?
# ============================================================================

cat("=" %>% stri_dup(80), "\n")
cat("SEMANTIC COHERENCE CHECK\n")
cat("=" %>% stri_dup(80), "\n\n")

# Look for items that might be expected together
test_pairs <- list(
  # Items asking similar questions (if they exist in our subset)
  "Cognitive items (asks/understands/responds)",
  "Physical items (moves/lifts/sits)",
  "Social items (smiles/plays/responds to caregiver)"
)

cat("Looking for items that should cluster together:\n\n")

# Find items with key phrases
keywords <- list(
  "cognitive" = c("understand", "ask", "respond", "know", "name"),
  "physical" = c("move", "lift", "sit", "stand", "walk", "grasp", "reach"),
  "social" = c("smile", "laugh", "play", "caregiver", "parent", "interaction")
)

for (category in names(keywords)) {
  cat(sprintf("\n%s items:\n", toupper(category)))
  pattern <- paste0("(?i)(", paste(keywords[[category]], collapse = "|"), ")")
  matches <- grepl(pattern, df_clusters$label)

  if (sum(matches) > 0) {
    subset_matches <- df_clusters[matches, ] %>%
      arrange(cluster) %>%
      select(item, cluster, label)

    cat(sprintf("  Found %d items\n", nrow(subset_matches)))
    # Show first few
    for (i in 1:min(10, nrow(subset_matches))) {
      row <- subset_matches[i, ]
      label_short <- ifelse(
        is.na(row$label),
        "(no label)",
        substr(row$label, 1, 50)
      )
      cat(sprintf(
        "    Cluster %2d: %s | %s\n",
        row$cluster,
        row$item,
        label_short
      ))
    }

    # Check if they cluster together
    cluster_freq <- table(subset_matches$cluster)
    if (length(cluster_freq) == 1) {
      cat(sprintf(
        "  ✓ All in cluster %d (good coherence)\n",
        names(cluster_freq)
      ))
    } else {
      cat(sprintf(
        "  ✗ Spread across %d clusters: %s\n",
        length(cluster_freq),
        paste(names(cluster_freq), collapse = ", ")
      ))
    }
  } else {
    cat("  (no items found)\n")
  }
}

cat("\n\n✓ Analysis complete!\n")
