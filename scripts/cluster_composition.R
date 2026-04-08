# Analyze cluster composition: what items cluster together and why?
# Shows semantic patterns within each cluster

library(dscore)
library(dplyr)
library(stringi)
source("scripts/dfine_run.R")

# ============================================================================
# 1. Load data and cluster
# ============================================================================

items_tbl <- get_itemtable()

# Get stratified sample (different instruments)
set.seed(42)
sample_indices <- c()

for (instr in unique(items_tbl$instrument <- sub('[0-9]+$', '', items_tbl$item))) {
  instr_idx <- which(items_tbl$instrument == instr)
  n_sample <- min(5, length(instr_idx))  # 5 items per instrument
  sample_indices <- c(sample_indices, sample(instr_idx, n_sample, replace = FALSE))
}

items_subset <- items_tbl$item[sample_indices]
labels_subset <- items_tbl$label[sample_indices]

cat("Sample: ", length(items_subset), " items from ",
    n_distinct(items_tbl$instrument[sample_indices]), " instruments\n\n")

# Get embeddings and cluster
use_real <- Sys.getenv("ANTHROPIC_API_KEY") != ""
cat("Using ", if (use_real) "REAL" else "MOCK", " embeddings\n\n")

embeddings <- if (use_real) {
  get_embeddings(labels_subset, use_cache = FALSE)  # Don't use cache — fresh for this sample
} else {
  get_mock_embeddings(labels_subset)
}

clusters <- cluster_items(embeddings, n_clusters = 20, method = "ward.D2")

df_clusters <- data.frame(
  item = items_subset,
  label = labels_subset,
  cluster = clusters,
  stringsAsFactors = FALSE
)

# ============================================================================
# 2. Cluster composition: show items within each cluster
# ============================================================================

cat(stri_dup("=", 80), "\n")
cat("CLUSTER COMPOSITION\n")
cat(stri_dup("=", 80), "\n\n")

for (c in sort(unique(df_clusters$cluster))) {
  items_in_cluster <- df_clusters %>% filter(cluster == c)

  if (nrow(items_in_cluster) < 2) next

  cat(sprintf("CLUSTER %2d (%d items):\n", c, nrow(items_in_cluster)))
  cat(stri_dup("-", 40), "\n")

  for (i in 1:nrow(items_in_cluster)) {
    row <- items_in_cluster[i, ]
    label_short <- ifelse(is.na(row$label),
                          "(no label)",
                          substr(row$label, 1, 60))
    cat(sprintf("  %s | %s\n", row$item, label_short))
  }
  cat("\n")
}

# ============================================================================
# 3. Cluster patterns: what do items in same cluster have in common?
# ============================================================================

cat(stri_dup("=", 80), "\n")
cat("CLUSTER PATTERNS (common themes)\n")
cat(stri_dup("=", 80), "\n\n")

for (c in sort(unique(df_clusters$cluster))) {
  items_in_cluster <- df_clusters %>% filter(cluster == c)

  if (nrow(items_in_cluster) < 2) next

  labels <- items_in_cluster$label
  labels_clean <- labels[!is.na(labels)]

  if (length(labels_clean) == 0) next

  # Find common words (excluding common stop words)
  stop_words <- c("child", "your", "does", "can", "if", "the", "a", "an", "is", "to", "of", "or", "and")

  all_words <- tolower(labels_clean) %>%
    strsplit("\\W+") %>%
    unlist() %>%
    setdiff(stop_words) %>%
    setdiff("")

  word_freq <- table(all_words)
  top_words <- names(sort(word_freq, decreasing = TRUE)[1:5])

  cat(sprintf("Cluster %2d: ", c))

  # Common themes
  themes <- c()
  if (any(grepl("\\b(walk|sit|stand|move|jump|run|crawl|balance|climb)\\b", labels_clean, ignore.case = TRUE))) {
    themes <- c(themes, "MOTOR")
  }
  if (any(grepl("\\b(understand|ask|respond|know|name|picture|say|word)\\b", labels_clean, ignore.case = TRUE))) {
    themes <- c(themes, "COGNITIVE")
  }
  if (any(grepl("\\b(smile|laugh|play|caregiver|parent|friendly|social)\\b", labels_clean, ignore.case = TRUE))) {
    themes <- c(themes, "SOCIAL")
  }
  if (any(grepl("\\b(hold|grasp|peg|write|draw|scribble|pinch|throw)\\b", labels_clean, ignore.case = TRUE))) {
    themes <- c(themes, "FINE_MOTOR")
  }

  if (length(themes) == 0) {
    themes <- "MIXED"
  }

  cat(paste(themes, collapse = " + "))
  cat(" | Top words: ", paste(top_words, collapse = ", "))
  cat("\n")
}

# ============================================================================
# 4. Semantic similarity within clusters
# ============================================================================

cat("\n", stri_dup("=", 80), "\n")
cat("SEMANTIC SIMILARITY (cosine distances within clusters)\n")
cat(stri_dup("=", 80), "\n\n")

# Compute pairwise distances for items in same cluster
norms <- sqrt(rowSums(embeddings^2))
norms[norms == 0] <- 1
embeddings_norm <- embeddings / norms

for (c in sort(unique(df_clusters$cluster))) {
  items_in_cluster <- df_clusters %>% filter(cluster == c)

  if (nrow(items_in_cluster) < 2) next

  indices <- which(df_clusters$cluster == c)

  if (length(indices) < 2) next

  # Compute pairwise cosine distances
  emb_subset <- embeddings_norm[indices, ]
  cos_sim <- tcrossprod(emb_subset)

  # Get mean similarity
  mean_sim <- mean(cos_sim[upper.tri(cos_sim)])

  cat(sprintf("Cluster %2d: mean cosine similarity = %.3f\n", c, mean_sim))
}

cat("\n✓ Cluster composition analysis complete!\n")
