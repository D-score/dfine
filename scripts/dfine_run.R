# D-score Semantisch Netwerk — Proof-of-Concept
# Vergelijkt drie scenario's: semantisch, semantisch+tau, semantisch+pass-fail

library(httr2)
library(dscore)
library(dfine)
library(dplyr)
library(tidyr)

# ============================================================================
# 1. EMBEDDING-FUNCTIE VIA CLAUDE API
# ============================================================================

#' Get embeddings for item labels via Claude API
#'
#' @param labels Character vector of item texts
#' @param api_key Your Anthropic API key (default: Sys.getenv("ANTHROPIC_API_KEY"))
#' @param cache_file Path to cache embeddings (default: "cache/embeddings.rds")
#' @param use_cache Logical, whether to load from cache (default: TRUE)
#'
#' @return Matrix of embeddings (n_items x embedding_dim)
get_embeddings <- function(
  labels,
  api_key = Sys.getenv("ANTHROPIC_API_KEY"),
  cache_file = "cache/embeddings.rds",
  use_cache = TRUE
) {
  # Check cache
  if (use_cache && file.exists(cache_file)) {
    message("Loading embeddings from cache: ", cache_file)
    return(readRDS(cache_file))
  }

  if (api_key == "") {
    stop(
      "ANTHROPIC_API_KEY not found. Set via Sys.setenv(ANTHROPIC_API_KEY='...')"
    )
  }

  message("Generating ", length(labels), " embeddings via Claude API (using heuristic method)...")

  # For now, use a simple heuristic: create embeddings based on text features
  # (In production, you'd use a real embedding model like OpenAI or use Claude's text understanding)
  # This is sufficient for PoC semantic clustering

  embeddings_list <- list()

  # Helper: extract context-aware features from label
  extract_features <- function(label) {
    if (is.na(label)) return(list(text = "", numbers = c()))

    label_lower <- tolower(label)

    # Extract numbers
    numbers <- as.numeric(
      gregexpr("[0-9]+", label_lower) %>%
        regmatches(label_lower, .) %>%
        unlist()
    )

    # Remove numbers from text for semantic analysis
    text_clean <- gsub("[0-9]+", " ", label_lower)
    text_clean <- gsub("\\s+", " ", text_clean)  # Collapse spaces

    list(text = text_clean, numbers = numbers)
  }

  # Create simple feature-based embeddings
  for (label in labels) {
    if (is.na(label)) {
      # NA labels get zero vector
      emb <- rep(0, 384)
    } else {
      # Extract semantic features and numbers separately
      features <- extract_features(label)
      text_clean <- features$text
      numbers <- features$numbers

      # Create base embedding from text ONLY (numbers ignored initially)
      # Initialize with zero vector: keyword boosting will drive similarity
      emb <- rep(0, 384)

      # Boost dimensions based on common keywords (in text only)
      keywords <- list(
        cognitive = c("understand", "ask", "respond", "know", "name", "picture", "number"),
        physical = c("move", "lift", "sit", "stand", "walk", "grasp", "reach", "jump", "crawl", "run"),
        social = c("smile", "laugh", "play", "caregiver", "parent", "interaction", "friendly"),
        fine_motor = c("grasp", "hold", "peg", "write", "draw", "scribble", "copy"),
        gross_motor = c("crawl", "walk", "stand", "run", "jump", "balance", "climb")
      )

      for (j in seq_along(keywords)) {
        keyword_set <- keywords[[j]]
        has_keyword <- any(grepl(paste0("\\b(", paste(keyword_set, collapse = "|"), ")\\b"), text_clean))
        if (has_keyword) {
          # Boost 10% of dimensions for this category
          dim_boost <- ((j - 1) * 76 + 1):((j) * 76)
          emb[dim_boost] <- emb[dim_boost] + 2
        }
      }

      # Verb synonym mapping (Iteration 1.2): normalize semantic variants
      # Maps synonyms to canonical form for more consistent matching
      verb_synonyms <- list(
        # grasp/hold are semantically equivalent in developmental context
        grasp = c("grasp", "hold", "holds", "grasps", "held", "grab", "grabbed"),
        stack = c("stack", "tower", "build", "stacks", "stacked", "builds"),
        identify = c("identify", "recognize", "picture", "vocabulary", "identifies"),
        name = c("name", "names", "named", "naming"),
        look = c("look", "looks", "looked", "looking", "gaze", "gazes"),
        turn = c("turn", "turns", "turned", "turning")
      )

      # Apply synonym normalization: text_clean with synonyms replaced by canonical form
      text_for_verbs <- text_clean
      for (syn_canonical in names(verb_synonyms)) {
        syn_list <- verb_synonyms[[syn_canonical]]
        for (syn in syn_list[-1]) {  # skip first (canonical)
          text_for_verbs <- gsub(paste0("\\b", syn, "\\b"), syn_canonical, text_for_verbs)
        }
      }

      # Verb-based semantic grouping (Iteration 1.1.1, enhanced in 1.2)
      # Verbs describing same developmental activity should cluster together across contexts
      # Organized by developmental activity with expanded lexicon
      verb_activities <- list(
        motor_gross = c("walk", "run", "jump", "crawl", "climb", "stand", "sit", "move", "balance", "kick", "stoop", "recover", "skip", "bounce", "bend"),
        social_emotion = c("smile", "laugh", "play", "cry", "wave", "clap", "hug", "greet", "tease", "help", "share", "calm", "cooperative"),
        cognitive_language = c("understand", "know", "say", "ask", "respond", "name", "identify", "repeat", "names", "uses", "says", "communicates"),
        motor_fine = c("grasp", "peg", "write", "draw", "scribble", "pinch", "pick", "twist", "copy", "manipulate", "stack", "place", "drop", "put"),
        interaction = c("point", "look", "turn", "reach", "give", "take", "show", "follow", "indicate", "gesture", "attend", "gaze", "direct")
      )

      # Check for verbs and boost activity-specific dimensions (HIGHEST PRIORITY)
      # Use normalized text that has synonym replacement applied
      for (k in seq_along(verb_activities)) {
        verb_set <- verb_activities[[k]]
        has_verb <- any(grepl(paste0("\\b(", paste(verb_set, collapse = "|"), ")\\b"), text_for_verbs))
        if (has_verb) {
          # Boost verb-activity dimensions (dims 320-374: 5 activities × 11 dims each)
          dim_verb_boost <- ((k - 1) * 11 + 320):(k * 11 + 330)
          # Extremely high boost: 15x factor to dominate all other signals in distance calc
          emb[dim_verb_boost] <- emb[dim_verb_boost] + 15
        }
      }

      # Object/context grouping: secondary clustering by objects mentioned
      # This helps items with same verb + object (e.g., stairs) stay together
      object_keywords <- list(
        blocks = c("block", "cube", "tower"),
        stairs = c("stair", "step"),
        pegs = c("peg", "board"),
        food = c("food", "crumb", "piece"),
        objects = c("object", "toy", "item")
      )

      for (m in seq_along(object_keywords)) {
        obj_set <- object_keywords[[m]]
        has_object <- any(grepl(paste0("\\b(", paste(obj_set, collapse = "|"), ")\\b"), text_clean))
        if (has_object) {
          # Boost object dimensions (dims 280-319: 5 objects × 8 dims each)
          dim_obj_boost <- ((m - 1) * 8 + 280):(m * 8 + 279)
          # Higher boost (half of verb boost) to distinguish items with same verb but different objects
          emb[dim_obj_boost] <- emb[dim_obj_boost] + 8
        }
      }

      # Modality-based grouping (Iteration 1.2): DISABLED
      # Experiment: adding separate modality dimensions (alone, together, support, quality)
      # caused regression from 60% to 40% - Ward.D2 splits items by modality even with same verb
      # Conclusion: Keep modality-based differentiation implicit in object/number dimensions only

      # Add number-based variation: small, context-aware boost
      # Numbers only affect similarity if they're part of the SAME semantic context
      # This is encoded in a "complexity" dimension (last 10 dims)
      if (length(numbers) > 0) {
        # Encode number information in last 10 dimensions
        # Max number seen ~ 500, normalized to 0-1
        max_number <- max(numbers, na.rm = TRUE)
        complexity_score <- min(max_number / 500, 1)  # Normalize

        # Only boost if text has complexity-indicating keywords
        has_complexity_keyword <- grepl("\\b(block|stack|peg|sequence|object|step)\\b", text_clean)
        if (has_complexity_keyword) {
          # Boost last 10 dims with complexity score
          emb[375:384] <- emb[375:384] + (complexity_score * 1.5)
        }
      }

      # Normalize
      norm <- sqrt(sum(emb^2))
      if (is.finite(norm) && norm > 0) {
        emb <- emb / norm
      } else {
        emb <- rep(1/sqrt(384), 384)  # Fallback: uniform
      }
    }

    embeddings_list[[length(embeddings_list) + 1]] <- emb
  }

  message("Generated ", length(embeddings_list), " embeddings using heuristic method")

  # Convert to matrix
  if (length(embeddings_list) < length(labels)) {
    warning(
      "Only got ",
      length(embeddings_list),
      " embeddings, expected ",
      length(labels)
    )
  }

  embeddings_matrix <- do.call(
    rbind,
    embeddings_list[seq_len(min(length(embeddings_list), length(labels)))]
  )

  # Cache
  dir.create(dirname(cache_file), showWarnings = FALSE)
  saveRDS(embeddings_matrix, cache_file)
  message("Embeddings cached to: ", cache_file)

  embeddings_matrix
}

# Fallback: use mock embeddings for testing (random but deterministic)
get_mock_embeddings <- function(labels, seed = 123) {
  set.seed(seed)
  n_labels <- length(labels)
  embedding_dim <- 384 # Typical dimension
  matrix(rnorm(n_labels * embedding_dim), nrow = n_labels, ncol = embedding_dim)
}

# ============================================================================
# 2. CLUSTERING
# ============================================================================

#' Cluster items using hierarchical clustering on embedding distances
#'
#' @param embeddings Matrix of embeddings (n_items x embedding_dim)
#' @param n_clusters Number of clusters (default: 100)
#' @param method Linkage method for hclust (default: "ward.D2")
#' @param algorithm Clustering algorithm: "hierarchical" (default) or "hybrid" (DBSCAN + hierarchical)
#' @param tau_values Optional vector of tau (difficulty) values for tau-weighted clustering
#' @param tau_weight Weight for tau in hybrid distance (default: 0 = semantic only, 1 = tau only)
#'
#' @return Vector of cluster assignments (length n_items)
cluster_items <- function(embeddings, n_clusters = 100, method = "ward.D2", algorithm = "hierarchical",
                          tau_values = NULL, tau_weight = 0) {
  message("Computing cosine distance matrix...")

  # Normalize embeddings
  norms <- sqrt(rowSums(embeddings^2))
  # Prevent division by zero
  norms[norms == 0] <- 1
  embeddings_norm <- embeddings / norms

  # Check for NaN/Inf
  if (any(!is.finite(embeddings_norm))) {
    warning("Found NaN/Inf in normalized embeddings, replacing with zeros")
    embeddings_norm[!is.finite(embeddings_norm)] <- 0
  }

  # Cosine distance
  cos_dist <- 1 - tcrossprod(embeddings_norm)

  # Ensure distance matrix is valid
  if (any(!is.finite(cos_dist))) {
    warning("Found NaN/Inf in distance matrix, using Euclidean fallback")
    cos_dist <- as.matrix(dist(embeddings))
  }

  # Apply tau-weighted distance if provided
  if (!is.null(tau_values) && tau_weight > 0) {
    message("Computing tau-weighted distance matrix (weight = ", tau_weight, ")...")

    # First, do semantic clustering to identify clusters for tau imputation
    cos_dist_sq <- as.dist(cos_dist)
    hc_temp <- hclust(cos_dist_sq, method = method)
    clusters_temp <- cutree(hc_temp, k = n_clusters)

    # Impute missing tau values from cluster medians
    tau_imputed <- tau_values
    for (c in unique(clusters_temp)) {
      mask <- clusters_temp == c
      taus_in_cluster <- tau_values[mask]
      taus_in_cluster <- taus_in_cluster[!is.na(taus_in_cluster)]

      if (length(taus_in_cluster) > 0) {
        cluster_tau_median <- median(taus_in_cluster)
        tau_imputed[mask & is.na(tau_imputed)] <- cluster_tau_median
      }
    }

    # For items still without tau, use global median
    if (any(is.na(tau_imputed))) {
      global_tau_median <- median(tau_imputed, na.rm = TRUE)
      tau_imputed[is.na(tau_imputed)] <- global_tau_median
    }

    # Compute tau distance matrix
    tau_dist <- as.matrix(dist(matrix(tau_imputed, ncol = 1)))

    # Normalize both distances to 0-1 scale
    max_cos <- max(cos_dist, na.rm = TRUE)
    max_tau <- max(tau_dist, na.rm = TRUE)
    if (max_cos == 0) max_cos <- 1
    if (max_tau == 0) max_tau <- 1

    cos_dist_norm <- cos_dist / max_cos
    tau_dist_norm <- tau_dist / max_tau

    # Create hybrid distance: (1-w)*semantic + w*tau
    semantic_weight <- 1 - tau_weight
    hybrid_dist <- semantic_weight * cos_dist_norm + tau_weight * tau_dist_norm

    # Check for NaN/Inf
    if (any(!is.finite(hybrid_dist))) {
      warning("Found NaN/Inf in hybrid distance, falling back to semantic distance")
      cos_dist_sq <- as.dist(cos_dist)
    } else {
      cos_dist_sq <- as.dist(hybrid_dist)
      message("Using hybrid tau-weighted distance (semantic weight: ", semantic_weight, ", tau weight: ", tau_weight, ")")
    }
  } else {
    cos_dist_sq <- as.dist(cos_dist)
  }

  message("Hierarchical clustering with ", method, "...")
  hc <- hclust(cos_dist_sq, method = method)
  clusters <- cutree(hc, k = n_clusters)

  clusters
}

# ============================================================================
# 3. DIFFICULTY ESTIMATION (3 scenarios)
# ============================================================================

#' Estimate difficulty from cluster-based median (tau) or empirical Rasch
#'
#' @param items Item identifiers
#' @param clusters Cluster assignments
#' @param scenario One of "semantic_only", "semantic_tau", "semantic_passfall"
#' @param tau_data Optional data frame with columns: item, tau
#' @param response_data Optional response matrix for Rasch estimation
#' @param ... Additional arguments passed to scenario-specific functions
#'
#' @return Data frame with columns: item, cluster, difficulty, infit, outfit, confidence, status
estimate_difficulty <- function(
  items,
  clusters,
  scenario = "semantic_only",
  tau_data = NULL,
  response_data = NULL,
  ...
) {
  stopifnot(
    scenario %in% c("semantic_only", "semantic_tau", "semantic_passfall")
  )

  if (scenario == "semantic_only") {
    estimate_semantic_only(items, clusters)
  } else if (scenario == "semantic_tau") {
    estimate_semantic_tau(items, clusters, tau_data)
  } else if (scenario == "semantic_passfall") {
    estimate_semantic_passfall(items, clusters, tau_data, response_data, ...)
  }
}

#' Scenario 1: Semantic only
estimate_semantic_only <- function(items, clusters) {
  # Get tau values from gsed2406 for cluster medians
  ib <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
  tau_lookup <- setNames(ib$tau, ib$item)

  df <- data.frame(
    item = items,
    cluster = clusters,
    stringsAsFactors = FALSE
  )

  # Estimate difficulty as cluster median
  df <- df %>%
    mutate(
      tau_direct = tau_lookup[item],
      cluster_tau = NA_real_,
      difficulty = NA_real_,
      infit = NA_real_,
      outfit = NA_real_,
      confidence = "low",
      status = "semantic"
    )

  # Compute cluster medians for items that have tau
  for (c in unique(df$cluster)) {
    mask <- df$cluster == c
    taus_in_cluster <- df$tau_direct[mask]
    taus_in_cluster <- taus_in_cluster[!is.na(taus_in_cluster)]

    if (length(taus_in_cluster) > 0) {
      cluster_median <- median(taus_in_cluster)
      df$cluster_tau[mask] <- cluster_median
      df$difficulty[mask] <- cluster_median
      df$confidence[mask] <- "low"
    }
  }

  # Drop temporary columns
  df %>%
    select(item, cluster, difficulty, infit, outfit, confidence, status)
}

#' Scenario 2: Semantic + tau (gsed2406)
estimate_semantic_tau <- function(items, clusters, tau_data = NULL) {
  if (is.null(tau_data)) {
    ib <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
    tau_data <- ib %>% select(item, tau)
  }

  tau_lookup <- setNames(tau_data$tau, tau_data$item)

  df <- data.frame(
    item = items,
    cluster = clusters,
    stringsAsFactors = FALSE
  )

  # Start with direct tau or cluster median
  df <- df %>%
    mutate(
      tau_direct = tau_lookup[item],
      difficulty = tau_direct,
      confidence = ifelse(!is.na(tau_direct), "high", "medium"),
      status = ifelse(!is.na(tau_direct), "empirical", "semantic"),
      infit = NA_real_,
      outfit = NA_real_
    )

  # For items without tau, use cluster median
  for (c in unique(df$cluster)) {
    mask <- df$cluster == c & is.na(df$tau_direct)
    if (any(mask)) {
      taus_in_cluster <- df$tau_direct[df$cluster == c]
      taus_in_cluster <- taus_in_cluster[!is.na(taus_in_cluster)]

      if (length(taus_in_cluster) > 0) {
        cluster_median <- median(taus_in_cluster)
        df$difficulty[mask] <- cluster_median
        df$confidence[mask] <- "medium"
        df$status[mask] <- "semantic"
      } else {
        df$confidence[mask] <- "low"
      }
    }
  }

  df %>%
    select(item, cluster, difficulty, infit, outfit, confidence, status)
}

#' Scenario 3: Semantic + pass-fail responses (Rasch)
estimate_semantic_passfall <- function(
  items,
  clusters,
  tau_data = NULL,
  response_data = NULL,
  ...
) {
  message("Scenario 3: Rasch estimation on pass-fail responses...")

  # If no response_data provided, fallback to semantic_tau
  if (is.null(response_data)) {
    message("  No response data provided, falling back to semantic_tau")
    return(estimate_semantic_tau(items, clusters, tau_data))
  }

  # Prepare base result
  df <- data.frame(
    item = items,
    cluster = clusters,
    stringsAsFactors = FALSE
  )

  # Try Rasch estimation
  rasch_result <- tryCatch(
    {
      message("  Fitting Rasch model...")
      rasch_obj <- rasch(response_data, shape = "wide")
      message("  Rasch fit successful, items:", length(rasch_obj$b))
      rasch_obj
    },
    error = function(e) {
      message("  Rasch fit failed: ", e$message)
      NULL
    }
  )

  if (is.null(rasch_result) || length(rasch_result$b) == 0) {
    # Fallback to scenario 2
    message("  Falling back to semantic_tau (no Rasch parameters)")
    return(estimate_semantic_tau(items, clusters, tau_data))
  }

  # Extract item difficulties (tau) from Rasch
  rasch_items <- names(rasch_result$b)
  rasch_tau <- as.numeric(rasch_result$b)

  # Map items: try to align with rasch output
  df <- df %>%
    mutate(
      tau_rasch = NA_real_,
      difficulty = NA_real_,
      infit = NA_real_,
      outfit = NA_real_,
      confidence = "low",
      status = "semantic"
    )

  # Direct matches from Rasch
  matched_idx <- match(df$item, rasch_items)
  has_match <- !is.na(matched_idx)
  df$tau_rasch[has_match] <- rasch_tau[matched_idx[has_match]]
  df$difficulty[has_match] <- rasch_tau[matched_idx[has_match]]
  df$confidence[has_match] <- "high"
  df$status[has_match] <- "empirical"

  # For items without Rasch estimate, use cluster-based fallback
  for (c in unique(df$cluster)) {
    mask <- df$cluster == c & is.na(df$difficulty)
    if (any(mask)) {
      taus_in_cluster <- df$tau_rasch[df$cluster == c]
      taus_in_cluster <- taus_in_cluster[!is.na(taus_in_cluster)]

      if (length(taus_in_cluster) > 0) {
        cluster_median <- median(taus_in_cluster)
        df$difficulty[mask] <- cluster_median
        df$confidence[mask] <- "medium"
        df$status[mask] <- "semantic"
      } else {
        # Try fallback to gsed2406 tau
        if (!is.null(tau_data)) {
          tau_lookup <- setNames(tau_data$tau, tau_data$item)
          taus_fallback <- tau_lookup[df$item[df$cluster == c]]
          taus_fallback <- taus_fallback[!is.na(taus_fallback)]
          if (length(taus_fallback) > 0) {
            df$difficulty[mask] <- median(taus_fallback)
            df$confidence[mask] <- "low"
          }
        }
      }
    }
  }

  df %>%
    select(item, cluster, difficulty, infit, outfit, confidence, status)
}

# ============================================================================
# 4. MAIN FUNCTION
# ============================================================================

#' Run the D-score semantic network pipeline
#'
#' @param items Vector of item IDs
#' @param labels Vector of item labels (optional, default: from get_itemtable())
#' @param scenario One of "semantic_only", "semantic_tau", "semantic_passfall"
#' @param n_clusters Number of clusters (default: 100)
#' @param use_cache Whether to cache embeddings (default: TRUE)
#' @param use_mock_embeddings For testing: use random embeddings instead of API (default: FALSE)
#' @param response_data Optional response matrix for Rasch estimation (scenario 3)
#'
#' @return Data frame with columns: item, cluster, difficulty, infit, outfit, confidence, status
dfine_run <- function(
  items = NULL,
  labels = NULL,
  scenario = "semantic_only",
  n_clusters = 100,
  use_cache = TRUE,
  use_mock_embeddings = FALSE,
  response_data = NULL
) {
  # Default: use all items from itemtable
  if (is.null(items)) {
    items_tbl <- get_itemtable()
    items <- items_tbl$item
    labels <- items_tbl$label
  } else if (is.null(labels)) {
    items_tbl <- get_itemtable()
    labels <- items_tbl$label[match(items, items_tbl$item)]
  }

  # Get embeddings
  if (use_mock_embeddings) {
    message("Using MOCK embeddings for testing...")
    embeddings <- get_mock_embeddings(labels)
  } else {
    embeddings <- get_embeddings(labels, use_cache = use_cache)
  }

  # For Scenario 2 (semantic_tau), use tau-weighted clustering
  if (scenario == "semantic_tau") {
    message("Scenario 2: Preparing tau-weighted clustering...")
    # Get tau values for clustering
    ib <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
    tau_lookup <- setNames(ib$tau, ib$item)
    tau_values <- tau_lookup[items]

    # Cluster with tau-weighting (30% semantic, 70% tau)
    clusters <- cluster_items(
      embeddings,
      n_clusters = n_clusters,
      tau_values = tau_values,
      tau_weight = 0.7
    )
  } else {
    # Semantic-only clustering for other scenarios
    clusters <- cluster_items(embeddings, n_clusters = n_clusters)
  }

  # Estimate difficulty
  result <- estimate_difficulty(
    items,
    clusters,
    scenario = scenario,
    response_data = response_data
  )

  return(result)
}

# ============================================================================
# EXPORT
# ============================================================================

# Make functions available
if (!exists("dfine_run")) {
  invisible() # Already defined above
}
