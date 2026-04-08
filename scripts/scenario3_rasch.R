# Scenario 3: Rasch Analysis with Fixed Tau Values

library(dscore)
library(dfine)
library(dplyr)
library(tidyr)
library(childdevdata)

cat("\n")
cat(strrep("=", 80), "\n")
cat("SCENARIO 3: RASCH ANALYSIS WITH FIXED TAU VALUES\n")
cat("Using gsed2406 as anchor and constraint\n")
cat(strrep("=", 80), "\n\n")

# ============================================================================
# 1. PREPARE RESPONSE MATRIX
# ============================================================================

cat("STEP 1: Preparing response matrix from childdevdata\n")
cat(strrep("-", 80), "\n\n")

meta_cols <- c(
  'ctrycd', 'cohort', 'cohortn', 'subjid', 'agedays', 'sex', 
  'gagebrth', 'agem', 'age'
)

datasets <- list(
  gcdg_chl_1, gcdg_chn, gcdg_col_lt42m, gcdg_col_lt45m, gcdg_ecu,
  gcdg_jam_lbw, gcdg_jam_stunted, gcdg_mdg, gcdg_nld_smocc, gcdg_zaf
)

dataset_names <- c(
  "gcdg_chl_1", "gcdg_chn", "gcdg_col_lt42m", "gcdg_col_lt45m", "gcdg_ecu",
  "gcdg_jam_lbw", "gcdg_jam_stunted", "gcdg_mdg", "gcdg_nld_smocc", "gcdg_zaf"
)

# Get all items and create matrix
all_items <- c()
for (d in datasets) all_items <- c(all_items, setdiff(colnames(d), meta_cols))
all_items <- unique(sort(all_items))

cat(sprintf("Combining %d datasets into single matrix...\n", length(datasets)))

response_list <- list()
for (i in seq_along(datasets)) {
  d <- datasets[[i]]
  item_cols <- setdiff(colnames(d), meta_cols)
  response_mat <- matrix(NA, nrow = nrow(d), ncol = length(all_items))
  colnames(response_mat) <- all_items
  for (col in item_cols) {
    idx <- match(col, all_items)
    response_mat[, idx] <- d[[col]]
  }
  response_list[[i]] <- response_mat
}

response_matrix <- do.call(rbind, response_list)
cat(sprintf("Combined: %d persons x %d items (%.1f%% sparse)\n", 
            nrow(response_matrix), ncol(response_matrix),
            100 * (1 - sum(!is.na(response_matrix)) / (nrow(response_matrix) * ncol(response_matrix)))))

# ============================================================================
# 2. REMOVE ORPHAN ITEMS
# ============================================================================

cat("\n")
cat(strrep("-", 80), "\n")
cat("STEP 2: Removing orphan items\n")
cat(strrep("-", 80), "\n\n")

item_n_resp <- colSums(!is.na(response_matrix))
item_n_success <- colSums(response_matrix == 1, na.rm = TRUE)
item_n_failure <- colSums(response_matrix == 0, na.rm = TRUE)

orphan_mask <- (item_n_resp < 10) | (item_n_success < 2) | (item_n_failure < 2)
valid_items <- colnames(response_matrix)[!orphan_mask]

cat(sprintf("Orphan items removed: %d\n", sum(orphan_mask)))
cat(sprintf("Valid items: %d\n\n", length(valid_items)))

response_matrix_clean <- response_matrix[, valid_items]

# ============================================================================
# 3. PREPARE FIXED TAU VALUES
# ============================================================================

cat("STEP 3: Preparing fixed tau values from gsed2406\n")
cat(strrep("-", 80), "\n\n")

ib_tau <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
tau_lookup <- setNames(ib_tau$tau, ib_tau$item)

items_with_tau <- valid_items[valid_items %in% names(tau_lookup)]
tau_values <- tau_lookup[items_with_tau]

cat(sprintf("Items with tau: %d\n", length(items_with_tau)))
cat(sprintf("Items without tau: %d\n\n", length(valid_items) - length(items_with_tau)))

# ============================================================================
# 4. RUN RASCH
# ============================================================================

cat("STEP 4: Running Rasch analysis with fixed tau values\n")
cat(strrep("-", 80), "\n\n")

rasch_result <- tryCatch(
  rasch(data = response_matrix_clean, shape = "wide", 
        items = valid_items, b_fixed = tau_values),
  error = function(e) { cat("Error:", e$message, "\n"); NULL }
)

if (is.null(rasch_result)) stop("Rasch failed")

cat("✓ Rasch fitting successful!\n\n")

# Extract results (betapar is the key)
rasch_items <- rasch_result$items
rasch_beta <- rasch_result$betapar

cat(sprintf("Items: %d, Beta params: %d\n", length(rasch_items), length(rasch_beta)))

# ============================================================================
# 5. CONVERT TO D-SCORE
# ============================================================================

cat("\n")
cat(strrep("-", 80), "\n")
cat("STEP 5: Converting to D-score scale\n")
cat(strrep("-", 80), "\n\n")

# Linear transformation using fixed items
fixed_in_rasch <- rasch_items[rasch_items %in% items_with_tau]
fixed_beta <- rasch_beta[match(fixed_in_rasch, rasch_items)]
fixed_tau <- tau_values[match(fixed_in_rasch, names(tau_values))]

fit_trans <- lm(fixed_tau ~ fixed_beta)
intercept <- coef(fit_trans)[1]
slope <- coef(fit_trans)[2]

cat(sprintf("Transformation: tau = %.4f + %.4f * beta\n", intercept, slope))
cat(sprintf("R-squared: %.4f\n\n", summary(fit_trans)$r.squared))

# Convert all
rasch_tau <- intercept + slope * rasch_beta

cat(sprintf("D-score range: %.1f to %.1f\n", min(rasch_tau), max(rasch_tau)))
cat(sprintf("Mean: %.2f\n\n", mean(rasch_tau)))

# ============================================================================
# 6. SUMMARY
# ============================================================================

cat(strrep("=", 80), "\n")
cat("SCENARIO 3 SUMMARY\n")
cat(strrep("=", 80), "\n\n")

n_estimated <- length(rasch_items) - length(fixed_in_rasch)

summary_table <- data.frame(
  Metric = c("Total persons", "Original items", "Orphan items", "Valid items",
             "Items in Rasch", "Items with fixed tau", "Items estimated from data"),
  Count = c(nrow(response_matrix), length(all_items), sum(orphan_mask),
            length(valid_items), length(rasch_items), length(fixed_in_rasch), n_estimated)
)

print(summary_table)
cat("\n✓ Scenario 3 complete!\n")

# Save for later use
saveRDS(list(
  rasch_result = rasch_result,
  rasch_items = rasch_items,
  rasch_tau = rasch_tau,
  tau_fixed = fixed_tau,
  items_fixed = fixed_in_rasch,
  transformation = c(intercept = intercept, slope = slope)
), "cache/scenario3_rasch.rds")

cat("✓ Saved to cache/scenario3_rasch.rds\n")
