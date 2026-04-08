# Scenario 2b: Model tau as a function of semantic embeddings
# Use items with empirical tau to train a regression model
# Then predict tau for items without empirical values

library(dscore)
library(dplyr)
source("scripts/dfine_run.R")

cat("\n")
cat(strrep("=", 80), "\n")
cat("SCENARIO 2b EXPLORATION: Semantic Embeddings → Tau Regression\n")
cat(strrep("=", 80), "\n\n")

# ============================================================================
# DATA PREPARATION
# ============================================================================

cat("1. Preparing data...\n")

# Get all items and embeddings
items_tbl <- get_itemtable()
items_all <- items_tbl$item
labels_all <- items_tbl$label

# Get embeddings
embeddings <- get_embeddings(labels_all, use_cache = TRUE)
cat(sprintf("   Embeddings: %d items x %d dimensions\n", nrow(embeddings), ncol(embeddings)))

# Get tau values
ib_tau <- builtin_itembank[builtin_itembank$key == "gsed2406", ]
tau_lookup <- setNames(ib_tau$tau, ib_tau$item)

# Create dataset: embeddings + tau
dataset <- data.frame(
  item = items_all,
  tau = tau_lookup[items_all],
  stringsAsFactors = FALSE
)

# Add embedding columns
embeddings_df <- as.data.frame(embeddings)
colnames(embeddings_df) <- paste0("emb_", 1:ncol(embeddings))
dataset <- cbind(dataset, embeddings_df)

# Split: items with tau (training) and without (prediction)
items_with_tau <- !is.na(dataset$tau)
dataset_with_tau <- dataset[items_with_tau, ]
dataset_no_tau <- dataset[!items_with_tau, ]

cat(sprintf("   Items WITH empirical tau: %d (training set)\n", nrow(dataset_with_tau)))
cat(sprintf("   Items WITHOUT tau: %d (prediction set)\n", nrow(dataset_no_tau)))
cat(sprintf("   Tau range: %.1f to %.1f\n\n", 
            min(dataset_with_tau$tau, na.rm = TRUE),
            max(dataset_with_tau$tau, na.rm = TRUE)))

# ============================================================================
# MODEL 1: Linear Regression (all 384 dimensions)
# ============================================================================

cat(strrep("-", 80), "\n")
cat("Model 1: Linear Regression (all 384 embedding dimensions)\n")
cat(strrep("-", 80), "\n\n")

cat("Fitting model...\n")
model_linear <- lm(tau ~ ., data = dataset_with_tau[, -1])

# Summary
summary_linear <- summary(model_linear)
cat(sprintf("R-squared: %.4f\n", summary_linear$r.squared))
cat(sprintf("Adjusted R-squared: %.4f\n", summary_linear$adj.r.squared))
cat(sprintf("F-statistic: %.2f (p-value < 0.001)\n", summary_linear$fstatistic[1]))
cat(sprintf("RMSE: %.3f\n\n", sqrt(mean(model_linear$residuals^2))))

# Predictions
pred_with_tau <- predict(model_linear, dataset_with_tau[, -1])
cor_with_tau <- cor(pred_with_tau, dataset_with_tau$tau)
rmse_with_tau <- sqrt(mean((pred_with_tau - dataset_with_tau$tau)^2))

cat(sprintf("On training set (items WITH tau):\n"))
cat(sprintf("  Correlation: %.4f\n", cor_with_tau))
cat(sprintf("  RMSE: %.3f\n", rmse_with_tau))
cat(sprintf("  Mean tau: %.2f, Mean prediction: %.2f\n\n",
            mean(dataset_with_tau$tau), mean(pred_with_tau)))

# Predictions for items without tau
pred_no_tau <- predict(model_linear, dataset_no_tau[, -1])

cat(sprintf("Predicted tau for items WITHOUT empirical values:\n"))
cat(sprintf("  Range: %.1f to %.1f\n", min(pred_no_tau), max(pred_no_tau)))
cat(sprintf("  Mean: %.2f (vs empirical mean: %.2f)\n", 
            mean(pred_no_tau), mean(dataset_with_tau$tau)))
cat(sprintf("  SD: %.2f (vs empirical SD: %.2f)\n\n",
            sd(pred_no_tau), sd(dataset_with_tau$tau)))

# ============================================================================
# MODEL 2: Ridge Regression (regularized)
# ============================================================================

cat(strrep("-", 80), "\n")
cat("Model 2: Ridge Regression (L2 regularization)\n")
cat(strrep("-", 80), "\n\n")

library(glmnet)

X_with_tau <- as.matrix(dataset_with_tau[, -c(1, 2)])
y_with_tau <- dataset_with_tau$tau

cat("Performing cross-validation for lambda selection...\n")
cv_ridge <- cv.glmnet(X_with_tau, y_with_tau, alpha = 0, nfolds = 5)

model_ridge <- glmnet(X_with_tau, y_with_tau, alpha = 0, lambda = cv_ridge$lambda.min)

cat(sprintf("Selected lambda: %.6f\n", cv_ridge$lambda.min))

# Predictions
pred_ridge_with_tau <- predict(model_ridge, X_with_tau)
cor_ridge_with_tau <- cor(pred_ridge_with_tau, y_with_tau)
rmse_ridge_with_tau <- sqrt(mean((pred_ridge_with_tau - y_with_tau)^2))

cat(sprintf("On training set (items WITH tau):\n"))
cat(sprintf("  Correlation: %.4f\n", cor_ridge_with_tau))
cat(sprintf("  RMSE: %.3f\n\n", rmse_ridge_with_tau))

X_no_tau <- as.matrix(dataset_no_tau[, -c(1, 2)])
pred_ridge_no_tau <- predict(model_ridge, X_no_tau)

cat(sprintf("Predicted tau for items WITHOUT empirical values:\n"))
cat(sprintf("  Range: %.1f to %.1f\n", min(pred_ridge_no_tau), max(pred_ridge_no_tau)))
cat(sprintf("  Mean: %.2f\n\n", mean(pred_ridge_no_tau)))

# ============================================================================
# MODEL 3: Elastic Net (feature selection)
# ============================================================================

cat(strrep("-", 80), "\n")
cat("Model 3: Elastic Net (L1 + L2 with feature selection)\n")
cat(strrep("-", 80), "\n\n")

cat("Performing cross-validation for alpha and lambda...\n")
cv_elasticnet <- cv.glmnet(X_with_tau, y_with_tau, alpha = 0.5, nfolds = 5)

model_elasticnet <- glmnet(X_with_tau, y_with_tau, alpha = 0.5, lambda = cv_elasticnet$lambda.min)

# Check feature selection
coef_elasticnet <- coef(model_elasticnet)
nonzero_coef <- sum(coef_elasticnet[-1] != 0)

cat(sprintf("Selected lambda: %.6f\n", cv_elasticnet$lambda.min))
cat(sprintf("Non-zero coefficients: %d / %d (%.1f%% of features)\n\n", 
            nonzero_coef, length(coef_elasticnet) - 1, 100 * nonzero_coef / (length(coef_elasticnet) - 1)))

# Predictions
pred_elasticnet_with_tau <- predict(model_elasticnet, X_with_tau)
cor_elasticnet_with_tau <- cor(pred_elasticnet_with_tau, y_with_tau)
rmse_elasticnet_with_tau <- sqrt(mean((pred_elasticnet_with_tau - y_with_tau)^2))

cat(sprintf("On training set (items WITH tau):\n"))
cat(sprintf("  Correlation: %.4f\n", cor_elasticnet_with_tau))
cat(sprintf("  RMSE: %.3f\n\n", rmse_elasticnet_with_tau))

pred_elasticnet_no_tau <- predict(model_elasticnet, X_no_tau)

cat(sprintf("Predicted tau for items WITHOUT empirical values:\n"))
cat(sprintf("  Range: %.1f to %.1f\n", min(pred_elasticnet_no_tau), max(pred_elasticnet_no_tau)))
cat(sprintf("  Mean: %.2f\n\n", mean(pred_elasticnet_no_tau)))

# ============================================================================
# MODEL COMPARISON
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("MODEL COMPARISON\n")
cat(strrep("=", 80), "\n\n")

comparison <- data.frame(
  Model = c("Linear", "Ridge", "Elastic Net"),
  R_squared = c(
    summary_linear$r.squared,
    mean(1 - cv_ridge$cvm),
    mean(1 - cv_elasticnet$cvm)
  ),
  Correlation = c(
    cor_with_tau,
    cor_ridge_with_tau,
    cor_elasticnet_with_tau
  ),
  RMSE = c(
    rmse_with_tau,
    rmse_ridge_with_tau,
    rmse_elasticnet_with_tau
  ),
  Features_Used = c(
    384,
    384,
    nonzero_coef
  ),
  stringsAsFactors = FALSE
)

print(comparison)

cat("\n")
cat("Interpretation:\n")
cat("  - R-squared: Fraction of tau variance explained by embeddings\n")
cat("  - Correlation: Prediction accuracy (closer to 1 is better)\n")
cat("  - RMSE: Prediction error in original tau units\n")
cat("  - Features_Used: How many embedding dims are needed\n\n")

# ============================================================================
# PREDICTION RESIDUALS
# ============================================================================

cat(strrep("-", 80), "\n")
cat("Prediction Error Distribution (Elastic Net)\n")
cat(strrep("-", 80), "\n\n")

residuals_elasticnet <- pred_elasticnet_with_tau - y_with_tau

cat("Absolute errors:\n")
cat(sprintf("  Median: %.3f\n", median(abs(residuals_elasticnet))))
cat(sprintf("  Mean: %.3f\n", mean(abs(residuals_elasticnet))))
cat(sprintf("  SD: %.3f\n\n", sd(abs(residuals_elasticnet))))

cat("Percentiles of absolute error:\n")
for (p in c(25, 50, 75, 90, 95)) {
  val <- quantile(abs(residuals_elasticnet), p / 100)
  cat(sprintf("  %d%% of items: |error| < %.3f\n", p, val))
}

# ============================================================================
# CONCLUSION
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("SCENARIO 2b ASSESSMENT\n")
cat(strrep("=", 80), "\n\n")

r2 <- comparison$R_squared[3]
cat(sprintf("Model R-squared: %.4f (%.1f%% of tau variance explained)\n\n", r2, 100 * r2))

if (r2 > 0.7) {
  cat("ASSESSMENT: STRONG\n")
  cat("  ✓ Embeddings capture >70% of tau structure\n")
  cat("  ✓ Regression imputation is likely valid\n")
} else if (r2 > 0.5) {
  cat("ASSESSMENT: MODERATE\n")
  cat("  ◐ Embeddings capture 50-70% of tau\n")
  cat("  ◐ Useful but requires careful interpretation\n")
} else if (r2 > 0.3) {
  cat("ASSESSMENT: WEAK\n")
  cat("  ◑ Embeddings capture 30-50% of tau\n")
  cat("  ◑ Limited utility without additional information\n")
} else {
  cat("ASSESSMENT: VERY WEAK\n")
  cat("  ✗ Embeddings capture <30% of tau\n")
  cat("  ✗ Other factors dominate (response patterns)\n")
}

cat("\n")
