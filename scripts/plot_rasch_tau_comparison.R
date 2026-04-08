# Visualize fixed vs predicted tau values from Rasch analysis

library(dscore)
library(ggplot2)
library(dplyr)

cat("Creating Rasch tau comparison plot...\n")

# Load Scenario 3 results
s3_data <- readRDS("cache/scenario3_rasch.rds")
rasch_items <- s3_data$rasch_items
rasch_tau <- s3_data$rasch_tau
tau_fixed <- s3_data$tau_fixed
items_fixed <- s3_data$items_fixed

# Create dataframe for visualization
comparison_df <- data.frame(
  item = rasch_items,
  tau_rasch = rasch_tau,
  is_fixed = rasch_items %in% items_fixed,
  stringsAsFactors = FALSE
)

# Add fixed tau values where applicable
comparison_df$tau_fixed <- NA_real_
comparison_df$tau_fixed[comparison_df$is_fixed] <- 
  tau_fixed[match(comparison_df$item[comparison_df$is_fixed], items_fixed)]

# Categorize
comparison_df <- comparison_df %>%
  mutate(
    category = case_when(
      is_fixed ~ "Fixed (constrained to gsed2406)",
      TRUE ~ "Estimated (from response patterns)"
    )
  )

cat("Data summary:\n")
cat(sprintf("  Fixed items: %d\n", sum(comparison_df$is_fixed)))
cat(sprintf("  Estimated items: %d\n", sum(!comparison_df$is_fixed)))
cat(sprintf("  Total: %d\n\n", nrow(comparison_df)))

# ============================================================================
# PLOT 1: Scatter plot - Fixed vs Rasch
# ============================================================================

plot1 <- ggplot(comparison_df %>% filter(is_fixed), 
                aes(x = tau_fixed, y = tau_rasch)) +
  geom_point(alpha = 0.6, size = 2, color = "darkblue") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red", size = 1) +
  labs(
    title = "Rasch Fixed Items: Expected vs Actual",
    subtitle = "Points should lie on diagonal (perfect fit by design)",
    x = "Fixed Tau (gsed2406)",
    y = "Rasch-Estimated Tau",
    caption = "482 items constrained to gsed2406 tau values"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "gray60"),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11)
  ) +
  coord_fixed()

ggsave("plots/rasch_fixed_vs_actual.png", plot1, width = 8, height = 7, dpi = 300)
cat("✓ Saved: plots/rasch_fixed_vs_actual.png\n")

# ============================================================================
# PLOT 2: Distribution comparison
# ============================================================================

plot2 <- ggplot(comparison_df, aes(x = tau_rasch, fill = category)) +
  geom_histogram(alpha = 0.6, bins = 30, position = "identity") +
  labs(
    title = "Distribution of Rasch Tau Estimates",
    subtitle = "Fixed items (constrained) vs Estimated items (from response data)",
    x = "Rasch Tau (D-score)",
    y = "Count",
    fill = "Item Type",
    caption = "Fixed items: anchored to gsed2406 | Estimated: learned from 28,465 persons"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "gray60"),
    legend.position = "top",
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 11)
  )

ggsave("plots/rasch_tau_distribution.png", plot2, width = 9, height = 6, dpi = 300)
cat("✓ Saved: plots/rasch_tau_distribution.png\n")

# ============================================================================
# PLOT 3: Scatter with color by category
# ============================================================================

plot3 <- ggplot(comparison_df, aes(x = seq_along(item), y = tau_rasch, 
                                    color = category, shape = category)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_manual(values = c(
    "Fixed (constrained to gsed2406)" = "darkblue",
    "Estimated (from response patterns)" = "darkorange"
  )) +
  scale_shape_manual(values = c(
    "Fixed (constrained to gsed2406)" = 19,
    "Estimated (from response patterns)" = 17
  )) +
  labs(
    title = "All Rasch Tau Estimates by Item Order",
    subtitle = "Blue circles = fixed to gsed2406 | Orange triangles = estimated from responses",
    x = "Item Index",
    y = "Rasch Tau (D-score)",
    color = "Item Type",
    shape = "Item Type",
    caption = "1,253 items total: 482 fixed, 771 estimated"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "gray60"),
    legend.position = "top",
    axis.text = element_text(size = 9),
    axis.title = element_text(size = 11),
    panel.grid.major.x = element_blank()
  )

ggsave("plots/rasch_tau_by_item.png", plot3, width = 12, height = 6, dpi = 300)
cat("✓ Saved: plots/rasch_tau_by_item.png\n")

# ============================================================================
# PLOT 4: Comparison metrics
# ============================================================================

# Calculate statistics
fixed_data <- comparison_df %>% filter(is_fixed)
estimated_data <- comparison_df %>% filter(!is_fixed)

stats_df <- data.frame(
  Category = c("Fixed Items\n(n=482)", "Estimated Items\n(n=771)"),
  Mean = c(mean(fixed_data$tau_rasch), mean(estimated_data$tau_rasch)),
  SD = c(sd(fixed_data$tau_rasch), sd(estimated_data$tau_rasch)),
  Min = c(min(fixed_data$tau_rasch), min(estimated_data$tau_rasch)),
  Max = c(max(fixed_data$tau_rasch), max(estimated_data$tau_rasch))
)

# Create bar plot of means with error bars
plot4 <- ggplot(stats_df, aes(x = Category, y = Mean, fill = Category)) +
  geom_col(alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SD, ymax = Mean + SD), 
                width = 0.2, size = 1, color = "darkgray") +
  geom_text(aes(label = sprintf("μ=%.1f\nσ=%.1f", Mean, SD)), 
            vjust = -0.5, size = 4, fontface = "bold") +
  scale_fill_manual(values = c("darkblue", "darkorange")) +
  labs(
    title = "Summary Statistics: Fixed vs Estimated Items",
    subtitle = "Mean tau with ±1 SD error bars",
    x = "",
    y = "Mean Tau (D-score)",
    fill = "Item Type",
    caption = "Fixed: τ anchored to gsed2406 | Estimated: τ learned from response patterns"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "gray60"),
    legend.position = "none",
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 11),
    panel.grid.major.x = element_blank()
  ) +
  ylim(0, max(stats_df$Mean + stats_df$SD) * 1.2)

ggsave("plots/rasch_tau_summary_stats.png", plot4, width = 8, height = 6, dpi = 300)
cat("✓ Saved: plots/rasch_tau_summary_stats.png\n")

# ============================================================================
# SUMMARY
# ============================================================================

cat("\n")
cat(strrep("=", 80), "\n")
cat("SUMMARY STATISTICS\n")
cat(strrep("=", 80), "\n\n")

print(stats_df)

cat("\n")
cat("Correlation (fixed items tau with Rasch):\n")
cor_fixed <- cor(fixed_data$tau_fixed, fixed_data$tau_rasch)
cat(sprintf("  r = %.4f (expected: 1.0000)\n\n", cor_fixed))

cat("✓ All plots created in plots/ directory\n")
cat("✓ Visualization complete!\n")
