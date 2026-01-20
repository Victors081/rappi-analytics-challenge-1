# ============================================================================
# Rappi Analytics Challenge - Model Interpretation
# ============================================================================
# Feature importance and model interpretation
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(ggplot2)
library(here)
library(vip)
library(workflows)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("MODEL INTERPRETATION")

# Set theme
theme_set(theme_rappi())

# ============================================================================
# 1. Load Best Model
# ============================================================================

print_subsection("1. Loading Best Model")

final_model <- readRDS(file.path(PATHS$models, "final_model.rds"))
model_comparison <- read.csv(file.path(PATHS$models, "model_comparison.csv"))
best_model_name <- model_comparison %>% arrange(desc(roc_auc)) %>% slice(1) %>% pull(model)

cat("✓ Best model loaded:", best_model_name, "\n\n")

# ============================================================================
# 2. Feature Importance
# ============================================================================

print_subsection("2. Calculating Feature Importance")

# Extract feature importance
importance_plot <- final_model %>%
  extract_fit_parsnip() %>%
  vip(num_features = 20, aesthetics = list(fill = VIZ_PARAMS$colors["primary"])) +
  labs(
    title = paste("Top 20 Feature Importance -", best_model_name),
    x = "Feature",
    y = "Importance"
  ) +
  theme_rappi()

save_plot(importance_plot, "feature_importance.png", subfolder = "models")

# Get importance scores
importance_scores <- final_model %>%
  extract_fit_parsnip() %>%
  vi() %>%
  arrange(desc(Importance))

cat("\nTop 10 Most Important Features:\n")
print(head(importance_scores, 10), n = 10)

# Save importance scores
write.csv(importance_scores, file.path(PATHS$processed, "feature_importance.csv"), row.names = FALSE)

# ============================================================================
# Summary
# ============================================================================

print_section("MODEL INTERPRETATION COMPLETE")

cat("Key Predictors Identified:\n")
top_features <- head(importance_scores, 5)$Variable
for(i in 1:min(5, nrow(importance_scores))) {
  cat("  ", i, ". ", importance_scores$Variable[i], "\n", sep = "")
}

cat("\nFiles saved:\n")
cat("  • output/figures/models/feature_importance.png\n")
cat("  • data/processed/feature_importance.csv\n\n")

cat("✓ Model interpretation complete!\n\n")
