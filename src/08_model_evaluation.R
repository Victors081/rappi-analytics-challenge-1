# ============================================================================
# Rappi Analytics Challenge - Model Evaluation
# ============================================================================
# Detailed model evaluation with ROC curves, confusion matrices, etc.
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(ggplot2)
library(here)
library(yardstick)
library(patchwork)
library(recipes)
# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("MODEL EVALUATION")

# Set theme
theme_set(theme_rappi())

# ============================================================================
# 1. Load Models and Predictions
# ============================================================================

print_subsection("1. Loading Models and Predictions")

logistic_preds <- readRDS(file.path(PATHS$models, "logistic_predictions.rds"))
rf_preds <- readRDS(file.path(PATHS$models, "rf_predictions.rds"))
xgb_preds <- readRDS(file.path(PATHS$models, "xgb_predictions.rds"))

cat("✓ Predictions loaded for all models\n\n")

# ============================================================================
# 2. ROC Curves
# ============================================================================

print_subsection("2. Generating ROC Curves")

# Calculate ROC curves
logistic_roc <- logistic_preds %>% roc_curve(truth = taken, .pred_taken)
rf_roc <- rf_preds %>% roc_curve(truth = taken, .pred_taken)
xgb_roc <- xgb_preds %>% roc_curve(truth = taken, .pred_taken)

# Combined ROC plot
p_roc <- bind_rows(
  logistic_roc %>% mutate(model = "Logistic Regression"),
  rf_roc %>% mutate(model = "Random Forest"),
  xgb_roc %>% mutate(model = "XGBoost")
) %>%
  ggplot(aes(x = 1 - specificity, y = sensitivity, color = model)) +
  geom_line(size = 1.2) +
  geom_abline(linetype = "dashed", color = "gray50") +
  labs(
    title = "ROC Curves - Model Comparison",
    x = "False Positive Rate (1 - Specificity)",
    y = "True Positive Rate (Sensitivity)",
    color = "Model"
  ) +
  coord_equal()

save_plot(p_roc, "roc_curves_comparison.png", subfolder = "models")

# ============================================================================
# 3. Confusion Matrices
# ============================================================================

print_subsection("3. Creating Confusion Matrices")

# Function to create confusion matrix plot
plot_confusion_matrix <- function(predictions, model_name) {
  cm <- predictions %>%
    conf_mat(truth = taken, estimate = .pred_class)

  autoplot(cm, type = "heatmap") +
    labs(title = paste("Confusion Matrix:", model_name)) +
    theme_rappi()
}

p_cm_logistic <- plot_confusion_matrix(logistic_preds, "Logistic Regression")
p_cm_rf <- plot_confusion_matrix(rf_preds, "Random Forest")
p_cm_xgb <- plot_confusion_matrix(xgb_preds, "XGBoost")

# Save individual confusion matrices
save_plot(p_cm_logistic, "confusion_matrix_logistic.png", subfolder = "models")
save_plot(p_cm_rf, "confusion_matrix_rf.png", subfolder = "models")
save_plot(p_cm_xgb, "confusion_matrix_xgb.png", subfolder = "models")

# Combined plot
p_cm_combined <- (p_cm_logistic | p_cm_rf | p_cm_xgb) +
  plot_annotation(title = "Confusion Matrices - All Models")

save_plot(p_cm_combined, "confusion_matrices_all.png", subfolder = "models", width = 14, height = 5)

# ============================================================================
# 4. Precision-Recall Curves
# ============================================================================

print_subsection("4. Generating Precision-Recall Curves")

# Calculate PR curves
logistic_pr <- logistic_preds %>% pr_curve(truth = taken, .pred_taken)
rf_pr <- rf_preds %>% pr_curve(truth = taken, .pred_taken)
xgb_pr <- xgb_preds %>% pr_curve(truth = taken, .pred_taken)

# Combined PR plot
p_pr <- bind_rows(
  logistic_pr %>% mutate(model = "Logistic Regression"),
  rf_pr %>% mutate(model = "Random Forest"),
  xgb_pr %>% mutate(model = "XGBoost")
) %>%
  ggplot(aes(x = recall, y = precision, color = model)) +
  geom_line(size = 1.2) +
  labs(
    title = "Precision-Recall Curves",
    x = "Recall",
    y = "Precision",
    color = "Model"
  )

save_plot(p_pr, "precision_recall_curves.png", subfolder = "models")

# ============================================================================
# 5. Metrics Summary Dashboard
# ============================================================================

print_subsection("5. Creating Metrics Dashboard")

# Load comparison table
model_comparison <- read.csv(file.path(PATHS$models, "model_comparison.csv"))

# Create dashboard visualization
p_metrics <- model_comparison %>%
  select(model, roc_auc, accuracy, precision, recall, f_meas) %>%
  pivot_longer(cols = -model, names_to = "metric", values_to = "value") %>%
  ggplot(aes(x = metric, y = value, fill = model)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = round(value, 3)), position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Model Performance Metrics Comparison",
    x = "Metric",
    y = "Value",
    fill = "Model"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

save_plot(p_metrics, "metrics_comparison.png", subfolder = "models")

# ============================================================================
# Summary
# ============================================================================

print_section("MODEL EVALUATION COMPLETE")

cat("Evaluation visualizations saved to output/figures/models/:\n")
cat("  • roc_curves_comparison.png\n")
cat("  • precision_recall_curves.png\n")
cat("  • confusion_matrices_all.png\n")
cat("  • metrics_comparison.png\n\n")

cat("Next Steps:\n")
cat("  1. Interpret models: source('src/09_model_interpretation.R')\n")
cat("  2. Render modeling report: quarto render briefs/03_predictive_modeling.qmd\n\n")

cat("✓ Model evaluation complete!\n\n")
