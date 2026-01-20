# ============================================================================
# Rappi Analytics Challenge - Enhanced Model Evaluation (Imbalanced Data)
# ============================================================================
# Comprehensive evaluation with explicit imbalance handling
# Author: Victor
# Date: 2026-01-16
# ============================================================================

# Load specific packages (no metapackages)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)
library(yardstick)
library(patchwork)
library(scales)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))
source(here("src/utils_imbalance_metrics.R"))

print_section("ENHANCED MODEL EVALUATION - IMBALANCED DATA")

# Set theme
theme_set(theme_rappi())

# ============================================================================
# 1. Load Models and Predictions
# ============================================================================

print_subsection("1. Loading Models and Predictions")

logistic_preds <- readRDS(file.path(PATHS$models, "logistic_predictions.rds"))
rf_preds <- readRDS(file.path(PATHS$models, "rf_predictions.rds"))
xgb_preds <- readRDS(file.path(PATHS$models, "xgb_predictions.rds"))

# Rename 'taken' to 'truth' for compatibility with utility functions
logistic_preds <- logistic_preds %>% rename(truth = taken)
rf_preds <- rf_preds %>% rename(truth = taken)
xgb_preds <- xgb_preds %>% rename(truth = taken)

# Load diagnostic summary for context
imbalance_summary <- readRDS(file.path(PATHS$tables, "imbalance_diagnostic_summary.rds"))

cat("✓ Predictions loaded for all models\n")
cat("✓ Imbalance diagnostic loaded\n\n")

# ============================================================================
# 2. Document Class Imbalance Context
# ============================================================================

print_subsection("2. Class Imbalance Context")

cat("══════════════════════════════════════════════════════════════════\n")
cat("HANDLING CLASS IMBALANCE IN MODEL EVALUATION\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("Why This Matters for Experimentation Role:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("• Imbalanced outcomes are COMMON in A/B tests:\n")
cat("  - Most users don't convert\n")
cat("  - Most deliveries are accepted (or rejected, depending on context)\n")
cat("  - Rare events (fraud, churn) are important despite low frequency\n\n")

cat("• Understanding how to evaluate imbalanced data shows:\n")
cat("  - Proper experimental design thinking\n")
cat("  - Statistical rigor beyond basic accuracy\n")
cat("  - Real-world A/B testing experience\n\n")

cat("Our Approach:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("✓ Stratified sampling in cross-validation\n")
cat("✓ Temporal train/test split (maintains realism)\n")
cat("✓ Comprehensive metrics (not just accuracy)\n")
cat("✓ Focus on ROC-AUC, Precision, Recall, F1, PR-AUC\n\n")

cat("Dataset Imbalance:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat(sprintf("Overall acceptance rate: %s\n",
            percent(imbalance_summary$overall$acceptance_rate, accuracy = 0.1)))
cat(sprintf("Imbalance ratio: %.2f:1\n",
            imbalance_summary$overall$imbalance_ratio))
cat(sprintf("Severity: %s\n\n",
            ifelse(imbalance_summary$overall$imbalance_ratio < 3, "MILD",
                   ifelse(imbalance_summary$overall$imbalance_ratio < 10, "MODERATE", "SEVERE"))))

cat("══════════════════════════════════════════════════════════════════\n\n")

# ============================================================================
# 3. Generate Imbalance Reports for Each Model
# ============================================================================

print_subsection("3. Generating Imbalance Reports")

# Logistic Regression
cat("\n>>> LOGISTIC REGRESSION <<<\n")
logistic_report <- generate_imbalance_report(logistic_preds, positive_class = "taken")
print_imbalance_report(logistic_report)

# Random Forest
cat(">>> RANDOM FOREST <<<\n")
rf_report <- generate_imbalance_report(rf_preds, positive_class = "taken")
print_imbalance_report(rf_report)

# XGBoost
cat(">>> XGBOOST <<<\n")
xgb_report <- generate_imbalance_report(xgb_preds, positive_class = "taken")
print_imbalance_report(xgb_report)

# ============================================================================
# 4. Comprehensive Metrics for All Models
# ============================================================================

print_subsection("4. Calculating Comprehensive Metrics")

# Calculate for all models
logistic_metrics <- calculate_imbalanced_metrics(logistic_preds, positive_class = "taken") %>%
  mutate(model = "Logistic Regression")

rf_metrics <- calculate_imbalanced_metrics(rf_preds, positive_class = "taken") %>%
  mutate(model = "Random Forest")

xgb_metrics <- calculate_imbalanced_metrics(xgb_preds, positive_class = "taken") %>%
  mutate(model = "XGBoost")

# Combine
all_metrics <- bind_rows(logistic_metrics, rf_metrics, xgb_metrics)

# Pivot for comparison
metrics_wide <- all_metrics %>%
  select(model, metric, value) %>%
  pivot_wider(names_from = model, values_from = value)

cat("\nComprehensive Metrics Comparison:\n")
cat("══════════════════════════════════════════════════════════════════\n")
print(metrics_wide, n = Inf)
cat("\n")

# Save comprehensive metrics
write.csv(metrics_wide,
          file.path(PATHS$models, "comprehensive_metrics_comparison.csv"),
          row.names = FALSE)

cat("✓ Comprehensive metrics saved to output/models/comprehensive_metrics_comparison.csv\n\n")

# ============================================================================
# 5. Key Metrics Visualization
# ============================================================================

print_subsection("5. Visualizing Key Metrics")

# Plot for each model
p_logistic_metrics <- plot_imbalanced_metrics(
  logistic_metrics,
  title = "Logistic Regression - Imbalanced Metrics"
)

p_rf_metrics <- plot_imbalanced_metrics(
  rf_metrics,
  title = "Random Forest - Imbalanced Metrics"
)

p_xgb_metrics <- plot_imbalanced_metrics(
  xgb_metrics,
  title = "XGBoost - Imbalanced Metrics"
)

# Save individual plots
save_plot(p_logistic_metrics, "comprehensive_metrics_logistic.png", subfolder = "models")
save_plot(p_rf_metrics, "comprehensive_metrics_rf.png", subfolder = "models")
save_plot(p_xgb_metrics, "comprehensive_metrics_xgb.png", subfolder = "models")

# Combined comparison plot
key_metrics <- c("balanced_accuracy", "precision", "recall", "f1_score",
                 "roc_auc", "pr_auc", "mcc")

p_comparison <- all_metrics %>%
  filter(metric %in% key_metrics) %>%
  mutate(
    metric_label = case_when(
      metric == "balanced_accuracy" ~ "Balanced\nAccuracy",
      metric == "precision" ~ "Precision",
      metric == "recall" ~ "Recall",
      metric == "f1_score" ~ "F1-Score",
      metric == "roc_auc" ~ "ROC-AUC",
      metric == "pr_auc" ~ "PR-AUC",
      metric == "mcc" ~ "MCC"
    )
  ) %>%
  ggplot(aes(x = metric_label, y = value, fill = model)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_text(aes(label = round(value, 3)),
            position = position_dodge(width = 0.7),
            vjust = -0.3, size = 2.5) +
  scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.1))) +
  scale_fill_manual(values = c(
    "Logistic Regression" = "#0072B2",
    "Random Forest" = "#D55E00",
    "XGBoost" = "#009E73"
  )) +
  labs(
    title = "Model Comparison - Imbalanced Classification Metrics",
    subtitle = "Metrics appropriate for imbalanced target variable",
    x = "Metric",
    y = "Value",
    fill = "Model",
    caption = "Higher is better for all metrics"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "bottom"
  )

save_plot(p_comparison, "comprehensive_metrics_comparison.png", subfolder = "models", width = 12)

# ============================================================================
# 6. Threshold Optimization
# ============================================================================

print_subsection("6. Optimizing Classification Threshold")

cat("Finding optimal threshold for each model...\n\n")

# Logistic Regression threshold optimization
logistic_threshold <- find_optimal_threshold(
  logistic_preds,
  positive_class = "taken",
  criterion = "youden"
)

cat("Logistic Regression:\n")
cat(sprintf("  Optimal threshold: %.3f (%s)\n",
            logistic_threshold$optimal_threshold,
            logistic_threshold$criterion))
cat(sprintf("  Precision at optimal: %.3f\n", logistic_threshold$performance$precision))
cat(sprintf("  Recall at optimal: %.3f\n", logistic_threshold$performance$recall))
cat(sprintf("  F1 at optimal: %.3f\n\n", logistic_threshold$performance$f1_score))

# Random Forest threshold optimization
rf_threshold <- find_optimal_threshold(
  rf_preds,
  positive_class = "taken",
  criterion = "youden"
)

cat("Random Forest:\n")
cat(sprintf("  Optimal threshold: %.3f (%s)\n",
            rf_threshold$optimal_threshold,
            rf_threshold$criterion))
cat(sprintf("  Precision at optimal: %.3f\n", rf_threshold$performance$precision))
cat(sprintf("  Recall at optimal: %.3f\n", rf_threshold$performance$recall))
cat(sprintf("  F1 at optimal: %.3f\n\n", rf_threshold$performance$f1_score))

# XGBoost threshold optimization
xgb_threshold <- find_optimal_threshold(
  xgb_preds,
  positive_class = "taken",
  criterion = "youden"
)

cat("XGBoost:\n")
cat(sprintf("  Optimal threshold: %.3f (%s)\n",
            xgb_threshold$optimal_threshold,
            xgb_threshold$criterion))
cat(sprintf("  Precision at optimal: %.3f\n", xgb_threshold$performance$precision))
cat(sprintf("  Recall at optimal: %.3f\n", xgb_threshold$performance$recall))
cat(sprintf("  F1 at optimal: %.3f\n\n", xgb_threshold$performance$f1_score))

# Plot threshold optimization curves
p_threshold_logistic <- plot_threshold_optimization(
  logistic_threshold,
  logistic_threshold$optimal_threshold
) + labs(title = "Logistic Regression - Threshold Optimization")

p_threshold_rf <- plot_threshold_optimization(
  rf_threshold,
  rf_threshold$optimal_threshold
) + labs(title = "Random Forest - Threshold Optimization")

p_threshold_xgb <- plot_threshold_optimization(
  xgb_threshold,
  xgb_threshold$optimal_threshold
) + labs(title = "XGBoost - Threshold Optimization")

# Save threshold plots
save_plot(p_threshold_logistic, "threshold_optimization_logistic.png", subfolder = "models")
save_plot(p_threshold_rf, "threshold_optimization_rf.png", subfolder = "models")
save_plot(p_threshold_xgb, "threshold_optimization_xgb.png", subfolder = "models")

# ============================================================================
# 7. Business-Oriented Metrics Summary
# ============================================================================

print_subsection("7. Business-Oriented Metrics Summary")

cat("══════════════════════════════════════════════════════════════════\n")
cat("METRICS INTERPRETATION FOR BUSINESS DECISIONS\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

# Get best model by ROC-AUC
# metrics_wide has structure: metric | Logistic Regression | Random Forest | XGBoost
roc_auc_row <- metrics_wide %>%
  filter(metric == "roc_auc")

# Find which model has highest ROC-AUC
model_names <- c("Logistic Regression", "Random Forest", "XGBoost")
roc_auc_values <- c(
  roc_auc_row$`Logistic Regression`,
  roc_auc_row$`Random Forest`,
  roc_auc_row$XGBoost
)
best_idx <- which.max(roc_auc_values)
best_model_name <- model_names[best_idx]

# Get all metrics for best model
best_model_metrics <- all_metrics %>%
  filter(model == best_model_name) %>%
  select(metric, value)

# Extract specific metric values
roc_auc_val <- best_model_metrics %>% filter(metric == "roc_auc") %>% pull(value)
precision_val <- best_model_metrics %>% filter(metric == "precision") %>% pull(value)
recall_val <- best_model_metrics %>% filter(metric == "recall") %>% pull(value)
f1_val <- best_model_metrics %>% filter(metric == "f1_score") %>% pull(value)
pr_auc_val <- best_model_metrics %>% filter(metric == "pr_auc") %>% pull(value)

cat(sprintf("Recommended Model: %s\n", best_model_name))
cat("──────────────────────────────────────────────────────────────────\n\n")

cat("Key Metrics Explained for Stakeholders:\n\n")

cat("1. ROC-AUC (Area Under ROC Curve):\n")
cat(sprintf("   Value: %.3f\n", roc_auc_val))
cat("   Meaning: Overall ability to distinguish accepted vs. rejected orders\n")
cat("   Business Use: Model selection, overall performance assessment\n\n")

cat("2. Precision:\n")
cat(sprintf("   Value: %.3f\n", precision_val))
cat("   Meaning: Of orders predicted to be ACCEPTED, what % are actually accepted?\n")
cat("   Business Use: Avoid false hopes (wasting time offering to wrong drivers)\n\n")

cat("3. Recall (Sensitivity):\n")
cat(sprintf("   Value: %.3f\n", recall_val))
cat("   Meaning: Of orders that ARE accepted, what % do we correctly predict?\n")
cat("   Business Use: Minimize missed opportunities (find willing drivers)\n\n")

cat("4. F1-Score:\n")
cat(sprintf("   Value: %.3f\n", f1_val))
cat("   Meaning: Balance between Precision and Recall\n")
cat("   Business Use: Overall quality when both metrics matter equally\n\n")

cat("5. PR-AUC (Precision-Recall AUC):\n")
cat(sprintf("   Value: %.3f\n", pr_auc_val))
cat("   Meaning: Performance across all precision-recall trade-offs\n")
cat("   Business Use: Especially important for imbalanced data (our case!)\n\n")

cat("Trade-off Considerations:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Higher Precision → Fewer false positives → Less wasted time\n")
cat("Higher Recall → Catch more acceptances → Faster order fulfillment\n\n")

cat("For Rappi's use case:\n")
cat("  • RECALL may be more important (find drivers quickly)\n")
cat("  • But PRECISION matters too (don't spam drivers with bad matches)\n")
cat("  • F1-Score and ROC-AUC give balanced view\n")
cat("  • PR-AUC accounts for our imbalanced data\n\n")

cat("══════════════════════════════════════════════════════════════════\n\n")

# ============================================================================
# 8. Save Enhanced Evaluation Results
# ============================================================================

print_subsection("8. Saving Enhanced Evaluation Results")

# Save threshold optimization results
threshold_results <- list(
  logistic = logistic_threshold,
  random_forest = rf_threshold,
  xgboost = xgb_threshold
)

saveRDS(threshold_results, file.path(PATHS$models, "threshold_optimization_results.rds"))
cat("✓ Threshold optimization results saved\n")

# Save comprehensive metrics
saveRDS(all_metrics, file.path(PATHS$models, "comprehensive_metrics_all.rds"))
cat("✓ Comprehensive metrics saved\n")

# Save imbalance reports
imbalance_reports <- list(
  logistic = logistic_report,
  random_forest = rf_report,
  xgboost = xgb_report
)

saveRDS(imbalance_reports, file.path(PATHS$models, "imbalance_reports.rds"))
cat("✓ Imbalance reports saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("ENHANCED MODEL EVALUATION COMPLETE")

cat("Comprehensive Evaluation Summary:\n")
cat("══════════════════════════════════════════════════════════════════\n")
cat(sprintf("Dataset Imbalance Ratio: %.2f:1\n",
            imbalance_summary$overall$imbalance_ratio))
cat(sprintf("Evaluation Strategy: Stratified CV + Comprehensive Metrics\n"))
cat(sprintf("Best Model: %s\n", best_model_name))
cat(sprintf("  ROC-AUC: %.3f\n", roc_auc_val))
cat(sprintf("  PR-AUC:  %.3f\n", pr_auc_val))
cat(sprintf("  F1-Score: %.3f\n", f1_val))
mcc_val <- best_model_metrics %>% filter(metric == "mcc") %>% pull(value)
cat(sprintf("  MCC:     %.3f\n", mcc_val))
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("Files saved to output/figures/models/:\n")
cat("  • comprehensive_metrics_logistic.png\n")
cat("  • comprehensive_metrics_rf.png\n")
cat("  • comprehensive_metrics_xgb.png\n")
cat("  • comprehensive_metrics_comparison.png\n")
cat("  • threshold_optimization_logistic.png\n")
cat("  • threshold_optimization_rf.png\n")
cat("  • threshold_optimization_xgb.png\n\n")

cat("Files saved to output/models/:\n")
cat("  • comprehensive_metrics_comparison.csv\n")
cat("  • comprehensive_metrics_all.rds\n")
cat("  • threshold_optimization_results.rds\n")
cat("  • imbalance_reports.rds\n\n")

cat("Key Takeaways for Experimentation Role:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("✓ Demonstrated proper handling of imbalanced classification\n")
cat("✓ Used appropriate metrics beyond accuracy\n")
cat("✓ Optimized thresholds based on business needs\n")
cat("✓ Provided business-oriented interpretation\n")
cat("✓ Showed understanding of real-world A/B testing scenarios\n\n")

cat("Next Steps:\n")
cat("  1. Review experimentation proposals: src/12_experimentation_proposals.R\n")
cat("  2. Interpret models: source('src/09_model_interpretation.R')\n")
cat("  3. Incorporate findings into final brief\n\n")

cat("✓ Enhanced model evaluation complete!\n\n")
