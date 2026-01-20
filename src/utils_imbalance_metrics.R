# ============================================================================
# Rappi Analytics Challenge - Imbalanced Data Metrics Utilities
# ============================================================================
# Comprehensive evaluation functions for imbalanced classification problems
# Author: Victor
# Date: 2026-01-16
# ============================================================================

library(yardstick)
library(dplyr)
library(ggplot2)

# ============================================================================
# 1. Comprehensive Metrics Calculation
# ============================================================================

#' Calculate comprehensive metrics for imbalanced classification
#'
#' @param predictions Data frame with columns: truth, .pred_class, .pred_<positive_class>
#' @param positive_class The positive class label (default: "taken")
#' @param negative_class The negative class label (default: "not_taken")
#'
#' @return A tibble with comprehensive metrics
calculate_imbalanced_metrics <- function(predictions,
                                          positive_class = "taken",
                                          negative_class = "not_taken") {

  # Ensure factors have correct levels
  predictions <- predictions %>%
    mutate(
      truth = factor(truth, levels = c(negative_class, positive_class)),
      .pred_class = factor(.pred_class, levels = c(negative_class, positive_class))
    )

  # Get probability column name
  prob_col <- paste0(".pred_", positive_class)

  # Basic metrics
  accuracy_val <- accuracy(predictions, truth = truth, estimate = .pred_class)$.estimate
  precision_val <- precision(predictions, truth = truth, estimate = .pred_class)$.estimate
  recall_val <- recall(predictions, truth = truth, estimate = .pred_class)$.estimate
  f1_val <- f_meas(predictions, truth = truth, estimate = .pred_class)$.estimate
  specificity_val <- specificity(predictions, truth = truth, estimate = .pred_class)$.estimate

  # ROC-AUC
  roc_auc_val <- roc_auc(predictions, truth = truth, !!sym(prob_col))$.estimate

  # PR-AUC (Precision-Recall AUC)
  pr_auc_val <- pr_auc(predictions, truth = truth, !!sym(prob_col))$.estimate

  # Balanced accuracy (average of sensitivity and specificity)
  balanced_acc <- (recall_val + specificity_val) / 2

  # Matthews Correlation Coefficient (MCC)
  # Especially good for imbalanced data
  mcc_val <- mcc(predictions, truth = truth, estimate = .pred_class)$.estimate

  # Confusion matrix values
  cm <- conf_mat(predictions, truth = truth, estimate = .pred_class)
  cm_table <- cm$table

  tn <- cm_table[1, 1]
  fp <- cm_table[1, 2]
  fn <- cm_table[2, 1]
  tp <- cm_table[2, 2]

  # Positive Predictive Value (PPV) = Precision
  ppv <- tp / (tp + fp)

  # Negative Predictive Value (NPV)
  npv <- tn / (tn + fn)

  # False Positive Rate (FPR)
  fpr <- fp / (fp + tn)

  # False Negative Rate (FNR)
  fnr <- fn / (fn + tp)

  # True Negative Rate (TNR) = Specificity
  tnr <- tn / (tn + fp)

  # Diagnostic Odds Ratio (DOR)
  # Higher is better; measures effectiveness of test
  dor <- (tp * tn) / (fp * fn)

  # Youden's J statistic (sensitivity + specificity - 1)
  # Ranges from 0 to 1, measures performance of binary classifier
  youdens_j <- recall_val + specificity_val - 1

  # Compile results
  metrics_df <- tibble(
    metric = c(
      "accuracy", "balanced_accuracy", "precision", "recall", "specificity",
      "f1_score", "roc_auc", "pr_auc", "mcc", "ppv", "npv",
      "fpr", "fnr", "tnr", "dor", "youdens_j"
    ),
    value = c(
      accuracy_val, balanced_acc, precision_val, recall_val, specificity_val,
      f1_val, roc_auc_val, pr_auc_val, mcc_val, ppv, npv,
      fpr, fnr, tnr, dor, youdens_j
    ),
    interpretation = c(
      "Overall correctness (can be misleading with imbalance)",
      "Average of sensitivity and specificity (better for imbalance)",
      "Of predicted positives, how many are correct?",
      "Of actual positives, how many did we catch? (Sensitivity)",
      "Of actual negatives, how many did we correctly identify?",
      "Harmonic mean of precision and recall",
      "Threshold-independent performance (area under ROC curve)",
      "Area under Precision-Recall curve (good for imbalance)",
      "Correlation between predictions and truth (-1 to +1)",
      "Same as precision (positive predictive value)",
      "Of predicted negatives, how many are correct?",
      "False alarm rate (1 - specificity)",
      "Miss rate (1 - recall)",
      "True negative rate (same as specificity)",
      "Odds ratio of correct vs incorrect predictions",
      "Youden's index (0 to 1, summarizes ROC curve)"
    )
  )

  return(metrics_df)
}

# ============================================================================
# 2. Metrics Comparison Across Models
# ============================================================================

#' Compare multiple models using imbalanced-appropriate metrics
#'
#' @param predictions_list Named list of prediction data frames
#' @param positive_class The positive class label
#'
#' @return A tibble comparing models across metrics
compare_models_imbalanced <- function(predictions_list,
                                       positive_class = "taken") {

  model_metrics <- list()

  for (model_name in names(predictions_list)) {
    metrics <- calculate_imbalanced_metrics(
      predictions_list[[model_name]],
      positive_class = positive_class
    )

    metrics <- metrics %>%
      mutate(model = model_name) %>%
      select(model, metric, value, interpretation)

    model_metrics[[model_name]] <- metrics
  }

  # Combine all model metrics
  comparison <- bind_rows(model_metrics)

  return(comparison)
}

# ============================================================================
# 3. Optimal Threshold Selection for Imbalanced Data
# ============================================================================

#' Find optimal classification threshold using different criteria
#'
#' @param predictions Data frame with truth and probability predictions
#' @param positive_class The positive class label
#' @param criterion One of: "youden", "f1", "cost_sensitive"
#' @param cost_fp Cost of false positive (for cost_sensitive)
#' @param cost_fn Cost of false negative (for cost_sensitive)
#'
#' @return A list with optimal threshold and performance at that threshold
find_optimal_threshold <- function(predictions,
                                    positive_class = "taken",
                                    criterion = "youden",
                                    cost_fp = 1,
                                    cost_fn = 1) {

  prob_col <- paste0(".pred_", positive_class)

  # Test thresholds from 0.1 to 0.9
  thresholds <- seq(0.1, 0.9, by = 0.01)

  results <- lapply(thresholds, function(thresh) {

    # Create predictions at this threshold
    temp_preds <- predictions %>%
      mutate(
        .pred_class_temp = factor(
          ifelse(!!sym(prob_col) >= thresh, positive_class, "not_taken"),
          levels = c("not_taken", positive_class)
        )
      )

    # Calculate metrics
    prec <- precision(temp_preds, truth = truth, estimate = .pred_class_temp)$.estimate
    rec <- recall(temp_preds, truth = truth, estimate = .pred_class_temp)$.estimate
    spec <- specificity(temp_preds, truth = truth, estimate = .pred_class_temp)$.estimate
    f1 <- f_meas(temp_preds, truth = truth, estimate = .pred_class_temp)$.estimate

    # Youden's J
    youden <- rec + spec - 1

    # Get confusion matrix for cost calculation
    cm <- conf_mat(temp_preds, truth = truth, estimate = .pred_class_temp)
    cm_table <- cm$table
    fp <- cm_table[1, 2]
    fn <- cm_table[2, 1]

    # Cost-sensitive criterion
    cost <- cost_fp * fp + cost_fn * fn

    tibble(
      threshold = thresh,
      precision = prec,
      recall = rec,
      specificity = spec,
      f1_score = f1,
      youdens_j = youden,
      cost = cost
    )
  })

  results_df <- bind_rows(results)

  # Find optimal based on criterion
  if (criterion == "youden") {
    optimal <- results_df %>%
      arrange(desc(youdens_j)) %>%
      slice(1)
    metric_name <- "Youden's J"
  } else if (criterion == "f1") {
    optimal <- results_df %>%
      arrange(desc(f1_score)) %>%
      slice(1)
    metric_name <- "F1-Score"
  } else if (criterion == "cost_sensitive") {
    optimal <- results_df %>%
      arrange(cost) %>%
      slice(1)
    metric_name <- "Minimum Cost"
  } else {
    stop("Invalid criterion. Use 'youden', 'f1', or 'cost_sensitive'")
  }

  return(list(
    optimal_threshold = optimal$threshold,
    criterion = metric_name,
    performance = optimal,
    all_thresholds = results_df
  ))
}

# ============================================================================
# 4. Class Imbalance Report
# ============================================================================

#' Generate a comprehensive imbalance report
#'
#' @param predictions Data frame with predictions
#' @param positive_class The positive class label
#'
#' @return A list with imbalance statistics and recommendations
generate_imbalance_report <- function(predictions,
                                       positive_class = "taken") {

  # Calculate class distribution
  class_dist <- predictions %>%
    count(truth) %>%
    mutate(proportion = n / sum(n))

  pos_prop <- class_dist %>%
    filter(truth == positive_class) %>%
    pull(proportion)

  neg_prop <- 1 - pos_prop

  # Imbalance ratio
  imbalance_ratio <- max(pos_prop, neg_prop) / min(pos_prop, neg_prop)

  # Determine severity
  if (imbalance_ratio < 3) {
    severity <- "MILD"
    recommendation <- "Standard metrics likely sufficient"
  } else if (imbalance_ratio < 10) {
    severity <- "MODERATE"
    recommendation <- "Use stratified sampling + comprehensive metrics (done!)"
  } else {
    severity <- "SEVERE"
    recommendation <- "Consider SMOTE, class weights, or threshold optimization"
  }

  # Calculate baseline accuracy (if we always predicted majority class)
  baseline_accuracy <- max(pos_prop, neg_prop)

  # Get actual model performance
  accuracy_val <- accuracy(predictions, truth = truth, estimate = .pred_class)$.estimate

  # Lift over baseline
  lift <- (accuracy_val - baseline_accuracy) / baseline_accuracy

  report <- list(
    class_distribution = class_dist,
    positive_proportion = pos_prop,
    negative_proportion = neg_prop,
    imbalance_ratio = imbalance_ratio,
    severity = severity,
    recommendation = recommendation,
    baseline_accuracy = baseline_accuracy,
    model_accuracy = accuracy_val,
    lift_over_baseline = lift
  )

  return(report)
}

# ============================================================================
# 5. Visualization Functions for Imbalanced Metrics
# ============================================================================

#' Plot comprehensive metrics comparison
#'
#' @param metrics_df Output from calculate_imbalanced_metrics
#' @param title Plot title
#'
#' @return A ggplot object
plot_imbalanced_metrics <- function(metrics_df, title = "Comprehensive Metrics for Imbalanced Classification") {

  # Select key metrics for visualization
  key_metrics <- c("balanced_accuracy", "precision", "recall", "f1_score",
                   "roc_auc", "pr_auc", "mcc", "youdens_j")

  plot_data <- metrics_df %>%
    filter(metric %in% key_metrics) %>%
    mutate(
      metric = factor(metric, levels = key_metrics),
      metric_label = case_when(
        metric == "balanced_accuracy" ~ "Balanced\nAccuracy",
        metric == "precision" ~ "Precision",
        metric == "recall" ~ "Recall\n(Sensitivity)",
        metric == "f1_score" ~ "F1-Score",
        metric == "roc_auc" ~ "ROC-AUC",
        metric == "pr_auc" ~ "PR-AUC",
        metric == "mcc" ~ "MCC",
        metric == "youdens_j" ~ "Youden's J"
      )
    )

  p <- ggplot(plot_data, aes(x = metric_label, y = value)) +
    geom_col(fill = "#0072B2", width = 0.6) +
    geom_text(aes(label = round(value, 3)), vjust = -0.5, fontface = "bold") +
    scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.1))) +
    labs(
      title = title,
      subtitle = "Metrics appropriate for imbalanced classification",
      x = "Metric",
      y = "Value",
      caption = "All metrics range from 0 to 1 (higher is better)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      axis.text.x = element_text(angle = 0, hjust = 0.5, size = 9)
    )

  return(p)
}

#' Plot threshold optimization curve
#'
#' @param threshold_results Output from find_optimal_threshold
#' @param optimal_threshold The optimal threshold value
#'
#' @return A ggplot object
plot_threshold_optimization <- function(threshold_results, optimal_threshold) {

  plot_data <- threshold_results$all_thresholds %>%
    select(threshold, precision, recall, f1_score, youdens_j) %>%
    tidyr::pivot_longer(cols = -threshold, names_to = "metric", values_to = "value")

  p <- ggplot(plot_data, aes(x = threshold, y = value, color = metric)) +
    geom_line(size = 1) +
    geom_vline(xintercept = optimal_threshold, linetype = "dashed",
               color = "red", size = 1) +
    annotate("text", x = optimal_threshold + 0.05, y = 0.9,
             label = paste("Optimal:", round(optimal_threshold, 3)),
             color = "red", fontface = "bold") +
    scale_color_manual(
      values = c("precision" = "#0072B2", "recall" = "#D55E00",
                 "f1_score" = "#009E73", "youdens_j" = "#CC79A7"),
      labels = c("Precision", "Recall", "F1-Score", "Youden's J")
    ) +
    scale_x_continuous(breaks = seq(0, 1, 0.1)) +
    labs(
      title = "Classification Threshold Optimization",
      subtitle = sprintf("Optimal threshold: %.3f (%s)",
                         optimal_threshold, threshold_results$criterion),
      x = "Classification Threshold",
      y = "Metric Value",
      color = "Metric"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      legend.position = "bottom"
    )

  return(p)
}

# ============================================================================
# 6. Print-Friendly Imbalance Report
# ============================================================================

#' Print a formatted imbalance report to console
#'
#' @param report Output from generate_imbalance_report
print_imbalance_report <- function(report) {

  cat("\n")
  cat("══════════════════════════════════════════════════════════════════\n")
  cat("                   CLASS IMBALANCE REPORT\n")
  cat("══════════════════════════════════════════════════════════════════\n\n")

  cat("CLASS DISTRIBUTION:\n")
  cat("──────────────────────────────────────────────────────────────────\n")
  for (i in 1:nrow(report$class_distribution)) {
    cat(sprintf("  %-15s: %6d (%.1f%%)\n",
                report$class_distribution$truth[i],
                report$class_distribution$n[i],
                report$class_distribution$proportion[i] * 100))
  }
  cat("\n")

  cat("IMBALANCE ASSESSMENT:\n")
  cat("──────────────────────────────────────────────────────────────────\n")
  cat(sprintf("  Imbalance Ratio:      %.2f:1\n", report$imbalance_ratio))
  cat(sprintf("  Severity:             %s\n", report$severity))
  cat(sprintf("  Recommendation:       %s\n\n", report$recommendation))

  cat("MODEL PERFORMANCE:\n")
  cat("──────────────────────────────────────────────────────────────────\n")
  cat(sprintf("  Baseline (majority):  %.3f\n", report$baseline_accuracy))
  cat(sprintf("  Model accuracy:       %.3f\n", report$model_accuracy))
  cat(sprintf("  Lift over baseline:   %.1f%%\n\n", report$lift_over_baseline * 100))

  cat("INTERPRETATION:\n")
  cat("──────────────────────────────────────────────────────────────────\n")
  if (report$model_accuracy > report$baseline_accuracy) {
    cat("  ✓ Model performs better than always predicting majority class\n")
  } else {
    cat("  ✗ WARNING: Model not better than baseline!\n")
  }

  if (report$severity == "MODERATE" || report$severity == "SEVERE") {
    cat("  ⚠  Accuracy alone is misleading due to imbalance\n")
    cat("  → Use Precision, Recall, F1, ROC-AUC, PR-AUC instead\n")
  }

  cat("\n")
  cat("══════════════════════════════════════════════════════════════════\n\n")
}

# ============================================================================
# Export message
# ============================================================================

cat("✓ Imbalanced data metrics utilities loaded\n")
cat("  Functions available:\n")
cat("    • calculate_imbalanced_metrics()\n")
cat("    • compare_models_imbalanced()\n")
cat("    • find_optimal_threshold()\n")
cat("    • generate_imbalance_report()\n")
cat("    • plot_imbalanced_metrics()\n")
cat("    • plot_threshold_optimization()\n")
cat("    • print_imbalance_report()\n\n")
