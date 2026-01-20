# ============================================================================
# Rappi Analytics Challenge - Utility Helper Functions
# ============================================================================
# Reusable utility functions for data manipulation, plotting, and analysis
# Author: Victor
# Date: 2026-01-15
# ============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(here)
library(glue)
library(scales)

# Load configuration
source(here("src/config.R"))

# ============================================================================
# File I/O Functions
# ============================================================================

#' Save plot with consistent settings
#' @param plot ggplot object
#' @param filename filename for the plot
#' @param subfolder subfolder within output/figures (default: "")
#' @param width plot width in inches (default: 10)
#' @param height plot height in inches (default: 6)
#' @param dpi resolution (default: 300)
save_plot <- function(plot, filename, subfolder = "",
                      width = VIZ_PARAMS$fig_width,
                      height = VIZ_PARAMS$fig_height,
                      dpi = VIZ_PARAMS$fig_dpi) {

  if(subfolder != "") {
    path <- here("output", "figures", subfolder, filename)
  } else {
    path <- here("output", "figures", filename)
  }

  ggsave(
    filename = path,
    plot = plot,
    width = width,
    height = height,
    dpi = dpi
  )

  cat("✓ Plot saved:", path, "\n")
  invisible(path)
}

#' Save data to RDS
#' @param data data frame to save
#' @param filename filename without path
#' @param folder "interim" or "processed"
save_data <- function(data, filename, folder = "interim") {

  if(folder == "interim") {
    path <- file.path(PATHS$interim, filename)
  } else if(folder == "processed") {
    path <- file.path(PATHS$processed, filename)
  } else {
    stop("folder must be 'interim' or 'processed'")
  }

  saveRDS(data, path)
  cat("✓ Data saved:", path, "\n")
  invisible(path)
}

#' Load data from RDS
#' @param filename filename without path
#' @param folder "interim" or "processed"
load_data <- function(filename, folder = "interim") {

  if(folder == "interim") {
    path <- file.path(PATHS$interim, filename)
  } else if(folder == "processed") {
    path <- file.path(PATHS$processed, filename)
  } else {
    stop("folder must be 'interim' or 'processed'")
  }

  if(!file.exists(path)) {
    stop(glue("File not found: {path}"))
  }

  data <- readRDS(path)
  cat("✓ Data loaded:", path, "\n")
  return(data)
}

# ============================================================================
# Data Summary Functions
# ============================================================================

#' Calculate summary statistics for numeric variables
#' @param data data frame
#' @param vars vector of variable names (default: NULL for all numeric)
summary_stats <- function(data, vars = NULL) {

  if(is.null(vars)) {
    vars <- names(data)[sapply(data, is.numeric)]
  }

  data %>%
    select(all_of(vars)) %>%
    pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
    group_by(variable) %>%
    summarise(
      n = n(),
      n_missing = sum(is.na(value)),
      pct_missing = percent(n_missing / n, accuracy = 0.1),
      min = min(value, na.rm = TRUE),
      q25 = quantile(value, 0.25, na.rm = TRUE),
      median = median(value, na.rm = TRUE),
      q75 = quantile(value, 0.75, na.rm = TRUE),
      max = max(value, na.rm = TRUE),
      mean = mean(value, na.rm = TRUE),
      sd = sd(value, na.rm = TRUE),
      .groups = "drop"
    )
}

#' Calculate frequency table for categorical variables
#' @param data data frame
#' @param var variable name
freq_table <- function(data, var) {
  data %>%
    count(.data[[var]], name = "n") %>%
    mutate(
      pct = n / sum(n),
      pct_label = percent(pct, accuracy = 0.1)
    ) %>%
    arrange(desc(n))
}

#' Calculate acceptance rate by group
#' @param data data frame
#' @param group_var grouping variable name
acceptance_rate_by_group <- function(data, group_var) {
  data %>%
    group_by(.data[[group_var]]) %>%
    summarise(
      n_orders = n(),
      n_taken = sum(taken == 1),
      n_not_taken = sum(taken == 0),
      acceptance_rate = mean(taken == 1),
      .groups = "drop"
    ) %>%
    mutate(
      acceptance_rate_pct = percent(acceptance_rate, accuracy = 0.1)
    ) %>%
    arrange(desc(acceptance_rate))
}

# ============================================================================
# Plotting Theme Functions
# ============================================================================

#' Apply custom theme to ggplot
theme_rappi <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 3, hjust = 0),
      plot.subtitle = element_text(size = base_size + 1, color = "gray40", hjust = 0),
      plot.caption = element_text(size = base_size - 2, color = "gray50", hjust = 1),
      axis.title = element_text(size = base_size, face = "bold"),
      axis.text = element_text(size = base_size - 1),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray90"),
      strip.text = element_text(face = "bold", size = base_size)
    )
}

#' Get color palette
get_color_palette <- function(type = "primary") {
  if(type == "primary") {
    return(VIZ_PARAMS$colors)
  } else if(type == "taken") {
    return(VIZ_PARAMS$taken_colors)
  }
}

# ============================================================================
# Data Validation Functions
# ============================================================================

#' Check for missing values
#' @param data data frame
#' @param threshold threshold for warning (default: 0.05)
check_missing <- function(data, threshold = 0.05) {

  missing_summary <- data %>%
    summarise(across(everything(), ~sum(is.na(.)))) %>%
    pivot_longer(everything(), names_to = "variable", values_to = "n_missing") %>%
    mutate(
      pct_missing = n_missing / nrow(data),
      warning = pct_missing > threshold
    ) %>%
    arrange(desc(n_missing))

  n_vars_with_missing <- sum(missing_summary$n_missing > 0)

  if(n_vars_with_missing > 0) {
    cat("\n⚠️ ", n_vars_with_missing, " variable(s) have missing values:\n\n")
    print(missing_summary %>% filter(n_missing > 0))
  } else {
    cat("\n✓ No missing values detected!\n")
  }

  invisible(missing_summary)
}

#' Check for duplicates
#' @param data data frame
#' @param id_col ID column name
check_duplicates <- function(data, id_col = DATA_CONSTANTS$id_column) {

  n_duplicates <- data %>%
    count(.data[[id_col]]) %>%
    filter(n > 1) %>%
    nrow()

  if(n_duplicates > 0) {
    cat("\n⚠️ ", n_duplicates, " duplicate ", id_col, "(s) found!\n")
  } else {
    cat("\n✓ No duplicates detected in ", id_col, "\n")
  }

  invisible(n_duplicates)
}

#' Detect outliers using IQR method
#' @param data data frame
#' @param var variable name
#' @param multiplier IQR multiplier (default: 1.5)
detect_outliers <- function(data, var, multiplier = 1.5) {

  values <- data[[var]]
  q1 <- quantile(values, 0.25, na.rm = TRUE)
  q3 <- quantile(values, 0.75, na.rm = TRUE)
  iqr <- q3 - q1

  lower_bound <- q1 - multiplier * iqr
  upper_bound <- q3 + multiplier * iqr

  outliers <- values < lower_bound | values > upper_bound
  n_outliers <- sum(outliers, na.rm = TRUE)
  pct_outliers <- mean(outliers, na.rm = TRUE)

  result <- list(
    variable = var,
    n_outliers = n_outliers,
    pct_outliers = pct_outliers,
    lower_bound = lower_bound,
    upper_bound = upper_bound,
    outlier_indices = which(outliers)
  )

  cat(glue("\n{var}: {n_outliers} outliers ({percent(pct_outliers, accuracy = 0.1)})"))
  cat(glue("\n  Valid range: [{round(lower_bound, 2)}, {round(upper_bound, 2)}]\n"))

  invisible(result)
}

# ============================================================================
# Model Evaluation Functions
# ============================================================================

#' Format model metrics for display
#' @param metrics metrics data frame from yardstick
format_metrics <- function(metrics) {
  metrics %>%
    mutate(
      .estimate = round(.estimate, 4),
      .estimatelabel = sprintf("%.3f", .estimate)
    ) %>%
    select(.metric, .estimate, .estimator)
}

#' Create confusion matrix summary
#' @param predictions predictions data frame
#' @param truth_col truth column name
#' @param pred_col predicted class column name
confusion_matrix_summary <- function(predictions, truth_col = "taken", pred_col = ".pred_class") {

  cm <- table(
    Predicted = predictions[[pred_col]],
    Actual = predictions[[truth_col]]
  )

  cat("\nConfusion Matrix:\n")
  print(cm)

  # Calculate metrics
  tp <- cm[2, 2]
  tn <- cm[1, 1]
  fp <- cm[2, 1]
  fn <- cm[1, 2]

  accuracy <- (tp + tn) / sum(cm)
  precision <- tp / (tp + fp)
  recall <- tp / (tp + fn)
  f1 <- 2 * (precision * recall) / (precision + recall)

  cat("\nMetrics:\n")
  cat(glue("  Accuracy:  {percent(accuracy, accuracy = 0.1)}\n"))
  cat(glue("  Precision: {percent(precision, accuracy = 0.1)}\n"))
  cat(glue("  Recall:    {percent(recall, accuracy = 0.1)}\n"))
  cat(glue("  F1-Score:  {round(f1, 3)}\n\n"))

  invisible(list(cm = cm, accuracy = accuracy, precision = precision,
                 recall = recall, f1 = f1))
}

# ============================================================================
# Utility Functions
# ============================================================================

#' Set random seed for reproducibility
set_seed <- function(seed = MODEL_PARAMS$random_seed) {
  set.seed(seed)
  cat("✓ Random seed set to:", seed, "\n")
}

#' Print section header
print_section <- function(title) {
  cat("\n")
  cat(strrep("=", nchar(title) + 4), "\n")
  cat("", title, "\n")
  cat(strrep("=", nchar(title) + 4), "\n\n")
}

#' Print subsection header
print_subsection <- function(title) {
  cat("\n")
  cat(strrep("-", nchar(title) + 4), "\n")
  cat("", title, "\n")
  cat(strrep("-", nchar(title) + 4), "\n\n")
}

cat("\n✓ Utility functions loaded successfully!\n\n")
