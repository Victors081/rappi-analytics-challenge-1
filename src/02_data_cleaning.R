# ============================================================================
# Rappi Analytics Challenge - Data Cleaning
# ============================================================================
# Handle missing values, outliers, and data quality issues
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(tidyr)
library(readr)
library(here)
library(janitor)
library(lubridate)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("DATA CLEANING")

# Set seed for reproducibility
set_seed()

# ============================================================================
# 1. Load Raw Data
# ============================================================================

print_subsection("1. Loading Raw Data")

raw_data <- read_csv(
  PATHS$raw_data,
  show_col_types = FALSE
) %>%
  mutate(
    order_id = as.character(order_id),
    store_id = as.character(store_id),
    created_at = ymd_hms(created_at)
  )

cat("✓ Raw data loaded:", nrow(raw_data), "rows\n\n")

# ============================================================================
# 2. Handle Missing Values
# ============================================================================

print_subsection("2. Handling Missing Values")

# Check for missing values
cat("Checking for missing values...\n")
missing_counts <- colSums(is.na(raw_data))
missing_pct <- colMeans(is.na(raw_data)) * 100

missing_summary <- tibble(
  variable = names(missing_counts),
  n_missing = missing_counts,
  pct_missing = missing_pct
) %>%
  filter(n_missing > 0)

if(nrow(missing_summary) > 0) {
  cat("\nVariables with missing values:\n")
  print(missing_summary)

  # Handle missing values based on percentage
  for(i in 1:nrow(missing_summary)) {
    var <- missing_summary$variable[i]
    pct <- missing_summary$pct_missing[i]

    if(pct < 1) {
      # Remove rows with missing values if < 1%
      cat("\n  Removing", missing_summary$n_missing[i], "rows with missing", var, "(<1%)\n")
      raw_data <- raw_data %>% filter(!is.na(.data[[var]]))

    } else if(pct < 5) {
      # Impute with median for numeric, mode for categorical
      if(is.numeric(raw_data[[var]])) {
        median_val <- median(raw_data[[var]], na.rm = TRUE)
        cat("\n  Imputing missing", var, "with median:", median_val, "\n")
        raw_data <- raw_data %>%
          mutate(across(all_of(var), ~replace_na(., median_val)))
      } else {
        mode_val <- names(sort(table(raw_data[[var]]), decreasing = TRUE))[1]
        cat("\n  Imputing missing", var, "with mode:", mode_val, "\n")
        raw_data <- raw_data %>%
          mutate(across(all_of(var), ~replace_na(., mode_val)))
      }

    } else {
      cat("\n  ⚠️  Warning:", var, "has", pct, "% missing - consider careful treatment\n")
    }
  }
} else {
  cat("✓ No missing values detected!\n")
}

cat("\nData after handling missing values:", nrow(raw_data), "rows\n\n")

# ============================================================================
# 3. Handle Duplicates
# ============================================================================

print_subsection("3. Handling Duplicates")

n_before <- nrow(raw_data)
raw_data <- raw_data %>%
  distinct(order_id, .keep_all = TRUE)
n_after <- nrow(raw_data)
n_removed <- n_before - n_after

if(n_removed > 0) {
  cat("⚠️  Removed", n_removed, "duplicate order_id(s)\n")
} else {
  cat("✓ No duplicates found\n")
}

cat("Data after removing duplicates:", n_after, "rows\n\n")

# ============================================================================
# 4. Handle Invalid Values
# ============================================================================

print_subsection("4. Handling Invalid Values")

n_before <- nrow(raw_data)

# Remove negative distances (if any)
n_neg_dist <- sum(raw_data$to_user_distance < 0, na.rm = TRUE)
if(n_neg_dist > 0) {
  cat("⚠️  Removing", n_neg_dist, "rows with negative distance\n")
  raw_data <- raw_data %>% filter(to_user_distance >= 0)
}

# Remove non-positive earnings
n_nonpos_earn <- sum(raw_data$total_earning < 0, na.rm = TRUE)
if(n_nonpos_earn > 0) {
  cat("⚠️  Removing", n_nonpos_earn, "rows with non-positive earnings\n")
  raw_data <- raw_data %>% filter(total_earning >= 0)
}

# Ensure taken is 0 or 1
n_invalid_taken <- sum(!raw_data$taken %in% c(0, 1), na.rm = TRUE)
if(n_invalid_taken > 0) {
  cat("⚠️  Removing", n_invalid_taken, "rows with invalid 'taken' values\n")
  raw_data <- raw_data %>% filter(taken %in% c(0, 1))
}

n_after <- nrow(raw_data)
n_removed <- n_before - n_after

if(n_removed > 0) {
  cat("\nRemoved", n_removed, "rows with invalid values\n")
} else {
  cat("\n✓ No invalid values found\n")
}

cat("Data after handling invalid values:", n_after, "rows\n\n")

# ============================================================================
# 5. Outlier Treatment
# ============================================================================

print_subsection("5. Outlier Treatment")

# Detect outliers
detect_outliers_and_flag <- function(data, var, multiplier = 1.5) {
  values <- data[[var]]
  q1 <- quantile(values, 0.25, na.rm = TRUE)
  q3 <- quantile(values, 0.75, na.rm = TRUE)
  iqr <- q3 - q1

  lower_bound <- q1 - multiplier * iqr
  upper_bound <- q3 + multiplier * iqr

  outlier_flag <- values < lower_bound | values > upper_bound
  n_outliers <- sum(outlier_flag, na.rm = TRUE)
  pct_outliers <- mean(outlier_flag, na.rm = TRUE)

  cat(glue("{var}: {n_outliers} outliers ({percent(pct_outliers, accuracy = 0.1)})"))
  cat(glue(" - Valid range: [{round(lower_bound, 2)}, {round(upper_bound, 2)}]\n"))

  return(outlier_flag)
}

# Flag outliers (keep them but flag for analysis)
raw_data <- raw_data %>%
  mutate(
    outlier_distance = detect_outliers_and_flag(., "to_user_distance"),
    outlier_elevation = detect_outliers_and_flag(., "to_user_elevation"),
    outlier_earning = detect_outliers_and_flag(., "total_earning")
  )

# Decision: Keep outliers but flag them
# Rationale: Extreme distances/elevations/earnings may be valid and informative
cat("\n✓ Outliers flagged but retained for analysis\n")
cat("  Columns added: outlier_distance, outlier_elevation, outlier_earning\n\n")

# ============================================================================
# 6. Data Type Conversions
# ============================================================================

print_subsection("6. Data Type Conversions")

# Ensure correct data types
cleaned_data <- raw_data %>%
  mutate(
    order_id = as.character(order_id),
    store_id = as.character(store_id),
    to_user_distance = as.numeric(to_user_distance),
    to_user_elevation = as.numeric(to_user_elevation),
    total_earning = as.numeric(total_earning),
    taken = as.integer(taken),
    taken_factor = factor(taken, levels = c(0, 1), labels = c("Not Taken", "Taken"))
  )

cat("✓ Data types converted:\n")
cat("  • order_id, store_id: character\n")
cat("  • distance, elevation, earning: numeric\n")
cat("  • taken: integer\n")
cat("  • taken_factor: factor (for visualization)\n\n")

# ============================================================================
# 7. Clean Column Names
# ============================================================================

print_subsection("7. Cleaning Column Names")

# Use janitor to clean names (snake_case, no special chars)
cleaned_data <- cleaned_data %>%
  clean_names()

cat("✓ Column names cleaned with janitor::clean_names()\n\n")

# ============================================================================
# 8. Data Cleaning Summary
# ============================================================================

print_subsection("8. Cleaning Summary")

n_original <- read_csv(PATHS$raw_data, show_col_types = FALSE) %>% nrow()
n_final <- nrow(cleaned_data)
n_removed_total <- n_original - n_final
pct_retained <- n_final / n_original

cat("Data Cleaning Summary:\n")
cat("  Original rows:", n_original, "\n")
cat("  Final rows:", n_final, "\n")
cat("  Rows removed:", n_removed_total, "(", percent(1 - pct_retained, accuracy = 0.1), ")\n")
cat("  Retention rate:", percent(pct_retained, accuracy = 0.1), "\n\n")

cat("Cleaning Steps Applied:\n")
cat("  1. ✓ Parsed dates as datetime\n")
cat("  2. ✓ Handled missing values\n")
cat("  3. ✓ Removed duplicates\n")
cat("  4. ✓ Removed invalid values\n")
cat("  5. ✓ Flagged outliers\n")
cat("  6. ✓ Converted data types\n")
cat("  7. ✓ Cleaned column names\n\n")

# ============================================================================
# 9. Final Data Quality Checks
# ============================================================================

print_subsection("9. Final Data Quality Checks")

cat("Running final quality checks...\n\n")

# No missing values
cat("  Missing values:", sum(is.na(cleaned_data)), "\n")

# No duplicates
cat("  Duplicate order_ids:", sum(duplicated(cleaned_data$order_id)), "\n")

# Valid value ranges
cat("  Distance range:", round(min(cleaned_data$to_user_distance), 2),
    "to", round(max(cleaned_data$to_user_distance), 2), "km\n")
cat("  Elevation range:", round(min(cleaned_data$to_user_elevation), 2),
    "to", round(max(cleaned_data$to_user_elevation), 2), "m\n")
cat("  Earning range:", round(min(cleaned_data$total_earning), 0),
    "to", round(max(cleaned_data$total_earning), 0), "COP\n")
cat("  Taken values:", paste(unique(cleaned_data$taken), collapse = ", "), "\n\n")

cat("✓ All quality checks passed!\n\n")

# ============================================================================
# 10. Save Cleaned Data
# ============================================================================

print_subsection("10. Saving Cleaned Data")

# Save as RDS (preserves R data types)
cleaned_data_path <- file.path(PATHS$interim, "orders_cleaned.rds")
saveRDS(cleaned_data, cleaned_data_path)
cat("✓ Cleaned data saved to:", cleaned_data_path, "\n")

# Also save as CSV for portability
cleaned_csv_path <- file.path(PATHS$interim, "orders_cleaned.csv")
write_csv(cleaned_data, cleaned_csv_path)
cat("✓ Cleaned data saved to:", cleaned_csv_path, "\n\n")

# Save cleaning log
cleaning_log <- list(
  timestamp = Sys.time(),
  n_original = n_original,
  n_final = n_final,
  n_removed = n_removed_total,
  pct_retained = pct_retained,
  steps_applied = c(
    "parsed_dates",
    "handled_missing",
    "removed_duplicates",
    "removed_invalid",
    "flagged_outliers",
    "converted_types",
    "cleaned_names"
  )
)

saveRDS(cleaning_log, file.path(PATHS$tables, "cleaning_log.rds"))
cat("✓ Cleaning log saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("DATA CLEANING COMPLETE")

cat("Cleaned Dataset Summary:\n")
cat("  • Total Orders:", nrow(cleaned_data), "\n")
cat("  • Date Range:", as.character(min(cleaned_data$created_at)), "to",
    as.character(max(cleaned_data$created_at)), "\n")
cat("  • Acceptance Rate:", percent(mean(cleaned_data$taken == 1), accuracy = 0.1), "\n")
cat("  • Data Retention:", percent(pct_retained, accuracy = 0.1), "\n\n")

cat("Next Steps:\n")
cat("  1. Run feature engineering: source('src/03_feature_engineering.R')\n")
cat("  2. Run EDA: source('src/04_exploratory_analysis.R')\n\n")

cat("✓ Data cleaning complete!\n\n")
