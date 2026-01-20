# ============================================================================
# Rappi Analytics Challenge - Data Quality Assessment
# ============================================================================
# Comprehensive data profiling and quality assessment
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(tidyr)
library(readr)
library(here)
library(skimr)
library(naniar)
library(visdat)
library(janitor)
library(tibble)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("DATA QUALITY ASSESSMENT")

# ============================================================================
# 1. Load Raw Data
# ============================================================================

print_subsection("1. Loading Raw Data")

raw_data <- read_csv(
  PATHS$raw_data,
  show_col_types = FALSE
) %>%
  # Convert ID columns to character (categorical)
  mutate(
    order_id = as.character(order_id),
    store_id = as.character(store_id)
  )

cat("✓ Data loaded successfully!\n")
cat("  Dimensions:", nrow(raw_data), "rows x", ncol(raw_data), "columns\n")
cat("  File size:", file.info(PATHS$raw_data)$size / 1024^2, "MB\n\n")

# ============================================================================
# 2. Initial Data Inspection
# ============================================================================

print_subsection("2. Initial Data Inspection")

cat("Column Names:\n")
print(names(raw_data))

cat("\nColumn Types:\n")
print(sapply(raw_data, class))

cat("\nFirst few rows:\n")
print(head(raw_data, 10))

# ============================================================================
# 3. Data Structure Validation
# ============================================================================

print_subsection("3. Data Structure Validation")

# Check expected columns exist
expected_cols <- c(
  "order_id",
  "store_id",
  "to_user_distance",
  "to_user_elevation",
  "total_earning",
  "created_at",
  "taken"
)

missing_cols <- setdiff(expected_cols, names(raw_data))
extra_cols <- setdiff(names(raw_data), expected_cols)

if(length(missing_cols) > 0) {
  cat("⚠️  Missing expected columns:", paste(missing_cols, collapse = ", "), "\n")
} else {
  cat("✓ All expected columns present\n")
}

if(length(extra_cols) > 0) {
  cat("ℹ️  Extra columns found:", paste(extra_cols, collapse = ", "), "\n")
}

# Validate data types
cat("\nValidating data types...\n")

type_checks <- tribble(
  ~column, ~expected_type, ~actual_type, ~valid,
  "order_id", "character", class(raw_data$order_id)[1], is.character(raw_data$order_id),
  "store_id", "character", class(raw_data$store_id)[1], is.character(raw_data$store_id),
  "to_user_distance", "numeric", class(raw_data$to_user_distance)[1], is.numeric(raw_data$to_user_distance),
  "to_user_elevation", "numeric", class(raw_data$to_user_elevation)[1], is.numeric(raw_data$to_user_elevation),
  "total_earning", "numeric", class(raw_data$total_earning)[1], is.numeric(raw_data$total_earning),
  "created_at", "POSIXct/character", class(raw_data$created_at)[1], TRUE,
  "taken", "numeric", class(raw_data$taken)[1], is.numeric(raw_data$taken)
)

print(type_checks)

# Parse created_at as datetime
raw_data <- raw_data %>%
  mutate(created_at = lubridate::ymd_hms(created_at))

cat("\n✓ created_at parsed as datetime\n")

# ============================================================================
# 4. Completeness Analysis
# ============================================================================

print_subsection("4. Completeness Analysis")

# Check for missing values
check_missing(raw_data, threshold = 0.05)

# Visualize missing patterns if any missing data exists
if(sum(is.na(raw_data)) > 0) {
  p_missing <- vis_miss(raw_data) +
    labs(title = "Missing Data Pattern") +
    theme_rappi()

  save_plot(p_missing, "missing_data_pattern.png", subfolder = "eda")
}

# ============================================================================
# 5. Data Quality Checks
# ============================================================================

print_subsection("5. Data Quality Checks")

# Check for duplicate order IDs
cat("\nChecking for duplicate order IDs...\n")
check_duplicates(raw_data, id_col = "order_id")

# Check for impossible/invalid values
cat("\nChecking for invalid values...\n\n")

# Distance should be positive
n_negative_distance <- sum(raw_data$to_user_distance < 0, na.rm = TRUE)
cat("  Negative distances:", n_negative_distance, "\n")

# Check distance range
cat("  Distance range:", min(raw_data$to_user_distance, na.rm = TRUE),
    "to", max(raw_data$to_user_distance, na.rm = TRUE), "km\n")

# Elevation can be negative (downhill)
cat("  Elevation range:", min(raw_data$to_user_elevation, na.rm = TRUE),
    "to", max(raw_data$to_user_elevation, na.rm = TRUE), "m\n")

# Earning should be positive
n_negative_earning <- sum(raw_data$total_earning < 0, na.rm = TRUE)
cat("  Non-positive earnings:", n_negative_earning, "\n")

# Check earning range
cat("  Earning range:", min(raw_data$total_earning, na.rm = TRUE),
    "to", max(raw_data$total_earning, na.rm = TRUE), "COP\n")

# Taken should be 0 or 1
unique_taken <- sort(unique(raw_data$taken))
cat("  Unique values in 'taken':", paste(unique_taken, collapse = ", "), "\n")

invalid_taken <- sum(!raw_data$taken %in% c(0, 1), na.rm = TRUE)
if(invalid_taken > 0) {
  cat("  ⚠️  Invalid 'taken' values:", invalid_taken, "\n")
} else {
  cat("  ✓ All 'taken' values are valid (0 or 1)\n")
}

# Check date range
date_range <- range(raw_data$created_at, na.rm = TRUE)
cat("  Date range:", as.character(date_range[1]), "to", as.character(date_range[2]), "\n")

# ============================================================================
# 6. Outlier Detection
# ============================================================================

print_subsection("6. Outlier Detection")

cat("Detecting outliers using IQR method (multiplier = 1.5)...\n")

outlier_distance <- detect_outliers(raw_data, "to_user_distance")
outlier_elevation <- detect_outliers(raw_data, "to_user_elevation")
outlier_earning <- detect_outliers(raw_data, "total_earning")

# ============================================================================
# 7. Target Variable Analysis
# ============================================================================

print_subsection("7. Target Variable Analysis")

target_summary <- raw_data %>%
  count(taken, name = "n") %>%
  mutate(
    percentage = n / sum(n),
    label = paste0(n, " (", percent(percentage, accuracy = 0.1), ")")
  )

cat("\nTarget Variable Distribution (taken):\n")
print(target_summary)

acceptance_rate <- mean(raw_data$taken == 1)
rejection_rate <- 1 - acceptance_rate

cat("\nOverall Statistics:\n")
cat("  Acceptance Rate:", percent(acceptance_rate, accuracy = 0.1), "\n")
cat("  Rejection Rate:", percent(rejection_rate, accuracy = 0.1), "\n")

# Check for class imbalance
imbalance_ratio <- min(table(raw_data$taken)) / max(table(raw_data$taken))
cat("  Imbalance Ratio:", round(imbalance_ratio, 3), "\n")

if(imbalance_ratio < 0.5) {
  cat("  ⚠️  Class imbalance detected! Consider stratification in modeling.\n")
} else {
  cat("  ✓ Classes are relatively balanced\n")
}

# ============================================================================
# 8. Summary Statistics
# ============================================================================

print_subsection("8. Summary Statistics")

cat("\nSummary statistics for numeric variables:\n\n")
numeric_summary <- summary_stats(raw_data)
print(numeric_summary, n = Inf)

# Use skimr for comprehensive summary
cat("\n\nComprehensive data summary (skimr):\n\n")
skim_summary <- skim(raw_data)
print(skim_summary)

# ============================================================================
# 9. Save Data Quality Report
# ============================================================================

print_subsection("9. Saving Data Quality Metrics")

# Create quality report data
quality_report <- list(
  assessment_date = Sys.time(),
  n_rows = nrow(raw_data),
  n_cols = ncol(raw_data),
  date_range = date_range,
  missing_summary = tibble(
    variable = names(raw_data),
    n_missing = colSums(is.na(raw_data)),
    pct_missing = colMeans(is.na(raw_data))
  ),
  duplicate_ids = sum(duplicated(raw_data$order_id)),
  target_distribution = target_summary,
  acceptance_rate = acceptance_rate,
  rejection_rate = rejection_rate,
  imbalance_ratio = imbalance_ratio,
  outliers = list(
    distance = outlier_distance,
    elevation = outlier_elevation,
    earning = outlier_earning
  ),
  numeric_summary = numeric_summary
)

# Save quality report
saveRDS(quality_report, file.path(PATHS$tables, "data_quality_report.rds"))
cat("✓ Quality report saved to:", file.path(PATHS$tables, "data_quality_report.rds"), "\n")

# Save numeric summary as CSV
write_csv(numeric_summary, file.path(PATHS$tables, "numeric_summary.csv"))
cat("✓ Numeric summary saved to:", file.path(PATHS$tables, "numeric_summary.csv"), "\n")

# ============================================================================
# 10. Data Quality Score
# ============================================================================

print_subsection("10. Overall Data Quality Score")

# Calculate quality score based on various criteria
completeness_score <- 1 - mean(is.na(raw_data))  # 0-1
uniqueness_score <- 1 - (sum(duplicated(raw_data$order_id)) / nrow(raw_data))  # 0-1
validity_score <- 1 - ((n_negative_distance + n_negative_earning + invalid_taken) / (3 * nrow(raw_data)))  # 0-1

overall_score <- mean(c(completeness_score, uniqueness_score, validity_score))

cat("\nData Quality Scores:\n")
cat("  Completeness:", percent(completeness_score, accuracy = 0.1), "\n")
cat("  Uniqueness:", percent(uniqueness_score, accuracy = 0.1), "\n")
cat("  Validity:", percent(validity_score, accuracy = 0.1), "\n")
cat("  Overall Score:", percent(overall_score, accuracy = 0.1), "\n\n")

if(overall_score >= 0.95) {
  cat("  ✓ EXCELLENT data quality!\n")
} else if(overall_score >= 0.85) {
  cat("  ✓ GOOD data quality\n")
} else if(overall_score >= 0.70) {
  cat("  ⚠️  FAIR data quality - some issues to address\n")
} else {
  cat("  ⚠️  POOR data quality - significant issues detected\n")
}

# ============================================================================
# Summary
# ============================================================================

print_section("DATA QUALITY ASSESSMENT COMPLETE")

cat("Key Findings:\n")
cat("  • Dataset:", nrow(raw_data), "orders from", as.character(date_range[1]),
    "to", as.character(date_range[2]), "\n")
cat("  • Overall acceptance rate:", percent(acceptance_rate, accuracy = 0.1), "\n")
cat("  • Data quality score:", percent(overall_score, accuracy = 0.1), "\n")
cat("  • Missing values:", sum(is.na(raw_data)), "\n")
cat("  • Duplicate IDs:", sum(duplicated(raw_data$order_id)), "\n\n")

cat("Next Steps:\n")
cat("  1. Review data quality report\n")
cat("  2. Run data cleaning script: source('src/02_data_cleaning.R')\n")
cat("  3. Render data quality report: quarto render briefs/01_data_quality_report.qmd\n\n")

cat("✓ Data quality assessment complete!\n\n")
