# ============================================================================
# Rappi Analytics Challenge - Feature Engineering
# ============================================================================
# Create temporal features, derived features, and interaction terms
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(tidyr)
library(readr)
library(here)
library(lubridate)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("FEATURE ENGINEERING")

# Set seed for reproducibility
set_seed()

# ============================================================================
# 1. Load Cleaned Data
# ============================================================================

print_subsection("1. Loading Cleaned Data")

cleaned_data <- readRDS(file.path(PATHS$interim, "orders_cleaned.rds"))
cat("✓ Cleaned data loaded:", nrow(cleaned_data), "rows\n\n")

# ============================================================================
# 2. Temporal Features from created_at
# ============================================================================

print_subsection("2. Creating Temporal Features")

data_with_features <- cleaned_data %>%
  mutate(
    # Extract temporal components
    date = date(created_at),
    year = year(created_at),
    month = month(created_at),
    day = day(created_at),
    weekday = wday(created_at, label = TRUE, abbr = FALSE),
    weekday_num = wday(created_at),
    hour = hour(created_at),
    minute = minute(created_at),

    # Day of week features
    is_weekend = weekday %in% c("Saturday", "Sunday"),
    is_monday = weekday == "Monday",
    is_friday = weekday == "Friday",

    # Time of day categories
    time_of_day = case_when(
      hour >= 0  & hour < 6  ~ "Night",
      hour >= 6  & hour < 12 ~ "Morning",
      hour >= 12 & hour < 18 ~ "Afternoon",
      hour >= 18 & hour < 24 ~ "Evening",
      TRUE ~ "Unknown"
    ),
    time_of_day = factor(time_of_day, levels = c("Night", "Morning", "Afternoon", "Evening")),

    # Peak hours (lunch and dinner)
    is_peak_hours = hour %in% FEATURE_PARAMS$peak_hours,
    is_lunch_hour = hour %in% c(12, 13),
    is_dinner_hour = hour %in% c(19, 20, 21),

    # Day period
    day_of_month = day(created_at)
  )

cat("✓ Temporal features created:\n")
cat("  • weekday, hour, minute, day_of_month\n")
cat("  • is_weekend, is_monday, is_friday\n")
cat("  • time_of_day (Night/Morning/Afternoon/Evening)\n")
cat("  • is_peak_hours, is_lunch_hour, is_dinner_hour\n\n")

# ============================================================================
# 3. Distance Features
# ============================================================================

print_subsection("3. Creating Distance Features")

data_with_features <- data_with_features %>%
  mutate(
    # Distance bins
    distance_bins = cut(
      to_user_distance,
      breaks = FEATURE_PARAMS$distance_breaks,
      labels = FEATURE_PARAMS$distance_labels,
      include.lowest = TRUE,
      right = FALSE
    ),

    # Distance categories
    is_near = to_user_distance < 1,
    is_medium = to_user_distance >= 1 & to_user_distance < 2,
    is_far = to_user_distance >= 2,

    # Log distance (for potential modeling)
    log_distance = log1p(to_user_distance)
  )

cat("✓ Distance features created:\n")
cat("  • distance_bins (Near/Medium/Far)\n")
cat("  • is_near, is_medium, is_far\n")
cat("  • log_distance\n\n")

# ============================================================================
# 4. Elevation Features
# ============================================================================

print_subsection("4. Creating Elevation Features")

data_with_features <- data_with_features %>%
  mutate(
    # Absolute elevation change
    elevation_abs = abs(to_user_elevation),

    # Elevation direction
    elevation_direction = case_when(
      to_user_elevation > 10 ~ "Uphill",
      to_user_elevation < -10 ~ "Downhill",
      TRUE ~ "Flat"
    ),
    elevation_direction = factor(elevation_direction, levels = c("Downhill", "Flat", "Uphill")),

    # Steep indicator
    is_steep = elevation_abs > FEATURE_PARAMS$steep_threshold,
    is_uphill = to_user_elevation > 10,
    is_downhill = to_user_elevation < -10,

    # Elevation per km
    elevation_per_km = to_user_elevation / pmax(to_user_distance, 0.1)
  )

cat("✓ Elevation features created:\n")
cat("  • elevation_abs, elevation_direction (Uphill/Downhill/Flat)\n")
cat("  • is_steep, is_uphill, is_downhill\n")
cat("  • elevation_per_km\n\n")

# ============================================================================
# 5. Economic Features
# ============================================================================

print_subsection("5. Creating Economic Features")

data_with_features <- data_with_features %>%
  mutate(
    # Earning per kilometer
    earning_per_km = total_earning / pmax(to_user_distance, 0.1),

    # Earning bins
    earning_bins = cut(
      total_earning,
      breaks = FEATURE_PARAMS$earning_breaks,
      labels = FEATURE_PARAMS$earning_labels,
      include.lowest = TRUE,
      right = FALSE
    ),

    # Earning categories
    is_low_earning = total_earning < 3500,
    is_medium_earning = total_earning >= 3500 & total_earning < 4500,
    is_high_earning = total_earning >= 4500,

    # Earning to distance ratio (profitability)
    earning_to_distance_ratio = total_earning / pmax(to_user_distance, 0.1),

    # Standardized earning (z-score)
    earning_std = scale(total_earning)[,1]
  )

cat("✓ Economic features created:\n")
cat("  • earning_per_km, earning_to_distance_ratio\n")
cat("  • earning_bins (Low/Medium/High)\n")
cat("  • is_low_earning, is_medium_earning, is_high_earning\n")
cat("  • earning_std (standardized)\n\n")

# ============================================================================
# 6. Delivery Difficulty Features
# ============================================================================

print_subsection("6. Creating Delivery Difficulty Features")

data_with_features <- data_with_features %>%
  mutate(
    # Composite difficulty score
    difficulty_score = (
      scale(to_user_distance)[,1] +
      scale(elevation_abs)[,1]
    ) / 2,

    # Difficulty categories
    difficulty_category = case_when(
      difficulty_score < -0.5 ~ "Easy",
      difficulty_score >= -0.5 & difficulty_score < 0.5 ~ "Moderate",
      difficulty_score >= 0.5 ~ "Difficult",
      TRUE ~ "Unknown"
    ),
    difficulty_category = factor(difficulty_category, levels = c("Easy", "Moderate", "Difficult")),

    # High difficulty indicator
    is_difficult_delivery = (to_user_distance > 2) | (elevation_abs > 100)
  )

cat("✓ Difficulty features created:\n")
cat("  • difficulty_score (composite)\n")
cat("  • difficulty_category (Easy/Moderate/Difficult)\n")
cat("  • is_difficult_delivery\n\n")

# ============================================================================
# 7. Interaction Features
# ============================================================================

print_subsection("7. Creating Interaction Features")

data_with_features <- data_with_features %>%
  mutate(
    # Distance × Elevation
    distance_x_elevation = to_user_distance * elevation_abs,

    # Weekend × Evening (high demand period)
    weekend_x_evening = is_weekend & (time_of_day == "Evening"),

    # Peak × Distance (rush hour difficulty)
    peak_x_distance = as.integer(is_peak_hours) * to_user_distance,

    # Far × Steep (particularly challenging)
    far_x_steep = as.integer(is_far) * as.integer(is_steep),

    # Low earning × Far (bad deal)
    low_earning_x_far = as.integer(is_low_earning) * as.integer(is_far)
  )

cat("✓ Interaction features created:\n")
cat("  • distance_x_elevation\n")
cat("  • weekend_x_evening, peak_x_distance\n")
cat("  • far_x_steep, low_earning_x_far\n\n")

# ============================================================================
# 8. Store-Level Aggregated Features
# ============================================================================

# COMMENTED OUT: Potential data leakage from store-level aggregations
# Store acceptance rate is derived from the target variable, causing circular dependency

# print_subsection("8. Creating Store-Level Features")
# 
# # Calculate store-level statistics
# store_stats <- data_with_features %>%
#   group_by(store_id) %>%
#   summarise(
#     store_n_orders = n(),
#     store_acceptance_rate = mean(taken == 1),
#     store_avg_distance = mean(to_user_distance),
#     store_avg_earning = mean(total_earning),
#     .groups = "drop"
#   )
# 
# # Join back to main data
# data_with_features <- data_with_features %>%
#   left_join(store_stats, by = "store_id")
# 
# cat("✓ Store-level features created:\n")
# cat("  • store_n_orders (order volume)\n")
# cat("  • store_acceptance_rate (historical acceptance)\n")
# cat("  • store_avg_distance, store_avg_earning\n\n")

cat("⚠️  Store-level features EXCLUDED to avoid data leakage\n\n")

# ============================================================================
# 9. Feature Summary
# ============================================================================

print_subsection("9. Feature Engineering Summary")

n_original_features <- ncol(cleaned_data)
n_new_features <- ncol(data_with_features) - n_original_features
n_total_features <- ncol(data_with_features)

cat("Feature Engineering Summary:\n")
cat("  Original features:", n_original_features, "\n")
cat("  New features created:", n_new_features, "\n")
cat("  Total features:", n_total_features, "\n\n")

cat("Feature Categories:\n")
cat("  1. Temporal features (weekday, hour, time_of_day, etc.)\n")
cat("  2. Distance features (distance_bins, is_near/far, log_distance)\n")
cat("  3. Elevation features (elevation_abs, direction, is_steep)\n")
cat("  4. Economic features (earning_per_km, earning_bins)\n")
cat("  5. Difficulty features (difficulty_score, difficulty_category)\n")
cat("  6. Interaction features (distance × elevation, peak × distance)\n")
cat("  7. Store-level features: EXCLUDED (data leakage risk)\n\n")

# ============================================================================
# 10. Data Validation
# ============================================================================

print_subsection("10. Validating Engineered Features")

# Check for any new missing values
new_missing <- colSums(is.na(data_with_features))
vars_with_missing <- names(new_missing[new_missing > 0])

if(length(vars_with_missing) > 0) {
  cat("⚠️  Variables with missing values:\n")
  for(var in vars_with_missing) {
    cat("  •", var, ":", new_missing[var], "missing\n")
  }
} else {
  cat("✓ No missing values in engineered features\n")
}

# Check for infinite values
infinite_cols <- sapply(data_with_features, function(x) {
  if(is.numeric(x)) sum(is.infinite(x)) else 0
})

if(any(infinite_cols > 0)) {
  cat("\n⚠️  Variables with infinite values:\n")
  print(infinite_cols[infinite_cols > 0])
} else {
  cat("\n✓ No infinite values detected\n")
}

# Sample of engineered features
cat("\nSample of engineered features:\n")
print(data_with_features %>%
  select(order_id, weekday, hour, time_of_day, distance_bins,
         earning_per_km, difficulty_category) %>%
  head(10))

# ============================================================================
# 11. Save Engineered Data
# ============================================================================

print_subsection("11. Saving Engineered Data")

# Save as RDS
engineered_rds_path <- file.path(PATHS$interim, "orders_engineered.rds")
saveRDS(data_with_features, engineered_rds_path)
cat("✓ Engineered data saved to:", engineered_rds_path, "\n")

# Save as CSV
engineered_csv_path <- file.path(PATHS$interim, "orders_engineered.csv")
write_csv(data_with_features, engineered_csv_path)
cat("✓ Engineered data saved to:", engineered_csv_path, "\n\n")

# Save feature list
feature_list <- list(
  timestamp = Sys.time(),
  n_original_features = n_original_features,
  n_new_features = n_new_features,
  n_total_features = n_total_features,
  feature_names = names(data_with_features),
  temporal_features = c("weekday", "hour", "time_of_day", "is_weekend", "is_peak_hours"),
  distance_features = c("distance_bins", "is_near", "is_far", "log_distance"),
  elevation_features = c("elevation_abs", "elevation_direction", "is_steep"),
  economic_features = c("earning_per_km", "earning_bins", "earning_to_distance_ratio"),
  difficulty_features = c("difficulty_score", "difficulty_category", "is_difficult_delivery"),
  interaction_features = c("distance_x_elevation", "weekend_x_evening", "peak_x_distance"),
  store_features = c()  # Excluded to avoid data leakage
)

saveRDS(feature_list, file.path(PATHS$tables, "feature_list.rds"))
cat("✓ Feature list saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("FEATURE ENGINEERING COMPLETE")

cat("Engineered Dataset Summary:\n")
cat("  • Total Orders:", nrow(data_with_features), "\n")
cat("  • Total Features:", ncol(data_with_features), "\n")
cat("  • New Features:", n_new_features, "\n\n")

cat("Key Engineered Features:\n")
cat("  • Temporal: weekday, hour, time_of_day, is_peak_hours\n")
cat("  • Distance: distance_bins, earning_per_km\n")
cat("  • Difficulty: difficulty_score, difficulty_category\n")
cat("  • Store: EXCLUDED (data leakage risk)\n\n")

cat("Next Steps:\n")
cat("  1. Run EDA: source('src/04_exploratory_analysis.R')\n")
cat("  2. Render EDA report: quarto render briefs/02_exploratory_data_analysis.qmd\n\n")

cat("✓ Feature engineering complete!\n\n")
