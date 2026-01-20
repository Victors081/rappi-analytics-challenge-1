# ============================================================================
# Rappi Analytics Challenge - Model Preparation
# ============================================================================
# Train/test split, preprocessing recipes, and cross-validation setup
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(tidyr)
library(here)
library(rsample)
library(recipes)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("MODEL PREPARATION")

# Set seed for reproducibility
set_seed()

# ============================================================================
# 1. Load Engineered Data
# ============================================================================

print_subsection("1. Loading Engineered Data")

data <- readRDS(file.path(PATHS$interim, "orders_engineered.rds"))
cat("✓ Data loaded:", nrow(data), "rows,", ncol(data), "columns\n\n")

# ============================================================================
# 2. Select Features for Modeling
# ============================================================================

print_subsection("2. Feature Selection")

# Define predictors
numeric_predictors <- c(
  "to_user_distance",
  "to_user_elevation",
  "total_earning",
  "earning_per_km",
  "elevation_abs",
  "difficulty_score",
  "hour",
  "weekday_num",
  "day_of_month"
)

categorical_predictors <- c(
  "time_of_day",
  "distance_bins",
  "earning_bins",
  "elevation_direction"
)

boolean_predictors <- c(
  "is_weekend",
  "is_peak_hours",
  "is_steep",
  "is_far"
)

# EXCLUDED: Store predictors removed to avoid data leakage
# store_predictors <- c(
#   "store_acceptance_rate",
#   "store_avg_distance",
#   "store_avg_earning"
# )

all_predictors <- c(numeric_predictors, categorical_predictors, boolean_predictors)

cat("Selected features for modeling:\n")
cat("  • Numeric predictors:", length(numeric_predictors), "\n")
cat("  • Categorical predictors:", length(categorical_predictors), "\n")
cat("  • Boolean predictors:", length(boolean_predictors), "\n")
cat("  • Store predictors: 0 (EXCLUDED - data leakage risk)\n")
cat("  • Total predictors:", length(all_predictors), "\n\n")

# Create modeling dataset
modeling_data <- data %>%
  select(
    order_id,
    taken,
    created_at,
    all_of(all_predictors)
  ) %>%
  mutate(
    taken = factor(taken, levels = c(0, 1), labels = c("not_taken", "taken"))
  )

cat("✓ Modeling dataset created\n")
cat("  Dimensions:", nrow(modeling_data), "rows x", ncol(modeling_data), "columns\n\n")

# ============================================================================
# 3. Train/Test Split (Temporal)
# ============================================================================

print_subsection("3. Train/Test Split")

# Use temporal split to simulate real-world deployment
# Train on first 70% of days, test on last 30%
date_threshold <- quantile(modeling_data$created_at, MODEL_PARAMS$train_split)

train_data <- modeling_data %>% filter(created_at <= date_threshold)
test_data <- modeling_data %>% filter(created_at > date_threshold)

cat("Temporal split strategy:\n")
cat("  Train period:", as.character(min(train_data$created_at)), "to", as.character(max(train_data$created_at)), "\n")
cat("  Test period:", as.character(min(test_data$created_at)), "to", as.character(max(test_data$created_at)), "\n\n")

cat("Split sizes:\n")
cat("  Train:", nrow(train_data), "rows (", round(nrow(train_data)/nrow(modeling_data)*100, 1), "%)\n")
cat("  Test:", nrow(test_data), "rows (", round(nrow(test_data)/nrow(modeling_data)*100, 1), "%)\n\n")

# Check class balance in splits
train_balance <- mean(train_data$taken == "taken")
test_balance <- mean(test_data$taken == "taken")

cat("Class balance:\n")
cat("  Train acceptance rate:", scales::percent(train_balance, accuracy = 0.1), "\n")
cat("  Test acceptance rate:", scales::percent(test_balance, accuracy = 0.1), "\n\n")

# ============================================================================
# 4. Create Preprocessing Recipe
# ============================================================================

print_subsection("4. Creating Preprocessing Recipe")

modeling_recipe <- recipe(taken ~ ., data = train_data) %>%
  # Remove ID and date columns
  update_role(order_id, created_at, new_role = "ID") %>%

  # Handle categorical variables
  step_mutate(across(c(is_weekend, is_peak_hours, is_steep, is_far), ~ factor(.x, levels = c(FALSE, TRUE)))) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE) %>%

  # Normalize numeric predictors
  step_normalize(all_numeric_predictors()) %>%

  # Remove zero variance predictors
  step_zv(all_predictors()) %>%

  # Remove highly correlated predictors (>0.9)
  step_corr(all_numeric_predictors(), threshold = 0.9)

cat("✓ Preprocessing recipe created:\n")
cat("  1. One-hot encoding for categorical variables\n")
cat("  2. Normalization for numeric variables\n")
cat("  3. Remove zero-variance features\n")
cat("  4. Remove highly correlated features (r > 0.9)\n\n")

# Prep and check recipe
recipe_prepped <- prep(modeling_recipe, training = train_data)
cat("✓ Recipe prepped on training data\n\n")

# Apply to training data to see final feature set
train_processed <- bake(recipe_prepped, new_data = train_data)
final_features <- names(train_processed)[!names(train_processed) %in% c("order_id", "created_at", "taken")]

cat("Final feature count after preprocessing:", length(final_features), "\n")
cat("Sample features:\n")
print(head(final_features, 15))
cat("...\n\n")

# ============================================================================
# 5. Cross-Validation Setup
# ============================================================================

print_subsection("5. Cross-Validation Setup")

# Create stratified CV folds
set_seed()
cv_folds <- vfold_cv(
  train_data,
  v = MODEL_PARAMS$cv_folds,
  strata = taken
)

cat("✓ Created", MODEL_PARAMS$cv_folds, "-fold cross-validation\n")
cat("  Stratified by target variable (taken)\n")
cat("  Each fold maintains class balance\n\n")

# ============================================================================
# 6. Save Prepared Data and Objects
# ============================================================================

print_subsection("6. Saving Prepared Data")

# Save train/test split
train_test_split <- list(
  train_data = train_data,
  test_data = test_data,
  date_threshold = date_threshold,
  train_balance = train_balance,
  test_balance = test_balance
)

saveRDS(train_test_split, file.path(PATHS$interim, "train_test_split.rds"))
cat("✓ Train/test split saved\n")

# Save preprocessing recipe
saveRDS(modeling_recipe, file.path(PATHS$processed, "modeling_recipe.rds"))
saveRDS(recipe_prepped, file.path(PATHS$processed, "modeling_recipe_prepped.rds"))
cat("✓ Preprocessing recipe saved\n")

# Save CV folds
saveRDS(cv_folds, file.path(PATHS$processed, "cv_folds.rds"))
cat("✓ Cross-validation folds saved\n")

# Save feature list
feature_info <- list(
  all_predictors = all_predictors,
  numeric_predictors = numeric_predictors,
  categorical_predictors = categorical_predictors,
  boolean_predictors = boolean_predictors,
  store_predictors = c(),  # Excluded
  final_features = final_features,
  n_features = length(final_features)
)

saveRDS(feature_info, file.path(PATHS$tables, "feature_info.rds"))
cat("✓ Feature information saved\n\n")

# Save final model-ready data
saveRDS(train_processed, file.path(PATHS$processed, "train_processed.rds"))
test_processed <- bake(recipe_prepped, new_data = test_data)
saveRDS(test_processed, file.path(PATHS$processed, "test_processed.rds"))
cat("✓ Processed train/test data saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("MODEL PREPARATION COMPLETE")

cat("Preparation Summary:\n")
cat("  • Total samples:", nrow(modeling_data), "\n")
cat("  • Training samples:", nrow(train_data), "\n")
cat("  • Test samples:", nrow(test_data), "\n")
cat("  • Input features:", length(all_predictors), "\n")
cat("  • Final features:", length(final_features), "\n")
cat("  • CV folds:", MODEL_PARAMS$cv_folds, "\n\n")

cat("Files saved to:\n")
cat("  • data/interim/train_test_split.rds\n")
cat("  • data/processed/modeling_recipe.rds\n")
cat("  • data/processed/cv_folds.rds\n")
cat("  • data/processed/train_processed.rds\n")
cat("  • data/processed/test_processed.rds\n\n")

cat("Next Steps:\n")
cat("  1. Train models: source('src/07_model_training.R')\n")
cat("  2. Evaluate models: source('src/08_model_evaluation.R')\n\n")

cat("✓ Model preparation complete!\n\n")
