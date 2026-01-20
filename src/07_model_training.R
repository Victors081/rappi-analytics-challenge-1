# ============================================================================
# Rappi Analytics Challenge - Model Training
# ============================================================================
# Train multiple classification models using tidymodels framework
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(here)
library(parsnip)
library(workflows)
library(tune)
library(yardstick)
library(recipes)
#library(tictoc)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("MODEL TRAINING")

# Set seed for reproducibility
set_seed()

# ============================================================================
# 1. Load Prepared Data
# ============================================================================

print_subsection("1. Loading Prepared Data")

train_test_split <- readRDS(file.path(PATHS$interim, "train_test_split.rds"))
train_data <- train_test_split$train_data
test_data <- train_test_split$test_data

modeling_recipe <- readRDS(file.path(PATHS$processed, "modeling_recipe.rds"))
cv_folds <- readRDS(file.path(PATHS$processed, "cv_folds.rds"))

cat("✓ Training data:", nrow(train_data), "rows\n")
cat("✓ Test data:", nrow(test_data), "rows\n")
cat("✓ CV folds:", nrow(cv_folds), "\n\n")

# ============================================================================
# 2. Define Model Specifications
# ============================================================================

print_subsection("2. Defining Model Specifications")

# Logistic Regression
logistic_spec <- logistic_reg() %>%
  set_engine("glm") %>%
  set_mode("classification")

cat("✓ Logistic Regression model defined\n")

# Random Forest
rf_spec <- rand_forest(
  trees = 500,
  min_n = 20
) %>%
  set_engine("ranger", importance = "impurity") %>%
  set_mode("classification")

cat("✓ Random Forest model defined (500 trees)\n")

# XGBoost
xgb_spec <- boost_tree(
  trees = 500,
  tree_depth = 6,
  learn_rate = 0.1,
  min_n = 10
) %>%
  set_engine("xgboost", objective = "binary:logistic") %>%
  set_mode("classification")

cat("✓ XGBoost model defined\n\n")

# ============================================================================
# 3. Create Workflows
# ============================================================================

print_subsection("3. Creating Workflows")

# Logistic Regression workflow
logistic_wf <- workflow() %>%
  add_model(logistic_spec) %>%
  add_recipe(modeling_recipe)

cat("✓ Logistic Regression workflow created\n")

# Random Forest workflow
rf_wf <- workflow() %>%
  add_model(rf_spec) %>%
  add_recipe(modeling_recipe)

cat("✓ Random Forest workflow created\n")

# XGBoost workflow
xgb_wf <- workflow() %>%
  add_model(xgb_spec) %>%
  add_recipe(modeling_recipe)

cat("✓ XGBoost workflow created\n\n")

# ============================================================================
# 4. Train Models
# ============================================================================

print_section("TRAINING MODELS")

# Metrics to evaluate
model_metrics <- metric_set(roc_auc, accuracy, precision, recall, f_meas)

# ============================================================================
# 4.1 Train Logistic Regression
# ============================================================================

print_subsection("4.1 Training Logistic Regression")

start_time <- proc.time()["elapsed"]
logistic_fit <- logistic_wf %>%
  fit(data = train_data)
end_time <- proc.time()["elapsed"]
logistic_time <- list(tic = as.numeric(start_time), toc = as.numeric(end_time))

cat("✓ Logistic Regression trained in", round(logistic_time$toc - logistic_time$tic, 2), "seconds\n\n")
# ============================================================================
# 4.2 Train Random Forest
# ============================================================================

print_subsection("4.2 Training Random Forest")

start_time <- proc.time()["elapsed"]
rf_fit <- rf_wf %>%
  fit(data = train_data)
end_time <- proc.time()["elapsed"]
rf_time <- list(tic = as.numeric(start_time), toc = as.numeric(end_time))

cat("✓ Random Forest trained in", round(rf_time$toc - rf_time$tic, 2), "seconds\n\n")

# ============================================================================
# 4.3 Train XGBoost
# ============================================================================

print_subsection("4.3 Training XGBoost")

start_time <- proc.time()["elapsed"]
xgb_fit <- xgb_wf %>%
  fit(data = train_data)
end_time <- proc.time()["elapsed"]
xgb_time <- list(tic = as.numeric(start_time), toc = as.numeric(end_time))

cat("✓ XGBoost trained in", round(xgb_time$toc - xgb_time$tic, 2), "seconds\n\n")

# ============================================================================
# 5. Make Predictions on Test Set
# ============================================================================

print_subsection("5. Making Predictions on Test Set")

# Logistic Regression predictions
logistic_preds <- predict(logistic_fit, test_data, type = "prob") %>%
  bind_cols(predict(logistic_fit, test_data, type = "class")) %>%
  bind_cols(test_data %>% select(order_id, taken))

cat("✓ Logistic Regression predictions generated\n")

# Random Forest predictions
rf_preds <- predict(rf_fit, test_data, type = "prob") %>%
  bind_cols(predict(rf_fit, test_data, type = "class")) %>%
  bind_cols(test_data %>% select(order_id, taken))

cat("✓ Random Forest predictions generated\n")

# XGBoost predictions
xgb_preds <- predict(xgb_fit, test_data, type = "prob") %>%
  bind_cols(predict(xgb_fit, test_data, type = "class")) %>%
  bind_cols(test_data %>% select(order_id, taken))

cat("✓ XGBoost predictions generated\n\n")

# ============================================================================
# 6. Evaluate Models on Test Set
# ============================================================================

print_subsection("6. Evaluating Models on Test Set")

# Logistic Regression metrics
logistic_metrics <- logistic_preds %>%
  model_metrics(truth = taken, estimate = .pred_class, .pred_taken)

cat("Logistic Regression Performance:\n")
print(logistic_metrics, n = Inf)
cat("\n")

# Random Forest metrics
rf_metrics <- rf_preds %>%
  model_metrics(truth = taken, estimate = .pred_class, .pred_taken)

cat("Random Forest Performance:\n")
print(rf_metrics, n = Inf)
cat("\n")

# XGBoost metrics
xgb_metrics <- xgb_preds %>%
  model_metrics(truth = taken, estimate = .pred_class, .pred_taken)

cat("XGBoost Performance:\n")
print(xgb_metrics, n = Inf)
cat("\n")

# ============================================================================
# 7. Create Model Comparison Table
# ============================================================================

print_subsection("7. Creating Model Comparison Table")

model_comparison <- bind_rows(
  logistic_metrics %>% mutate(model = "Logistic Regression", train_time = round(logistic_time$toc - logistic_time$tic, 2)),
  rf_metrics %>% mutate(model = "Random Forest", train_time = round(rf_time$toc - rf_time$tic, 2)),
  xgb_metrics %>% mutate(model = "XGBoost", train_time = round(xgb_time$toc - xgb_time$tic, 2))
) %>%
  select(model, .metric, .estimate, train_time) %>%
  pivot_wider(names_from = .metric, values_from = .estimate) %>%
  select(model, roc_auc, accuracy, precision, recall, f_meas, train_time)

cat("\nModel Comparison Table:\n")
print(model_comparison, n = Inf)

# Identify best model
best_model_name <- model_comparison %>%
  arrange(desc(roc_auc)) %>%
  slice(1) %>%
  pull(model)

cat("\n✓ Best model by AUC-ROC:", best_model_name, "\n\n")

# ============================================================================
# 8. Save Models and Results
# ============================================================================

print_subsection("8. Saving Models and Results")

# Save fitted models
saveRDS(logistic_fit, file.path(PATHS$models, "logistic_regression.rds"))
cat("✓ Logistic Regression saved\n")

saveRDS(rf_fit, file.path(PATHS$models, "random_forest.rds"))
cat("✓ Random Forest saved\n")

saveRDS(xgb_fit, file.path(PATHS$models, "xgboost.rds"))
cat("✓ XGBoost saved\n")

# Save best model
if(best_model_name == "Logistic Regression") {
  best_fit <- logistic_fit
} else if(best_model_name == "Random Forest") {
  best_fit <- rf_fit
} else {
  best_fit <- xgb_fit
}

saveRDS(best_fit, file.path(PATHS$models, "final_model.rds"))
cat("✓ Best model (", best_model_name, ") saved as final_model.rds\n")

# Save predictions
saveRDS(logistic_preds, file.path(PATHS$models, "logistic_predictions.rds"))
saveRDS(rf_preds, file.path(PATHS$models, "rf_predictions.rds"))
saveRDS(xgb_preds, file.path(PATHS$models, "xgb_predictions.rds"))
cat("✓ Predictions saved\n")

# Save comparison table
write.csv(model_comparison, file.path(PATHS$models, "model_comparison.csv"), row.names = FALSE)
cat("✓ Model comparison table saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("MODEL TRAINING COMPLETE")

cat("Models Trained:\n")
cat("  1. Logistic Regression (", round(logistic_time$toc - logistic_time$tic, 1), "s)\n")
cat("  2. Random Forest (", round(rf_time$toc - rf_time$tic, 1), "s)\n")
cat("  3. XGBoost (", round(xgb_time$toc - xgb_time$tic, 1), "s)\n\n")

cat("Best Model:", best_model_name, "\n")
cat("  AUC-ROC:", round(model_comparison %>% filter(model == best_model_name) %>% pull(roc_auc), 4), "\n")
cat("  Accuracy:", round(model_comparison %>% filter(model == best_model_name) %>% pull(accuracy), 4), "\n")
cat("  F1-Score:", round(model_comparison %>% filter(model == best_model_name) %>% pull(f_meas), 4), "\n\n")

cat("Files saved to output/models/:\n")
cat("  • logistic_regression.rds\n")
cat("  • random_forest.rds\n")
cat("  • xgboost.rds\n")
cat("  • final_model.rds (best model)\n")
cat("  • model_comparison.csv\n\n")

cat("Next Steps:\n")
cat("  1. Evaluate models: source('src/08_model_evaluation.R')\n")
cat("  2. Interpret results: source('src/09_model_interpretation.R')\n\n")

cat("✓ Model training complete!\n\n")
