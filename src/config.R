# ============================================================================
# Rappi Analytics Challenge - Project Configuration
# ============================================================================
# Centralized configuration for paths, constants, and parameters
# Author: Victor
# Date: 2026-01-15
# ============================================================================

library(here)

# Project paths
PATHS <- list(
  # Data paths
  raw_data = here("data/raw/Orders (2025 Case).csv"),
  interim = here("data/interim"),
  processed = here("data/processed"),
  external = here("data/external"),

  # Output paths
  models = here("output/models"),
  figures = here("output/figures"),
  figures_eda = here("output/figures/eda"),
  figures_models = here("output/figures/models"),
  figures_business = here("output/figures/business"),
  tables = here("output/tables"),
  reports = here("output/reports"),

  # Documentation
  briefs = here("briefs")
)

# Create directories if they don't exist
create_directories <- function() {
  for(path in PATHS) {
    if(!dir.exists(path)) {
      dir.create(path, recursive = TRUE, showWarnings = FALSE)
      cat("Created directory:", path, "\n")
    }
  }
}

# Data constants
DATA_CONSTANTS <- list(
  # Column names
  target_variable = "taken",
  date_column = "created_at",
  id_column = "order_id",
  store_column = "store_id",

  # Feature lists
  numeric_features = c("to_user_distance", "to_user_elevation", "total_earning"),
  categorical_features = c("store_id"),

  # Target classes
  positive_class = 1,
  negative_class = 0
)

# Model parameters
MODEL_PARAMS <- list(
  # Reproducibility
  random_seed = 42,

  # Train/test split
  train_split = 0.7,
  test_split = 0.3,

  # Cross-validation
  cv_folds = 5,
  cv_repeats = 1,

  # Model evaluation
  metric_focus = "roc_auc",
  secondary_metrics = c("accuracy", "precision", "recall", "f_meas"),

  # Class imbalance
  stratify = TRUE,

  # Model types to train
  models_to_train = c("logistic", "random_forest", "xgboost", "elastic_net")
)

# Feature engineering parameters
FEATURE_PARAMS <- list(
  # Distance bins (km)
  distance_breaks = c(0, 1, 2, Inf),
  distance_labels = c("Near", "Medium", "Far"),

  # Earning bins (COP)
  earning_breaks = c(0, 3500, 4500, Inf),
  earning_labels = c("Low", "Medium", "High"),

  # Time of day bins
  time_of_day_breaks = c(0, 6, 12, 18, 24),
  time_of_day_labels = c("Night", "Morning", "Afternoon", "Evening"),

  # Peak hours
  peak_hours = c(12, 13, 19, 20, 21),

  # Elevation threshold for "steep" (meters)
  steep_threshold = 100
)

# Visualization parameters
VIZ_PARAMS <- list(
  # Color palette (colorblind-friendly)
  colors = c(
    primary = "#0072B2",
    secondary = "#D55E00",
    success = "#009E73",
    warning = "#F0E442",
    danger = "#CC79A7",
    neutral = "#999999"
  ),

  # Binary colors for taken variable
  taken_colors = c(
    "0" = "#D55E00",  # Not taken - Orange/Red
    "1" = "#009E73"   # Taken - Green
  ),

  # Default figure dimensions
  fig_width = 10,
  fig_height = 6,

  # DPI for saved figures
  fig_dpi = 300,

  # Theme
  base_theme = "theme_minimal"
)

# Business parameters
BUSINESS_PARAMS <- list(
  # Scenario analysis
  earning_increase_scenarios = c(0.10, 0.15, 0.20, 0.30),

  # High-risk probability threshold
  high_risk_threshold = 0.3,

  # Currency
  currency = "COP",

  # Time periods for analysis
  analysis_start_date = "2017-09-07",
  analysis_end_date = "2017-09-29"
)

# Reporting parameters
REPORT_PARAMS <- list(
  # Author information
  author = "Victor",
  organization = "Rappi Analytics Challenge",

  # Output formats
  output_formats = c("html", "pdf"),

  # Code folding in reports
  code_fold = TRUE,

  # Include code tools
  code_tools = TRUE,

  # Table of contents
  toc = TRUE,
  toc_depth = 3
)

# Helper function to print configuration summary
print_config <- function() {
  cat("\n==================================================\n")
  cat("Rappi Analytics Challenge - Configuration Loaded\n")
  cat("==================================================\n\n")

  cat("Data Source:", PATHS$raw_data, "\n")
  cat("Target Variable:", DATA_CONSTANTS$target_variable, "\n")
  cat("Random Seed:", MODEL_PARAMS$random_seed, "\n")
  cat("Train Split:", MODEL_PARAMS$train_split * 100, "%\n")
  cat("CV Folds:", MODEL_PARAMS$cv_folds, "\n")
  cat("Primary Metric:", MODEL_PARAMS$metric_focus, "\n")

  cat("\n==================================================\n\n")
}

# Initialize: Create directories and print config
create_directories()
print_config()

cat("✓ Configuration loaded successfully!\n")
cat("  Use PATHS, DATA_CONSTANTS, MODEL_PARAMS, etc. throughout project\n\n")
