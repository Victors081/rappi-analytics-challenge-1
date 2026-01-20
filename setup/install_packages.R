# ============================================================================
# Rappi Analytics Challenge - Package Installation Script
# ============================================================================
# This script installs all required R packages for the analytics challenge
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Set CRAN mirror
#options(repos = c(CRAN = "https://cran.rstudio.com"))

cat("==================================================\n")
cat("Rappi Analytics Challenge - Package Installation\n")
cat("==================================================\n\n")

# Function to install if not already installed
install_if_missing <- function(packages) {
  new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
  if(length(new_packages)) {
    cat("Installing", length(new_packages), "new packages...\n")
    install.packages(new_packages)
  } else {
    cat("All packages in this group already installed.\n")
  }
}

# Core packages (no meta-packages)
cat("\n1. Installing Core Packages...\n")
core_packages <- c(
  # Instead of tidyverse, install only what we need:
  "dplyr",        # Data manipulation
  "ggplot2",      # Visualization
  "tidyr",        # Data reshaping
  "readr",        # Reading CSV files
  "purrr",        # Functional programming
  "forcats",      # Factor handling
  "tibble",       # Modern data frames
  "stringr",      # String manipulation

  # Modeling (tidymodels components)
  "parsnip",      # Model specification
  "recipes",      # Feature engineering
  "rsample",      # Resampling
  "tune",         # Hyperparameter tuning
  "yardstick",    # Model metrics
  "workflows",    # Model workflows
  "workflowsets", # Compare workflows
  "dials",        # Parameter tuning

  # Utilities
  "here",         # Project-relative paths
  "renv",         # Dependency management
  "lubridate",    # Date/time manipulation
  "glue"          # String interpolation
)
install_if_missing(core_packages)

# Data quality packages
cat("\n2. Installing Data Quality Packages...\n")
data_quality_packages <- c(
  "janitor",      # Clean column names, tabulation
  "naniar",       # Missing data visualization
  "visdat",       # Data visualization overview
  "skimr"         # Quick data summary
)
install_if_missing(data_quality_packages)

# Visualization packages
cat("\n3. Installing Visualization Packages...\n")
viz_packages <- c(
  "patchwork",    # Combine multiple plots
  "scales",       # Scale functions for axes
  "ggridges",     # Ridge plots for distributions
  "corrplot",     # Correlation matrices
  "GGally",       # ggpairs for scatter matrix
  "gghighlight",  # Highlight specific data points
  "ggrepel",      # Better text labels
  "plotly",       # Interactive plots
  "DT"            # Interactive tables
)
install_if_missing(viz_packages)

# Statistical packages
cat("\n4. Installing Statistical Packages...\n")
stats_packages <- c(
  "broom",        # Tidy statistical output
  "psych",        # Descriptive statistics
  "car",          # ANOVA, regression diagnostics
  "DescTools"     # Descriptive statistics tools
)
install_if_missing(stats_packages)

# Modeling packages
cat("\n5. Installing Modeling Packages...\n")
modeling_packages <- c(
  "ranger",       # Fast random forest
  "xgboost",      # Gradient boosting
  "glmnet",       # Elastic net logistic regression
  "rpart",        # Decision trees
  "rpart.plot",   # Decision tree visualization
  "vip",          # Variable importance plots
  "DALEX",        # Model explainability
  "iml",          # Interpretable ML
  "pdp"           # Partial dependence plots
)
install_if_missing(modeling_packages)

# Reporting packages
cat("\n6. Installing Reporting Packages...\n")
reporting_packages <- c(
  "knitr",        # Knitting documents
  "kableExtra",   # Enhanced tables
  "gt",           # Grammar of tables
  "rmarkdown"     # R Markdown support
)
install_if_missing(reporting_packages)

# Utility packages
cat("\n7. Installing Utility Packages...\n")
utility_packages <- c(
  "fs"           # File system operations
  #"tictoc"        # Code timing
)
install_if_missing(utility_packages)

# Verify installation
cat("\n==================================================\n")
cat("Verifying Installation...\n")
cat("==================================================\n")

all_packages <- c(
  core_packages, data_quality_packages, viz_packages,
  stats_packages, modeling_packages, reporting_packages,
  utility_packages
)

installed <- all_packages %in% installed.packages()[,"Package"]
success_count <- sum(installed)
total_count <- length(all_packages)

if(all(installed)) {
  cat("\n✓ SUCCESS! All", total_count, "packages installed successfully!\n\n")
} else {
  cat("\n✗ WARNING: Some packages failed to install:\n")
  failed_packages <- all_packages[!installed]
  for(pkg in failed_packages) {
    cat("  -", pkg, "\n")
  }
  cat("\nInstalled:", success_count, "/", total_count, "packages\n\n")
}

# Create renv snapshot
cat("==================================================\n")
cat("Creating renv snapshot...\n")
cat("==================================================\n")

tryCatch({
  renv::snapshot(prompt = FALSE)
  cat("\n✓ renv snapshot created successfully!\n")
}, error = function(e) {
  cat("\n✗ Warning: Could not create renv snapshot\n")
  cat("Error:", e$message, "\n")
})

cat("\n==================================================\n")
cat("Setup Complete!\n")
cat("==================================================\n")
cat("\nNext steps:\n")
cat("1. Run: source('src/config.R')\n")
cat("2. Run: source('src/01_data_quality.R')\n")
cat("3. Continue with data processing pipeline\n\n")
