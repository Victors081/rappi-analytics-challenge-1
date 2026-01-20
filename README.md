# Rappi Analytics Challenge - Part 1
## Order Acceptance Prediction & Business Recommendations

**Author:** Victor
**Challenge Deadline:** Monday, January 19, 2026 - 23:00 hrs

---

## Project Overview

This project analyzes Rappi courier order acceptance patterns using 125,550 orders from September 2017. The goal is to understand which factors determine whether couriers accept orders and provide actionable recommendations to improve operations.

### Challenge Sections

- **Section 2.1:** Exploratory Data Analysis → `briefs/02_exploratory_data_analysis.qmd`
- **Section 2.2:** Predictive Modeling → `briefs/03_predictive_modeling.qmd`
- **Section 2.3:** Business Recommendations → `briefs/04_business_recommendations.qmd`
- **Section 2.4:** Impact Analysis → `briefs/05_impact_analysis.qmd`

---

## Quick Start

### 1. Install Required Packages

```r
# Run package installation script
source("setup/install_packages.R")
```

This will install all required R packages (~60 packages) and create an renv snapshot.

###2. Run Data Processing Pipeline

```r
# Load configuration
source("src/config.R")

# Step 1: Data quality assessment
source("src/01_data_quality.R")

# Step 2: Data cleaning
source("src/02_data_cleaning.R")

# Step 3: Feature engineering
source("src/03_feature_engineering.R")
```

**Outputs:**
- `data/interim/orders_cleaned.rds` - Cleaned dataset
- `data/interim/orders_engineered.rds` - Dataset with engineered features
- `output/tables/data_quality_report.rds` - Quality metrics

### 3. Render Reports

**Important:** Since the `.qmd` files are in `briefs/` but need to access files from the project root, use the wrapper scripts:

```bash
# Using R script (recommended)
Rscript render_quarto_from_root.R briefs/03_predictive_modeling.qmd

# Or using shell script
./render_quarto.sh briefs/03_predictive_modeling.qmd
```

**Why?** The Quarto documents use `here()` to reference files in `data/`, `output/`, and `src/` directories. When rendering from `briefs/`, these paths don't resolve correctly. The wrapper scripts temporarily copy the `.qmd` file to the project root, render it there, then move the output to `output/reports/` and clean up.

**Alternative (if you want to render all):**
```bash
# Render all reports as a website (from briefs directory)
cd briefs
quarto render
```

---

## Project Structure

```
rappi-analytics-challenge-1/
├── README.md                   # This file
├── .Rprofile                   # R environment activation
├── renv.lock                   # Dependency lock file
│
├── data/
│   ├── raw/                    # Original data (Orders (2025 Case).csv)
│   ├── interim/                # Intermediate processed data
│   │   ├── orders_cleaned.rds
│   │   └── orders_engineered.rds
│   └── processed/              # Final model-ready data
│
├── src/                        # R scripts
│   ├── config.R                # ✓ Project configuration
│   ├── utils_helper_functions.R  # ✓ Utility functions
│   ├── 01_data_quality.R       # ✓ Data profiling
│   ├── 02_data_cleaning.R      # ✓ Data cleaning
│   ├── 03_feature_engineering.R # ✓ Feature creation
│   ├── 04_exploratory_analysis.R  # TODO: EDA computations
│   ├── 05_visualization_library.R # TODO: Plotting functions
│   ├── 06_model_prep.R         # TODO: Model preparation
│   ├── 07_model_training.R     # TODO: Train models
│   ├── 08_model_evaluation.R   # TODO: Evaluate models
│   ├── 09_model_interpretation.R # TODO: Feature importance
│   ├── 10_business_metrics.R   # TODO: Business KPIs
│   └── 11_recommendation_engine.R # TODO: Generate recommendations
│
├── briefs/                     # Quarto reports
│   ├── _quarto.yml             # ✓ Quarto configuration
│   ├── 00_executive_summary.qmd  # TODO: Executive summary
│   ├── 01_data_quality_report.qmd # TODO: Data quality report
│   ├── 02_exploratory_data_analysis.qmd # ✓ Section 2.1 (EDA)
│   ├── 03_predictive_modeling.qmd # TODO: Section 2.2 (Modeling)
│   ├── 04_business_recommendations.qmd # TODO: Section 2.3
│   └── 05_impact_analysis.qmd  # TODO: Section 2.4
│
├── output/                     # Analysis outputs
│   ├── figures/                # Plots and visualizations
│   │   ├── eda/
│   │   ├── models/
│   │   └── business/
│   ├── tables/                 # CSV tables
│   ├── models/                 # Saved model objects
│   └── reports/                # Rendered HTML/PDF reports
│
└── setup/
    └── install_packages.R      # ✓ Package installation script
```

---
