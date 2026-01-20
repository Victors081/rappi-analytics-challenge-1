# ============================================================================
# Rappi Analytics Challenge - Recommendation Engine
# ============================================================================
# Generate prioritized business recommendations
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(readr)
library(here)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("GENERATING RECOMMENDATIONS")

# ============================================================================
# 1. Load Analysis Results
# ============================================================================

business_metrics <- readRDS(file.path(PATHS$tables, "business_metrics.rds"))
feature_importance <- read_csv(file.path(PATHS$processed, "feature_importance.csv"), show_col_types = FALSE)

# ============================================================================
# 2. Generate Recommendations
# ============================================================================

recommendations <- tribble(
  ~priority, ~category, ~recommendation, ~rationale, ~expected_impact, ~timeframe,

  # High Priority (Quick Wins)
  1, "Operations", "Dynamic Pricing for Long-Distance Orders",
  "Increase earnings by 15-20% for orders >2km. Model shows distance is #1 predictor of rejection.",
  "Increase acceptance rate by 10-15% on long-distance orders. ROI: 1.5-2.0x",
  "0-3 months",

  2, "Operations", "Peak Hour Incentive Bonuses",
  "Provide fixed bonuses (500-1000 COP) during lunch (12-13h) and dinner (19-21h) peak periods.",
  "Reduce rejection rate on peak hours by 15%. ROI: 1.2-1.5x",
  "0-3 months",

  3, "Operations", "Elevation-Based Compensation",
  "Add elevation premium of 100 COP per 50m of uphill elevation change.",
  "Improve acceptance on challenging deliveries by 8-12%",
  "0-3 months",

  # Medium Priority
  4, "Supply", "Targeted Courier Recruitment",
  paste0("Recruit couriers in zones with low acceptance rates, especially for ", business_metrics$current_state$worst_weekday),
  "Increase courier availability in underserved areas by 20%",
  "3-6 months",

  5, "Operations", "Order Batching Algorithm",
  "Group nearby orders from same store or area to improve efficiency.",
  "Reduce effective distance per order by 15-25%",
  "3-6 months",

  6, "Data", "Real-Time Acceptance Prediction Model",
  "Deploy model in production to predict order acceptance probability in real-time.",
  "Enable proactive interventions on high-risk orders",
  "3-6 months",

  # Long-term
  7, "Strategy", "Store Partnership Review",
  "Renegotiate with stores showing consistently low acceptance rates.",
  "Improve overall acceptance rate by 5-8%",
  "6-12 months",

  8, "Growth", "Geographic Expansion Analysis",
  "Use insights to inform new market entry and courier density planning.",
  "Optimize resource allocation in new markets",
  "6-12 months"
)

# ============================================================================
# 3. Save Recommendations
# ============================================================================

write_csv(recommendations, file.path(PATHS$tables, "recommendations.csv"))

cat("\n✓ Generated", nrow(recommendations), "prioritized recommendations\n")
cat("✓ Recommendations saved to:", file.path(PATHS$tables, "recommendations.csv"), "\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("RECOMMENDATIONS GENERATED")

cat("Top 3 Recommendations (Quick Wins):\n\n")
top_3 <- recommendations %>% slice(1:3)
for(i in 1:3) {
  cat(i, ". ", top_3$recommendation[i], "\n", sep = "")
  cat("   Rationale: ", top_3$rationale[i], "\n", sep = "")
  cat("   Impact: ", top_3$expected_impact[i], "\n", sep = "")
  cat("   Timeframe: ", top_3$timeframe[i], "\n\n", sep = "")
}

cat("✓ Recommendation engine complete!\n\n")
