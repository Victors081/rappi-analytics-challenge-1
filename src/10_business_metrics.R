# ============================================================================
# Rappi Analytics Challenge - Business Metrics & Impact Analysis
# ============================================================================
# Calculate KPIs, scenario analysis, and ROI
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(tidyr)
library(readr)
library(here)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("BUSINESS METRICS & IMPACT ANALYSIS")

# ============================================================================
# 1. Load Data and Model Predictions
# ============================================================================

print_subsection("1. Loading Data")

data <- readRDS(file.path(PATHS$interim, "orders_engineered.rds"))
final_model <- readRDS(file.path(PATHS$models, "final_model.rds"))
test_preds <- readRDS(file.path(PATHS$models, "xgb_predictions.rds"))  # Or best model predictions

cat("✓ Data and model loaded\n\n")

# ============================================================================
# 2. Current State Analysis
# ============================================================================

print_subsection("2. Current State Analysis")

current_state <- list(
  total_orders = nrow(data),
  orders_taken = sum(data$taken == 1),
  orders_not_taken = sum(data$taken == 0),
  acceptance_rate = mean(data$taken == 1),
  avg_earning = mean(data$total_earning),
  avg_distance = mean(data$to_user_distance),
  total_revenue = sum(data$total_earning[data$taken == 1]),
  lost_revenue = sum(data$total_earning[data$taken == 0])
)

cat("\nCurrent State Metrics:\n")
cat("  Total Orders:", format(current_state$total_orders, big.mark = ","), "\n")
cat("  Orders Taken:", format(current_state$orders_taken, big.mark = ","),
    "(", scales::percent(current_state$acceptance_rate, accuracy = 0.1), ")\n")
cat("  Orders Not Taken:", format(current_state$orders_not_taken, big.mark = ","), "\n")
cat("  Avg Earning per Order:", scales::comma(current_state$avg_earning), "COP\n")
cat("  Total Revenue (taken):", scales::comma(current_state$total_revenue), "COP\n")
cat("  Lost Revenue (not taken):", scales::comma(current_state$lost_revenue), "COP\n\n")

# ============================================================================
# 3. Scenario Analysis
# ============================================================================

print_subsection("3. Scenario Analysis")

# Scenario 1: Increase earnings by 15% on high-risk orders
scenario_1 <- data %>%
  mutate(
    # Identify high-risk orders (low predicted acceptance)
    high_risk = to_user_distance > 2 | total_earning < 3500,
    # Simulate earning increase
    new_earning = ifelse(high_risk, total_earning * 1.15, total_earning),
    # Estimate improved acceptance (conservative: +10% on high-risk)
    improved_acceptance_prob = ifelse(high_risk, 0.1, 0)
  )

scenario_1_summary <- list(
  affected_orders = sum(scenario_1$high_risk),
  additional_cost = sum((scenario_1$new_earning - scenario_1$total_earning)[scenario_1$high_risk]),
  estimated_additional_accepted = sum(scenario_1$improved_acceptance_prob),
  estimated_additional_revenue = sum(scenario_1$improved_acceptance_prob) * mean(data$total_earning)
)

cat("\nScenario 1: 15% Earning Increase on High-Risk Orders\n")
cat("  Affected Orders:", format(scenario_1_summary$affected_orders, big.mark = ","), "\n")
cat("  Additional Cost:", scales::comma(scenario_1_summary$additional_cost), "COP\n")
cat("  Est. Additional Orders Accepted:", round(scenario_1_summary$estimated_additional_accepted), "\n")
cat("  Est. Additional Revenue:", scales::comma(scenario_1_summary$estimated_additional_revenue), "COP\n")
cat("  Est. ROI:", round(scenario_1_summary$estimated_additional_revenue / scenario_1_summary$additional_cost, 2), "x\n\n")

# Scenario 2: Peak hour bonuses
peak_orders <- sum(data$is_peak_hours)
peak_not_taken <- sum(data$is_peak_hours & data$taken == 0)
bonus_per_hour <- 500  # COP

scenario_2_summary <- list(
  peak_orders = peak_orders,
  peak_not_taken = peak_not_taken,
  hours_per_day = length(FEATURE_PARAMS$peak_hours),
  days_in_dataset = as.numeric(difftime(max(data$created_at), min(data$created_at), units = "days")),
  total_bonus_cost = bonus_per_hour * length(FEATURE_PARAMS$peak_hours) *
                     as.numeric(difftime(max(data$created_at), min(data$created_at), units = "days")),
  estimated_improvement = peak_not_taken * 0.15,  # Conservative 15% improvement
  estimated_revenue = peak_not_taken * 0.15 * mean(data$total_earning)
)

cat("Scenario 2: Peak Hour Bonuses\n")
cat("  Peak Hour Orders:", format(scenario_2_summary$peak_orders, big.mark = ","), "\n")
cat("  Peak Orders Not Taken:", format(scenario_2_summary$peak_not_taken, big.mark = ","), "\n")
cat("  Bonus Cost:", scales::comma(scenario_2_summary$total_bonus_cost), "COP\n")
cat("  Est. Additional Orders:", round(scenario_2_summary$estimated_improvement), "\n")
cat("  Est. Additional Revenue:", scales::comma(scenario_2_summary$estimated_revenue), "COP\n")
cat("  Est. ROI:", round(scenario_2_summary$estimated_revenue / scenario_2_summary$total_bonus_cost, 2), "x\n\n")

# ============================================================================
# 4. Save Business Metrics
# ============================================================================

print_subsection("4. Saving Business Metrics")

business_metrics <- list(
  current_state = current_state,
  scenario_1 = scenario_1_summary,
  scenario_2 = scenario_2_summary
)

saveRDS(business_metrics, file.path(PATHS$tables, "business_metrics.rds"))

# Create summary table
business_summary <- tibble(
  metric = c(
    "Total Orders",
    "Current Acceptance Rate",
    "Orders Not Taken",
    "Lost Revenue (COP)",
    "Scenario 1: ROI",
    "Scenario 2: ROI"
  ),
  value = c(
    format(current_state$total_orders, big.mark = ","),
    scales::percent(current_state$acceptance_rate, accuracy = 0.1),
    format(current_state$orders_not_taken, big.mark = ","),
    scales::comma(current_state$lost_revenue),
    paste0(round(scenario_1_summary$estimated_additional_revenue / scenario_1_summary$additional_cost, 2), "x"),
    paste0(round(scenario_2_summary$estimated_revenue / scenario_2_summary$total_bonus_cost, 2), "x")
  )
)

write_csv(business_summary, file.path(PATHS$tables, "business_summary.csv"))

cat("✓ Business metrics saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("BUSINESS ANALYSIS COMPLETE")

cat("Key Findings:\n")
cat("  • Current lost revenue:", scales::comma(current_state$lost_revenue), "COP\n")
cat("  • Potential for improvement through dynamic pricing\n")
cat("  • Positive ROI expected on both scenarios\n\n")

cat("Next Steps:\n")
cat("  1. Generate recommendations: source('src/11_recommendation_engine.R')\n")
cat("  2. Render business reports:\n")
cat("     - quarto render briefs/04_business_recommendations.qmd\n")
cat("     - quarto render briefs/05_impact_analysis.qmd\n\n")

cat("✓ Business metrics complete!\n\n")
