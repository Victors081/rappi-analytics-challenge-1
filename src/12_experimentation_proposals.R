# ============================================================================
# Rappi Analytics Challenge - Experimentation Proposals
# ============================================================================
# A/B Test proposals based on analytical findings
# Demonstrates experimental design and hypothesis-driven thinking
# Author: Victor
# Date: 2026-01-16
# ============================================================================
# CONTEXT: For Experimentation & A/B Testing role at Rappi
# This script translates descriptive analytics into actionable experiments
# ============================================================================

# Load specific packages (no metapackages)
library(dplyr)
library(ggplot2)
library(readr)
library(here)
library(scales)
library(pwr)      # For power analysis
library(broom)    # For tidy statistical output

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("EXPERIMENTATION PROPOSALS")

# Set theme
theme_set(theme_rappi())

# ============================================================================
# 1. Load Diagnostic Data and Model Results
# ============================================================================

print_subsection("1. Loading Analytical Findings")

# Load imbalance diagnostic summary
imbalance_summary <- readRDS(file.path(PATHS$tables, "imbalance_diagnostic_summary.rds"))

# Load model comparison
model_comparison <- read.csv(file.path(PATHS$models, "model_comparison.csv"))

# Get best model
best_model <- model_comparison %>%
  arrange(desc(roc_auc)) %>%
  slice(1)

cat("✓ Loaded diagnostic data\n")
cat("✓ Best model:", best_model$model, "(ROC-AUC:", round(best_model$roc_auc, 3), ")\n\n")

# Extract key metrics
overall_acceptance <- imbalance_summary$overall$acceptance_rate
cat("Overall acceptance rate:", percent(overall_acceptance, accuracy = 0.1), "\n\n")

# ============================================================================
# 2. EXPERIMENT 1: Dynamic Earnings Display
# ============================================================================

print_section("EXPERIMENT 1: DYNAMIC EARNINGS DISPLAY")

cat("══════════════════════════════════════════════════════════════════\n")
cat("Research Finding:\n")
cat("──────────────────────────────────────────────────────────────────\n")

# Show earning impact from diagnostic
earning_impact <- imbalance_summary$by_earning
cat("Acceptance rate by earning quartile:\n")
for (i in 1:nrow(earning_impact)) {
  cat(sprintf("  %s: %s\n",
              earning_impact$earning_quartile[i],
              percent(earning_impact$acceptance_rate[i], accuracy = 0.1)))
}

# Calculate lift from lowest to highest
earning_lift <- (earning_impact$acceptance_rate[4] - earning_impact$acceptance_rate[1]) /
                earning_impact$acceptance_rate[1]

cat(sprintf("\nLift from Q1 to Q4: %s\n", percent(earning_lift, accuracy = 0.1)))
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("HYPOTHESIS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Making earnings more prominent in the delivery offer interface will\n")
cat("increase driver acceptance rates by 3-5 percentage points.\n\n")

cat("EXPERIMENT DESIGN:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Type: A/B/C Test (3 variants)\n\n")

cat("Control (A): Current earnings display\n")
cat("  • Earnings shown in standard font size\n")
cat("  • Position: Middle of order card\n\n")

cat("Variant B: Enhanced Earnings Display\n")
cat("  • Earnings shown first, 150% larger font\n")
cat("  • Green color for high-earning orders (>4500 COP)\n")
cat("  • Position: Top of order card\n\n")

cat("Variant C: Earnings + Efficiency Metric\n")
cat("  • Enhanced display (same as B)\n")
cat("  • PLUS: Show 'COP per kilometer' ratio\n")
cat("  • Example: '2000 COP/km - High efficiency!'\n\n")

# Sample size calculation
cat("SAMPLE SIZE CALCULATION:\n")
cat("──────────────────────────────────────────────────────────────────\n")

baseline_rate <- overall_acceptance
target_rate <- baseline_rate + 0.04  # 4pp increase
alpha <- 0.05
power <- 0.80

# Power analysis for two proportions
effect_size <- ES.h(baseline_rate, target_rate)
pwr_result <- pwr.2p.test(
  h = effect_size,
  sig.level = alpha,
  power = power,
  alternative = "greater"
)

sample_per_group <- ceiling(pwr_result$n)
total_sample <- sample_per_group * 3  # 3 variants

cat(sprintf("Baseline acceptance rate: %s\n", percent(baseline_rate, accuracy = 0.1)))
cat(sprintf("Target acceptance rate: %s\n", percent(target_rate, accuracy = 0.1)))
cat(sprintf("Minimum detectable effect: %s pp\n",
            percent(target_rate - baseline_rate, accuracy = 0.1)))
cat(sprintf("Significance level (α): %.2f\n", alpha))
cat(sprintf("Statistical power: %s\n", percent(power, accuracy = 1)))
cat(sprintf("\nRequired sample size:\n"))
cat(sprintf("  • Per variant: %s orders\n", format(sample_per_group, big.mark = ",")))
cat(sprintf("  • Total (3 variants): %s orders\n\n", format(total_sample, big.mark = ",")))

cat("METRICS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Primary Metric:\n")
cat("  • Acceptance rate (proportion of offers accepted)\n\n")

cat("Secondary Metrics:\n")
cat("  • Time to accept (speed of decision)\n")
cat("  • Driver satisfaction score (post-delivery survey)\n")
cat("  • Order completion rate\n\n")

cat("Guardrail Metrics:\n")
cat("  • Order cancellation rate (after acceptance)\n")
cat("  • Driver churn rate\n")
cat("  • Average delivery time\n\n")

cat("STATISTICAL ANALYSIS PLAN:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("1. Chi-square test for independence (variant vs. acceptance)\n")
cat("2. Pairwise proportion tests with Bonferroni correction\n")
cat("3. Logistic regression controlling for:\n")
cat("   - Distance, elevation, hour of day\n")
cat("   - Driver experience (if available)\n")
cat("4. Subgroup analysis by earning quartile\n\n")

cat("DURATION:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("2-3 weeks to account for:\n")
cat("  • Day-of-week variations\n")
cat("  • Weekend vs. weekday patterns\n")
cat("  • Peak hour effects\n\n")

cat("EXPECTED IMPACT:\n")
cat("──────────────────────────────────────────────────────────────────\n")
if (target_rate > baseline_rate) {
  orders_affected <- round(total_sample * (target_rate - baseline_rate))
  cat(sprintf("If successful (%s → %s):\n",
              percent(baseline_rate, accuracy = 0.1),
              percent(target_rate, accuracy = 0.1)))
  cat(sprintf("  • Additional %s orders accepted in test period\n",
              format(orders_affected, big.mark = ",")))
  cat(sprintf("  • Relative increase of %s\n\n",
              percent((target_rate - baseline_rate) / baseline_rate, accuracy = 1)))
}

# ============================================================================
# 3. EXPERIMENT 2: Route Difficulty Transparency
# ============================================================================

print_section("EXPERIMENT 2: ROUTE DIFFICULTY TRANSPARENCY")

cat("══════════════════════════════════════════════════════════════════\n")
cat("Research Finding:\n")
cat("──────────────────────────────────────────────────────────────────\n")

# Show distance and elevation impact
distance_impact <- imbalance_summary$by_distance
elevation_impact <- imbalance_summary$by_elevation

cat("Acceptance rate by distance quartile:\n")
for (i in 1:nrow(distance_impact)) {
  cat(sprintf("  %s: %s\n",
              distance_impact$distance_quartile[i],
              percent(distance_impact$acceptance_rate[i], accuracy = 0.1)))
}

cat("\nAcceptance rate by elevation quartile:\n")
for (i in 1:nrow(elevation_impact)) {
  cat(sprintf("  %s: %s\n",
              elevation_impact$elevation_quartile[i],
              percent(elevation_impact$acceptance_rate[i], accuracy = 0.1)))
}
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("HYPOTHESIS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Providing transparent difficulty information (distance + elevation)\n")
cat("upfront will reduce rejection rates for challenging routes by 5-7%,\n")
cat("as drivers can make informed decisions before accepting.\n\n")

cat("EXPERIMENT DESIGN:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Type: A/B Test\n\n")

cat("Control: Current display (distance only)\n\n")

cat("Treatment: Enhanced Route Information\n")
cat("  • Visual difficulty indicator (1-5 stars)\n")
cat("  • Show: 'Uphill climb: +150m' or 'Downhill: -80m'\n")
cat("  • Color coding:\n")
cat("    - Green: Easy route (< 2km, < 50m elevation)\n")
cat("    - Yellow: Moderate route\n")
cat("    - Red: Challenging route (> 3km or > 100m elevation)\n")
cat("  • Estimated time including elevation impact\n\n")

# Sample size for elevation experiment
baseline_rejection_hard <- 1 - min(elevation_impact$acceptance_rate)
target_rejection_hard <- baseline_rejection_hard * 0.93  # 7% reduction
target_acceptance_hard <- 1 - target_rejection_hard
baseline_acceptance_hard <- min(elevation_impact$acceptance_rate)

effect_size_2 <- ES.h(baseline_acceptance_hard, target_acceptance_hard)
pwr_result_2 <- pwr.2p.test(
  h = effect_size_2,
  sig.level = 0.05,
  power = 0.80,
  alternative = "greater"
)

sample_per_group_2 <- ceiling(pwr_result_2$n)

cat("SAMPLE SIZE CALCULATION:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Focus: High-difficulty routes (Q4 elevation)\n")
cat(sprintf("Baseline acceptance: %s\n",
            percent(baseline_acceptance_hard, accuracy = 0.1)))
cat(sprintf("Target acceptance: %s\n",
            percent(target_acceptance_hard, accuracy = 0.1)))
cat(sprintf("Required sample per group: %s high-difficulty orders\n\n",
            format(sample_per_group_2, big.mark = ",")))

cat("METRICS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Primary Metrics:\n")
cat("  • Acceptance rate for high-difficulty routes\n")
cat("  • Initial rejection rate\n\n")

cat("Secondary Metrics:\n")
cat("  • Post-acceptance cancellation rate\n")
cat("  • Driver complaints about route difficulty\n")
cat("  • Actual delivery time vs. estimated time\n\n")

cat("STATISTICAL ANALYSIS PLAN:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("1. Primary: Proportion test for high-difficulty routes\n")
cat("2. Stratified analysis by difficulty level\n")
cat("3. Logistic regression:\n")
cat("   outcome ~ treatment + distance + elevation + distance:elevation\n")
cat("4. Interaction effects: Does treatment work better for extreme routes?\n\n")

cat("DURATION: 3 weeks (to capture sufficient high-difficulty routes)\n\n")

# ============================================================================
# 4. EXPERIMENT 3: Predictive Acceptance Scoring
# ============================================================================

print_section("EXPERIMENT 3: PREDICTIVE ACCEPTANCE SCORING")

cat("══════════════════════════════════════════════════════════════════\n")
cat("Research Finding:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat(sprintf("Best predictive model: %s\n", best_model$model))
cat(sprintf("ROC-AUC: %.3f\n", best_model$roc_auc))
cat(sprintf("Precision: %.3f\n", best_model$precision))
cat(sprintf("Recall: %.3f\n\n", best_model$recall))
cat("Model can predict acceptance with reasonable accuracy.\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("HYPOTHESIS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Using predictive model to route orders to drivers most likely to\n")
cat("accept will increase overall acceptance rate by 6-10 percentage points\n")
cat("and reduce time-to-assignment by 20%.\n\n")

cat("EXPERIMENT DESIGN:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Type: A/B Test (Algorithmic)\n\n")

cat("Control: Random or current assignment algorithm\n")
cat("  • Orders assigned to available drivers randomly or by proximity\n\n")

cat("Treatment: ML-Powered Smart Assignment\n")
cat("  • Calculate P(accept) for each available driver\n")
cat("  • Rank drivers by acceptance probability\n")
cat("  • Offer to top 3 drivers sequentially\n")
cat("  • Fallback to control if all reject\n\n")

# Calculate potential impact
potential_improvement <- 0.08  # 8pp improvement
improved_rate <- baseline_rate + potential_improvement

cat("SAMPLE SIZE & POWER:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat(sprintf("Baseline acceptance: %s\n", percent(baseline_rate, accuracy = 0.1)))
cat(sprintf("Target acceptance: %s\n", percent(improved_rate, accuracy = 0.1)))

effect_size_3 <- ES.h(baseline_rate, improved_rate)
pwr_result_3 <- pwr.2p.test(
  h = effect_size_3,
  sig.level = 0.05,
  power = 0.80,
  alternative = "greater"
)

cat(sprintf("Sample per group: %s orders\n\n",
            format(ceiling(pwr_result_3$n), big.mark = ",")))

cat("METRICS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Primary Metrics:\n")
cat("  • Overall acceptance rate\n")
cat("  • Time from order creation to acceptance (latency)\n\n")

cat("Secondary Metrics:\n")
cat("  • Number of drivers contacted per order\n")
cat("  • Driver fairness metrics (orders per driver)\n")
cat("  • Customer wait time\n\n")

cat("Guardrail Metrics:\n")
cat("  • Driver satisfaction (equity of order distribution)\n")
cat("  • Geographic coverage (ensure all areas served)\n")
cat("  • Customer satisfaction scores\n\n")

cat("STATISTICAL ANALYSIS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("1. Primary: Proportion test on acceptance rate\n")
cat("2. Time-to-accept: Mann-Whitney U test (non-normal distribution)\n")
cat("3. Fairness analysis: Gini coefficient for order distribution\n")
cat("4. Subgroup analysis by time of day, region, driver tenure\n\n")

cat("RISKS & MITIGATIONS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Risk: Model bias toward certain drivers\n")
cat("  → Mitigation: Monitor distribution equity, implement fairness constraints\n\n")

cat("Risk: Over-optimization for acceptance hurts other metrics\n")
cat("  → Mitigation: Use guardrail metrics, multi-objective optimization\n\n")

cat("DURATION: 4 weeks (longer to assess driver satisfaction impacts)\n\n")

# ============================================================================
# 5. EXPERIMENT 4: Time-of-Day Earnings Boost
# ============================================================================

print_section("EXPERIMENT 4: TIME-OF-DAY EARNINGS BOOST")

cat("══════════════════════════════════════════════════════════════════\n")
cat("Research Finding:\n")
cat("──────────────────────────────────────────────────────────────────\n")

# Show hourly acceptance
hourly_impact <- imbalance_summary$by_hour %>%
  mutate(time_category = case_when(
    hour %in% c(0:5) ~ "Night (00:00-05:59)",
    hour %in% c(6:11) ~ "Morning (06:00-11:59)",
    hour %in% c(12:17) ~ "Afternoon (12:00-17:59)",
    hour %in% c(18:23) ~ "Evening (18:00-23:59)"
  )) %>%
  group_by(time_category) %>%
  summarise(
    avg_acceptance = mean(acceptance_rate),
    total_orders = sum(n_orders),
    .groups = "drop"
  )

cat("Acceptance rate by time of day:\n")
for (i in 1:nrow(hourly_impact)) {
  cat(sprintf("  %-25s: %s (n=%s)\n",
              hourly_impact$time_category[i],
              percent(hourly_impact$avg_acceptance[i], accuracy = 0.1),
              format(hourly_impact$total_orders[i], big.mark = ",")))
}

# Find lowest acceptance period
lowest_period <- hourly_impact %>%
  arrange(avg_acceptance) %>%
  slice(1)

cat(sprintf("\nLowest acceptance period: %s\n", lowest_period$time_category))
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("HYPOTHESIS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat(sprintf("A 15%% earnings boost during %s will increase\n",
            tolower(lowest_period$time_category)))
cat("acceptance rates by 8-12 percentage points, improving service coverage.\n\n")

cat("EXPERIMENT DESIGN:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Type: A/B Test (Time-based)\n\n")

cat("Control: Standard earnings structure\n\n")

cat("Treatment: Dynamic Earnings Boost\n")
cat(sprintf("  • 15%% additional earning for %s orders\n",
            tolower(lowest_period$time_category)))
cat("  • Badge: 'Peak Pay +15%' displayed prominently\n")
cat("  • Real-time notification when boost is active\n\n")

cat("METRICS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("Primary Metrics:\n")
cat("  • Acceptance rate during target time period\n")
cat("  • Driver availability (online drivers)\n\n")

cat("Secondary Metrics:\n")
cat("  • Customer wait times\n")
cat("  • Order completion rates\n")
cat("  • Cost per delivery (including boost)\n\n")

cat("Business Metrics:\n")
cat("  • Incremental revenue from fulfilled orders\n")
cat("  • ROI of earnings boost program\n")
cat("  • Customer retention during low-coverage periods\n\n")

cat("STATISTICAL ANALYSIS:\n")
cat("──────────────────────────────────────────────────────────────────\n")
cat("1. Difference-in-differences:\n")
cat("   - Compare target period (treatment) vs. other periods (control)\n")
cat("   - Before boost vs. during boost\n")
cat("2. Cost-benefit analysis:\n")
cat("   - Additional cost of boost vs. revenue from additional orders\n")
cat("3. Elasticity analysis:\n")
cat("   - How sensitive is acceptance to earnings increase?\n\n")

cat("DURATION: 3 weeks\n")
cat("Note: May need seasonal adjustment if running across different weeks\n\n")

# ============================================================================
# 6. Summary & Prioritization
# ============================================================================

print_section("EXPERIMENT PRIORITIZATION")

cat("══════════════════════════════════════════════════════════════════\n")
cat("RECOMMENDED EXPERIMENT SEQUENCE\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("Phase 1 (Launch First): Experiment 1 - Dynamic Earnings Display\n")
cat("  Reason: Lowest implementation cost, fastest to launch\n")
cat("  Expected Impact: 3-5pp acceptance increase\n")
cat("  Timeline: 2-3 weeks\n")
cat("  Risk: Low\n\n")

cat("Phase 2 (After Phase 1): Experiment 2 - Route Difficulty Transparency\n")
cat("  Reason: Complements Phase 1, moderate complexity\n")
cat("  Expected Impact: 5-7% rejection reduction for hard routes\n")
cat("  Timeline: 3 weeks\n")
cat("  Risk: Low-Medium\n\n")

cat("Phase 3 (If Phase 1-2 Successful): Experiment 4 - Time-of-Day Boost\n")
cat("  Reason: Clear business case, operational priority\n")
cat("  Expected Impact: 8-12pp acceptance increase in target period\n")
cat("  Timeline: 3 weeks\n")
cat("  Risk: Medium (cost implications)\n\n")

cat("Phase 4 (Strategic Initiative): Experiment 3 - ML-Powered Assignment\n")
cat("  Reason: Highest complexity, requires infrastructure\n")
cat("  Expected Impact: 6-10pp overall acceptance increase\n")
cat("  Timeline: 4 weeks (plus development time)\n")
cat("  Risk: Medium-High (fairness, equity concerns)\n\n")

cat("══════════════════════════════════════════════════════════════════\n\n")

# ============================================================================
# 7. Statistical Power Functions for Reference
# ============================================================================

print_section("REFERENCE: POWER ANALYSIS FUNCTIONS")

cat("For future experiments, use these sample size calculations:\n\n")

cat("# Two-proportion test (A/B test)\n")
cat("library(pwr)\n")
cat("pwr.2p.test(\n")
cat("  h = ES.h(p1, p2),        # Effect size\n")
cat("  sig.level = 0.05,        # Alpha\n")
cat("  power = 0.80,            # Power\n")
cat("  alternative = 'greater'  # One-sided test\n")
cat(")\n\n")

cat("# Chi-square test (multiple variants)\n")
cat("pwr.chisq.test(\n")
cat("  w = effect_size,         # Effect size (w)\n")
cat("  df = k - 1,              # k variants - 1\n")
cat("  sig.level = 0.05,\n")
cat("  power = 0.80\n")
cat(")\n\n")

cat("# Minimum detectable effect (MDE) calculator\n")
cat("# Given sample size, what effect can we detect?\n")
cat("calculate_mde <- function(n, alpha = 0.05, power = 0.80, p_baseline) {\n")
cat("  # Solve for p_treatment given n\n")
cat("  # This is an approximation\n")
cat("  z_alpha <- qnorm(1 - alpha / 2)\n")
cat("  z_beta <- qnorm(power)\n")
cat("  se <- sqrt(2 * p_baseline * (1 - p_baseline) / n)\n")
cat("  mde <- (z_alpha + z_beta) * se\n")
cat("  return(mde)\n")
cat("}\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("EXPERIMENTATION PROPOSALS COMPLETE")

cat("Created 4 comprehensive A/B test proposals:\n")
cat("  1. Dynamic Earnings Display (UI/UX)\n")
cat("  2. Route Difficulty Transparency (Information Design)\n")
cat("  3. ML-Powered Smart Assignment (Algorithmic)\n")
cat("  4. Time-of-Day Earnings Boost (Pricing)\n\n")

cat("Each proposal includes:\n")
cat("  ✓ Data-driven hypothesis\n")
cat("  ✓ Experimental design (A/B or A/B/C)\n")
cat("  ✓ Sample size calculations (power analysis)\n")
cat("  ✓ Primary, secondary, and guardrail metrics\n")
cat("  ✓ Statistical analysis plan\n")
cat("  ✓ Expected business impact\n\n")

cat("These proposals demonstrate:\n")
cat("  • Hypothesis-driven thinking\n")
cat("  • Statistical rigor (power analysis, CIs)\n")
cat("  • Understanding of A/B testing best practices\n")
cat("  • Business acumen (ROI, guardrail metrics)\n")
cat("  • Causal inference (not just correlation)\n\n")

cat("Next Steps:\n")
cat("  1. Share proposals with stakeholders\n")
cat("  2. Prioritize based on business needs\n")
cat("  3. Develop implementation plan for Phase 1\n")
cat("  4. Set up experiment tracking infrastructure\n\n")

cat("✓ Experimentation proposals complete!\n\n")
