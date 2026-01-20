# ============================================================================
# Rappi Analytics Challenge - Class Imbalance Diagnostic
# ============================================================================
# Comprehensive analysis of target variable imbalance
# Author: Victor
# Date: 2026-01-16
# ============================================================================

# Load specific packages
library(dplyr)
library(ggplot2)
library(readr)
library(here)
library(scales)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("CLASS IMBALANCE DIAGNOSTIC")

# Set theme
theme_set(theme_rappi())

# ============================================================================
# 1. Load Data
# ============================================================================

print_subsection("1. Loading Data")

# Load cleaned data
data <- read_csv(file.path(PATHS$interim, "orders_cleaned.csv"),
                 show_col_types = FALSE)

cat("✓ Data loaded:", nrow(data), "rows\n\n")

# ============================================================================
# 2. Overall Target Distribution
# ============================================================================

print_subsection("2. Overall Target Variable Distribution")

# Calculate frequencies
target_freq <- table(data$taken)
target_prop <- prop.table(target_freq)

cat("Target Variable (taken) Distribution:\n")
cat("─────────────────────────────────────\n")
cat("Not Taken (0):", target_freq[1], "orders (",
    percent(target_prop[1], accuracy = 0.01), ")\n")
cat("Taken (1):    ", target_freq[2], "orders (",
    percent(target_prop[2], accuracy = 0.01), ")\n")
cat("─────────────────────────────────────\n\n")

# Calculate imbalance ratio
imbalance_ratio <- max(target_prop) / min(target_prop)

cat("Imbalance Ratio:", round(imbalance_ratio, 2), ":1\n\n")

# Interpret imbalance severity
cat("Imbalance Severity Assessment:\n")
if (imbalance_ratio < 3) {
  cat("  → MILD imbalance (< 3:1)\n")
  cat("  → Standard methods likely sufficient\n")
} else if (imbalance_ratio < 10) {
  cat("  → MODERATE imbalance (3:1 to 10:1)\n")
  cat("  → Stratified sampling + appropriate metrics recommended\n")
} else {
  cat("  → SEVERE imbalance (> 10:1)\n")
  cat("  → Advanced techniques required (SMOTE, class weights, etc.)\n")
}
cat("\n")

# ============================================================================
# 3. Visualize Overall Distribution
# ============================================================================

print_subsection("3. Visualizing Target Distribution")

# Create distribution data for plotting
dist_data <- data.frame(
  status = c("Not Taken", "Taken"),
  count = as.numeric(target_freq),
  proportion = as.numeric(target_prop)
)

# Bar plot with proportions
p_overall <- ggplot(dist_data, aes(x = status, y = proportion, fill = status)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = percent(proportion, accuracy = 0.1)),
            vjust = -0.5, size = 5, fontface = "bold") +
  geom_text(aes(label = paste0("n = ", format(count, big.mark = ","))),
            vjust = 2, size = 4, color = "white") +
  scale_fill_manual(values = c("Not Taken" = "#D55E00", "Taken" = "#009E73")) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Target Variable Distribution",
    subtitle = sprintf("Imbalance Ratio: %.2f:1 (Majority:Minority)", imbalance_ratio),
    x = "Order Status",
    y = "Proportion of Orders",
    caption = "Data: Rappi Analytics Challenge - Challenge 1"
  ) +
  theme(legend.position = "none")

save_plot(p_overall, "00_target_distribution_overall.png", subfolder = "eda")

# ============================================================================
# 4. Acceptance Rate by Time Variables
# ============================================================================

print_subsection("4. Acceptance Rate by Time Variables")

# Add time variables
data_time <- data %>%
  mutate(
    hour = lubridate::hour(lubridate::ymd_hms(created_at)),
    weekday = lubridate::wday(lubridate::ymd_hms(created_at), label = TRUE),
    date = as.Date(lubridate::ymd_hms(created_at))
  )

# By hour
acceptance_by_hour <- data_time %>%
  group_by(hour) %>%
  summarise(
    acceptance_rate = mean(taken),
    n_orders = n(),
    .groups = "drop"
  )

cat("Acceptance Rate by Hour of Day:\n")
cat("Hour | Accept Rate | N Orders\n")
cat("─────┼─────────────┼─────────\n")
for (i in 1:nrow(acceptance_by_hour)) {
  cat(sprintf("%4d | %10s | %8d\n",
              acceptance_by_hour$hour[i],
              percent(acceptance_by_hour$acceptance_rate[i], accuracy = 0.1),
              acceptance_by_hour$n_orders[i]))
}
cat("\n")

# By weekday
acceptance_by_weekday <- data_time %>%
  group_by(weekday) %>%
  summarise(
    acceptance_rate = mean(taken),
    n_orders = n(),
    .groups = "drop"
  )

cat("Acceptance Rate by Day of Week:\n")
cat("Weekday | Accept Rate | N Orders\n")
cat("────────┼─────────────┼─────────\n")
for (i in 1:nrow(acceptance_by_weekday)) {
  cat(sprintf("%-7s | %10s | %8d\n",
              acceptance_by_weekday$weekday[i],
              percent(acceptance_by_weekday$acceptance_rate[i], accuracy = 0.1),
              acceptance_by_weekday$n_orders[i]))
}
cat("\n")

# By date
acceptance_by_date <- data_time %>%
  group_by(date) %>%
  summarise(
    acceptance_rate = mean(taken),
    n_orders = n(),
    .groups = "drop"
  )

cat("Acceptance Rate by Date (first 5 days):\n")
print(head(acceptance_by_date, 5))
cat("\n")

# ============================================================================
# 5. Acceptance Rate by Distance Quartiles
# ============================================================================

print_subsection("5. Acceptance Rate by Distance Quartiles")

# Create distance quartiles
data_distance <- data %>%
  mutate(
    distance_quartile = cut(
      to_user_distance,
      breaks = quantile(to_user_distance, probs = seq(0, 1, 0.25)),
      labels = c("Q1 (Closest)", "Q2", "Q3", "Q4 (Farthest)"),
      include.lowest = TRUE
    )
  )

acceptance_by_distance <- data_distance %>%
  group_by(distance_quartile) %>%
  summarise(
    acceptance_rate = mean(taken),
    n_orders = n(),
    avg_distance = mean(to_user_distance),
    .groups = "drop"
  )

cat("Acceptance Rate by Distance Quartile:\n")
cat("Quartile         | Accept Rate | N Orders | Avg Distance (km)\n")
cat("─────────────────┼─────────────┼──────────┼──────────────────\n")
for (i in 1:nrow(acceptance_by_distance)) {
  cat(sprintf("%-16s | %10s | %8d | %16.2f\n",
              acceptance_by_distance$distance_quartile[i],
              percent(acceptance_by_distance$acceptance_rate[i], accuracy = 0.1),
              acceptance_by_distance$n_orders[i],
              acceptance_by_distance$avg_distance[i]))
}
cat("\n")

# ============================================================================
# 6. Acceptance Rate by Earning Quartiles
# ============================================================================

print_subsection("6. Acceptance Rate by Earning Quartiles")

# Create earning quartiles
data_earning <- data %>%
  mutate(
    earning_quartile = cut(
      total_earning,
      breaks = quantile(total_earning, probs = seq(0, 1, 0.25)),
      labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"),
      include.lowest = TRUE
    )
  )

acceptance_by_earning <- data_earning %>%
  group_by(earning_quartile) %>%
  summarise(
    acceptance_rate = mean(taken),
    n_orders = n(),
    avg_earning = mean(total_earning),
    .groups = "drop"
  )

cat("Acceptance Rate by Earning Quartile:\n")
cat("Quartile         | Accept Rate | N Orders | Avg Earning (COP)\n")
cat("─────────────────┼─────────────┼──────────┼──────────────────\n")
for (i in 1:nrow(acceptance_by_earning)) {
  cat(sprintf("%-16s | %10s | %8d | %16.0f\n",
              acceptance_by_earning$earning_quartile[i],
              percent(acceptance_by_earning$acceptance_rate[i], accuracy = 0.1),
              acceptance_by_earning$n_orders[i],
              acceptance_by_earning$avg_earning[i]))
}
cat("\n")

# ============================================================================
# 7. Acceptance Rate by Elevation Quartiles
# ============================================================================

print_subsection("7. Acceptance Rate by Elevation Quartiles")

# Create elevation quartiles
data_elevation <- data %>%
  mutate(
    elevation_quartile = cut(
      to_user_elevation,
      breaks = quantile(to_user_elevation, probs = seq(0, 1, 0.25)),
      labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"),
      include.lowest = TRUE
    )
  )

acceptance_by_elevation <- data_elevation %>%
  group_by(elevation_quartile) %>%
  summarise(
    acceptance_rate = mean(taken),
    n_orders = n(),
    avg_elevation = mean(to_user_elevation),
    .groups = "drop"
  )

cat("Acceptance Rate by Elevation Change Quartile:\n")
cat("Quartile         | Accept Rate | N Orders | Avg Elevation (m)\n")
cat("─────────────────┼─────────────┼──────────┼──────────────────\n")
for (i in 1:nrow(acceptance_by_elevation)) {
  cat(sprintf("%-16s | %10s | %8d | %16.1f\n",
              acceptance_by_elevation$elevation_quartile[i],
              percent(acceptance_by_elevation$acceptance_rate[i], accuracy = 0.1),
              acceptance_by_elevation$n_orders[i],
              acceptance_by_elevation$avg_elevation[i]))
}
cat("\n")

# ============================================================================
# 8. Combined Visualizations
# ============================================================================

print_subsection("8. Creating Combined Visualizations")

# Acceptance rate by hour plot
p_hour <- ggplot(acceptance_by_hour, aes(x = hour, y = acceptance_rate)) +
  geom_line(size = 1, color = "#0072B2") +
  geom_point(size = 2.5, color = "#0072B2") +
  geom_hline(yintercept = mean(data$taken), linetype = "dashed",
             color = "red", alpha = 0.5) +
  scale_y_continuous(labels = percent, limits = c(0, NA)) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title = "Acceptance Rate by Hour of Day",
    subtitle = "Red dashed line = overall acceptance rate",
    x = "Hour of Day",
    y = "Acceptance Rate"
  )

save_plot(p_hour, "00_acceptance_by_hour.png", subfolder = "eda")

# Acceptance rate by distance quartile
p_distance <- ggplot(acceptance_by_distance,
                     aes(x = distance_quartile, y = acceptance_rate,
                         fill = distance_quartile)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = percent(acceptance_rate, accuracy = 0.1)),
            vjust = -0.5, fontface = "bold") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  scale_fill_viridis_d(option = "D") +
  labs(
    title = "Acceptance Rate by Distance Quartile",
    x = "Distance Quartile",
    y = "Acceptance Rate"
  ) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 15, hjust = 1))

save_plot(p_distance, "00_acceptance_by_distance.png", subfolder = "eda")

# Acceptance rate by earning quartile
p_earning <- ggplot(acceptance_by_earning,
                    aes(x = earning_quartile, y = acceptance_rate,
                        fill = earning_quartile)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = percent(acceptance_rate, accuracy = 0.1)),
            vjust = -0.5, fontface = "bold") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  scale_fill_viridis_d(option = "C") +
  labs(
    title = "Acceptance Rate by Earning Quartile",
    x = "Earning Quartile",
    y = "Acceptance Rate"
  ) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 15, hjust = 1))

save_plot(p_earning, "00_acceptance_by_earning.png", subfolder = "eda")

# ============================================================================
# 9. Statistical Rigor: Confidence Intervals
# ============================================================================

print_subsection("9. Statistical Confidence Intervals")

# Overall acceptance rate with 95% CI
overall_acceptance <- mean(data$taken)
n_total <- nrow(data)

# Using binomial exact test for CI
binom_test <- binom.test(sum(data$taken), n_total, conf.level = 0.95)

cat("Overall Acceptance Rate with 95% Confidence Interval:\n")
cat("─────────────────────────────────────────────────────\n")
cat(sprintf("Point Estimate: %s\n", percent(overall_acceptance, accuracy = 0.01)))
cat(sprintf("95%% CI: [%s, %s]\n",
            percent(binom_test$conf.int[1], accuracy = 0.01),
            percent(binom_test$conf.int[2], accuracy = 0.01)))
cat(sprintf("Sample Size: %s orders\n", format(n_total, big.mark = ",")))
cat("─────────────────────────────────────────────────────\n\n")

# ============================================================================
# 10. Imbalance Handling Recommendation
# ============================================================================

print_subsection("10. Imbalance Handling Recommendations")

cat("══════════════════════════════════════════════════════════════════\n")
cat("IMBALANCE HANDLING STRATEGY\n")
cat("══════════════════════════════════════════════════════════════════\n\n")

cat("Current Approach (RECOMMENDED for Experimentation Role):\n")
cat("  ✓ Stratified sampling in cross-validation (maintains class balance)\n")
cat("  ✓ Temporal train/test split (realistic for time-series data)\n")
cat("  ✓ Comprehensive metrics beyond accuracy (Precision, Recall, F1, ROC-AUC)\n\n")

cat("Why This Approach is Best:\n")
cat("  1. Reflects real-world A/B testing scenarios (imbalance is normal)\n")
cat("  2. Demonstrates proper experimental design thinking\n")
cat("  3. Uses appropriate metrics for business decisions\n")
cat("  4. Maintains temporal validity (no data leakage)\n\n")

cat("Alternative Approaches (if needed):\n")
if (imbalance_ratio > 10) {
  cat("  → Consider SMOTE or class weights due to severe imbalance\n")
  cat("  → Focus on precision/recall trade-off based on business needs\n")
} else {
  cat("  → Current approach sufficient for this imbalance level\n")
  cat("  → Additional techniques (SMOTE, class weights) available if needed\n")
}
cat("\n")

cat("Key Metrics for Evaluation:\n")
cat("  • ROC-AUC: Threshold-independent performance\n")
cat("  • Precision: How many predicted acceptances are correct?\n")
cat("  • Recall: How many actual acceptances did we catch?\n")
cat("  • F1-Score: Balance between precision and recall\n")
cat("  • Confusion Matrix: Detailed error analysis\n\n")

cat("══════════════════════════════════════════════════════════════════\n\n")

# ============================================================================
# 11. Save Diagnostic Summary
# ============================================================================

print_subsection("11. Saving Diagnostic Summary")

# Create diagnostic summary object
imbalance_summary <- list(
  overall = list(
    n_total = n_total,
    n_not_taken = as.numeric(target_freq[1]),
    n_taken = as.numeric(target_freq[2]),
    prop_not_taken = as.numeric(target_prop[1]),
    prop_taken = as.numeric(target_prop[2]),
    imbalance_ratio = imbalance_ratio,
    acceptance_rate = overall_acceptance,
    ci_lower = binom_test$conf.int[1],
    ci_upper = binom_test$conf.int[2]
  ),
  by_hour = acceptance_by_hour,
  by_weekday = acceptance_by_weekday,
  by_distance = acceptance_by_distance,
  by_earning = acceptance_by_earning,
  by_elevation = acceptance_by_elevation
)

saveRDS(imbalance_summary, file.path(PATHS$tables, "imbalance_diagnostic_summary.rds"))
cat("✓ Diagnostic summary saved to output/tables/imbalance_diagnostic_summary.rds\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("IMBALANCE DIAGNOSTIC COMPLETE")

cat("Key Findings:\n")
cat("  • Imbalance Ratio:", round(imbalance_ratio, 2), ":1\n")
cat("  • Overall Acceptance Rate:", percent(overall_acceptance, accuracy = 0.1), "\n")
cat("  • 95% CI: [", percent(binom_test$conf.int[1], accuracy = 0.1),
    ", ", percent(binom_test$conf.int[2], accuracy = 0.1), "]\n", sep = "")
cat("  • Total Orders:", format(n_total, big.mark = ","), "\n\n")

cat("Visualizations saved to output/figures/eda/:\n")
cat("  • 00_target_distribution_overall.png\n")
cat("  • 00_acceptance_by_hour.png\n")
cat("  • 00_acceptance_by_distance.png\n")
cat("  • 00_acceptance_by_earning.png\n\n")

cat("Next Steps:\n")
cat("  1. Review current stratification in src/06_model_prep.R\n")
cat("  2. Ensure model evaluation uses comprehensive metrics\n")
cat("  3. Consider experimentation proposals: src/12_experimentation_proposals.R\n\n")

cat("✓ Class imbalance diagnostic complete!\n\n")
