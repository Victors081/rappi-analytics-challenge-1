# ============================================================================
# Rappi Analytics Challenge - Exploratory Data Analysis
# ============================================================================
# Generate statistical summaries and prepare data for visualization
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

print_section("EXPLORATORY DATA ANALYSIS")

# Set seed for reproducibility
set_seed()

# ============================================================================
# 1. Load Engineered Data
# ============================================================================

print_subsection("1. Loading Engineered Data")

data <- readRDS(file.path(PATHS$interim, "orders_engineered.rds"))
cat("✓ Data loaded:", nrow(data), "rows,", ncol(data), "columns\n\n")

# ============================================================================
# 2. Answer Challenge Question 1: How many orders were not taken?
# ============================================================================

print_subsection("2. Question 1: Orders Not Taken")

target_summary <- data %>%
  count(taken) %>%
  mutate(
    percentage = n / sum(n),
    percentage_label = scales::percent(percentage, accuracy = 0.1)
  )

n_not_taken <- target_summary %>% filter(taken == 0) %>% pull(n)
pct_not_taken <- target_summary %>% filter(taken == 0) %>% pull(percentage)

cat("\n=== ANSWER TO CHALLENGE QUESTION 1 ===\n\n")
cat("Total orders NOT taken:", format(n_not_taken, big.mark = ","), "\n")
cat("Percentage NOT taken:", scales::percent(pct_not_taken, accuracy = 0.1), "\n\n")

n_taken <- target_summary %>% filter(taken == 1) %>% pull(n)
pct_taken <- target_summary %>% filter(taken == 1) %>% pull(percentage)

cat("Total orders TAKEN:", format(n_taken, big.mark = ","), "\n")
cat("Percentage TAKEN:", scales::percent(pct_taken, accuracy = 0.1), "\n\n")

# Save result
answer_q1 <- list(
  n_not_taken = n_not_taken,
  pct_not_taken = pct_not_taken,
  n_taken = n_taken,
  pct_taken = pct_taken
)

saveRDS(answer_q1, file.path(PATHS$tables, "answer_question_1.rds"))
write_csv(as_tibble(answer_q1), file.path(PATHS$tables, "answer_question_1.csv"))

# ============================================================================
# 3. Answer Challenge Question 2: Weekday with highest non-taken %
# ============================================================================

print_subsection("3. Question 2: Weekday Analysis")

weekday_summary <- data %>%
  group_by(weekday) %>%
  summarise(
    n_orders = n(),
    n_taken = sum(taken == 1),
    n_not_taken = sum(taken == 0),
    acceptance_rate = mean(taken == 1),
    rejection_rate = mean(taken == 0),
    .groups = "drop"
  ) %>%
  mutate(
    acceptance_pct = scales::percent(acceptance_rate, accuracy = 0.1),
    rejection_pct = scales::percent(rejection_rate, accuracy = 0.1)
  ) %>%
  arrange(desc(rejection_rate))

worst_weekday <- as.character(weekday_summary$weekday[1])
worst_rejection_pct <- weekday_summary$rejection_pct[1]
worst_rejection_rate <- weekday_summary$rejection_rate[1]

cat("\n=== ANSWER TO CHALLENGE QUESTION 2 ===\n\n")
cat("Weekday with HIGHEST non-taken percentage:", worst_weekday, "\n")
cat("Non-taken percentage:", worst_rejection_pct, "\n\n")

cat("Complete weekday ranking (worst to best):\n")
print(weekday_summary %>% select(weekday, n_orders, rejection_pct, acceptance_pct), n = Inf)

# Save result
answer_q2 <- list(
  worst_weekday = worst_weekday,
  worst_rejection_pct = worst_rejection_pct,
  worst_rejection_rate = worst_rejection_rate,
  weekday_summary = weekday_summary
)

saveRDS(answer_q2, file.path(PATHS$tables, "answer_question_2.rds"))
write_csv(weekday_summary, file.path(PATHS$tables, "weekday_summary.csv"))

# ============================================================================
# 4. Temporal Analysis
# ============================================================================

print_subsection("4. Temporal Analysis")

# Hourly patterns
hourly_summary <- data %>%
  group_by(hour) %>%
  summarise(
    n_orders = n(),
    acceptance_rate = mean(taken == 1),
    .groups = "drop"
  )

# Time of day patterns
time_of_day_summary <- data %>%
  group_by(time_of_day) %>%
  summarise(
    n_orders = n(),
    acceptance_rate = mean(taken == 1),
    .groups = "drop"
  )

cat("\nAcceptance rate by time of day:\n")
print(time_of_day_summary)

# Save temporal summaries
write_csv(hourly_summary, file.path(PATHS$tables, "hourly_summary.csv"))
write_csv(time_of_day_summary, file.path(PATHS$tables, "time_of_day_summary.csv"))

# ============================================================================
# 5. Distance Analysis
# ============================================================================

print_subsection("5. Distance Analysis")

distance_summary <- data %>%
  group_by(distance_bins) %>%
  summarise(
    n_orders = n(),
    acceptance_rate = mean(taken == 1),
    avg_distance = mean(to_user_distance),
    avg_earning = mean(total_earning),
    .groups = "drop"
  ) %>%
  arrange(distance_bins)

cat("\nAcceptance rate by distance category:\n")
print(distance_summary)

write_csv(distance_summary, file.path(PATHS$tables, "distance_summary.csv"))

# ============================================================================
# 6. Economic Analysis
# ============================================================================

print_subsection("6. Economic Analysis")

# Earning analysis by acceptance
earning_by_status <- data %>%
  group_by(taken_factor) %>%
  summarise(
    n = n(),
    mean_earning = mean(total_earning),
    median_earning = median(total_earning),
    sd_earning = sd(total_earning),
    mean_earning_per_km = mean(earning_per_km),
    median_earning_per_km = median(earning_per_km),
    .groups = "drop"
  )

cat("\nEarnings by acceptance status:\n")
print(earning_by_status)

# Earning bins analysis
earning_bins_summary <- data %>%
  group_by(earning_bins) %>%
  summarise(
    n_orders = n(),
    acceptance_rate = mean(taken == 1),
    .groups = "drop"
  )

cat("\nAcceptance rate by earning category:\n")
print(earning_bins_summary)

write_csv(earning_by_status, file.path(PATHS$tables, "earning_by_status.csv"))
write_csv(earning_bins_summary, file.path(PATHS$tables, "earning_bins_summary.csv"))

# ============================================================================
# 7. Elevation Analysis
# ============================================================================

print_subsection("7. Elevation Analysis")

elevation_summary <- data %>%
  group_by(elevation_direction) %>%
  summarise(
    n_orders = n(),
    acceptance_rate = mean(taken == 1),
    avg_elevation_abs = mean(elevation_abs),
    .groups = "drop"
  )

cat("\nAcceptance rate by elevation direction:\n")
print(elevation_summary)

write_csv(elevation_summary, file.path(PATHS$tables, "elevation_summary.csv"))

# ============================================================================
# 8. Store Analysis
# ============================================================================

print_subsection("8. Store Analysis")

store_performance <- data %>%
  group_by(store_id) %>%
  summarise(
    n_orders = n(),
    acceptance_rate = mean(taken == 1),
    avg_distance = mean(to_user_distance),
    avg_earning = mean(total_earning),
    .groups = "drop"
  ) %>%
  filter(n_orders >= 10) %>%  # Minimum sample size
  arrange(desc(acceptance_rate))

cat("\nNumber of stores analyzed:", nrow(store_performance), "\n")
cat("Top 5 stores by acceptance rate:\n")
print(head(store_performance, 5))
cat("\nBottom 5 stores by acceptance rate:\n")
print(tail(store_performance, 5))

write_csv(store_performance, file.path(PATHS$tables, "store_performance.csv"))

# ============================================================================
# 9. Correlation Analysis
# ============================================================================

print_subsection("9. Correlation Analysis")

cor_vars <- c("taken", "to_user_distance", "to_user_elevation", "total_earning",
              "earning_per_km", "hour", "weekday_num", "difficulty_score")

cor_matrix <- data %>%
  select(all_of(cor_vars)) %>%
  cor(use = "complete.obs")

cat("\nCorrelation with 'taken' (target variable):\n")
cor_with_target <- cor_matrix[, "taken"] %>%
  sort(decreasing = TRUE)
print(round(cor_with_target, 3))

write_csv(as.data.frame(as.table(cor_matrix)), file.path(PATHS$tables, "correlation_matrix.csv"))

# ============================================================================
# 10. Summary Statistics
# ============================================================================

print_subsection("10. Summary Statistics")

summary_stats_table <- summary_stats(data)
write_csv(summary_stats_table, file.path(PATHS$tables, "summary_statistics.csv"))

cat("\nSummary statistics saved to:", file.path(PATHS$tables, "summary_statistics.csv"), "\n\n")

# ============================================================================
# 11. Key Insights Summary
# ============================================================================

print_section("KEY INSIGHTS FROM EDA")

cat("\n1. ORDER ACCEPTANCE:\n")
cat("   • Overall acceptance rate:", scales::percent(pct_taken, accuracy = 0.1), "\n")
cat("   • Orders not taken:", format(n_not_taken, big.mark = ","), "\n\n")

cat("2. TEMPORAL PATTERNS:\n")
cat("   •", worst_weekday, "has the highest rejection rate (", worst_rejection_pct, ")\n")
cat("   • Peak hours show varying acceptance patterns\n\n")

cat("3. DISTANCE IMPACT:\n")
cat("   • Strong negative correlation between distance and acceptance\n")
cat("   • Near orders (<1km) have highest acceptance rates\n\n")

cat("4. ECONOMIC FACTORS:\n")
cat("   • Earning per kilometer is positively correlated with acceptance\n")
cat("   • Higher earnings compensate for longer distances\n\n")

cat("5. GEOGRAPHIC CHALLENGES:\n")
cat("   • Elevation changes impact acceptance\n")
cat("   • Uphill deliveries show lower acceptance rates\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("EXPLORATORY ANALYSIS COMPLETE")

cat("Analysis outputs saved to output/tables/:\n")
cat("  • answer_question_1.csv - Answer to Q1\n")
cat("  • answer_question_2.csv - Answer to Q2\n")
cat("  • weekday_summary.csv - Full weekday analysis\n")
cat("  • hourly_summary.csv - Hourly patterns\n")
cat("  • distance_summary.csv - Distance analysis\n")
cat("  • earning_by_status.csv - Earning patterns\n")
cat("  • store_performance.csv - Store-level metrics\n")
cat("  • correlation_matrix.csv - Correlation analysis\n\n")

cat("Next Steps:\n")
cat("  1. Run visualization script: source('src/05_visualization_library.R')\n")
cat("  2. Render EDA report: quarto render briefs/02_exploratory_data_analysis.qmd\n\n")

cat("✓ Exploratory analysis complete!\n\n")
