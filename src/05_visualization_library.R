# ============================================================================
# Rappi Analytics Challenge - Visualization Library
# ============================================================================
# Create all EDA visualizations and save to output/figures/eda/
# Author: Victor
# Date: 2026-01-15
# ============================================================================

# Load dependencies
library(dplyr)
library(ggplot2)
library(here)
library(scales)
library(patchwork)
library(forcats)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("GENERATING VISUALIZATIONS")

# Set seed and theme
set_seed()
theme_set(theme_rappi())

# ============================================================================
# 1. Load Data and Summaries
# ============================================================================

print_subsection("1. Loading Data")

data <- readRDS(file.path(PATHS$interim, "orders_engineered.rds"))
cat("✓ Data loaded:", nrow(data), "rows\n\n")

# ============================================================================
# 2. Target Variable Visualizations
# ============================================================================

print_subsection("2. Target Variable Plots")

# Overall distribution
p_target_dist <- data %>%
  count(taken_factor) %>%
  mutate(pct = n / sum(n)) %>%
  ggplot(aes(x = taken_factor, y = n, fill = taken_factor)) +
  geom_col() +
  geom_text(aes(label = paste0(comma(n), " (", percent(pct, accuracy = 0.1), ")")),
            vjust = -0.3, size = 4, fontface = "bold") +
  scale_fill_manual(values = VIZ_PARAMS$taken_colors) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Order Acceptance Distribution",
    x = "Order Status",
    y = "Number of Orders"
  ) +
  theme(legend.position = "none")

save_plot(p_target_dist, "target_distribution.png", subfolder = "eda")

# ============================================================================
# 3. Temporal Visualizations
# ============================================================================

print_subsection("3. Temporal Plots")

# Weekday analysis
weekday_data <- readr::read_csv(file.path(PATHS$tables, "weekday_summary.csv"), show_col_types = FALSE)

p_weekday <- weekday_data %>%
  ggplot(aes(x = fct_reorder(weekday, rejection_rate), y = rejection_rate)) +
  geom_col(aes(fill = rejection_rate), show.legend = FALSE) +
  geom_text(aes(label = rejection_pct), hjust = -0.2, fontface = "bold", size = 3.5) +
  scale_fill_gradient(low = VIZ_PARAMS$colors["success"], high = VIZ_PARAMS$colors["danger"]) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(
    title = "Order Rejection Rate by Weekday",
    subtitle = "Answer to Challenge Question 2",
    x = "Day of Week",
    y = "Rejection Rate (%)"
  )

save_plot(p_weekday, "weekday_rejection_rate.png", subfolder = "eda")

# Hourly patterns
hourly_data <- readr::read_csv(file.path(PATHS$tables, "hourly_summary.csv"), show_col_types = FALSE)

p_hourly <- ggplot(hourly_data, aes(x = hour, y = acceptance_rate)) +
  geom_line(color = VIZ_PARAMS$colors["primary"], size = 1) +
  geom_point(color = VIZ_PARAMS$colors["primary"], size = 2.5) +
  geom_hline(yintercept = mean(data$taken), linetype = "dashed", color = "gray50", alpha = 0.7) +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  scale_y_continuous(labels = percent, limits = c(0, NA)) +
  labs(
    title = "Order Acceptance Rate by Hour of Day",
    x = "Hour of Day (24h format)",
    y = "Acceptance Rate"
  )

save_plot(p_hourly, "hourly_acceptance_rate.png", subfolder = "eda")

# ============================================================================
# 4. Distance Visualizations
# ============================================================================

print_subsection("4. Distance Plots")

# Distance distribution by status
p_distance_hist <- data %>%
  ggplot(aes(x = to_user_distance, fill = taken_factor)) +
  geom_histogram(bins = 50, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = VIZ_PARAMS$taken_colors) +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Distribution of Delivery Distance",
    subtitle = "By acceptance status",
    x = "Distance to User (km)",
    y = "Number of Orders",
    fill = "Status"
  )

save_plot(p_distance_hist, "distance_distribution.png", subfolder = "eda")

# Distance vs acceptance boxplot
p_distance_box <- data %>%
  ggplot(aes(x = taken_factor, y = to_user_distance, fill = taken_factor)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_fill_manual(values = VIZ_PARAMS$taken_colors) +
  labs(
    title = "Distance by Acceptance Status",
    x = "Order Status",
    y = "Distance (km)"
  ) +
  theme(legend.position = "none")

save_plot(p_distance_box, "distance_by_status.png", subfolder = "eda")

# ============================================================================
# 5. Economic Visualizations
# ============================================================================

print_subsection("5. Economic Plots")

# Earnings distribution
p_earning_box <- data %>%
  ggplot(aes(x = taken_factor, y = total_earning, fill = taken_factor)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_fill_manual(values = VIZ_PARAMS$taken_colors) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Earnings Distribution by Acceptance Status",
    x = "Order Status",
    y = "Total Earning (COP)"
  ) +
  theme(legend.position = "none")

save_plot(p_earning_box, "earnings_by_status.png", subfolder = "eda")

# Earning per km
p_earning_per_km <- data %>%
  ggplot(aes(x = taken_factor, y = earning_per_km, fill = taken_factor)) +
  geom_violin(alpha = 0.7) +
  geom_boxplot(width = 0.2, fill = "white", outlier.alpha = 0) +
  scale_fill_manual(values = VIZ_PARAMS$taken_colors) +
  scale_y_continuous(labels = comma) +
  coord_cartesian(ylim = c(0, quantile(data$earning_per_km, 0.95))) +
  labs(
    title = "Earning Efficiency: COP per Kilometer",
    x = "Order Status",
    y = "Earning per km (COP/km)"
  ) +
  theme(legend.position = "none")

save_plot(p_earning_per_km, "earning_per_km.png", subfolder = "eda")

# ============================================================================
# 6. Elevation Visualizations
# ============================================================================

print_subsection("6. Elevation Plots")

p_elevation <- data %>%
  ggplot(aes(x = elevation_direction, y = acceptance_rate, fill = elevation_direction)) +
  stat_summary(fun = mean, geom = "col") +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Acceptance Rate by Elevation Direction",
    x = "Elevation Direction",
    y = "Acceptance Rate"
  ) +
  theme(legend.position = "none")

# Calculate acceptance rate for the plot
elevation_acceptance <- data %>%
  group_by(elevation_direction) %>%
  summarise(acceptance_rate = mean(taken), .groups = "drop")

p_elevation <- ggplot(elevation_acceptance, aes(x = elevation_direction, y = acceptance_rate, fill = elevation_direction)) +
  geom_col() +
  geom_text(aes(label = percent(acceptance_rate, accuracy = 0.1)), vjust = -0.5, fontface = "bold") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Acceptance Rate by Elevation Direction",
    x = "Elevation Direction",
    y = "Acceptance Rate"
  ) +
  theme(legend.position = "none")

save_plot(p_elevation, "elevation_direction.png", subfolder = "eda")

# ============================================================================
# 7. Combined Visualizations
# ============================================================================

print_subsection("7. Combined Plots")

# Distance and Earnings combined
p_dist_earn <- data %>%
  #sample_n(min(5000, nrow(data))) %>%  # Sample for performance
  ggplot(aes(x = to_user_distance, y = total_earning, color = as.character(taken))) +
  geom_point(alpha = 0.4, size = 1) +
  scale_color_manual(values = VIZ_PARAMS$taken_colors) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Distance vs Earnings (Colored by Acceptance)",
    x = "Distance (km)",
    y = "Total Earning (COP)",
    color = "Status"
  )

save_plot(p_dist_earn, "distance_vs_earnings.png", subfolder = "eda")

# ============================================================================
# 8. Dashboard Summary Plot
# ============================================================================

print_subsection("8. Dashboard Summary")

# Create a 2x2 dashboard of key metrics
p_dashboard <- (p_target_dist + p_weekday) / (p_distance_box + p_earning_box) +
  plot_annotation(
    title = "Rappi Order Acceptance Analysis - Key Metrics Dashboard",
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )

save_plot(p_dashboard, "dashboard_summary.png", subfolder = "eda", width = 14, height = 10)

# ============================================================================
# Summary
# ============================================================================

print_section("VISUALIZATION GENERATION COMPLETE")

cat("Visualizations saved to output/figures/eda/:\n")
cat("  • target_distribution.png\n")
cat("  • weekday_rejection_rate.png (Answer to Q2)\n")
cat("  • hourly_acceptance_rate.png\n")
cat("  • distance_distribution.png\n")
cat("  • distance_by_status.png\n")
cat("  • earnings_by_status.png\n")
cat("  • earning_per_km.png\n")
cat("  • elevation_direction.png\n")
cat("  • distance_vs_earnings.png\n")
cat("  • dashboard_summary.png\n\n")

cat("Next Steps:\n")
cat("  1. Render EDA report: quarto render briefs/02_exploratory_data_analysis.qmd\n")
cat("  2. Run model prep: source('src/06_model_prep.R')\n\n")

cat("✓ All visualizations created!\n\n")
