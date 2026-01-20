# ============================================================================
# Rappi Analytics Challenge - Marginal Effects Analysis
# ============================================================================
# Calculate Average Marginal Effects (AME) for logistic regression
# Author: Victor
# Date: 2026-01-19
# ============================================================================

# Load dependencies
library(dplyr)
library(ggplot2)
library(here)
library(marginaleffects)
library(broom)
library(workflows)
library(parsnip)

# Load configuration and utilities
source(here("src/config.R"))
source(here("src/utils_helper_functions.R"))

print_section("MARGINAL EFFECTS ANALYSIS")

# Set theme
theme_set(theme_rappi())

# ============================================================================
# 1. Load Model and Data
# ============================================================================

print_subsection("1. Loading Model and Data")

# Load final model (workflow)
final_model_workflow <- readRDS(file.path(PATHS$models, "final_model.rds"))

# Load processed test data (with all features)
test_processed <- readRDS(file.path(PATHS$processed, "test_processed.rds"))

# Extract the fitted model (not the workflow)
fitted_model <- final_model_workflow %>%
  extract_fit_parsnip() %>%
  extract_fit_engine()

cat("✓ Model loaded: Logistic Regression\n")
cat("✓ Test data:", nrow(test_processed), "observations\n\n")

# ============================================================================
# 2. Calculate Average Marginal Effects (AME)
# ============================================================================

print_subsection("2. Calculating Average Marginal Effects")

# Calculate AME for all variables
cat("Calculating Average Marginal Effects (AME)...\n")

# Get average slopes (marginal effects)
ame_results <- avg_slopes(fitted_model, 
                          newdata = test_processed,
                          type = "response")

# Clean up results
ame_summary <- ame_results %>%
  as_tibble() %>%
  select(term, estimate, std.error, statistic, p.value, conf.low, conf.high) %>%
  mutate(
    # Convert to percentage points
    estimate_pp = estimate * 100,
    conf.low_pp = conf.low * 100,
    conf.high_pp = conf.high * 100,
    # Significance
    significant = p.value < 0.05,
    # Direction
    direction = case_when(
      estimate > 0 ~ "Positive",
      estimate < 0 ~ "Negative",
      TRUE ~ "None"
    )
  ) %>%
  arrange(desc(abs(estimate)))

cat("✓ AME calculated for", nrow(ame_summary), "features\n\n")

# Display top results
cat("Top 15 Average Marginal Effects (in percentage points):\n")
cat("==========================================================\n\n")

top_ames <- head(ame_summary, 15)
for(i in 1:nrow(top_ames)) {
  row <- top_ames[i,]
  sig_marker <- ifelse(row$significant, "***", "   ")
  cat(sprintf("%-30s: %+6.3f pp [%+6.3f, %+6.3f] %s\n",
              row$term,
              row$estimate_pp,
              row$conf.low_pp,
              row$conf.high_pp,
              sig_marker))
}
cat("\n*** = p < 0.05\n\n")

# ============================================================================
# 3. Visualize Marginal Effects
# ============================================================================

print_subsection("3. Visualizing Marginal Effects")

# Select top features by absolute effect size
top_n_features <- 15
top_features_data <- ame_summary %>%
  slice_max(abs(estimate_pp), n = top_n_features) %>%
  mutate(
    term = reorder(term, estimate_pp),
    fill_color = ifelse(estimate_pp > 0, "Positive", "Negative")
  )

# Create marginal effects plot
marginal_plot <- ggplot(top_features_data, 
                        aes(x = estimate_pp, y = term, fill = fill_color)) +
  geom_col(width = 0.7) +
  geom_errorbar(aes(xmin = conf.low_pp, xmax = conf.high_pp),
                width = 0.3, linewidth = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray30") +
  scale_fill_manual(values = c("Positive" = "#2ecc71", "Negative" = "#e74c3c"),
                    name = "Effect Direction") +
  labs(
    title = paste("Top", top_n_features, "Average Marginal Effects - Logistic Regression"),
    subtitle = "Change in probability of acceptance per unit change in predictor",
    x = "Average Marginal Effect (percentage points)",
    y = "Feature",
    caption = "Error bars show 95% confidence intervals"
  ) +
  theme_rappi() +
  theme(
    legend.position = "bottom",
    plot.subtitle = element_text(size = 10, color = "gray30")
  )

save_plot(marginal_plot, "marginal_effects.png", subfolder = "models", 
          width = 12, height = 8)

# ============================================================================
# 4. Interpretation for Key Features
# ============================================================================

print_subsection("4. Interpreting Key Marginal Effects")

# Function to interpret marginal effect
interpret_effect <- function(term, estimate_pp, conf_low_pp, conf_high_pp) {
  direction <- ifelse(estimate_pp > 0, "increases", "decreases")
  magnitude <- abs(estimate_pp)
  
  # Determine scale
  if(grepl("TRUE", term, fixed = TRUE)) {
    change <- "Being in this category"
    unit <- ""
  } else if(grepl("_", term)) {
    change <- "This categorical level"
    unit <- ""
  } else {
    change <- "A 1-unit increase in this variable"
    unit <- "pp"
  }
  
  interpretation <- sprintf(
    "%s %s the probability of acceptance by %.2f%s [95%% CI: %.2f to %.2f]",
    change, direction, magnitude, unit, abs(conf_low_pp), abs(conf_high_pp)
  )
  
  return(interpretation)
}

cat("\nBusiness-Friendly Interpretations:\n")
cat("===================================\n\n")

for(i in 1:min(10, nrow(top_features_data))) {
  row <- top_features_data[i,]
  cat(i, ". ", row$term, "\n", sep = "")
  cat("   ", interpret_effect(row$term, row$estimate_pp, 
                               row$conf.low_pp, row$conf.high_pp), "\n\n")
}

# ============================================================================
# 5. Calculate Effects for Specific Scenarios
# ============================================================================

print_subsection("5. Scenario Analysis")

# Example scenarios
cat("Effect of changing key variables:\n")
cat("==================================\n\n")

# Scenario 1: Distance impact
distance_effect <- ame_summary %>% filter(term == "to_user_distance")
if(nrow(distance_effect) > 0) {
  cat("DISTANCE:\n")
  cat(sprintf("  • 1 km increase → %.2f pp decrease in acceptance\n", 
              abs(distance_effect$estimate_pp)))
  cat(sprintf("  • 2 km increase → %.2f pp decrease in acceptance\n", 
              abs(distance_effect$estimate_pp) * 2))
  cat(sprintf("  • 5 km increase → %.2f pp decrease in acceptance\n\n", 
              abs(distance_effect$estimate_pp) * 5))
}

# Scenario 2: Earnings impact  
earning_effect <- ame_summary %>% filter(term == "total_earning")
if(nrow(earning_effect) > 0) {
  cat("EARNINGS:\n")
  cat(sprintf("  • 1 unit increase → %+.3f pp change in acceptance\n", 
              earning_effect$estimate_pp))
  cat(sprintf("  • 500 units increase → %+.3f pp change in acceptance\n", 
              earning_effect$estimate_pp * 500))
  cat(sprintf("  • 1000 units increase → %+.3f pp change in acceptance\n\n", 
              earning_effect$estimate_pp * 1000))
  cat("  Note: Check data scale - if earnings are in COP, effects are per COP\n")
  cat("        if scaled, adjust interpretation accordingly\n\n")
}

# ============================================================================
# 6. Save Results
# ============================================================================

print_subsection("6. Saving Results")

# Save AME summary
write.csv(ame_summary, 
          file.path(PATHS$tables, "average_marginal_effects.csv"),
          row.names = FALSE)
cat("✓ AME summary saved to output/tables/average_marginal_effects.csv\n")

# Save as RDS for later use
saveRDS(ame_summary, 
        file.path(PATHS$processed, "average_marginal_effects.rds"))
cat("✓ AME saved as RDS\n")

# Save top features interpretation
top_interpretation <- top_features_data %>%
  select(term, estimate_pp, conf.low_pp, conf.high_pp, direction, significant) %>%
  mutate(
    interpretation = mapply(interpret_effect, term, estimate_pp, 
                           conf.low_pp, conf.high_pp)
  )

write.csv(top_interpretation,
          file.path(PATHS$tables, "marginal_effects_interpretation.csv"),
          row.names = FALSE)
cat("✓ Interpretations saved\n\n")

# ============================================================================
# Summary
# ============================================================================

print_section("MARGINAL EFFECTS ANALYSIS COMPLETE")

cat("Summary Statistics:\n")
cat("  • Total features analyzed:", nrow(ame_summary), "\n")
cat("  • Significant effects (p<0.05):", sum(ame_summary$significant), "\n")
cat("  • Positive effects:", sum(ame_summary$estimate > 0), "\n")
cat("  • Negative effects:", sum(ame_summary$estimate < 0), "\n\n")

cat("Strongest Effects:\n")
strongest <- ame_summary %>% slice_max(abs(estimate_pp), n = 3)
for(i in 1:nrow(strongest)) {
  cat(sprintf("  %d. %s: %+.3f pp\n", i, strongest$term[i], strongest$estimate_pp[i]))
}

cat("\nFiles saved:\n")
cat("  • output/figures/models/marginal_effects.png\n")
cat("  • output/tables/average_marginal_effects.csv\n")
cat("  • output/tables/marginal_effects_interpretation.csv\n")
cat("  • data/processed/average_marginal_effects.rds\n\n")

cat("✓ Marginal effects analysis complete!\n\n")
