library(tidyverse)

# Load the historical features data
# (assuming you've run the previous script)

# ===== PROPER CROSS-VALIDATION TEST =====
# Test on holdout weeks to see real predictive power

set.seed(123)

# Function to train on some weeks, predict on others
cross_validate_by_week <- function(data, test_weeks) {
  train_data <- data %>% filter(!week %in% test_weeks)
  test_data <- data %>% filter(week %in% test_weeks)
  
  results <- list()
  
  for (pos in c("QB", "RB", "WR", "TE")) {
    train_pos <- train_data %>% filter(position == pos)
    test_pos <- test_data %>% filter(position == pos)
    
    # Skip if not enough data
    if (nrow(train_pos) < 20 || nrow(test_pos) < 5) {
      next
    }
    
    # Fit model on training data
    formula <- ownership ~ proj_percentile + ceiling_percentile + salary_percentile + 
      value_percentile + upside_percentile + overall_proj_percentile +
      is_slate_breaker + prev_week_points
    
    model <- lm(formula, data = train_pos)
    
    # Predict on test data
    test_pos$predicted <- predict(model, newdata = test_pos)
    
    # Calculate metrics
    complete_cases <- test_pos %>% filter(!is.na(predicted), !is.na(ownership))
    
    if (nrow(complete_cases) > 0) {
      results[[pos]] <- tibble(
        position = pos,
        test_weeks = paste(test_weeks, collapse = ","),
        n_test = nrow(complete_cases),
        mae = mean(abs(complete_cases$ownership - complete_cases$predicted)),
        rmse = sqrt(mean((complete_cases$ownership - complete_cases$predicted)^2)),
        r_squared = cor(complete_cases$ownership, complete_cases$predicted)^2,
        in_sample_r2 = summary(model)$r.squared
      )
    }
  }
  
  bind_rows(results)
}

# Test Week 5 (train on 1-4, predict 5)
cv_week5 <- cross_validate_by_week(historical_features, test_weeks = 5)

# Test Week 4 (train on 1-3,5, predict 4)  
cv_week4 <- cross_validate_by_week(historical_features, test_weeks = 4)

# Test Week 3 (train on 1-2,4-5, predict 3)
cv_week3 <- cross_validate_by_week(historical_features, test_weeks = 3)

# Combine results
cv_results <- bind_rows(
  cv_week5,
  cv_week4,
  cv_week3
) %>%
  group_by(position) %>%
  summarise(
    avg_out_sample_r2 = mean(r_squared, na.rm = TRUE),
    avg_in_sample_r2 = mean(in_sample_r2, na.rm = TRUE),
    avg_mae = mean(mae, na.rm = TRUE),
    avg_rmse = mean(rmse, na.rm = TRUE),
    n_tests = n()
  )

cat("\n===== REALITY CHECK: Out-of-Sample Performance =====\n")
print(cv_results)

cat("\n===== Comparison =====\n")
cat("If 'avg_out_sample_r2' is much lower than 'avg_in_sample_r2', the model is overfit.\n")
cat("\nTypical drops expected:\n")
cat("- Healthy model: 5-10% drop in R²\n")
cat("- Overfit model: 15-30%+ drop in R²\n")

# ===== Sample Size Analysis =====
cat("\n===== Sample Size Analysis =====\n")

sample_analysis <- historical_features %>%
  filter(!is.na(ownership)) %>%
  group_by(position) %>%
  summarise(
    total_players = n(),
    with_prev_week = sum(!is.na(prev_week_points)),
    complete_features = sum(complete.cases(
      proj_percentile, ceiling_percentile, salary_percentile,
      value_percentile, upside_percentile, overall_proj_percentile,
      is_slate_breaker, prev_week_points
    )),
    pct_complete = round(complete_features / total_players * 100, 1)
  )

print(sample_analysis)

cat("\n===== Per Week Breakdown =====\n")
weekly_breakdown <- historical_features %>%
  filter(!is.na(ownership)) %>%
  group_by(week, position) %>%
  summarise(
    n_players = n(),
    n_complete = sum(complete.cases(
      proj_percentile, ceiling_percentile, salary_percentile,
      prev_week_points
    )),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = position,
    values_from = c(n_players, n_complete),
    names_glue = "{position}_{.value}"
  )

print(weekly_breakdown)

# ===== Reality Check: Simple Baseline =====
cat("\n===== Baseline Comparison =====\n")
cat("Testing: Can we predict ownership just from salary?\n\n")

baseline_results <- list()
for (pos in c("QB", "RB", "WR", "TE")) {
  pos_data <- historical_features %>% 
    filter(position == pos, !is.na(ownership), !is.na(salary_percentile))
  
  if (nrow(pos_data) > 10) {
    # Simple model: just salary
    simple_model <- lm(ownership ~ salary_percentile, data = pos_data)
    
    baseline_results[[pos]] <- tibble(
      position = pos,
      salary_only_r2 = summary(simple_model)$r.squared
    )
  }
}

baseline_df <- bind_rows(baseline_results)
print(baseline_df)

cat("\nIf the complex model barely beats 'salary only', the extra features aren't helping much.\n")