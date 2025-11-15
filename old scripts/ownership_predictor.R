library(tidyverse)

# Assuming realistic_features is already loaded

cat("===== ENHANCED OWNERSHIP MODEL =====\n")
cat("Testing ceiling projections and advanced features\n\n")

# ===== STEP 1: Create Advanced Features =====

enhanced_features <- realistic_features %>%
  group_by(week, position) %>%
  mutate(
    # === CEILING-BASED FEATURES ===
    
    # 1. Ceiling relative to projection (boom/bust factor)
    ceiling_multiplier = dk_ceiling / full_ppr_proj,
    
    # 2. Absolute ceiling level (raw tournament appeal)
    ceiling_rank = rank(-dk_ceiling, ties.method = "min"),
    is_ceiling_alpha = dk_ceiling >= max(dk_ceiling, na.rm = TRUE) * 0.95,
    
    # 3. Ceiling value (ceiling per $1K)
    ceiling_value = dk_ceiling / (salary / 1000),
    
    # 4. Ceiling gap from top (is there a clear ceiling play?)
    ceiling_gap_from_top = max(dk_ceiling, na.rm = TRUE) - dk_ceiling,
    
    # 5. Variance proxy (high upside = boom/bust)
    variance_proxy = (dk_ceiling - full_ppr_proj) / full_ppr_proj,
    
    # === FLOOR-BASED FEATURES ===
    # Players care about floor too (especially in cash games)
    
    # 6. Implied floor (projection - half of upside)
    implied_floor = full_ppr_proj - (dk_ceiling - full_ppr_proj) * 0.5,
    floor_per_1k = implied_floor / (salary / 1000),
    
    # === VALUE CONCENTRATION ===
    
    # 7. How many "good value" plays exist? (more options = ownership spreads)
    n_good_value = sum(value >= quantile(value, 0.7, na.rm = TRUE), na.rm = TRUE),
    value_concentration = n_good_value / n(),
    
    # 8. Is this player a "value outlier"? (way better than next best)
    next_best_value = sort(value, decreasing = TRUE)[min(2, n())],
    value_alpha_gap = value - next_best_value,
    
    # === SLATE STRENGTH ===
    
    # 9. How strong is this slate overall? (affects ownership distribution)
    slate_ceiling_avg = mean(dk_ceiling, na.rm = TRUE),
    slate_quality = slate_top_proj / slate_avg_proj,  # ratio of top to average
    
    # 10. Position scarcity (fewer good options = concentrate on the top)
    n_viable_options = sum(full_ppr_proj >= quantile(full_ppr_proj, 0.6, na.rm = TRUE), 
                           na.rm = TRUE),
    
    # === PRICING EFFICIENCY ===
    
    # 11. Is this player "mispriced"? (great value = ownership magnet)
    expected_salary = median(salary / full_ppr_proj, na.rm = TRUE) * full_ppr_proj,
    salary_discount = expected_salary - salary,  # positive = underpriced
    
    # 12. Ceiling efficiency (ceiling relative to price point)
    ceiling_efficiency = dk_ceiling / salary * 1000000
    
  ) %>%
  ungroup() %>%
  
  # === CROSS-POSITION FEATURES ===
  group_by(week) %>%
  mutate(
    # 13. Overall ceiling rank (how does ceiling compare across ALL positions?)
    overall_ceiling_rank = rank(-dk_ceiling, ties.method = "min"),
    is_slate_ceiling_leader = dk_ceiling >= max(dk_ceiling, na.rm = TRUE) * 0.98,
    
    # 14. Is this the best tournament play on the slate?
    best_ceiling_value = dk_ceiling / salary,
    is_best_gpp_play = best_ceiling_value >= max(best_ceiling_value, na.rm = TRUE) * 0.95
  ) %>%
  ungroup()

# ===== STEP 2: Correlation Analysis - What Actually Matters? =====

cat("\n===== Feature Correlation Analysis =====\n")

for (pos in c("QB", "RB", "WR", "TE")) {
  pos_data <- enhanced_features %>% 
    filter(position == pos, !is.na(ownership))
  
  if (nrow(pos_data) < 20) next
  
  cat(sprintf("\n%s - Top Correlations with Ownership:\n", pos))
  
  # Calculate correlations for all numeric features
  feature_cors <- tibble(
    feature = c(
      "Projection", "Salary", "Value", "Ceiling", 
      "Ceiling Upside", "Ceiling Multiplier", "Ceiling Value",
      "Gap from Top", "Ceiling Gap from Top", "Variance Proxy",
      "Is Top Proj", "Is Ceiling Alpha", "Prev Week Points",
      "Value Alpha Gap", "Salary Discount", "Ceiling Efficiency"
    ),
    correlation = c(
      cor(pos_data$full_ppr_proj, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$salary, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$value, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$dk_ceiling, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$ceiling_upside, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$ceiling_multiplier, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$ceiling_value, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$proj_gap_from_top, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$ceiling_gap_from_top, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$variance_proxy, pos_data$ownership, use = "complete.obs"),
      cor(as.numeric(pos_data$is_top_proj), pos_data$ownership, use = "complete.obs"),
      cor(as.numeric(pos_data$is_ceiling_alpha), pos_data$ownership, use = "complete.obs"),
      cor(pos_data$prev_week_points, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$value_alpha_gap, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$salary_discount, pos_data$ownership, use = "complete.obs"),
      cor(pos_data$ceiling_efficiency, pos_data$ownership, use = "complete.obs")
    )
  ) %>%
    arrange(desc(abs(correlation))) %>%
    filter(!is.na(correlation)) %>%
    head(10)
  
  print(feature_cors)
}

# ===== STEP 3: Build Enhanced Models =====

cat("\n\n===== Enhanced Models with Ceiling Features =====\n")

enhanced_models <- list()

for (pos in c("QB", "RB", "WR", "TE")) {
  pos_data <- enhanced_features %>% 
    filter(position == pos, !is.na(ownership))
  
  if (nrow(pos_data) < 30) {
    cat(sprintf("\n%s: Not enough data\n", pos))
    next
  }
  
  # Enhanced model with ceiling features
  model <- lm(
    ownership ~ 
      # Base features
      full_ppr_proj + 
      value + 
      salary +
      
      # Ceiling features
      dk_ceiling +
      ceiling_value +
      ceiling_multiplier +
      is_ceiling_alpha +
      
      # Gap features
      proj_gap_from_top +
      ceiling_gap_from_top +
      value_alpha_gap +
      
      # Context features
      prev_week_points +
      is_top_proj +
      is_top_value +
      salary_discount,
    
    data = pos_data
  )
  
  enhanced_models[[pos]] <- model
  
  cat(sprintf("\n===== %s Enhanced Model =====\n", pos))
  cat(sprintf("Sample size: %d\n", sum(complete.cases(model.frame(model)))))
  cat(sprintf("R-squared: %.3f\n", summary(model)$r.squared))
  
  # Show significant predictors
  coefs <- summary(model)$coefficients
  sig_idx <- which(coefs[, "Pr(>|t|)"] < 0.1)
  
  if (length(sig_idx) > 1) {
    cat("\nSignificant predictors (p < 0.10):\n")
    sig_coefs <- coefs[sig_idx, c("Estimate", "Pr(>|t|)")]
    sig_coefs <- sig_coefs[order(sig_coefs[, "Pr(>|t|)"], decreasing = FALSE), ]
    print(head(sig_coefs[-1, ], 5))  # Top 5 most significant
  }
}

# ===== STEP 4: Cross-Validation Comparison =====

cat("\n\n===== Cross-Validation: All Model Versions =====\n")

cv_full_comparison <- function(data, test_weeks) {
  train_data <- data %>% filter(!week %in% test_weeks)
  test_data <- data %>% filter(week %in% test_weeks)
  
  results <- list()
  
  for (pos in c("QB", "RB", "WR", "TE")) {
    train_pos <- train_data %>% filter(position == pos)
    test_pos <- test_data %>% filter(position == pos)
    
    if (nrow(train_pos) < 20 || nrow(test_pos) < 5) next
    
    # Model 1: Percentile (baseline)
    m1 <- lm(ownership ~ proj_percentile + salary_percentile + value_percentile + 
               prev_week_points, data = train_pos)
    
    # Model 2: Realistic (raw values)
    m2 <- lm(ownership ~ full_ppr_proj + value + salary + proj_gap_from_top + 
               prev_week_points + is_top_proj, data = train_pos)
    
    # Model 3: Enhanced (with ceiling)
    m3 <- lm(ownership ~ full_ppr_proj + value + salary + dk_ceiling + 
               ceiling_value + proj_gap_from_top + ceiling_gap_from_top +
               prev_week_points + is_top_proj + is_ceiling_alpha, data = train_pos)
    
    # Predict
    test_pos$pred_pct <- predict(m1, newdata = test_pos)
    test_pos$pred_real <- predict(m2, newdata = test_pos)
    test_pos$pred_enh <- predict(m3, newdata = test_pos)
    
    complete <- test_pos %>% 
      filter(!is.na(pred_pct), !is.na(pred_real), !is.na(pred_enh), !is.na(ownership))
    
    if (nrow(complete) > 0) {
      results[[pos]] <- tibble(
        position = pos,
        n_test = nrow(complete),
        percentile_r2 = cor(complete$ownership, complete$pred_pct)^2,
        realistic_r2 = cor(complete$ownership, complete$pred_real)^2,
        enhanced_r2 = cor(complete$ownership, complete$pred_enh)^2
      )
    }
  }
  
  bind_rows(results)
}

cv_all <- bind_rows(
  cv_full_comparison(enhanced_features, 5),
  cv_full_comparison(enhanced_features, 4),
  cv_full_comparison(enhanced_features, 3)
) %>%
  group_by(position) %>%
  summarise(
    percentile_r2 = mean(percentile_r2, na.rm = TRUE),
    realistic_r2 = mean(realistic_r2, na.rm = TRUE),
    enhanced_r2 = mean(enhanced_r2, na.rm = TRUE),
    improvement = enhanced_r2 - realistic_r2,
    n_tests = n()
  )

cat("\n")
print(cv_all)

cat("\n===== Key Findings =====\n")
cat("Does adding ceiling features improve predictions?\n")
cat("- If 'improvement' > 0.02: YES, ceiling helps\n")
cat("- If 'improvement' ≈ 0: Ceiling adds no value\n")
cat("- If 'improvement' < 0: Ceiling causes overfitting\n")

# ===== STEP 5: Practical Recommendations =====

cat("\n\n===== PRACTICAL INSIGHTS =====\n")

for (pos in c("RB", "WR")) {  # Focus on usable positions
  pos_data <- enhanced_features %>% 
    filter(position == pos, !is.na(ownership))
  
  if (nrow(pos_data) > 20) {
    cat(sprintf("\n%s Strategy:\n", pos))
    
    # High ceiling vs high ownership
    high_ceiling <- pos_data %>% 
      filter(dk_ceiling >= quantile(dk_ceiling, 0.8, na.rm = TRUE))
    
    cat(sprintf("- Players with top 20%% ceiling average %.1f%% ownership\n", 
                mean(high_ceiling$ownership, na.rm = TRUE)))
    
    # High variance plays
    high_var <- pos_data %>%
      filter(variance_proxy >= quantile(variance_proxy, 0.8, na.rm = TRUE))
    
    cat(sprintf("- High variance (boom/bust) players average %.1f%% ownership\n",
                mean(high_var$ownership, na.rm = TRUE)))
    
    # Ceiling alpha
    ceiling_alpha <- pos_data %>%
      filter(is_ceiling_alpha == TRUE)
    
    cat(sprintf("- Ceiling leaders average %.1f%% ownership\n",
                mean(ceiling_alpha$ownership, na.rm = TRUE)))
  }
}

cat("\n===== CONCLUSION =====\n")
cat("Use the model version with the highest out-of-sample R² for each position!\n")