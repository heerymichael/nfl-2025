library(tidyverse)
library(janitor)

# ===== LOAD DATA =====
cat("Loading historical data...\n")
combined_data <- read_csv("combined_projections_ownership_weeks_1_6.csv", show_col_types = FALSE)

# ===== CREATE FEATURES =====
cat("Creating features...\n")

enhanced_features <- combined_data %>%
  filter(!is.na(ownership)) %>%
  group_by(week, position) %>%
  mutate(
    # Basic value
    value = full_ppr_proj / (salary / 1000),
    
    # Ceiling features
    ceiling_upside = dk_ceiling - full_ppr_proj,
    ceiling_multiplier = dk_ceiling / full_ppr_proj,
    
    # Price buckets
    is_expensive = case_when(
      position == "RB" ~ salary >= 14000000,
      position == "WR" ~ salary >= 12000000,
      position == "TE" ~ salary >= 10000000,
      TRUE ~ FALSE
    ),
    is_cheap = salary < 9000000
  ) %>%
  ungroup() %>%
  # Add previous week data
  arrange(player, week) %>%
  group_by(player) %>%
  mutate(prev_week_points = lag(actual_points)) %>%
  ungroup()

# ===== ANALYSIS BEGINS =====

cat("\n===== CROSS-POSITION VALUE DEPENDENCIES =====\n")
cat("How does value in other positions affect RB ownership?\n\n")

cat("HYPOTHESES:\n")
cat("H1: When WR/TE value is HIGH (cheap + good) → Salary freed up → MORE expensive RB ownership\n")
cat("H2: When WR/TE value is LOW (expensive) → Salary constrained → LESS expensive RB ownership\n")
cat("H3: When one position has many good options → People stack that position → Others get less ownership\n\n")

# ===== STEP 1: Create Position-Level Value Metrics per Week =====

position_weekly_metrics <- enhanced_features %>%
  group_by(week, position) %>%
  summarise(
    # Value metrics
    median_value = median(value, na.rm = TRUE),
    mean_value = mean(value, na.rm = TRUE),
    max_value = max(value, na.rm = TRUE),
    top3_avg_value = mean(sort(value, decreasing = TRUE)[1:min(3, n())], na.rm = TRUE),
    
    # Projection metrics
    median_proj = median(full_ppr_proj, na.rm = TRUE),
    max_proj = max(full_ppr_proj, na.rm = TRUE),
    
    # Salary metrics
    median_salary = median(salary, na.rm = TRUE),
    
    # Value concentration (how many good options?)
    n_good_value = sum(value >= quantile(value, 0.7, na.rm = TRUE), na.rm = TRUE),
    
    .groups = "drop"
  )

# ===== STEP 2: Create Wide Format with All Positions =====

position_wide <- position_weekly_metrics %>%
  select(week, position, median_value, max_value, top3_avg_value, 
         median_proj, median_salary, n_good_value) %>%
  pivot_wider(
    names_from = position,
    values_from = c(median_value, max_value, top3_avg_value, 
                    median_proj, median_salary, n_good_value),
    names_sep = "_"
  )

cat("===== Weekly Position Value Summary =====\n")
print(position_wide %>% select(week, starts_with("median_value")))

# ===== STEP 3: Join RBs with Other Position Context =====

rb_with_context <- enhanced_features %>%
  filter(position == "RB") %>%
  left_join(position_wide, by = "week")

# ===== STEP 4: Test H1 & H2 - Salary Complementarity =====

cat("\n\n===== HYPOTHESIS 1 & 2: Salary Complementarity =====\n")
cat("Does good WR/TE value free up salary for expensive RBs?\n\n")

# Split RBs by salary tier
expensive_rbs <- rb_with_context %>% filter(is_expensive)
mid_rbs <- rb_with_context %>% filter(!is_expensive & !is_cheap)
cheap_rbs <- rb_with_context %>% filter(is_cheap)

cat("For EXPENSIVE RBs ($14M+):\n")
cat(sprintf("  n = %d players\n", nrow(expensive_rbs)))
cat(sprintf("  Correlation with WR median value: %.3f\n",
            cor(expensive_rbs$median_value_WR, expensive_rbs$ownership, use = "complete.obs")))
cat(sprintf("  Correlation with TE median value: %.3f\n",
            cor(expensive_rbs$median_value_TE, expensive_rbs$ownership, use = "complete.obs")))
cat(sprintf("  Correlation with WR median salary: %.3f\n",
            cor(expensive_rbs$median_salary_WR, expensive_rbs$ownership, use = "complete.obs")))

if (nrow(expensive_rbs) > 3) {
  wr_cor_exp <- cor(expensive_rbs$median_value_WR, expensive_rbs$ownership, use = "complete.obs")
  if (!is.na(wr_cor_exp)) {
    if (wr_cor_exp > 0.3) {
      cat("  ✓ POSITIVE correlation: High WR value → MORE expensive RB ownership (salary freed up)\n")
    } else if (wr_cor_exp < -0.3) {
      cat("  ✗ NEGATIVE correlation: High WR value → LESS expensive RB ownership (unexpected!)\n")
    } else {
      cat("  → Weak correlation: Expensive RBs picked independently of WR value\n")
    }
  }
}

cat("\nFor MID-PRICE RBs ($9-14M):\n")
cat(sprintf("  n = %d players\n", nrow(mid_rbs)))
cat(sprintf("  Correlation with WR median value: %.3f\n",
            cor(mid_rbs$median_value_WR, mid_rbs$ownership, use = "complete.obs")))

cat("\nFor CHEAP RBs (<$9M):\n")
cat(sprintf("  n = %d players\n", nrow(cheap_rbs)))
cat(sprintf("  Correlation with WR median value: %.3f\n",
            cor(cheap_rbs$median_value_WR, cheap_rbs$ownership, use = "complete.obs")))

# Test with WR salary instead of value
cat("\n--- Testing with WR SALARY (inverse logic) ---\n")
cat("When WRs are EXPENSIVE (high median salary), do people punt at RB?\n\n")

cat("For EXPENSIVE RBs:\n")
cat(sprintf("  Correlation with WR median SALARY: %.3f\n",
            cor(expensive_rbs$median_salary_WR, expensive_rbs$ownership, use = "complete.obs")))

if (nrow(expensive_rbs) > 3) {
  sal_cor <- cor(expensive_rbs$median_salary_WR, expensive_rbs$ownership, use = "complete.obs")
  if (!is.na(sal_cor)) {
    if (sal_cor < -0.3) {
      cat("  ✓ NEGATIVE correlation: Expensive WRs → LESS expensive RB ownership (salary constraint!)\n")
    } else if (sal_cor > 0.3) {
      cat("  ✗ POSITIVE correlation: Expensive WRs → MORE expensive RB ownership (unexpected!)\n")
    } else {
      cat("  → Weak correlation: No clear salary constraint\n")
    }
  }
}

# ===== STEP 5: Scenario-Based Analysis =====

cat("\n\n===== SCENARIO ANALYSIS =====\n")

# Scenario 1: Strong WR value weeks
strong_wr_value <- rb_with_context %>%
  filter(median_value_WR >= quantile(median_value_WR, 0.6, na.rm = TRUE))

weak_wr_value <- rb_with_context %>%
  filter(median_value_WR <= quantile(median_value_WR, 0.4, na.rm = TRUE))

cat("\nScenario 1: When WR value is STRONG (top 40% of weeks):\n")
cat(sprintf("  Average expensive RB ownership: %.2f%%\n",
            mean(strong_wr_value$ownership[strong_wr_value$is_expensive], na.rm = TRUE) * 100))
cat(sprintf("  Average cheap RB ownership: %.2f%%\n",
            mean(strong_wr_value$ownership[strong_wr_value$is_cheap], na.rm = TRUE) * 100))

cat("\nScenario 2: When WR value is WEAK (bottom 40% of weeks):\n")
cat(sprintf("  Average expensive RB ownership: %.2f%%\n",
            mean(weak_wr_value$ownership[weak_wr_value$is_expensive], na.rm = TRUE) * 100))
cat(sprintf("  Average cheap RB ownership: %.2f%%\n",
            mean(weak_wr_value$ownership[weak_wr_value$is_cheap], na.rm = TRUE) * 100))

# Calculate the difference
exp_rb_strong_wr <- mean(strong_wr_value$ownership[strong_wr_value$is_expensive], na.rm = TRUE)
exp_rb_weak_wr <- mean(weak_wr_value$ownership[weak_wr_value$is_expensive], na.rm = TRUE)

if (!is.na(exp_rb_strong_wr) & !is.na(exp_rb_weak_wr)) {
  exp_rb_diff <- exp_rb_strong_wr - exp_rb_weak_wr
  cat(sprintf("\nDifference for expensive RBs: %.2f percentage points\n", exp_rb_diff * 100))
  
  if (exp_rb_diff > 0.02) {
    cat("✓ Expensive RBs get MORE ownership when WR value is strong (salary freed up!)\n")
  } else if (exp_rb_diff < -0.02) {
    cat("✗ Expensive RBs get LESS ownership when WR value is strong (unexpected)\n")
  } else {
    cat("→ Minimal difference - no clear salary complementarity effect\n")
  }
}

# ===== STEP 6: QB Impact =====

cat("\n\n===== QB SALARY IMPACT =====\n")
cat("Do expensive QBs force punts at RB?\n\n")

expensive_qb_weeks <- rb_with_context %>%
  filter(median_salary_QB >= quantile(median_salary_QB, 0.6, na.rm = TRUE))

cheap_qb_weeks <- rb_with_context %>%
  filter(median_salary_QB <= quantile(median_salary_QB, 0.4, na.rm = TRUE))

cat("When QB salaries are HIGH:\n")
cat(sprintf("  Average expensive RB ownership: %.2f%%\n",
            mean(expensive_qb_weeks$ownership[expensive_qb_weeks$is_expensive], na.rm = TRUE) * 100))

cat("\nWhen QB salaries are LOW:\n")
cat(sprintf("  Average expensive RB ownership: %.2f%%\n",
            mean(cheap_qb_weeks$ownership[cheap_qb_weeks$is_expensive], na.rm = TRUE) * 100))

qb_diff <- mean(expensive_qb_weeks$ownership[expensive_qb_weeks$is_expensive], na.rm = TRUE) -
  mean(cheap_qb_weeks$ownership[cheap_qb_weeks$is_expensive], na.rm = TRUE)

if (!is.na(qb_diff)) {
  cat(sprintf("\nDifference: %.2f percentage points\n", qb_diff * 100))
  if (qb_diff < -0.02) {
    cat("✓ Expensive QBs DO reduce expensive RB ownership (salary constraint!)\n")
  } else {
    cat("→ No clear QB salary impact on RB ownership\n")
  }
}

# ===== STEP 7: Reverse Test - WR Ownership =====

cat("\n\n===== REVERSE TEST: WR Ownership vs RB Value =====\n")

wr_with_context <- enhanced_features %>%
  filter(position == "WR") %>%
  left_join(position_wide, by = "week")

expensive_wrs <- wr_with_context %>% filter(is_expensive)
cheap_wrs <- wr_with_context %>% filter(is_cheap)

cat("\nFor EXPENSIVE WRs ($12M+):\n")
cat(sprintf("  n = %d players\n", nrow(expensive_wrs)))
cat(sprintf("  Correlation with RB median value: %.3f\n",
            cor(expensive_wrs$median_value_RB, expensive_wrs$ownership, use = "complete.obs")))

cat("\nFor CHEAP WRs (<$9M):\n")
cat(sprintf("  n = %d players\n", nrow(cheap_wrs)))
cat(sprintf("  Correlation with RB median value: %.3f\n",
            cor(cheap_wrs$median_value_RB, cheap_wrs$ownership, use = "complete.obs")))

# ===== STEP 8: Summary =====

cat("\n\n===== SUMMARY OF FINDINGS =====\n\n")

if (nrow(expensive_rbs) > 3) {
  wr_val_cor <- cor(expensive_rbs$median_value_WR, expensive_rbs$ownership, use = "complete.obs")
  wr_sal_cor <- cor(expensive_rbs$median_salary_WR, expensive_rbs$ownership, use = "complete.obs")
  
  cat("1. SALARY COMPLEMENTARITY:\n")
  if (!is.na(wr_val_cor) & !is.na(wr_sal_cor)) {
    if (abs(wr_val_cor) > 0.2 | abs(wr_sal_cor) > 0.2) {
      cat(sprintf("   ✓ DETECTED: WR metrics correlate with expensive RB ownership\n"))
      cat(sprintf("     - WR value correlation: %.3f\n", wr_val_cor))
      cat(sprintf("     - WR salary correlation: %.3f\n", wr_sal_cor))
      
      if (wr_val_cor > 0.2) {
        cat("   → Interpretation: Good WR value = More expensive RB ownership\n")
      }
      if (wr_sal_cor < -0.2) {
        cat("   → Interpretation: Expensive WRs = Less expensive RB ownership\n")
      }
    } else {
      cat("   ✗ NOT DETECTED: RB ownership appears independent of WR value/salary\n")
      cat("   → People pick RBs in isolation, salary cap not binding\n")
    }
  }
}

cat("\n2. PRACTICAL IMPLICATIONS:\n")
cat("   - If complementarity exists: Look for weeks with cheap, good WRs to play expensive RBs\n")
cat("   - If no relationship: Focus only on RB value, ignore other positions\n")
cat("   - Check if YOUR strategy differs from field tendencies for edge\n")

cat("\n\nAnalysis complete!\n")