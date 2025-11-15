library(tidyverse)

cat("===== TRUE FLEX POSITION ANALYSIS =====\n")
cat("Accounting for required roster spots\n\n")

# ===== ROSTER REQUIREMENTS =====
cat("Roster Requirements:\n")
cat("- QB: 1 (not flex eligible)\n")
cat("- RB: 2 required\n")
cat("- WR: 3 required\n")
cat("- TE: 1 required\n")
cat("- FLEX: 1 (can be RB, WR, or TE)\n")
cat("- DST: 1 (not flex eligible)\n\n")

# ===== STEP 1: Calculate Total Ownership by Position =====

position_totals <- enhanced_features %>%
  filter(!is.na(ownership)) %>%
  group_by(week, position) %>%
  summarise(
    total_ownership = sum(ownership, na.rm = TRUE),
    n_players = n(),
    avg_ownership = mean(ownership, na.rm = TRUE),
    median_ownership = median(ownership, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(position %in% c("RB", "WR", "TE"))

cat("===== Total Ownership by Position =====\n")
print(position_totals)

# ===== STEP 2: Calculate Expected "Required" Ownership =====

# Assuming 100 lineups (for easy percentage math)
TOTAL_LINEUPS <- 100

roster_requirements <- tibble(
  position = c("RB", "WR", "TE"),
  required_slots = c(2, 3, 1),
  required_ownership = required_slots * TOTAL_LINEUPS  # If evenly distributed
)

cat("\n\n===== Expected Ownership from Required Slots =====\n")
cat("If 100 lineups and ownership evenly distributed:\n")
print(roster_requirements)

# ===== STEP 3: Calculate Flex Usage =====

flex_analysis_true <- position_totals %>%
  left_join(roster_requirements, by = "position") %>%
  mutate(
    # Excess ownership = actual - required minimum
    excess_ownership = total_ownership - required_ownership,
    
    # This excess must be from flex spots
    flex_usage = pmax(0, excess_ownership),
    
    # What % of flex spots did this position get?
    # Note: Total flex spots = TOTAL_LINEUPS (one flex per lineup)
    flex_usage_pct = flex_usage / TOTAL_LINEUPS
  )

cat("\n\n===== FLEX POSITION USAGE =====\n")
flex_summary <- flex_analysis_true %>%
  select(week, position, total_ownership, required_ownership, 
         flex_usage, flex_usage_pct) %>%
  arrange(week, desc(flex_usage_pct))

print(flex_summary)

# ===== STEP 4: Weekly Flex Distribution =====

cat("\n\n===== Weekly Flex Distribution (% of Flex Spots) =====\n")

weekly_flex_dist <- flex_analysis_true %>%
  group_by(week) %>%
  mutate(
    flex_share = flex_usage / sum(flex_usage),
    total_flex = sum(flex_usage)
  ) %>%
  select(week, position, flex_share, flex_usage_pct) %>%
  arrange(week, desc(flex_share))

for (w in unique(weekly_flex_dist$week)) {
  cat(sprintf("\n--- Week %d ---\n", w))
  week_data <- weekly_flex_dist %>% filter(week == w)
  
  week_formatted <- week_data %>%
    mutate(
      flex_share_pct = sprintf("%.1f%%", flex_share * 100),
      flex_usage_pct_fmt = sprintf("%.1f%%", flex_usage_pct * 100)
    ) %>%
    select(position, flex_share_pct, flex_usage_pct_fmt)
  
  print(week_formatted)
  
  # Check if it adds to 100%
  total_flex <- sum(week_data$flex_usage, na.rm = TRUE)
  cat(sprintf("Total flex usage: %.1f (should be ~100 for 100 lineups)\n", total_flex))
}

# ===== STEP 5: Position-Specific Analysis =====

cat("\n\n===== FLEX USAGE BY POSITION =====\n")

flex_by_position <- flex_analysis_true %>%
  group_by(position) %>%
  summarise(
    avg_flex_usage_pct = mean(flex_usage_pct, na.rm = TRUE),
    min_flex_usage = min(flex_usage_pct, na.rm = TRUE),
    max_flex_usage = max(flex_usage_pct, na.rm = TRUE),
    n_weeks = n()
  ) %>%
  arrange(desc(avg_flex_usage_pct))

cat("\nAverage Flex Usage Across All Weeks:\n")
print(flex_by_position)

# ===== STEP 6: Correlate Flex Usage with Position Strength =====

cat("\n\n===== What Drives Flex Selection? =====\n")

# Get position strength metrics
position_strength <- enhanced_features %>%
  filter(!is.na(ownership)) %>%
  group_by(week, position) %>%
  summarise(
    median_proj = median(full_ppr_proj, na.rm = TRUE),
    median_ceiling = median(dk_ceiling, na.rm = TRUE),
    median_value = median(value, na.rm = TRUE),
    max_proj = max(full_ppr_proj, na.rm = TRUE),
    max_ceiling = max(dk_ceiling, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(position %in% c("RB", "WR", "TE"))

# Join with flex usage
flex_with_strength <- flex_analysis_true %>%
  left_join(position_strength, by = c("week", "position"))

# Calculate relative strength vs other flex positions
flex_with_strength <- flex_with_strength %>%
  group_by(week) %>%
  mutate(
    is_best_median_value = median_value == max(median_value, na.rm = TRUE),
    is_best_median_proj = median_proj == max(median_proj, na.rm = TRUE),
    is_best_max_ceiling = max_ceiling == max(max_ceiling, na.rm = TRUE),
    rel_median_value = median_value / max(median_value, na.rm = TRUE)
  ) %>%
  ungroup()

# Correlations
for (pos in c("RB", "WR", "TE")) {
  pos_data <- flex_with_strength %>% filter(position == pos)
  
  cat(sprintf("\n%s Flex Usage Correlations:\n", pos))
  
  cors <- tibble(
    metric = c(
      "Median Value",
      "Median Projection",
      "Median Ceiling",
      "Max Projection",
      "Max Ceiling"
    ),
    correlation = c(
      cor(pos_data$median_value, pos_data$flex_usage_pct, use = "complete.obs"),
      cor(pos_data$median_proj, pos_data$flex_usage_pct, use = "complete.obs"),
      cor(pos_data$median_ceiling, pos_data$flex_usage_pct, use = "complete.obs"),
      cor(pos_data$max_proj, pos_data$flex_usage_pct, use = "complete.obs"),
      cor(pos_data$max_ceiling, pos_data$flex_usage_pct, use = "complete.obs")
    )
  ) %>%
    arrange(desc(abs(correlation)))
  
  print(cors)
}

# ===== STEP 7: When Position is "Best", How Often is it in Flex? =====

cat("\n\n===== Flex Usage When Position is 'Best' =====\n")

best_position_flex <- flex_with_strength %>%
  filter(is_best_median_value) %>%
  group_by(position) %>%
  summarise(
    avg_flex_usage_when_best = mean(flex_usage_pct, na.rm = TRUE),
    n_times_best = n()
  )

cat("\nWhen a position has the best median value:\n")
print(best_position_flex)

# ===== STEP 8: Validation Check =====

cat("\n\n===== VALIDATION CHECK =====\n")

validation <- flex_analysis_true %>%
  group_by(week) %>%
  summarise(
    total_flex_usage = sum(flex_usage, na.rm = TRUE),
    total_ownership_all = sum(total_ownership, na.rm = TRUE)
  )

cat("\nTotal flex usage per week (should be ~100 if our math is right):\n")
print(validation)

# Average validation
avg_flex <- mean(validation$total_flex_usage, na.rm = TRUE)
if (abs(avg_flex - 100) < 10) {
  cat(sprintf("\n✓ Validation PASSED: Average flex usage = %.1f (close to 100)\n", avg_flex))
} else {
  cat(sprintf("\n✗ Validation FAILED: Average flex usage = %.1f (should be ~100)\n", avg_flex))
  cat("This suggests our ownership data or assumptions are off.\n")
}

# ===== STEP 9: Strategic Insights =====

cat("\n\n===== STRATEGIC INSIGHTS =====\n")

# Calculate which position gets neglected
neglected <- flex_analysis_true %>%
  group_by(week) %>%
  arrange(week, flex_usage_pct) %>%
  slice(1) %>%
  ungroup()

cat("\nMost neglected flex position each week:\n")
neglected_summary <- neglected %>%
  select(week, position, flex_usage_pct) %>%
  mutate(flex_usage_pct = sprintf("%.1f%%", flex_usage_pct * 100))

print(neglected_summary)

# Position that gets neglected most often
neglect_count <- neglected %>%
  count(position, name = "n_weeks_least_used")

cat("\n")
print(neglect_count)

cat("\n===== CONCLUSION =====\n")
cat("This shows TRUE flex position selection after accounting for required slots.\n")
cat("Use this to identify:\n")
cat("1. Which position actually fills flex spots (not just total ownership)\n")
cat("2. Contrarian flex opportunities (underused position with good value)\n")
cat("3. Field tendencies (e.g., do they always flex WR regardless of value?)\n")