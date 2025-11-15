# Lineup Optimization Functions
# Linear programming optimization for DFS lineups
# Enhanced with comprehensive debugging

library(lpSolve)

#' Generate multiple optimized lineups with variance
#' 
#' @param players Data frame with player information
#' @param num_lineups Number of lineups to generate
#' @param projection_col Column name for projections
#' @param salary_cap Maximum salary cap
#' @param variance_pct Percentage variance to apply to projections
#' @param min_unique Minimum number of unique players between consecutive lineups
#' @param locked_players Vector of player names to lock in all lineups
#' @param excluded_players Vector of player names to exclude from all lineups
#' @return List of lineup data frames
generate_lineups <- function(players, num_lineups, projection_col, 
                             salary_cap, variance_pct = 10, min_unique = 3,
                             locked_players = NULL, excluded_players = NULL) {
  
  cat("\n=== LINEUP GENERATION STARTED ===\n")
  cat("Parameters:\n")
  cat("  - Total players:", nrow(players), "\n")
  cat("  - Requested lineups:", num_lineups, "\n")
  cat("  - Projection column:", projection_col, "\n")
  cat("  - Salary cap:", salary_cap, "\n")
  cat("  - Variance:", variance_pct, "%\n")
  cat("  - Min unique:", min_unique, "\n")
  cat("  - Locked players:", ifelse(length(locked_players) > 0, 
                                    paste(locked_players, collapse = ", "), 
                                    "none"), "\n")
  cat("  - Excluded players:", ifelse(length(excluded_players) > 0, 
                                      paste(excluded_players, collapse = ", "), 
                                      "none"), "\n")
  
  # Verify projection column exists
  if (!projection_col %in% names(players)) {
    stop("Projection column '", projection_col, "' not found in player data. ",
         "Available columns: ", paste(names(players), collapse = ", "))
  }
  
  lineups <- list()
  lineup_signatures <- character(0)  # Track unique lineups
  
  # Only use user-specified excluded players
  all_excluded <- excluded_players %||% character(0)
  
  # Create a copy of players with base projections
  players_base <- players %>%
    mutate(base_projection = .data[[projection_col]])
  
  cat("Base projections set. Range:", 
      round(min(players_base$base_projection), 1), "-", 
      round(max(players_base$base_projection), 1), "\n")
  
  attempts <- 0
  max_attempts <- num_lineups * 50  # Allow many attempts to find unique lineups
  
  cat("\nStarting lineup generation loop...\n")
  
  while (length(lineups) < num_lineups && attempts < max_attempts) {
    attempts <- attempts + 1
    
    if (attempts %% 10 == 0) {
      cat("  Attempt", attempts, "- Generated", length(lineups), "lineups so far\n")
    }
    
    # Apply variance to projections for this lineup
    set.seed(1000 + attempts)  # Different seed for each attempt
    
    players_varied <- players_base %>%
      mutate(
        variance_multiplier = 1 + runif(n(), 
                                        min = -variance_pct/100, 
                                        max = variance_pct/100),
        varied_projection = base_projection * variance_multiplier
      )
    
    # Generate one lineup with varied projections
    lineup <- optimize_lineup(
      players = players_varied,
      projection_col = "varied_projection",
      salary_cap = salary_cap,
      locked_players = locked_players,
      excluded_players = all_excluded,
      debug = FALSE  # Set to TRUE for detailed optimization debug
    )
    
    if (is.null(lineup)) {
      if (attempts <= 5) {
        cat("  [WARNING] Attempt", attempts, "- No feasible lineup found\n")
      }
      next  # Skip this attempt, try again
    }
    
    # Create a unique signature for this lineup (sorted player names)
    lineup_signature <- paste(sort(lineup$player), collapse = "|")
    
    # Check if this is a duplicate
    if (lineup_signature %in% lineup_signatures) {
      if (attempts <= 20 && attempts %% 5 == 0) {
        cat("  [INFO] Duplicate lineup detected at attempt", attempts, "\n")
      }
      next  # Skip duplicate, try again with different variance
    }
    
    # Check minimum unique players constraint
    if (length(lineups) > 0 && min_unique > 0) {
      # Compare with most recent lineup
      last_lineup <- lineups[[length(lineups)]]
      shared_players <- sum(lineup$player %in% last_lineup$player)
      unique_players <- 9 - shared_players
      
      if (unique_players < min_unique) {
        if (attempts <= 20 && attempts %% 5 == 0) {
          cat("  [INFO] Not enough unique players (", unique_players, "<", min_unique, 
              ") at attempt", attempts, "\n")
        }
        next  # Not enough unique players, try again
      }
    }
    
    # Store the lineup with base projection (not varied)
    lineup <- lineup %>%
      select(-any_of(c("varied_projection", "variance_multiplier", "base_projection"))) %>%
      mutate(projection = players_base[[projection_col]][match(player, players_base$player)]) %>%
      # Ensure headshot fields, opponent, and home are present (join from base if needed)
      left_join(
        players_base %>% select(player, any_of(c("opponent", "home", "headshot_url", "team_bg_color"))),
        by = "player"
      ) %>%
      # Use coalesce to prefer joined values if lineup values are missing
      mutate(
        opponent = coalesce(opponent.y, opponent.x),
        home = coalesce(home.y, home.x),
        headshot_url = coalesce(headshot_url.y, headshot_url.x, "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png"),
        team_bg_color = coalesce(team_bg_color.y, team_bg_color.x, "#E0E0E0")
      ) %>%
      select(-any_of(c("opponent.x", "opponent.y", "home.x", "home.y", "headshot_url.x", "headshot_url.y", "team_bg_color.x", "team_bg_color.y")))
    
    # Accept this lineup
    lineups[[length(lineups) + 1]] <- lineup
    lineup_signatures <- c(lineup_signatures, lineup_signature)
    
    cat("  ✓ Lineup", length(lineups), "accepted (attempt", attempts, 
        ") - Total Proj:", round(sum(lineup$projection), 1), 
        "| Total Sal: $", sum(lineup$salary), "\n")
  }
  
  if (length(lineups) < num_lineups) {
    warning_msg <- sprintf(
      "Only generated %d of %d requested lineups after %d attempts (try increasing variance or reducing min_unique)", 
      length(lineups), num_lineups, attempts
    )
    cat("\n[WARNING]", warning_msg, "\n")
    warning(warning_msg)
  }
  
  cat("\n=== LINEUP GENERATION COMPLETE ===\n")
  cat("Generated", length(lineups), "unique lineups in", attempts, "attempts\n\n")
  
  lineups
}

#' Optimize a single lineup using linear programming
#' 
#' @param players Data frame with player information
#' @param projection_col Column name for projections
#' @param salary_cap Maximum salary cap
#' @param locked_players Vector of player names to lock
#' @param excluded_players Vector of player names to exclude
#' @param debug Print detailed debugging information
#' @return Data frame with optimized lineup or NULL if no solution
optimize_lineup <- function(players, projection_col, salary_cap,
                            locked_players = NULL, excluded_players = NULL,
                            debug = FALSE) {
  
  if (debug) {
    cat("\n--- Optimizing Single Lineup ---\n")
    cat("Starting players:", nrow(players), "\n")
  }
  
  # Filter available players
  available <- players
  
  if (!is.null(excluded_players) && length(excluded_players) > 0) {
    available <- available %>% filter(!(player %in% excluded_players))
    if (debug) {
      cat("After excluding", length(excluded_players), "players:", nrow(available), "remaining\n")
    }
  }
  
  n <- nrow(available)
  
  if (n == 0) {
    if (debug) cat("[ERROR] No available players after exclusions\n")
    return(NULL)
  }
  
  # Verify locked players are available
  if (!is.null(locked_players) && length(locked_players) > 0) {
    missing_locked <- setdiff(locked_players, available$player)
    if (length(missing_locked) > 0) {
      if (debug) {
        cat("[ERROR] Locked players not available:", paste(missing_locked, collapse = ", "), "\n")
      }
      return(NULL)
    }
  }
  
  # Objective: maximize projections
  objective <- available[[projection_col]]
  
  if (debug) {
    cat("Objective function (projections) range:", 
        round(min(objective), 1), "-", round(max(objective), 1), "\n")
  }
  
  # Position constraints
  constraint_matrix <- rbind(
    # QB = 1
    as.numeric(available$position == "QB"),
    # RB >= 2
    as.numeric(available$position == "RB"),
    # WR >= 3
    as.numeric(available$position == "WR"),
    # TE >= 1
    as.numeric(available$position == "TE"),
    # DST = 1
    as.numeric(available$position == "DST"),
    # FLEX (RB + WR + TE) >= 6 (includes regular positions)
    as.numeric(available$position %in% c("RB", "WR", "TE")),
    # Total roster = 9
    rep(1, n),
    # Salary <= cap
    available$salary
  )
  
  constraint_dirs <- c("==", ">=", ">=", ">=", "==", ">=", "==", "<=")
  constraint_rhs <- c(1, 2, 3, 1, 1, 6, 9, salary_cap)
  
  if (debug) {
    cat("\nPosition availability:\n")
    cat("  QB:", sum(available$position == "QB"), "\n")
    cat("  RB:", sum(available$position == "RB"), "\n")
    cat("  WR:", sum(available$position == "WR"), "\n")
    cat("  TE:", sum(available$position == "TE"), "\n")
    cat("  DST:", sum(available$position == "DST"), "\n")
    cat("Salary cap:", salary_cap, "\n")
  }
  
  # Add locked player constraints
  if (!is.null(locked_players) && length(locked_players) > 0) {
    if (debug) cat("Adding", length(locked_players), "locked player constraints\n")
    
    for (player in locked_players) {
      if (player %in% available$player) {
        constraint_matrix <- rbind(
          constraint_matrix,
          as.numeric(available$player == player)
        )
        constraint_dirs <- c(constraint_dirs, "==")
        constraint_rhs <- c(constraint_rhs, 1)
      }
    }
  }
  
  if (debug) {
    cat("\nConstraint matrix size:", nrow(constraint_matrix), "x", ncol(constraint_matrix), "\n")
    cat("Attempting to solve...\n")
  }
  
  # Solve
  solution <- lp(
    direction = "max",
    objective.in = objective,
    const.mat = constraint_matrix,
    const.dir = constraint_dirs,
    const.rhs = constraint_rhs,
    all.bin = TRUE
  )
  
  if (debug) {
    cat("Solution status:", solution$status, 
        ifelse(solution$status == 0, "(optimal)", "(no solution)"), "\n")
  }
  
  if (solution$status != 0) {
    if (debug) {
      cat("[ERROR] No feasible solution found\n")
      cat("This could be due to:\n")
      cat("  - Salary cap too restrictive\n")
      cat("  - Not enough players at required positions\n")
      cat("  - Locked players exceed salary cap\n")
    }
    return(NULL)
  }
  
  # Extract lineup
  lineup <- available[solution$solution == 1, ] %>%
    mutate(
      projection = .data[[projection_col]],
      value = projection / salary
    ) %>%
    select(player, position, team, salary, projection, value, 
           any_of(c("opponent", "home", "headshot_url", "team_bg_color", "varied_projection", "variance_multiplier", "base_projection"))) %>%
    arrange(match(position, c("QB", "RB", "WR", "TE", "DST")))
  
  if (debug) {
    cat("\n✓ Lineup found:\n")
    cat("  Total projection:", round(sum(lineup$projection), 1), "\n")
    cat("  Total salary: $", sum(lineup$salary), "/", salary_cap, 
        "(", round(sum(lineup$salary)/salary_cap*100, 1), "%)\n")
    cat("  Players:\n")
    for (i in 1:nrow(lineup)) {
      cat(sprintf("    %s (%s) - $%.1f - %.1f pts\n", 
                  lineup$player[i], lineup$position[i], 
                  lineup$salary[i], lineup$projection[i]))
    }
  }
  
  lineup
}