# Utility Functions
# Helper functions for the DFS Optimizer app

#' Null coalescing operator
#' @param a First value
#' @param b Fallback value if a is NULL or empty
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) b else a
}

#' Format salary for display
#' @param salary Numeric salary value
#' @return Formatted string
format_salary <- function(salary) {
  sprintf("$%s", format(salary, big.mark = ","))
}

#' Format projection for display
#' @param projection Numeric projection value
#' @return Formatted string
format_projection <- function(projection) {
  sprintf("%.1f", projection)
}

#' Create player headshot HTML element
#' @param headshot_url URL to player headshot image
#' @param team_color Background color (hex)
#' @param size Size of container ("small" for lineup cards, "normal" for exposure cards)
#' @param position Player position (to detect DST)
#' @param team Team abbreviation (for DST logo)
#' @return HTML div with circular headshot
create_headshot_html <- function(headshot_url, team_color, size = "normal", position = NULL, team = NULL) {
  
  container_class <- if (size == "small") "lineup-player-headshot-container" else "player-headshot-container"
  img_class <- if (size == "small") "lineup-player-headshot" else "player-headshot"
  
  # Default values if missing
  team_color <- team_color %||% "#E0E0E0"
  
  # Use team logo for DST positions
  if (!is.null(position) && position == "DST" && !is.null(team)) {
    headshot_url <- sprintf("logos/%s.webp", team)
  } else {
    headshot_url <- headshot_url %||% "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png"
  }
  
  div(class = container_class,
      style = sprintf("background-color: %s; border-radius: 50%%;", team_color),
      tags$img(src = headshot_url, class = img_class, 
               onerror = "this.src='https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png'")
  )
}

#' Create matchup display HTML
#' @param team Player's team
#' @param opponent Opponent team  
#' @param home Is player's team at home (TRUE/FALSE/1/0/"TRUE"/"FALSE")
#' @return HTML div with matchup (always away @ home, player's team in bold)
create_matchup_html <- function(team, opponent = NULL, home = TRUE) {
  
  # If no opponent data, just show team
  if (is.null(opponent) || is.na(opponent) || opponent == "") {
    return(
      div(style = "font-size: 1.5rem; color: #999; margin-top: 0.3rem;",
          span(style = "font-weight: 700;", team))
    )
  }
  
  # Convert home to boolean - handle all possible input types
  # Check for FALSE cases first
  if (identical(home, FALSE) || home == 0 || home == "FALSE" || home == "false") {
    is_home <- FALSE
  } else if (identical(home, TRUE) || home == 1 || home == "TRUE" || home == "true") {
    is_home <- TRUE
  } else {
    is_home <- TRUE  # Default to TRUE if ambiguous
  }
  
  # DEBUG: Print values (uncomment to debug)
  cat(sprintf("Team: %s, Opponent: %s, Home: %s (type: %s), is_home: %s\n", 
              team, opponent, home, typeof(home), is_home))
  
  # Determine which team is away and which is home
  if (!is_home) {
    # Player's team is AWAY
    away_team <- team
    home_team <- opponent
  } else {
    # Player's team is HOME
    away_team <- opponent
    home_team <- team
  }
  
  # DEBUG: Print result (uncomment to debug)
  cat(sprintf("  -> Display: %s @ %s (player team: %s)\n", away_team, home_team, team))
  
  # Always display as: AWAY @ HOME
  # Bold the player's team (wherever it appears)
  div(style = "font-size: 1.5rem; color: #999; margin-top: 0.3rem;",
      span(style = if (away_team == team) "font-weight: 700;" else "font-weight: 400;", away_team),
      span(" @ "),
      span(style = if (home_team == team) "font-weight: 700;" else "font-weight: 400;", home_team)
  )
}

#' Get full team name from abbreviation
#' @param abbr Team abbreviation
#' @return Full team name
get_team_full_name <- function(abbr) {
  team_names <- c(
    "ARI" = "Arizona Cardinals",
    "ATL" = "Atlanta Falcons",
    "BAL" = "Baltimore Ravens",
    "BUF" = "Buffalo Bills",
    "CAR" = "Carolina Panthers",
    "CHI" = "Chicago Bears",
    "CIN" = "Cincinnati Bengals",
    "CLE" = "Cleveland Browns",
    "DAL" = "Dallas Cowboys",
    "DEN" = "Denver Broncos",
    "DET" = "Detroit Lions",
    "GB" = "Green Bay Packers",
    "HOU" = "Houston Texans",
    "IND" = "Indianapolis Colts",
    "JAX" = "Jacksonville Jaguars",
    "KC" = "Kansas City Chiefs",
    "LAC" = "Los Angeles Chargers",
    "LAR" = "Los Angeles Rams",
    "LV" = "Las Vegas Raiders",
    "MIA" = "Miami Dolphins",
    "MIN" = "Minnesota Vikings",
    "NE" = "New England Patriots",
    "NO" = "New Orleans Saints",
    "NYG" = "New York Giants",
    "NYJ" = "New York Jets",
    "PHI" = "Philadelphia Eagles",
    "PIT" = "Pittsburgh Steelers",
    "SEA" = "Seattle Seahawks",
    "SF" = "San Francisco 49ers",
    "TB" = "Tampa Bay Buccaneers",
    "TEN" = "Tennessee Titans",
    "WAS" = "Washington Commanders"
  )
  
  unname(team_names[abbr])
}

# ===== COMBO GENERATION HELPERS =====

#' Generate combo lineups by replacing selected players
#' @param week_data Filtered player data for the week
#' @param players_to_replace Character vector of player names to replace
#' @param filled_slots List of current lineup slots
#' @param num_combos Number of different combos to generate
#' @return List of combo lineups
generate_combo_lineups <- function(week_data, players_to_replace, filled_slots, num_combos = 10) {
  
  # Find which positions we need to replace
  positions_to_replace <- c()
  salary_to_replace <- 0
  
  for (slot_name in names(filled_slots)) {
    slot_data <- filled_slots[[slot_name]]
    if (slot_data$player[1] %in% players_to_replace) {
      pos <- slot_data$position[1]
      positions_to_replace <- c(positions_to_replace, pos)
      salary_to_replace <- salary_to_replace + slot_data$salary[1]
    }
  }
  
  cat("Positions to replace:", paste(positions_to_replace, collapse = ", "), "\n")
  cat("Salary available:", salary_to_replace, "\n")
  cat("Generating", num_combos, "combos\n")
  
  # Get ALL players currently in the lineup to exclude them
  all_lineup_players <- sapply(filled_slots, function(x) x$player[1])
  cat("Excluding all lineup players:", paste(all_lineup_players, collapse = ", "), "\n")
  
  # Filter week_data to only positions we need, excluding ALL lineup players
  position_data <- week_data %>%
    filter(position %in% positions_to_replace) %>%
    filter(!(player %in% all_lineup_players))
  
  cat("Available players for these positions:", nrow(position_data), "\n")
  
  # Generate multiple combos by sampling different players
  combos <- list()
  attempts <- 0
  max_attempts <- num_combos * 100
  
  while (length(combos) < num_combos && attempts < max_attempts) {
    attempts <- attempts + 1
    
    # Apply variance to create different combos
    set.seed(1000 + attempts)
    
    varied_data <- position_data %>%
      mutate(
        variance_mult = 1 + runif(n(), -0.2, 0.2),
        varied_proj = blended * variance_mult
      ) %>%
      arrange(desc(varied_proj))
    
    # Greedy selection: pick top players that fit under salary cap
    selected_players <- data.frame()
    remaining_salary <- salary_to_replace
    positions_needed <- positions_to_replace
    
    for (i in 1:nrow(varied_data)) {
      if (length(positions_needed) == 0) break
      
      player <- varied_data[i, ]
      
      # Check if we need this position and can afford it
      if (player$position[1] %in% positions_needed && player$salary[1] <= remaining_salary) {
        selected_players <- rbind(selected_players, player)
        remaining_salary <- remaining_salary - player$salary[1]
        # Remove one instance of this position from needed list
        pos_idx <- which(positions_needed == player$position[1])[1]
        positions_needed <- positions_needed[-pos_idx]
      }
    }
    
    # Check if we got all positions we need
    if (nrow(selected_players) == length(positions_to_replace)) {
      # Check for duplicates
      combo_sig <- paste(sort(selected_players$player), collapse = "|")
      existing_sigs <- sapply(combos, function(c) paste(sort(c$player), collapse = "|"))
      
      if (length(existing_sigs) == 0 || !(combo_sig %in% existing_sigs)) {
        # Get full player data with all fields and add projection column
        combo_full <- week_data %>%
          filter(player %in% selected_players$player) %>%
          mutate(projection = blended)
        
        combos[[length(combos) + 1]] <- combo_full
        cat("  ✓ Combo", length(combos), "added (salary: $", 
            round(sum(combo_full$salary), 1), ")\n")
      }
    }
  }
  
  cat("Generated", length(combos), "unique combos after", attempts, "attempts\n")
  
  return(combos)
}

#' Create a player card UI element
#' @param player Single row data frame with player data
#' @param position_label Position to display
#' @return Shiny div element
create_player_card <- function(player, position_label) {
  if (is.null(player) || nrow(player) == 0) {
    return(
      div(style = "background: #f5f5f5; border: 2px solid #ccc; padding: 1rem; text-align: center;",
          div(style = "font-weight: 700; color: #999;", position_label),
          div(style = "color: #999; font-style: italic;", "Empty")
      )
    )
  }
  
  div(style = "background: #fff; border: 3px solid #000; padding: 1.5rem;",
      # Position label at top
      div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.4rem; margin-bottom: 1rem; text-align: center;",
          position_label),
      
      # Single horizontal row with headshot, name/matchup, and stats
      div(style = "display: flex; align-items: center; gap: 1.2rem;",
          # Headshot
          create_headshot_html(player$headshot_url[1], player$team_bg_color[1], "small", player$position[1], player$team[1]),
          
          # Name and matchup (flexible to take remaining space)
          div(style = "flex: 1; min-width: 0;",
              div(style = "font-weight: 700; font-size: 1.8rem; line-height: 1.2;", player$player[1]),
              create_matchup_html(player$team[1], player$opponent[1], player$home[1])
          ),
          
          # Salary stat
          div(style = "text-align: center;",
              div(style = "color: #666; font-size: 1.1rem; font-weight: 600; text-transform: uppercase;", "Salary"),
              div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.8rem;", 
                  sprintf("$%.1f", player$salary[1]))
          ),
          
          # Projection stat
          div(style = "text-align: center;",
              div(style = "color: #666; font-size: 1.1rem; font-weight: 600; text-transform: uppercase;", "Proj"),
              div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.8rem; color: #ffb904;", 
                  sprintf("%.1f", player$projection[1]))
          )
      )
  )
}

#' Render combo lineup cards
#' @param lineups List of combo lineups
#' @param locked_players Players that should not be shown (were replaced)
#' @param current_total Current lineup total projection for comparison
#' @return tagList of lineup cards
render_combo_cards <- function(lineups, locked_players, current_total) {
  
  lineup_cards <- lapply(seq_along(lineups), function(i) {
    lineup <- lineups[[i]]
    
    # Filter to only show players NOT in the locked set (the replacements)
    replacement_players <- lineup %>% 
      filter(!(player %in% locked_players))
    
    if (nrow(replacement_players) == 0) {
      return(NULL)
    }
    
    # Calculate stats for ONLY the replacement players
    total_salary <- sum(replacement_players$salary)
    total_proj <- sum(replacement_players$projection)
    
    # For comparison, we need the total of the players being REPLACED
    # This is passed as a separate calculation - for now just show the replacement total
    diff_vs_current <- total_proj - current_total
    
    # Determine number of columns based on replacement count
    num_replacements <- nrow(replacement_players)
    grid_cols <- min(num_replacements, 3)
    
    div(class = "lineup-card",
        style = "background: #fff; border: 4px solid #000; box-shadow: 6px 6px 0 0 #000; padding: 2rem; margin-bottom: 2rem;",
        
        # Header
        div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 1.5rem; padding-bottom: 1rem; border-bottom: 3px dashed #000;",
            div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 2rem;",
                sprintf("COMBO #%d", i)),
            div(style = "display: flex; gap: 2rem;",
                div(
                  div(style = "font-size: 1.2rem; font-weight: 700; color: #666; text-transform: uppercase;", "Salary"),
                  div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 2rem;", 
                      sprintf("$%.1f", total_salary))
                ),
                div(
                  div(style = "font-size: 1.2rem; font-weight: 700; color: #666; text-transform: uppercase;", "Projection"),
                  div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 2rem; color: #ffb904;", 
                      sprintf("%.1f", total_proj))
                ),
                div(
                  div(style = "font-size: 1.2rem; font-weight: 700; color: #666; text-transform: uppercase;", "Difference"),
                  div(style = sprintf("font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 2rem; color: %s;",
                                      if(diff_vs_current >= 0) "#4caf50" else "#ff5052"), 
                      sprintf("%+.1f", diff_vs_current))
                )
            )
        ),
        
        # Replacement Players
        div(style = sprintf("display: grid; grid-template-columns: repeat(%d, 1fr); gap: 1rem;", grid_cols),
            lapply(1:nrow(replacement_players), function(j) {
              player <- replacement_players[j,]
              pos_label <- player$position[1]
              create_player_card(player, pos_label)
            })
        )
    )
  })
  
  # Remove NULL entries
  lineup_cards <- Filter(Negate(is.null), lineup_cards)
  
  tagList(lineup_cards)
}