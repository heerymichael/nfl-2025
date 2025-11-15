# Player Headshots Helper
# Functions to get NFL player headshots and team colors

library(tidyverse)
library(nflreadr)

#' Get player headshots data from nflreadr
#' @return Tibble with player names, IDs, and headshot URLs
get_player_headshots <- function() {
  # Load roster data which includes headshot URLs
  rosters <- nflreadr::load_rosters(seasons = 2024)
  
  # Check which headshot column exists
  headshot_col <- if("headshot_url" %in% names(rosters)) {
    "headshot_url"
  } else if("headshot" %in% names(rosters)) {
    "headshot"
  } else if("headshot_nfl" %in% names(rosters)) {
    "headshot_nfl"
  } else {
    stop("No headshot column found in roster data. Available columns: ", 
         paste(names(rosters), collapse = ", "))
  }
  
  headshots <- rosters %>%
    select(
      player = full_name,
      gsis_id,
      team = team,
      headshot_url = all_of(headshot_col)
    ) %>%
    distinct(player, .keep_all = TRUE)
  
  return(headshots)
}

#' NFL team colors (primary color for background fill)
#' Using lighter/pastel versions suitable for backgrounds
nfl_team_colors <- tribble(
  ~team, ~color,
  "ARI", "#FFB3BA",  # Light Cardinal Red
  "ATL", "#A50021",  # Falcons Red
  "BAL", "#241773",  # Ravens Purple
  "BUF", "#00539B",  # Bills Blue
  "CAR", "#0085CA",  # Panthers Blue
  "CHI", "#C83803",  # Bears Orange
  "CIN", "#FB4F14",  # Bengals Orange
  "CLE", "#311D00",  # Browns Brown
  "DAL", "#041E42",  # Cowboys Navy
  "DEN", "#FB4F14",  # Broncos Orange
  "DET", "#0076B6",  # Lions Blue
  "GB",  "#203731",  # Packers Green
  "HOU", "#03202F",  # Texans Navy
  "IND", "#002C5F",  # Colts Blue
  "JAX", "#006778",  # Jaguars Teal
  "KC",  "#E31837",  # Chiefs Red
  "LAC", "#0080C6",  # Chargers Blue
  "LAR", "#003594",  # Rams Blue
  "LV",  "#000000",  # Raiders Black
  "MIA", "#008E97",  # Dolphins Aqua
  "MIN", "#4F2683",  # Vikings Purple
  "NE",  "#002244",  # Patriots Navy
  "NO",  "#D3BC8D",  # Saints Gold
  "NYG", "#0B2265",  # Giants Blue
  "NYJ", "#125740",  # Jets Green
  "PHI", "#004C54",  # Eagles Green
  "PIT", "#FFB612",  # Steelers Gold
  "SF",  "#AA0000",  # 49ers Red
  "SEA", "#002244",  # Seahawks Navy
  "TB",  "#D50A0A",  # Bucs Red
  "TEN", "#0C2340",  # Titans Navy
  "WAS", "#5A1414"   # Commanders Burgundy
)

#' Get lighter pastel version of team color for player card backgrounds
#' @param team Team abbreviation
#' @return Hex color code (lightened version)
get_team_bg_color <- function(team) {
  base_colors <- nfl_team_colors %>%
    deframe()
  
  base_color <- base_colors[team]
  
  # Return default gray if team not found or is NA
  if (is.na(team) || is.null(base_color) || is.na(base_color)) {
    return("#E0E0E0")
  }
  
  # Convert to RGB and lighten
  tryCatch({
    rgb_vals <- col2rgb(base_color)[,1]
    
    # Lighten by blending with white (70% lighter)
    lightened <- rgb_vals + (255 - rgb_vals) * 0.7
    
    return(rgb(lightened[1], lightened[2], lightened[3], maxColorValue = 255))
  }, error = function(e) {
    # If color conversion fails, return gray
    return("#E0E0E0")
  })
}

#' Join headshot data to player data
#' @param player_data Your player data frame with player names
#' @param headshots_data Headshot data from get_player_headshots()
#' @return Player data with headshot URLs and team colors added
add_headshot_info <- function(player_data, headshots_data = NULL) {
  
  if (is.null(headshots_data)) {
    headshots_data <- get_player_headshots()
  }
  
  # Join headshots
  player_data_with_headshots <- player_data %>%
    left_join(headshots_data %>% select(player, headshot_url), by = "player") %>%
    # Add team background colors - vectorized approach
    rowwise() %>%
    mutate(
      team_bg_color = get_team_bg_color(team),
      # Default headshot if missing
      headshot_url = if_else(
        is.na(headshot_url) | headshot_url == "",
        "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png",
        headshot_url
      )
    ) %>%
    ungroup()
  
  return(player_data_with_headshots)
}

#' Create player name mapping file for manual corrections
#' This helps fix mismatches between your data and nflreadr
#' @param player_data Your player data
#' @param output_file Path to save mapping CSV
create_player_mapping_template <- function(player_data, output_file = "player_name_mapping.csv") {
  
  headshots <- get_player_headshots()
  
  # Find players in your data not in headshots
  missing_players <- player_data %>%
    filter(!player %in% headshots$player) %>%
    distinct(player, team) %>%
    arrange(team, player) %>%
    mutate(
      correct_name = "",  # User fills this in
      notes = ""
    )
  
  write_csv(missing_players, output_file)
  
  message(sprintf("Created mapping template with %d players. Fill in 'correct_name' column and save.", 
                  nrow(missing_players)))
  
  return(missing_players)
}

#' Apply player name mapping
#' @param player_data Your player data
#' @param mapping_file Path to completed mapping CSV
#' @return Player data with corrected names
apply_player_mapping <- function(player_data, mapping_file = "player_name_mapping.csv") {
  
  if (!file.exists(mapping_file)) {
    message("No mapping file found. Using original names.")
    return(player_data)
  }
  
  mapping <- read_csv(mapping_file, show_col_types = FALSE) %>%
    filter(!is.na(correct_name), correct_name != "")
  
  if (nrow(mapping) == 0) {
    message("Mapping file is empty. Using original names.")
    return(player_data)
  }
  
  player_data_corrected <- player_data %>%
    left_join(mapping %>% select(player, correct_name), by = "player") %>%
    mutate(player = if_else(!is.na(correct_name), correct_name, player)) %>%
    select(-correct_name)
  
  message(sprintf("Applied %d name corrections", nrow(mapping)))
  
  return(player_data_corrected)
}