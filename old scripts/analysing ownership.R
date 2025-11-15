library(tidyverse)
library(janitor)
library(googlesheets4)

# Authenticate with Google Sheets (will prompt for auth first time)
gs4_auth()

# Google Sheet URL
sheet_url <- "https://docs.google.com/spreadsheets/d/1gfSaEHjyx49cN5-NK_b324v_Ibve3MIfF0GkMr3r4A4/edit?gid=0#gid=0"

# Function to standardize player names (matching your conversion logic)
standardize_player_names <- function(df) {
  df %>%
    mutate(player = str_remove(player, regex("\\s+Jr\\.?$", ignore_case = TRUE))) %>%
    mutate(player = str_remove(player, regex("\\s+Sr\\.?$", ignore_case = TRUE))) %>%
    mutate(player = case_when(
      player == "Amon-Ra St. Brown" ~ "Amon-Ra St Brown",
      player == "A.J. Brown" ~ "AJ Brown",
      player == "J.K. Dobbins" ~ "JK Dobbins",
      str_detect(player, "Kenneth Walker III") ~ "Kenneth Walker",
      str_detect(player, "Luther Burden III") ~ "Luther Burden",
      player == "DeMario Douglas" ~ "Demario Douglas",
      str_detect(player, "Calvin Austin III") ~ "Calvin Austin",
      player == "Hollywood Brown" ~ "Marquise Brown",
      player == "KaVontae Turpin" ~ "Kavontae Turpin",
      str_detect(player, "Ollie Gordon II") ~ "Ollie Gordon",
      TRUE ~ player
    )) %>%
    mutate(team = case_when(
      team == "LA" ~ "LAR",
      TRUE ~ team
    )) %>%
    # Standardize DST names - convert both formats to "TEAM DST"
    mutate(player = case_when(
      # If it starts with "DEF/ST" (from ownership), extract team code and format
      str_detect(player, "^DEF/ST") ~ paste0(team, " DST"),
      # If it ends with " DST" and starts with team code (from projections), keep as is
      str_detect(player, "^[A-Z]{2,3} DST$") ~ player,
      # Otherwise keep original
      TRUE ~ player
    ))
}

# Function to load and process projections for a given week
load_projections <- function(week_num) {
  file_path <- paste0("projections/week_", week_num, "_projections.csv")
  
  if (!file.exists(file_path)) {
    message(paste("Warning: File not found for week", week_num))
    return(NULL)
  }
  
  df <- read_csv(file_path, show_col_types = FALSE) %>%
    clean_names()
  
  # Handle different column naming conventions
  if (week_num >= 6) {
    df <- df %>%
      rename(
        position = pos,
        full_ppr_proj = full_ppr_proj
      ) %>%
      select(player, team, position, full_ppr_proj, dk_ceiling)
  } else {
    df <- df %>%
      rename(
        full_ppr_proj = full,
        dk_ceiling = dk_ceiling
      ) %>%
      select(player, team, position, full_ppr_proj, dk_ceiling)
  }
  
  df <- df %>%
    standardize_player_names() %>%
    mutate(week = week_num)
  
  return(df)
}

# Function to load ownership data for a given week
load_ownership <- function(week_num, sheet_url) {
  sheet_name <- paste0("week-", week_num, "-redzone")
  
  tryCatch({
    df <- read_sheet(sheet_url, sheet = sheet_name) %>%
      clean_names()
    
    # Debug: print column names to see what we got
    message(paste("Week", week_num, "columns:", paste(names(df), collapse = ", ")))
    
    # Find the ownership column (could be own_percent, own, or own_x)
    own_col <- names(df)[str_detect(names(df), "own")]
    message(paste("Ownership column detected:", own_col))
    
    # Select and rename columns to match Google Sheet structure
    # Columns: Player, Pos, Team, Price, Own %, Form, Score
    df <- df %>%
      select(player, pos, team, price, matches("own"), score) %>%
      rename(
        position = pos,
        salary = price,
        actual_points = score
      )
    
    # Rename the ownership column (whatever it's called)
    own_col_idx <- which(str_detect(names(df), "own"))
    names(df)[own_col_idx] <- "ownership"
    
    df <- df %>%
      # Convert ownership - first unlist it since Google Sheets returns list columns
      mutate(ownership = unlist(ownership)) %>%
      mutate(ownership = as.character(ownership)) %>%
      mutate(ownership = if_else(ownership %in% c("N/A", "NA", ""), NA_character_, ownership)) %>%
      mutate(ownership = parse_number(ownership)) %>%
      # Also unlist and convert actual_points and salary
      mutate(actual_points = unlist(actual_points)) %>%
      mutate(actual_points = as.numeric(as.character(actual_points))) %>%
      mutate(salary = unlist(salary)) %>%
      # Handle salary - format is like "15M", "12.8M" (millions)
      mutate(salary = as.character(salary)) %>%
      mutate(salary = str_remove(salary, "M$")) %>%  # Remove the M suffix
      mutate(salary = as.numeric(salary) * 1000000) %>%  # Convert to actual number
      standardize_player_names() %>%
      mutate(week = week_num)
    
    return(df)
  }, error = function(e) {
    message(paste("Warning: Could not load ownership data for week", week_num))
    message(paste("Error:", e$message))
    return(NULL)
  })
}

# Load all weeks (1-6, adjust if week 6 doesn't exist yet)
weeks <- 1:5  # Change to 1:6 once week 6 data is available

# Load all projections
all_projections <- map_df(weeks, load_projections)

# Load all ownership data
all_ownership <- map_df(weeks, ~load_ownership(.x, sheet_url))

# Combine projections with ownership data
# Remove NULL entries from ownership data first
all_ownership_clean <- all_ownership %>%
  filter(!is.null(.))

# Get list of teams that were actually in the RedZone slate each week
redzone_teams <- all_ownership_clean %>%
  distinct(week, team)

# Filter projections to only include teams that were in the RedZone slate
all_projections_filtered <- all_projections %>%
  inner_join(redzone_teams, by = c("week", "team"))

# Use right_join to keep ALL players from ownership data, even if they don't have projections
combined_data <- all_projections_filtered %>%
  right_join(
    all_ownership_clean %>% select(player, team, position, week, ownership, actual_points, salary),
    by = c("player", "team", "week")
  ) %>%
  # Use position from ownership data if projection position is missing
  mutate(position = coalesce(position.x, position.y)) %>%
  select(-position.x, -position.y) %>%
  # Filter out rows where salary is NA (shouldn't happen but just in case)
  filter(!is.na(salary)) %>%
  # Calculate difference between projection and actual
  mutate(
    proj_vs_actual = actual_points - full_ppr_proj,
    ceiling_vs_actual = actual_points - dk_ceiling
  ) %>%
  # Reorder columns for better readability
  select(week, player, team, position, 
         full_ppr_proj, dk_ceiling, 
         ownership, salary, actual_points,
         proj_vs_actual, ceiling_vs_actual)

# Display summary
cat("\n=== Data Summary ===\n")
cat("Total rows:", nrow(combined_data), "\n")
cat("Weeks covered:", paste(unique(combined_data$week), collapse = ", "), "\n")
cat("Players with ownership data:", sum(!is.na(combined_data$ownership)), "\n")
cat("\n=== Column Names ===\n")
print(names(combined_data))

# Save combined dataset
write_csv(combined_data, "combined_projections_ownership_weeks_1_6.csv")
cat("\nData saved to: combined_projections_ownership_weeks_1_6.csv\n")

# View first few rows
head(combined_data, 20)

# Optional: Create summary statistics by week
weekly_summary <- combined_data %>%
  group_by(week) %>%
  summarise(
    n_players = n(),
    n_with_ownership = sum(!is.na(ownership)),
    avg_projection = mean(full_ppr_proj, na.rm = TRUE),
    avg_actual = mean(actual_points, na.rm = TRUE),
    avg_ownership = mean(ownership, na.rm = TRUE)
  )

print(weekly_summary)

