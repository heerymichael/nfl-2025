# Data Loading Module

library(shiny)
library(tidyverse)
library(janitor)

source("player_headshots.R")

data_loader_ui <- function(id) {
  ns <- NS(id)
  
  # No UI needed - data loads automatically
  return(NULL)
}

data_loader_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    rv <- reactiveValues(
      player_data = NULL,
      available_weeks = NULL
    )
    
    # Load all data on startup - run once only
    observe({
      isolate({
        tryCatch({
          cat("\n=== LOADING ALL DATA ===\n")
          
          # Find all available projection files
          proj_files <- list.files("projections", pattern = "week_.*_projections.csv", full.names = TRUE)
          weeks <- as.numeric(gsub(".*week_(\\d+)_projections.csv", "\\1", proj_files))
          rv$available_weeks <- sort(weeks)
          
          cat("Found projections for weeks:", paste(weeks, collapse = ", "), "\n")
          
          all_data <- list()
          
          for (week_num in weeks) {
            cat("\nLoading week", week_num, "...\n")
            
            # Load schedule data for this week
            schedule <- nflreadr::load_schedules(seasons = 2025) %>%
              filter(week == week_num) %>%
              mutate(
                home_team = if_else(home_team == "LA", "LAR", home_team),
                away_team = if_else(away_team == "LA", "LAR", away_team)
              ) %>%
              select(week, home_team, away_team)
            
            # Create opponent lookup
            opponent_lookup <- bind_rows(
              schedule %>% mutate(team = home_team, opponent = away_team, home = TRUE),
              schedule %>% mutate(team = away_team, opponent = home_team, home = FALSE)
            ) %>%
              select(team, opponent, home)
            
            # Load projections
            proj_file <- paste0("projections/week_", week_num, "_projections.csv")
            projections <- read_csv(proj_file, show_col_types = FALSE, locale = locale(encoding = "UTF-8")) %>% 
              clean_names()
            
            # Handle different column formats (weeks 1-5 vs weeks 6+)
            projections_full <- projections %>% 
              {
                if ("pos" %in% names(.)) {
                  # New format (weeks 6+): Pos, Full PPR Proj, DK Ceiling
                  select(., player, team, pos, full_ppr_proj, dk_ceiling) %>%
                    rename(position = pos, full = full_ppr_proj, ceiling = dk_ceiling)
                } else {
                  # Old format (weeks 1-5): Position, Full, DK Ceiling
                  select(., player, team, position, full, dk_ceiling) %>%
                    rename(ceiling = dk_ceiling)
                }
              } %>%
              filter(position != "K") %>%
              mutate(team = case_when(
                team == "LA" ~ "LAR",
                TRUE ~ team
              )) %>% 
              mutate(player = case_when(
                player == "LA DST" ~ "LAR DST",
                TRUE ~ player
              ))
            
            # Load both slate salary files
            main_file <- paste0("fanteam_salaries/week_", week_num, "_main.csv")
            late_file <- paste0("fanteam_salaries/week_", week_num, "_fumble.csv")
            
            # Process salaries function to avoid repetition
            process_salaries <- function(file, slate_name) {
              if (!file.exists(file)) {
                cat("  Warning: File not found -", file, "\n")
                return(NULL)
              }
              
              read_csv(file, show_col_types = FALSE, locale = locale(encoding = "UTF-8")) %>% 
                clean_names() %>% 
                filter(lineup != "refuted") %>%
                filter(position != "kicker") %>%
                mutate(name = str_remove(name, regex("\\s+Jr\\.?$", ignore_case = TRUE))) %>% 
                mutate(name = str_remove(name, regex("\\s+Sr\\.?$", ignore_case = TRUE))) %>% 
                mutate(player = paste0(f_name, " ", name)) %>% 
                rename(salary = price, team = club) %>% 
                select(player, team, position, salary) %>% 
                mutate(position = case_when(
                  position == "quarterback" ~ "QB",
                  position == "running_back" ~ "RB",
                  position == "wide_receiver" ~ "WR",
                  position == "tight_end" ~ "TE",
                  position == "defense_special" ~ "DST"
                )) %>% 
                mutate(player = case_when(
                  position == "DST" ~ paste0(team, " ", position),
                  TRUE ~ player
                )) %>% 
                mutate(player = case_when(
                  player == "Amon-Ra St. Brown" ~ "Amon-Ra St Brown",
                  player == "A.J. Brown" ~ "AJ Brown",
                  player == "J.K. Dobbins" ~ "JK Dobbins",
                  player == "Kenneth Walker III" ~ "Kenneth Walker",
                  player == "Luther Burden III" ~ "Luther Burden",
                  player == "DeMario Douglas" ~ "Demario Douglas",
                  player == "Calvin Austin III" ~ "Calvin Austin",
                  player == "Hollywood Brown" ~ "Marquise Brown",
                  player == "KaVontae Turpin" ~ "Kavontae Turpin",
                  player == "Ollie Gordon II" ~ "Ollie Gordon",
                  player == "T.J. Hockenson" ~ "TJ Hockenson",
                  TRUE ~ player
                )) %>%
                mutate(slate = slate_name)
            }
            
            salaries_main <- process_salaries(main_file, "main")
            salaries_late <- process_salaries(late_file, "late")
            
            # Combine salaries
            salaries <- bind_rows(salaries_main, salaries_late) %>%
              filter(!is.null(.))
            
            # Combine with projections
            week_data <- left_join(salaries, projections_full, 
                                   by = c("player", "team", "position")) %>% 
              mutate(blended = (full + ceiling) / 2) %>% 
              mutate(value = blended / salary) %>% 
              filter(!is.na(full)) %>%
              mutate(week = week_num) %>%
              left_join(opponent_lookup, by = "team") %>%
              mutate(
                opponent = if_else(is.na(opponent), "", opponent),
                home = if_else(is.na(home), TRUE, home)
              )
            
            all_data[[as.character(week_num)]] <- week_data
            cat("  Loaded", nrow(week_data), "player records for week", week_num, "\n")
          }
          
          # Combine all weeks
          rv$player_data <- bind_rows(all_data)
          
          cat("\n=== DATA LOADING COMPLETE ===\n")
          cat("Total records:", nrow(rv$player_data), "\n")
          cat("Weeks available:", paste(rv$available_weeks, collapse = ", "), "\n\n")
          
          # Add headshot information
          tryCatch({
            cat("Loading headshots...\n")
            rv$player_data <- apply_player_mapping(rv$player_data)
            headshots <- get_player_headshots()
            rv$player_data <- add_headshot_info(rv$player_data, headshots)
            
            matched <- sum(!is.na(rv$player_data$headshot_url) & 
                             rv$player_data$headshot_url != "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png")
            cat("Matched headshots for", matched, "of", nrow(rv$player_data), "total records\n")
          }, error = function(e) {
            warning("Could not load headshots: ", e$message)
            rv$player_data <- rv$player_data %>%
              mutate(
                headshot_url = "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png",
                team_bg_color = "#E0E0E0"
              )
          })
          
        }, error = function(e) {
          cat("Error loading data:", e$message, "\n")
          print(e)
        })
      })  # Close isolate
    })  # Close observe
    
    return(list(
      player_data = reactive(rv$player_data),
      available_weeks = reactive(rv$available_weeks),
      salary_cap = reactive(120)  # Default salary cap
    ))
  })
}