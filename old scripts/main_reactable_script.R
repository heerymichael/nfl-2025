library(tidyverse)
library(janitor)
library(reactable)
library(reactablefmtr)
library(htmltools)

# Set Game week ====
gameweek = 8

# Loading schedule ====
fixtures = nflreadr::load_schedules(seasons = 2025) %>% 
  filter(week == paste0(gameweek))

# Loading projections ====
projections = read_csv(paste0("projections/week_", gameweek, "_projections.csv")) %>% 
  clean_names()

projections_full = projections %>% 
  select(player, team, pos, full_ppr_proj, dk_ceiling) %>% 
  rename(ceiling = dk_ceiling,
         position = pos,
         full = full_ppr_proj) %>% 
  mutate(team = case_when(
    team == "LA" ~ "LAR",
    TRUE ~ team
  )) %>% 
  mutate(player = case_when(
    player == "LA DST" ~ "LAR DST",
    TRUE ~ player
  ))

# # Loading fantasy game day salaries ====
fgd_salaries = read_csv(paste0("fantasy_gameday_salaries/week_",paste0(gameweek),".csv")) %>%
  clean_names() %>%
  head(n = 510) %>% 
  mutate(last_name = str_remove(last_name, regex("\\s+Jr\\.?$", ignore_case = TRUE))) %>%
  mutate(last_name = str_remove(last_name, regex("\\s+Sr\\.?$", ignore_case = TRUE))) %>%
  mutate(player = paste0(first_name, " ", last_name)) %>%
  select(player, team, position, salary) %>%
  mutate(team = case_when(
    team == "LA" ~ "LAR",
    TRUE ~ team
  )) %>%
  mutate(player = case_when(
    player == "LA DST" ~ "LAR DST",
    TRUE ~ player
  ))
  

# Loading fanteam main slate salaries ====
fanteam_main_salaries = read_csv(paste0("fanteam_salaries/week_", gameweek, "_main.csv")) %>% 
  clean_names() %>% 
  mutate(name = str_remove(name, regex("\\s+Jr\\.?$", ignore_case = TRUE))) %>% 
  mutate(name = str_remove(name, regex("\\s+Sr\\.?$", ignore_case = TRUE))) %>% 
  mutate(player = paste0(f_name, " ", name)) %>% 
  rename(salary = price,
         team = club) %>% 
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
    TRUE ~ player)) %>% 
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
  ))


# Loading fanteam main slate salaries ====
fanteam_late_salaries = read_csv(paste0("fanteam_salaries/week_", gameweek, "_fumble.csv")) %>% 
  clean_names() %>% 
  mutate(name = str_remove(name, regex("\\s+Jr\\.?$", ignore_case = TRUE))) %>% 
  mutate(name = str_remove(name, regex("\\s+Sr\\.?$", ignore_case = TRUE))) %>% 
  mutate(player = paste0(f_name, " ", name)) %>% 
  rename(salary = price,
         team = club) %>% 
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
    TRUE ~ player)) %>% 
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
  ))


# Adding projections to salaries ====
fanteam_main_final = left_join(
  fanteam_main_salaries,
  projections_full,
  by = c("player", "team", "position")
) %>% 
  mutate(blended_proj = (full + ceiling) / 2) %>% 
  mutate(value = blended_proj / salary)

fanteam_late_final = left_join(
  fanteam_late_salaries,
  projections_full,
  by = c("player", "team", "position")
) %>% 
  mutate(blended_proj = (full + ceiling) / 2) %>% 
  mutate(value = blended_proj / salary)


unmapped_players = fanteam_main_final %>% filter(is.na(full)) %>%
  filter(position != "QB") %>%
  arrange(desc(salary))

# Helper operator
`%||%` <- function(a, b) if (is.null(a)) b else a

# Create the enhanced reactable
reactable(
  fanteam_main_final %>% 
    filter(!is.na(full)) %>%
    arrange(desc(salary)),
  
  # Apply the clean ETR-style theme
  theme = reactableTheme(
    color = "#333333",
    backgroundColor = "#ffffff",
    borderColor = "#e7e7e7",
    stripedColor = "#f9f9f9",
    highlightColor = "#f0f0f0",
    cellPadding = "8px 12px",
    style = list(
      fontFamily = "'Inter', -apple-system, sans-serif",
      fontSize = "14px"
    ),
    headerStyle = list(
      background = "#ffffff",
      borderBottom = "2px solid #e7e7e7",
      color = "#999999",
      fontWeight = "600",
      textTransform = "uppercase",
      fontSize = "11px",
      letterSpacing = "0.5px",
      padding = "10px 12px"
    ),
    searchInputStyle = list(
      border = "1px solid #d1d1d1",
      borderRadius = "4px",
      padding = "6px 10px",
      fontSize = "13px",
      "&:focus" = list(
        borderColor = "#37af4a",
        outline = "none"
      )
    ),
    paginationStyle = list(
      color = "#666666",
      fontSize = "13px",
      ".rt-page-button" = list(
        "&:hover" = list(
          background = "#37af4a",
          color = "white"
        )
      ),
      ".rt-page-button-current" = list(
        background = "#37af4a",
        color = "white"
      )
    )
  ),
  
  pagination = FALSE,
  searchable = TRUE,
  filterable = TRUE,
  
  columns = list(
    player = colDef(
      name = "Player",
      minWidth = 150,
      sticky = "left",
      style = list(
        fontWeight = "500",
        borderRight = "1px solid #e7e7e7"
      )
    ),
    
    team = colDef(
      name = "Team",
      minWidth = 60,
      align = "center"
    ),
    
    position = colDef(
      name = "Position",
      minWidth = 80,
      align = "center",
      # Enhanced position badges with ETR styling
      cell = function(value) {
        colors <- list(
          "RB" = "#e3f2fd",
          "WR" = "#fff3e0", 
          "TE" = "#f3e5f5",
          "QB" = "#e8f5e9"
        )
        text_colors <- list(
          "RB" = "#1565c0",
          "WR" = "#f57c00",
          "TE" = "#7b1fa2",
          "QB" = "#2e7d32"
        )
        
        bg_color <- colors[[toupper(value)]] %||% "#f5f5f5"
        text_color <- text_colors[[toupper(value)]] %||% "#666"
        
        div(
          style = paste0(
            "background: ", bg_color, "; ",
            "color: ", text_color, "; ",
            "padding: 3px 8px; border-radius: 4px; ",
            "font-weight: 600; font-size: 11px; text-transform: uppercase; ",
            "display: inline-block;"
          ),
          value
        )
      },
      html = TRUE
    ),
    
    salary = colDef(
      name = "Salary",
      format = colFormat(prefix = "$", separators = TRUE, digits = 1),
      minWidth = 90,
      align = "center",
      style = list(fontWeight = "500")
    ),
    
    full = colDef(
      name = "Projection",
      format = colFormat(digits = 1),
      minWidth = 90,
      align = "center"
    ),
    
    ceiling = colDef(
      name = "Ceiling",
      format = colFormat(digits = 1),
      minWidth = 80,
      align = "center"
    ),
    
    blended_proj = colDef(
      name = "Blended",
      format = colFormat(digits = 1),
      minWidth = 80,
      align = "center"
    ),
    
    value = colDef(
      name = "Value",
      format = colFormat(digits = 1),
      minWidth = 80,
      align = "center",
      # Enhanced value column with bar visualization
      cell = function(value) {
        # Calculate percentiles
        all_values <- fanteam_main_final %>% 
          filter(!is.na(full)) %>% 
          pull(value)
        
        percentile <- ecdf(all_values)(value)
        
        # Determine bar color based on percentile
        bar_color <- case_when(
          percentile >= 0.9 ~ "#006837",   # Dark green
          percentile >= 0.75 ~ "#31a354",  # Medium green
          percentile >= 0.5 ~ "#78c679",   # Light green
          percentile >= 0.25 ~ "#fdc086",  # Light orange
          TRUE ~ "#e34a33"                 # Red
        )
        
        # Calculate bar width (scale to max 100%)
        width <- paste0(min(100, max(0, percentile * 100)), "%")
        
        div(
          style = list(
            background = sprintf("linear-gradient(90deg, %s %s, transparent %s)", 
                                 paste0(bar_color, "33"), width, width),
            padding = "4px 8px",
            borderRadius = "4px",
            fontWeight = if(percentile >= 0.75) "600" else "400",
            color = if(percentile >= 0.9) bar_color else "#333333"
          ),
          sprintf("%.1f", value)
        )
      },
      html = TRUE
    )
  ),
  
  elementId = "fanteam-table",
  defaultSorted = "salary",
  defaultSortOrder = "desc",
  
  # Add a subtle highlight on row hover
  rowStyle = list(
    cursor = "pointer",
    "&:hover" = list(
      backgroundColor = "#f8f8f8"
    )
  ),
  
  # Compact mode for better data density
  compact = TRUE
)





# Create the enhanced reactable
reactable(
  fanteam_late_final %>% 
    filter(!is.na(full)) %>%
    arrange(desc(salary)),
  
  # Apply the clean ETR-style theme
  theme = reactableTheme(
    color = "#333333",
    backgroundColor = "#ffffff",
    borderColor = "#e7e7e7",
    stripedColor = "#f9f9f9",
    highlightColor = "#f0f0f0",
    cellPadding = "8px 12px",
    style = list(
      fontFamily = "'Inter', -apple-system, sans-serif",
      fontSize = "14px"
    ),
    headerStyle = list(
      background = "#ffffff",
      borderBottom = "2px solid #e7e7e7",
      color = "#999999",
      fontWeight = "600",
      textTransform = "uppercase",
      fontSize = "11px",
      letterSpacing = "0.5px",
      padding = "10px 12px"
    ),
    searchInputStyle = list(
      border = "1px solid #d1d1d1",
      borderRadius = "4px",
      padding = "6px 10px",
      fontSize = "13px",
      "&:focus" = list(
        borderColor = "#37af4a",
        outline = "none"
      )
    ),
    paginationStyle = list(
      color = "#666666",
      fontSize = "13px",
      ".rt-page-button" = list(
        "&:hover" = list(
          background = "#37af4a",
          color = "white"
        )
      ),
      ".rt-page-button-current" = list(
        background = "#37af4a",
        color = "white"
      )
    )
  ),
  
  pagination = FALSE,
  searchable = TRUE,
  filterable = TRUE,
  
  columns = list(
    player = colDef(
      name = "Player",
      minWidth = 150,
      sticky = "left",
      style = list(
        fontWeight = "500",
        borderRight = "1px solid #e7e7e7"
      )
    ),
    
    team = colDef(
      name = "Team",
      minWidth = 60,
      align = "center"
    ),
    
    position = colDef(
      name = "Position",
      minWidth = 80,
      align = "center",
      # Enhanced position badges with ETR styling
      cell = function(value) {
        colors <- list(
          "RB" = "#e3f2fd",
          "WR" = "#fff3e0", 
          "TE" = "#f3e5f5",
          "QB" = "#e8f5e9"
        )
        text_colors <- list(
          "RB" = "#1565c0",
          "WR" = "#f57c00",
          "TE" = "#7b1fa2",
          "QB" = "#2e7d32"
        )
        
        bg_color <- colors[[toupper(value)]] %||% "#f5f5f5"
        text_color <- text_colors[[toupper(value)]] %||% "#666"
        
        div(
          style = paste0(
            "background: ", bg_color, "; ",
            "color: ", text_color, "; ",
            "padding: 3px 8px; border-radius: 4px; ",
            "font-weight: 600; font-size: 11px; text-transform: uppercase; ",
            "display: inline-block;"
          ),
          value
        )
      },
      html = TRUE
    ),
    
    salary = colDef(
      name = "Salary",
      format = colFormat(prefix = "$", separators = TRUE, digits = 1),
      minWidth = 90,
      align = "center",
      style = list(fontWeight = "500")
    ),
    
    full = colDef(
      name = "Projection",
      format = colFormat(digits = 1),
      minWidth = 90,
      align = "center"
    ),
    
    ceiling = colDef(
      name = "Ceiling",
      format = colFormat(digits = 1),
      minWidth = 80,
      align = "center"
    ),
    
    blended_proj = colDef(
      name = "Blended",
      format = colFormat(digits = 1),
      minWidth = 80,
      align = "center"
    ),
    
    value = colDef(
      name = "Value",
      format = colFormat(digits = 1),
      minWidth = 80,
      align = "center",
      # Enhanced value column with bar visualization
      cell = function(value) {
        # Calculate percentiles
        all_values <- fanteam_main_final %>% 
          filter(!is.na(full)) %>% 
          pull(value)
        
        percentile <- ecdf(all_values)(value)
        
        # Determine bar color based on percentile
        bar_color <- case_when(
          percentile >= 0.9 ~ "#006837",   # Dark green
          percentile >= 0.75 ~ "#31a354",  # Medium green
          percentile >= 0.5 ~ "#78c679",   # Light green
          percentile >= 0.25 ~ "#fdc086",  # Light orange
          TRUE ~ "#e34a33"                 # Red
        )
        
        # Calculate bar width (scale to max 100%)
        width <- paste0(min(100, max(0, percentile * 100)), "%")
        
        div(
          style = list(
            background = sprintf("linear-gradient(90deg, %s %s, transparent %s)", 
                                 paste0(bar_color, "33"), width, width),
            padding = "4px 8px",
            borderRadius = "4px",
            fontWeight = if(percentile >= 0.75) "600" else "400",
            color = if(percentile >= 0.9) bar_color else "#333333"
          ),
          sprintf("%.1f", value)
        )
      },
      html = TRUE
    )
  ),
  
  elementId = "fanteam-table",
  defaultSorted = "salary",
  defaultSortOrder = "desc",
  
  # Add a subtle highlight on row hover
  rowStyle = list(
    cursor = "pointer",
    "&:hover" = list(
      backgroundColor = "#f8f8f8"
    )
  ),
  
  # Compact mode for better data density
  compact = TRUE
)

