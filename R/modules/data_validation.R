# Data Validation Module
# Module for validating player data between projections and salaries

library(shiny)
library(tidyverse)
library(janitor)

#' Data Validation UI
#' 
#' @param id Module namespace ID
#' @return UI elements for data validation
data_validation_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(class = "control-panel",
        div(class = "section-header", "Data Validation"),
        div(class = "control-row",
            div(
              selectInput(ns("val_contest_type"), "Contest Type",
                          choices = c("Main Slate" = "main", "Late Slate" = "late"),
                          selected = "main")
            ),
            div(
              numericInput(ns("val_gameweek"), "Game Week", value = 10, min = 1, max = 18)
            ),
            div(
              numericInput(ns("min_projection"), "Min Projection", value = 3, min = 0, max = 20, step = 0.5)
            ),
            div(
              actionButton(ns("validate_data"), "Validate Data", 
                           class = "btn-primary",
                           icon = icon("check-circle"))
            )
        )
    ),
    
    uiOutput(ns("validation_results_ui"))
  )
}

#' Data Validation Server
#' 
#' @param id Module namespace ID
#' @return NULL
data_validation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    rv <- reactiveValues(
      missing_players = NULL,
      extra_salary_players = NULL,
      matched_players = NULL,
      slate_teams = NULL
    )
    
    # Validate data when button clicked
    observeEvent(input$validate_data, {
      req(input$val_gameweek, input$val_contest_type, input$min_projection)
      
      showNotification("Validating data...", 
                       type = "message", duration = NULL, id = "val_notif")
      
      tryCatch({
        # Load projections
        proj_file <- paste0("projections/week_", input$val_gameweek, "_projections.csv")
        
        projections <- read_csv(proj_file, show_col_types = FALSE) %>% 
          clean_names()
        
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
          filter(position != "K") %>%  # Remove kickers
          mutate(team = case_when(
            team == "LA" ~ "LAR",
            TRUE ~ team
          )) %>% 
          mutate(player = case_when(
            player == "LA DST" ~ "LAR DST",
            TRUE ~ player
          )) %>% 
          mutate(blended = (full + ceiling) / 2) %>% 
          filter(blended >= input$min_projection)
        
        # Load salaries based on contest type
        if(input$val_contest_type == "main") {
          salary_file <- paste0("fanteam_salaries/week_", input$val_gameweek, "_main.csv")
        } else {
          salary_file <- paste0("fanteam_salaries/week_", input$val_gameweek, "_fumble.csv")
        }
        
        salaries <- read_csv(salary_file, show_col_types = FALSE) %>% 
          clean_names() %>% 
          filter(lineup != "refuted") %>%  # Remove refuted players
          filter(position != "kicker") %>%  # Remove kickers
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
        
        # Get list of teams in the FanTeam slate
        slate_teams <- salaries %>% 
          distinct(team) %>% 
          pull(team)
        
        # Filter projections to only include teams in the slate
        projections_slate <- projections_full %>% 
          filter(team %in% slate_teams)
        
        # Find players in projections (from slate teams) but not in salaries
        rv$missing_players <- projections_slate %>% 
          anti_join(salaries, by = c("player", "team", "position")) %>% 
          arrange(desc(blended))
        
        # Find players in salaries but not in projections (with min projection filter)
        rv$extra_salary_players <- salaries %>% 
          anti_join(projections_slate, by = c("player", "team", "position")) %>% 
          arrange(position, player)
        
        # Successfully matched players
        rv$matched_players <- projections_slate %>% 
          inner_join(salaries, by = c("player", "team", "position")) %>% 
          arrange(desc(blended))
        
        # Store slate teams for display
        rv$slate_teams <- slate_teams
        
        removeNotification("val_notif")
        showNotification(
          sprintf("✓ Validation complete: %d missing, %d matched", 
                  nrow(rv$missing_players), nrow(rv$matched_players)),
          type = "message",
          duration = 3
        )
        
      }, error = function(e) {
        removeNotification("val_notif")
        showNotification(
          paste("Error validating data:", e$message),
          type = "error",
          duration = 10
        )
      })
    })# Render validation results
    output$validation_results_ui <- renderUI({
      req(rv$missing_players)
      
      tagList(
        # Summary Stats
        div(class = "results-panel",
            div(class = "section-header", "Validation Summary"),
            
            div(style = "margin-bottom: 2rem; padding: 1.5rem; background: #fff9e6; border: 3px dashed #000;",
                div(style = "font-family: 'Public Sans', sans-serif; font-weight: 700; font-size: 1.4rem; text-transform: uppercase; margin-bottom: 0.8rem;", 
                    "Teams in Slate:"),
                div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem;",
                    paste(sort(rv$slate_teams), collapse = " • "))
            ),
            
            div(style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(250px, 1fr)); gap: 2rem; margin-bottom: 2rem;",
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", "MISSING PLAYERS"),
                    div(class = "stat-value", style = "font-size: 2.4rem; color: #ff5052;", nrow(rv$missing_players)),
                    div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                        sprintf("Projection ≥ %.1f pts", input$min_projection))
                ),
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", "MATCHED PLAYERS"),
                    div(class = "stat-value", style = "font-size: 2.4rem; color: #4caf50;", nrow(rv$matched_players)),
                    div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                        "Successfully reconciled")
                ),
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", "SALARY ONLY"),
                    div(class = "stat-value", style = "font-size: 2.4rem; color: #ff9800;", nrow(rv$extra_salary_players)),
                    div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                        sprintf("Below %.1f pts threshold", input$min_projection))
                )
            )
        ),
        
        # Missing Players Table
        if(nrow(rv$missing_players) > 0) {
          div(class = "results-panel",
              div(class = "section-header", 
                  style = "display: flex; justify-content: space-between; align-items: center;",
                  span("Missing Players (In Projections, Not in FanTeam)"),
                  downloadButton(ns("download_missing"), "Download CSV", class = "btn-secondary")
              ),
              
              div(style = "overflow-x: auto;",
                  tags$table(style = "width: 100%; border-collapse: collapse; font-family: 'Public Sans', sans-serif;",
                             tags$thead(
                               tags$tr(style = "background: #000; color: #fff;",
                                       tags$th(style = "padding: 1.2rem; text-align: left; font-weight: 700; text-transform: uppercase; font-size: 1.3rem;", "Player"),
                                       tags$th(style = "padding: 1.2rem; text-align: left; font-weight: 700; text-transform: uppercase; font-size: 1.3rem;", "Team"),
                                       tags$th(style = "padding: 1.2rem; text-align: left; font-weight: 700; text-transform: uppercase; font-size: 1.3rem;", "Position"),
                                       tags$th(style = "padding: 1.2rem; text-align: right; font-weight: 700; text-transform: uppercase; font-size: 1.3rem;", "Median"),
                                       tags$th(style = "padding: 1.2rem; text-align: right; font-weight: 700; text-transform: uppercase; font-size: 1.3rem;", "Ceiling"),
                                       tags$th(style = "padding: 1.2rem; text-align: right; font-weight: 700; text-transform: uppercase; font-size: 1.3rem;", "Blended")
                               )
                             ),
                             tags$tbody(
                               lapply(1:nrow(rv$missing_players), function(i) {
                                 player <- rv$missing_players[i, ]
                                 tags$tr(style = "border-bottom: 2px solid #eee;",
                                         tags$td(style = "padding: 1rem; font-weight: 600; font-size: 1.4rem;", player$player),
                                         tags$td(style = "padding: 1rem; font-size: 1.4rem;", player$team),
                                         tags$td(style = "padding: 1rem;",
                                                 span(style = "display: inline-block; background: #000; color: #fff; padding: 0.3rem 0.8rem; font-weight: 700; font-size: 1.2rem;", 
                                                      player$position)),
                                         tags$td(style = "padding: 1rem; text-align: right; font-size: 1.4rem;", sprintf("%.1f", player$full)),
                                         tags$td(style = "padding: 1rem; text-align: right; font-size: 1.4rem;", sprintf("%.1f", player$ceiling)),
                                         tags$td(style = "padding: 1rem; text-align: right; font-weight: 700; font-size: 1.4rem; color: #ffb904;", sprintf("%.1f", player$blended))
                                 )
                               })
                             )
                  )
              )
          )
        } else {
          div(class = "results-panel",
              div(class = "section-header", "Missing Players"),
              div(style = "text-align: center; padding: 3rem; font-size: 1.6rem; color: #4caf50; font-weight: 700;",
                  icon("check-circle", style = "font-size: 3rem; margin-bottom: 1rem;"),
                  br(),
                  "✓ No missing players found! All projections are matched with FanTeam salaries."
              )
          )
        }
      )
    })
    
    # Download missing players
    output$download_missing <- downloadHandler(
      filename = function() {
        sprintf("missing_players_week%d_%s.csv", 
                input$val_gameweek, format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        req(rv$missing_players)
        write_csv(rv$missing_players, file)
      }
    )
  })
}