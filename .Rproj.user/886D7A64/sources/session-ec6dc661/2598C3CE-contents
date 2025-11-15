# Projections Table Module

library(shiny)
library(tidyverse)

projections_table_ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("projections_ui"))
}

projections_table_server <- function(id, player_data, available_weeks) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Reactive for sort column and direction - DEFAULT TO SALARY
    sort_col <- reactiveVal("salary")
    sort_dir <- reactiveVal("desc")
    
    output$projections_ui <- renderUI({
      
      if (is.null(player_data()) || nrow(player_data()) == 0) {
        return(
          div(class = "results-panel",
              div(class = "section-header", "Player Projections"),
              div(style = "padding: 3rem; text-align: center; font-size: 1.8rem; color: #666;",
                  "Loading player data... Please wait.")
          )
        )
      }
      
      tagList(
        div(class = "results-panel",
            div(class = "section-header", "Player Projections"),
            
            # Week and Slate filter controls - first row (same width, evenly spaced)
            div(class = "control-row", style = "margin-top: 2rem; margin-bottom: 0; padding-bottom: 5rem; display: grid; grid-template-columns: 1fr 1fr; gap: 3rem;",
                div(
                  numericInput(ns("selected_week"), "Game Week", 
                               value = 11, min = 1, max = 18, step = 1)
                ),
                div(
                  tags$label("Select Slate", class = "dashed-label"),
                  selectInput(ns("slate_filter"), NULL,
                              choices = c("Main" = "main", "Late" = "late"),
                              selected = "main",
                              width = "100%")
                )
            ),
            
            # Position, Team, Heatmap filter controls - second row (Position and Heatmap narrower with more gap)
            div(class = "control-row", style = "margin-bottom: 2rem; padding-top: 3rem; display: grid; grid-template-columns: 0.5fr 1.6fr 0.5fr; gap: 3rem;",
                div(
                  tags$label("Select Position", class = "dashed-label"),
                  selectInput(ns("position_filter"), NULL,
                              choices = c("All Positions" = "all", "QB", "RB", "WR", "TE", "DST"),
                              selected = "all",
                              width = "100%")
                ),
                uiOutput(ns("team_select_ui")),
                div(
                  tags$label("Heatmap", class = "dashed-label"),
                  selectInput(ns("heatmap"), NULL,
                              choices = c("None" = "none", "Projection" = "full", "Ceiling" = "ceiling", "Blended" = "blended", "Salary" = "salary", "Value" = "value"),
                              selected = "none",
                              width = "100%")
                )
            ),
            
            uiOutput(ns("projections_table"))
        )
      )
    })
    
    # Render team select UI with full team names
    output$team_select_ui <- renderUI({
      
      # Return default if data not ready
      if (is.null(player_data()) || is.null(input$selected_week) || 
          is.na(input$selected_week) || is.null(input$slate_filter)) {
        return(
          div(
            tags$label("Select Team", class = "dashed-label"),
            selectInput(
              ns("team_filter"),
              NULL,
              choices = c("All Teams" = "all"),
              selected = "all",
              width = "100%"
            )
          )
        )
      }
      
      data <- player_data() %>%
        filter(week == input$selected_week) %>%
        filter(slate == input$slate_filter)
      
      teams <- sort(unique(data$team))
      
      # Create named vector with full team names
      team_choices <- c("All Teams" = "all")
      for (team in teams) {
        full_name <- get_team_full_name(team)
        if (is.na(full_name)) full_name <- team
        team_choices[full_name] <- team
      }
      
      div(
        tags$label("Select Team", class = "dashed-label"),
        selectInput(
          ns("team_filter"),
          NULL,
          choices = team_choices,
          selected = "all",
          width = "100%"
        )
      )
    })
    
    filtered_data <- reactive({
      
      # Return NULL if data not loaded yet
      if (is.null(player_data()) || nrow(player_data()) == 0) {
        return(NULL)
      }
      
      # Return NULL if week not selected yet
      if (is.null(input$selected_week) || is.na(input$selected_week)) {
        return(NULL)
      }
      
      req(input$slate_filter, input$position_filter, input$team_filter)
      
      data <- player_data()
      
      # Week filter
      data <- data %>% filter(week == input$selected_week)
      
      # Check if we have data for this week
      if (nrow(data) == 0) {
        return(NULL)
      }
      
      # Slate filter
      if (input$slate_filter != "all") {
        data <- data %>% filter(slate == input$slate_filter)
      }
      
      # Position filter
      if (input$position_filter != "all") {
        data <- data %>% filter(position == input$position_filter)
      }
      
      # Team filter
      if (input$team_filter != "all") {
        data <- data %>% filter(team == input$team_filter)
      }
      
      # Apply sorting
      col <- sort_col()
      dir <- sort_dir()
      
      if (dir == "desc") {
        data <- data %>% arrange(desc(.data[[col]]))
      } else {
        data <- data %>% arrange(.data[[col]])
      }
      
      data %>%
        select(player, position, team, opponent, home, salary, full, ceiling, blended, value, headshot_url, team_bg_color)
    })
    
    # Handle column header clicks for sorting
    observeEvent(input$sort_salary, {
      if (sort_col() == "salary") {
        sort_dir(if (sort_dir() == "desc") "asc" else "desc")
      } else {
        sort_col("salary")
        sort_dir("desc")
      }
    })
    
    observeEvent(input$sort_projection, {
      if (sort_col() == "full") {
        sort_dir(if (sort_dir() == "desc") "asc" else "desc")
      } else {
        sort_col("full")
        sort_dir("desc")
      }
    })
    
    observeEvent(input$sort_ceiling, {
      if (sort_col() == "ceiling") {
        sort_dir(if (sort_dir() == "desc") "asc" else "desc")
      } else {
        sort_col("ceiling")
        sort_dir("desc")
      }
    })
    
    observeEvent(input$sort_blended, {
      if (sort_col() == "blended") {
        sort_dir(if (sort_dir() == "desc") "asc" else "desc")
      } else {
        sort_col("blended")
        sort_dir("desc")
      }
    })
    
    observeEvent(input$sort_value, {
      if (sort_col() == "value") {
        sort_dir(if (sort_dir() == "desc") "asc" else "desc")
      } else {
        sort_col("value")
        sort_dir("desc")
      }
    })
    
    output$projections_table <- renderUI({
      
      data <- filtered_data()
      
      if (is.null(data) || nrow(data) == 0) {
        return(
          div(style = "padding: 3rem; text-align: center; font-size: 1.6rem; color: #666;",
              "No players found for the selected filters.")
        )
      }
      
      req(input$heatmap)
      
      # Helper function for sort indicator
      sort_indicator <- function(col_name) {
        if (sort_col() == col_name) {
          if (sort_dir() == "desc") "▼" else "▲"
        } else {
          ""
        }
      }
      
      # Helper function for heatmap color
      get_heatmap_color <- function(value, col_name) {
        if (input$heatmap == "none" || input$heatmap != col_name) {
          return("")
        }
        
        # Normalize value to 0-1 range
        col_values <- data[[col_name]]
        min_val <- min(col_values, na.rm = TRUE)
        max_val <- max(col_values, na.rm = TRUE)
        
        if (max_val == min_val) return("")
        
        normalized <- (value - min_val) / (max_val - min_val)
        
        # Interpolate from white (low) to yellow (high)
        # White: rgb(255, 255, 255)
        # Yellow: rgb(255, 255, 100)
        green_blue <- round(255 - (normalized * 155))  # Goes from 255 (white) to 100 (yellow)
        sprintf("background-color: rgb(255, %d, %d);", green_blue, green_blue);
      }
      
      div(style = "margin-top: 2rem;",
          tags$table(
            style = "width: 100%; border-collapse: collapse; font-family: 'Public Sans', sans-serif; font-size: 2.0rem;",
            
            # Header
            tags$thead(
              tags$tr(style = "background: #000; color: #fff; font-weight: 700; text-transform: uppercase; font-size: 1.9rem;",
                      tags$th(style = "padding: 1.8rem; text-align: left; border: 1px solid #000;", "Player"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 95px;", "Pos"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 140px; cursor: pointer;",
                              onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("sort_salary")),
                              HTML(sprintf("Salary %s", sort_indicator("salary")))),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 140px; cursor: pointer;",
                              onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("sort_projection")),
                              HTML(sprintf("Projection %s", sort_indicator("full")))),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 140px; cursor: pointer;",
                              onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("sort_ceiling")),
                              HTML(sprintf("Ceiling %s", sort_indicator("ceiling")))),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 140px; cursor: pointer;",
                              onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("sort_blended")),
                              HTML(sprintf("Blended %s", sort_indicator("blended")))),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 140px; cursor: pointer;",
                              onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("sort_value")),
                              HTML(sprintf("Value %s", sort_indicator("value"))))
              )
            ),
            
            # Body
            tags$tbody(
              lapply(1:nrow(data), function(i) {
                row <- data[i, ]
                tags$tr(
                  style = "border-bottom: 1px solid #e0e0e0; transition: background 0.15s;",
                  onmouseover = "this.style.background='#fff9e6';",
                  onmouseout = "this.style.background='#fff';",
                  
                  # Player cell with image and name/matchup
                  tags$td(
                    style = "padding: 1.5rem; border: 1px solid #e0e0e0;",
                    div(style = "display: flex; align-items: center; gap: 1rem;",
                        create_headshot_html(row$headshot_url, row$team_bg_color, "small", row$position, row$team),
                        div(
                          div(style = "font-weight: 600; font-size: 2.0rem;", row$player),
                          create_matchup_html(row$team, row$opponent, row$home)
                        )
                    )
                  ),
                  
                  # Position
                  tags$td(
                    style = "padding: 1.5rem; text-align: center; border: 1px solid #e0e0e0; width: 95px;",
                    span(style = "font-family: 'Archivo', sans-serif; font-weight: 900; background: #000; color: #fff; padding: 0.4rem 0.8rem; border-radius: 4px; font-size: 1.6rem;",
                         row$position)
                  ),
                  
                  # Salary
                  tags$td(
                    style = sprintf("padding: 1.5rem; text-align: center; font-weight: 600; border: 1px solid #e0e0e0; font-size: 2.0rem; width: 140px; %s", get_heatmap_color(row$salary, "salary")),
                    sprintf("$%.1f", row$salary)
                  ),
                  
                  # Projection
                  tags$td(
                    style = sprintf("padding: 1.5rem; text-align: center; font-weight: 600; border: 1px solid #e0e0e0; font-size: 2.0rem; width: 140px; %s", get_heatmap_color(row$full, "full")),
                    sprintf("%.1f", row$full)
                  ),
                  
                  # Ceiling
                  tags$td(
                    style = sprintf("padding: 1.5rem; text-align: center; font-weight: 600; border: 1px solid #e0e0e0; font-size: 2.0rem; width: 140px; %s", get_heatmap_color(row$ceiling, "ceiling")),
                    sprintf("%.1f", row$ceiling)
                  ),
                  
                  # Blended
                  tags$td(
                    style = sprintf("padding: 1.5rem; text-align: center; font-weight: 600; border: 1px solid #e0e0e0; font-size: 2.0rem; width: 140px; %s", get_heatmap_color(row$blended, "blended")),
                    sprintf("%.1f", row$blended)
                  ),
                  
                  # Value
                  tags$td(
                    style = sprintf("padding: 1.5rem; text-align: center; font-weight: 600; border: 1px solid #e0e0e0; font-size: 2.0rem; width: 140px; %s", get_heatmap_color(row$value, "value")),
                    sprintf("%.2f", row$value)
                  )
                )
              })
            )
          )
      )
    })
  })
}