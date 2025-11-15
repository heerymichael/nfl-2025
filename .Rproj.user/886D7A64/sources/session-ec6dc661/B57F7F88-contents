# NFL DFS Lineup Optimizer
# Properly modularized version maintaining original appearance and functionality
# Author: Michael
# Last Updated: 2025-11-15
# Fixed: Generate lineups button functionality + comprehensive debugging

################################################################################
# LOAD PACKAGES
################################################################################

library(shiny)
library(tidyverse)
library(janitor)
library(reactable)
library(htmltools)
library(lpSolve)

################################################################################
# SOURCE MODULES AND UTILITIES
################################################################################

# Load utility functions
tryCatch({
  source("R/utils/helpers.R")
  source("R/utils/lineup_optimizer.R")
  
  # Load modules
  source("R/modules/data_loader.R")
  source("R/modules/optimizer_controls.R")
  source("R/modules/lineup_results.R")
  source("R/modules/data_validation.R")
  source("R/modules/projections_table.R")
  source("R/modules/handbuild.R")
  source("R/modules/draft_board.R")
  
  message("✓ All modules loaded successfully")
}, error = function(e) {
  stop("Error loading modules: ", e$message)
})

################################################################################
# UI
################################################################################

ui <- fluidPage(
  title = "NFL DFS Optimizer",
  
  tags$head(
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Archivo:wght@700;900&display=swap"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Public+Sans:wght@400;600;700;800&display=swap"),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"),
    tags$link(rel = "stylesheet", href = "styles.css")
  ),
  
  div(class = "app-container",
      
      # Header
      div(class = "app-header",
          h1(class = "app-title", "NFL DFS Optimizer"),
          p(class = "app-subtitle", "Generate optimized lineups for FanTeam DFS")
      ),
      
      # Tab Navigation
      div(style = "margin-bottom: 3rem;",
          uiOutput("tab_buttons")
      ),
      
      # Optimizer Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'optimizer'",
        
        # Control Panel
        div(class = "control-panel",
            
            # Data Loading Section (Module)
            data_loader_ui("data_loader"),
            
            # Optimization Settings (Module)
            optimizer_controls_ui("optimizer")
        ),
        
        # Results (Module)
        lineup_results_ui("results")
      ),
      
      # Handbuild Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'handbuild'",
        
        # Handbuild Module
        handbuild_ui("handbuild")
      ),
      
      # Data Validation Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'validation'",
        
        # Data Validation (Module)
        data_validation_ui("validation")
      ),
      
      # Projections Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'projections'",
        
        # Projections Table (Module)
        projections_table_ui("projections")
      ),
      
      # Draft Board Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'draft_board'",
        
        # Draft Board Module
        draft_board_ui("draft_board")
      )
  )
)

################################################################################
# SERVER
################################################################################

server <- function(input, output, session) {
  
  # Enable console logging for debugging
  cat("\n=== APP STARTED ===\n")
  cat("Session ID:", session$token, "\n\n")
  
  # Tab state
  current_tab <- reactiveVal("optimizer")
  
  # Render tab buttons with dynamic styling (Pomodoro style with pressed animation)
  output$tab_buttons <- renderUI({
    div(style = "display: flex; gap: 1rem;",
        actionButton("tab_optimizer", "Optimizer", 
                     class = if(current_tab() == "optimizer") "btn-tab active" else "btn-tab",
                     onclick = "this.classList.add('pressing'); setTimeout(() => this.classList.remove('pressing'), 200);"),
        actionButton("tab_handbuild", "Handbuild", 
                     class = if(current_tab() == "handbuild") "btn-tab active" else "btn-tab",
                     onclick = "this.classList.add('pressing'); setTimeout(() => this.classList.remove('pressing'), 200);"),
        actionButton("tab_projections", "Projections", 
                     class = if(current_tab() == "projections") "btn-tab active" else "btn-tab",
                     onclick = "this.classList.add('pressing'); setTimeout(() => this.classList.remove('pressing'), 200);"),
        actionButton("tab_validation", "Data Validation", 
                     class = if(current_tab() == "validation") "btn-tab active" else "btn-tab",
                     onclick = "this.classList.add('pressing'); setTimeout(() => this.classList.remove('pressing'), 200);"),
        actionButton("tab_draft_board", "FFPC SF Draft Board", 
                     class = if(current_tab() == "draft_board") "btn-tab active" else "btn-tab",
                     onclick = "this.classList.add('pressing'); setTimeout(() => this.classList.remove('pressing'), 200);")
    )
  })
  
  # Tab switching
  observeEvent(input$tab_optimizer, {
    cat("→ Switching to Optimizer tab\n")
    current_tab("optimizer")
  })
  
  observeEvent(input$tab_handbuild, {
    cat("→ Switching to Handbuild tab\n")
    current_tab("handbuild")
  })
  
  observeEvent(input$tab_projections, {
    cat("→ Switching to Projections tab\n")
    current_tab("projections")
  })
  
  observeEvent(input$tab_validation, {
    cat("→ Switching to Validation tab\n")
    current_tab("validation")
  })
  
  observeEvent(input$tab_draft_board, {
    cat("→ Switching to Draft Board tab\n")
    current_tab("draft_board")
  })
  
  output$current_tab <- reactive({
    current_tab()
  })
  outputOptions(output, "current_tab", suspendWhenHidden = FALSE)
  
  # Data loader module
  data_loader <- data_loader_server("data_loader")
  
  # Optimizer controls module
  optimizer_controls <- optimizer_controls_server("optimizer", 
                                                  player_data = data_loader$player_data,
                                                  available_weeks = data_loader$available_weeks)
  
  # Reactive value to store generated lineups
  generated_lineups <- reactiveVal(NULL)
  
  # DEBUG: Monitor when generate button is clicked
  observe({
    cat("\n[DEBUG] Generate button value:", optimizer_controls$generate_trigger(), "\n")
  })
  
  # DEBUG: Monitor player data availability
  observe({
    if (!is.null(data_loader$player_data())) {
      cat("[DEBUG] Player data available: ", nrow(data_loader$player_data()), "players\n")
    } else {
      cat("[DEBUG] Player data: NULL\n")
    }
  })
  
  # Generate lineups when button clicked
  # FIXED: Use the actual button input from the module, not the reactive
  observeEvent(optimizer_controls$generate_trigger(), {
    
    cat("\n=== GENERATE LINEUPS TRIGGERED ===\n")
    cat("Timestamp:", Sys.time(), "\n")
    
    # Check if data is loaded
    if (is.null(data_loader$player_data())) {
      cat("[ERROR] No player data loaded\n")
      showNotification(
        "Please load player data first",
        type = "warning",
        duration = 5
      )
      return()
    }
    
    cat("Players available:", nrow(data_loader$player_data()), "\n")
    cat("Salary cap:", data_loader$salary_cap(), "\n")
    cat("Projection type:", optimizer_controls$projection_type(), "\n")
    cat("Number of lineups:", optimizer_controls$num_lineups(), "\n")
    cat("Variance:", optimizer_controls$variance(), "%\n")
    cat("Min unique:", optimizer_controls$min_unique(), "\n")
    cat("Locked players:", paste(optimizer_controls$locked_players(), collapse = ", "), "\n")
    cat("Excluded players:", paste(optimizer_controls$excluded_players(), collapse = ", "), "\n")
    
    showNotification("Generating optimized lineups...", 
                     type = "message", duration = NULL, id = "gen_notif")
    
    tryCatch({
      # Determine projection column
      proj_col <- optimizer_controls$projection_type()
      cat("\nUsing projection column:", proj_col, "\n")
      
      # Get locked and excluded players
      locked <- optimizer_controls$locked_players()
      excluded <- optimizer_controls$excluded_players()
      
      cat("Starting lineup generation...\n")
      
      # Filter players by selected week and slate
      slate_players <- data_loader$player_data() %>%
        filter(week == optimizer_controls$selected_week()) %>%
        filter(slate == optimizer_controls$contest_slate())
      
      cat("Using week:", optimizer_controls$selected_week(), 
          "slate:", optimizer_controls$contest_slate(), 
          "with", nrow(slate_players), "players\n")
      
      # Generate lineups with variance
      lineups <- generate_lineups(
        players = slate_players,
        num_lineups = optimizer_controls$num_lineups(),
        projection_col = proj_col,
        salary_cap = data_loader$salary_cap(),
        variance_pct = optimizer_controls$variance(),
        min_unique = optimizer_controls$min_unique(),
        locked_players = locked,
        excluded_players = excluded
      )
      
      cat("Generated", length(lineups), "lineups\n")
      
      generated_lineups(lineups)
      
      removeNotification("gen_notif")
      showNotification(
        sprintf("✓ Generated %d lineups", length(lineups)),
        type = "message",
        duration = 3
      )
      
      cat("=== GENERATION COMPLETE ===\n\n")
      
    }, error = function(e) {
      cat("[ERROR]", e$message, "\n")
      cat("Traceback:\n")
      print(traceback())
      
      removeNotification("gen_notif")
      showNotification(
        paste("Error generating lineups:", e$message),
        type = "error",
        duration = 10
      )
    })
  }, ignoreNULL = TRUE, ignoreInit = TRUE)
  
  # Lineup results module
  lineup_results_server("results", generated_lineups, data_loader$salary_cap)
  
  # Handbuild module
  handbuild_server("handbuild", 
                   player_data = data_loader$player_data,
                   available_weeks = data_loader$available_weeks,
                   salary_cap = data_loader$salary_cap)
  
  # Data validation module
  data_validation_server("validation")
  
  # Projections table module
  projections_table_server("projections", 
                           player_data = data_loader$player_data,
                           available_weeks = data_loader$available_weeks)
  
  # Draft board module
  draft_board_server("draft_board", 
                     player_data = data_loader$player_data)
}

################################################################################
# RUN APP
################################################################################

shinyApp(ui = ui, server = server)