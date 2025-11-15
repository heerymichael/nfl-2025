# Handbuild Module
# Manual lineup construction interface

library(shiny)
library(tidyverse)

handbuild_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    uiOutput(ns("handbuild_ui"))
  )
}

handbuild_server <- function(id, player_data, available_weeks, salary_cap) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Reactive values for lineup slots
    lineup_slots <- reactiveValues(
      QB = NULL,
      RB1 = NULL,
      RB2 = NULL,
      WR1 = NULL,
      WR2 = NULL,
      WR3 = NULL,
      TE = NULL,
      FLEX = NULL,
      DST = NULL
    )
    
    # Selected week, slate, and salary cap
    selected_week <- reactiveVal(11)
    selected_slate <- reactiveVal("main")
    selected_salary_cap <- reactiveVal(120)
    
    # Reactive for selected combo players
    selected_combo_players <- reactiveVal(character(0))
    
    # Render custom combo player selector
    output$combo_player_selector <- renderUI({
      slots <- reactiveValuesToList(lineup_slots)
      filled_slots <- Filter(Negate(is.null), slots)
      
      if (length(filled_slots) == 0) {
        return(
          div(
            style = "border-bottom: 3px dashed #000; padding: 1rem 0; min-height: 50px; display: flex; align-items: center; justify-content: center;",
            span(style = "color: #999; font-size: 1.6rem; font-weight: 600;", "No players in lineup")
          )
        )
      }
      
      player_names <- sapply(filled_slots, function(x) x$player[1])
      current_selected <- selected_combo_players()
      
      div(
        style = "border-bottom: 3px dashed #000; padding: 1rem 0; min-height: 50px; display: flex; flex-wrap: wrap; gap: 0.8rem; align-items: center;",
        lapply(player_names, function(player) {
          is_selected <- player %in% current_selected
          
          # Escape player name for JavaScript (replace single quotes with escaped version)
          player_escaped <- gsub("'", "\\\\'", player)
          
          tags$button(
            class = if(is_selected) "combo-player-pill selected" else "combo-player-pill",
            onclick = sprintf("Shiny.setInputValue('%s', {player: '%s', action: '%s', nonce: Math.random()}, {priority: 'event'})",
                              ns("combo_player_click"), 
                              player_escaped,
                              if(is_selected) "remove" else "add"),
            player,
            if(is_selected) span(style = "margin-left: 0.5rem;", "×") else NULL
          )
        })
      )
    })
    
    # Handle combo player clicks
    observeEvent(input$combo_player_click, {
      req(input$combo_player_click)
      
      player <- input$combo_player_click$player
      action <- input$combo_player_click$action
      current <- selected_combo_players()
      
      if (action == "add") {
        if (length(current) >= 3) {
          showNotification("Maximum 3 players can be selected", type = "warning", duration = 2)
        } else {
          selected_combo_players(c(current, player))
        }
      } else if (action == "remove") {
        selected_combo_players(current[current != player])
      }
    })
    
    output$handbuild_ui <- renderUI({
      
      if (is.null(player_data()) || nrow(player_data()) == 0) {
        return(
          div(class = "results-panel",
              div(class = "section-header", "Handbuild Lineup"),
              div(style = "padding: 3rem; text-align: center; font-size: 1.8rem; color: #999;",
                  "Loading player data... Please wait.")
          )
        )
      }
      
      tagList(
        # Control Panel
        div(class = "control-panel",
            div(class = "section-header", "Build Your Lineup"),
            
            # Week, Slate, and Salary Selection
            div(style = "display: grid; grid-template-columns: 1fr 1fr 1fr; gap: 2rem; margin-bottom: 3rem;",
                div(
                  tags$label("Game Week", class = "dashed-label"),
                  numericInput(ns("week"), NULL, 
                               value = 11, min = 1, max = 18, step = 1)
                ),
                div(
                  tags$label("Select Slate", class = "dashed-label"),
                  selectInput(ns("slate"), NULL,
                              choices = c("Main" = "main", "Late" = "late"),
                              selected = "main")
                ),
                div(
                  tags$label("Salary Cap", class = "dashed-label"),
                  numericInput(ns("salary_cap"), NULL, 
                               value = 120, min = 50, max = 200, step = 0.1)
                )
            ),
            
            # Player Selection Row
            div(class = "control-row-2", style = "margin-bottom: 2rem;",
                div(
                  tags$label("Select Position", class = "dashed-label"),
                  selectInput(ns("filter_position"), NULL,
                              choices = c("All" = "all", "QB", "RB", "WR", "TE", "DST"),
                              selected = "all")
                ),
                div(
                  tags$label("Select Player", class = "dashed-label"),
                  selectInput(ns("selected_player"), NULL,
                              choices = c("Choose a player..." = ""))
                )
            ),
            
            # Autocomplete Button
            div(style = "margin-top: 2rem;",
                actionButton(ns("autocomplete"), "AUTOCOMPLETE LINEUP", 
                             class = "btn-primary",
                             style = "width: 100%;")
            )
        ),
        
        # Summary Cards
        uiOutput(ns("summary_cards")),
        
        # Lineup Table
        uiOutput(ns("lineup_table")),
        
        # Player Combos Section
        div(class = "results-panel",
            div(class = "section-header", "Player Combos"),
            
            # Player selector - custom horizontal pills
            div(style = "margin-bottom: 3rem;",
                tags$label("Select Players to Compare (max 3)", class = "dashed-label"),
                uiOutput(ns("combo_player_selector"))
            ),
            
            # Number of combos
            div(style = "margin-bottom: 2rem;",
                tags$label("Number of Combos", class = "dashed-label"),
                numericInput(ns("num_combos"), NULL,
                             value = 10, min = 1, max = 20, step = 1)
            ),
            
            # Generate button
            actionButton(ns("generate_combos"), "GENERATE COMBOS", 
                         class = "btn-primary",
                         style = "width: 100%; margin-bottom: 2rem;"),
            
            # Combo results
            uiOutput(ns("combo_results"))
        )
      )
    })
    
    # Update selected week/slate/salary
    observeEvent(input$week, {
      selected_week(input$week)
    })
    
    observeEvent(input$slate, {
      selected_slate(input$slate)
    })
    
    observeEvent(input$salary_cap, {
      selected_salary_cap(input$salary_cap)
    })
    
    # Calculate lineup stats
    lineup_stats <- reactive({
      slots <- reactiveValuesToList(lineup_slots)
      filled_slots <- Filter(Negate(is.null), slots)
      
      if (length(filled_slots) == 0) {
        return(list(
          total_salary = 0,
          remaining_salary = selected_salary_cap(),
          avg_remaining = selected_salary_cap() / 9,
          total_projection = 0,
          total_ceiling = 0,
          total_blended = 0,
          filled_count = 0
        ))
      }
      
      total_salary <- sum(sapply(filled_slots, function(x) x$salary[1]))
      remaining_salary <- selected_salary_cap() - total_salary
      filled_count <- length(filled_slots)
      remaining_count <- 9 - filled_count
      
      avg_remaining <- if (remaining_count > 0) remaining_salary / remaining_count else 0
      
      total_projection <- sum(sapply(filled_slots, function(x) x$full[1]))
      total_ceiling <- sum(sapply(filled_slots, function(x) x$ceiling[1]))
      total_blended <- sum(sapply(filled_slots, function(x) x$blended[1]))
      
      list(
        total_salary = total_salary,
        remaining_salary = remaining_salary,
        avg_remaining = avg_remaining,
        total_projection = total_projection,
        total_ceiling = total_ceiling,
        total_blended = total_blended,
        filled_count = filled_count
      )
    })
    
    # Calculate optimal projection for current week
    optimal_projection <- reactive({
      req(player_data(), selected_week(), selected_slate())
      
      week_data <- player_data() %>%
        filter(week == selected_week()) %>%
        filter(slate == selected_slate())
      
      optimal_lineup <- optimize_lineup(
        players = week_data,
        projection_col = "blended",
        salary_cap = selected_salary_cap(),
        locked_players = NULL,
        excluded_players = NULL,
        debug = FALSE
      )
      
      if (is.null(optimal_lineup)) return(0)
      
      # optimize_lineup returns a 'projection' column, not 'blended'
      sum(optimal_lineup$projection)
    })
    
    # Update player dropdown based on position filter and current lineup
    observe({
      req(player_data(), selected_week(), selected_slate(), input$filter_position)
      
      week_data <- player_data() %>%
        filter(week == selected_week()) %>%
        filter(slate == selected_slate())
      
      # Get already selected players
      slots <- reactiveValuesToList(lineup_slots)
      filled_players <- sapply(Filter(Negate(is.null), slots), function(x) x$player[1])
      
      # Get current salary usage
      stats <- lineup_stats()
      remaining_budget <- selected_salary_cap() - stats$total_salary
      
      # Filter by position if needed
      if (input$filter_position != "all") {
        week_data <- week_data %>%
          filter(position == input$filter_position)
      }
      
      # Exclude already selected players
      week_data <- week_data %>%
        filter(!(player %in% filled_players))
      
      # Filter to only players that fit within remaining budget
      week_data <- week_data %>%
        filter(salary <= remaining_budget)
      
      # Create choices
      if (nrow(week_data) == 0) {
        choices <- c("No affordable players available" = "")
      } else {
        week_data <- week_data %>%
          arrange(desc(blended))
        
        player_labels <- sprintf("%s - %s - $%.1f - %.1f pts",
                                 week_data$player,
                                 week_data$position,
                                 week_data$salary,
                                 week_data$blended)
        
        choices <- setNames(week_data$player, player_labels)
        choices <- c("Choose a player..." = "", choices)
      }
      
      updateSelectInput(session, "selected_player", choices = choices)
    })
    
    # Add player to lineup
    observeEvent(input$selected_player, {
      req(input$selected_player != "")
      req(player_data(), selected_week(), selected_slate())
      
      week_data <- player_data() %>%
        filter(week == selected_week()) %>%
        filter(slate == selected_slate())
      
      player_row <- week_data %>%
        filter(player == input$selected_player)
      
      if (nrow(player_row) == 0) return()
      
      # Check salary cap before adding
      stats <- lineup_stats()
      player_salary <- player_row$salary[1]
      
      if (stats$total_salary + player_salary > selected_salary_cap()) {
        showNotification(
          sprintf("Cannot add %s - would exceed salary cap ($%.1f + $%.1f = $%.1f > $%.1f)", 
                  input$selected_player, 
                  stats$total_salary,
                  player_salary,
                  stats$total_salary + player_salary,
                  selected_salary_cap()),
          type = "warning",
          duration = 5
        )
        updateSelectInput(session, "selected_player", selected = "")
        return()
      }
      
      pos <- player_row$position[1]
      assigned <- FALSE
      
      # Try to assign to appropriate slot
      if (pos == "QB" && is.null(lineup_slots$QB)) {
        lineup_slots$QB <- player_row
        assigned <- TRUE
      } else if (pos == "RB") {
        if (is.null(lineup_slots$RB1)) {
          lineup_slots$RB1 <- player_row
          assigned <- TRUE
        } else if (is.null(lineup_slots$RB2)) {
          lineup_slots$RB2 <- player_row
          assigned <- TRUE
        } else if (is.null(lineup_slots$FLEX)) {
          lineup_slots$FLEX <- player_row
          assigned <- TRUE
        }
      } else if (pos == "WR") {
        if (is.null(lineup_slots$WR1)) {
          lineup_slots$WR1 <- player_row
          assigned <- TRUE
        } else if (is.null(lineup_slots$WR2)) {
          lineup_slots$WR2 <- player_row
          assigned <- TRUE
        } else if (is.null(lineup_slots$WR3)) {
          lineup_slots$WR3 <- player_row
          assigned <- TRUE
        } else if (is.null(lineup_slots$FLEX)) {
          lineup_slots$FLEX <- player_row
          assigned <- TRUE
        }
      } else if (pos == "TE") {
        if (is.null(lineup_slots$TE)) {
          lineup_slots$TE <- player_row
          assigned <- TRUE
        } else if (is.null(lineup_slots$FLEX)) {
          lineup_slots$FLEX <- player_row
          assigned <- TRUE
        }
      } else if (pos == "DST" && is.null(lineup_slots$DST)) {
        lineup_slots$DST <- player_row
        assigned <- TRUE
      }
      
      if (!assigned) {
        showNotification(
          sprintf("No available slot for %s", input$selected_player),
          type = "warning",
          duration = 3
        )
      }
      
      # Reset selection
      updateSelectInput(session, "selected_player", selected = "")
    })
    
    
    # Reactive value to store combo lineups
    combo_lineups <- reactiveVal(NULL)
    
    # Generate combo lineups
    observeEvent(input$generate_combos, {
      req(player_data(), selected_week(), selected_slate())
      
      cat("\n=== GENERATING COMBOS ===\n")
      
      # Get players to replace
      players_to_replace <- selected_combo_players()
      if (is.null(players_to_replace) || length(players_to_replace) == 0) {
        showNotification("Please select players to compare", 
                         type = "warning", duration = 3)
        return()
      }
      
      cat("Players to replace:", paste(players_to_replace, collapse = ", "), "\n")
      
      week_data <- player_data() %>%
        filter(week == selected_week()) %>%
        filter(slate == selected_slate())
      
      if (nrow(week_data) == 0) {
        showNotification("No players available for this week/slate", 
                         type = "warning", duration = 5)
        return()
      }
      
      # Get the current lineup slots
      slots <- reactiveValuesToList(lineup_slots)
      filled_slots <- Filter(Negate(is.null), slots)
      
      showNotification("Generating combo lineups...", 
                       type = "message", duration = NULL, id = "combo_notif")
      
      tryCatch({
        # Use helper function to generate combos
        combos <- generate_combo_lineups(
          week_data = week_data,
          players_to_replace = players_to_replace,
          filled_slots = filled_slots,
          num_combos = input$num_combos
        )
        
        combo_lineups(combos)
        
        removeNotification("combo_notif")
        showNotification(
          sprintf("✓ Generated %d combo lineups", length(combos)),
          type = "message",
          duration = 3
        )
        
        cat("=== COMBOS GENERATED ===\n")
        cat("Number of combos stored:", length(combos), "\n\n")
        
      }, error = function(e) {
        cat("[ERROR]", e$message, "\n")
        removeNotification("combo_notif")
        showNotification(
          paste("Error generating combos:", e$message),
          type = "error",
          duration = 10
        )
      })
    })
    
    # Render combo results
    output$combo_results <- renderUI({
      lineups <- combo_lineups()
      
      cat("[COMBO RENDER] Triggered. Lineups:", if(is.null(lineups)) "NULL" else length(lineups), "\n")
      
      if (is.null(lineups) || length(lineups) == 0) {
        return(
          div(style = "padding: 3rem; text-align: center; color: #666; font-size: 1.6rem;",
              "Select players to compare and click GENERATE COMBOS")
        )
      }
      
      # Get the players being compared (locked players)
      locked_players <- selected_combo_players()
      if (is.null(locked_players) || length(locked_players) == 0) {
        locked_players <- character(0)
      }
      
      # Calculate total projection of players being REPLACED (for comparison)
      slots <- reactiveValuesToList(lineup_slots)
      filled_slots <- Filter(Negate(is.null), slots)
      
      replaced_total <- 0
      for (slot_data in filled_slots) {
        if (slot_data$player[1] %in% locked_players) {
          replaced_total <- replaced_total + slot_data$blended[1]
        }
      }
      
      # Sort lineups by total projection (best differential first)
      lineups_sorted <- lineups[order(sapply(lineups, function(x) sum(x$blended)), decreasing = TRUE)]
      
      cat("[COMBO RENDER] Rendering", length(lineups_sorted), "combo cards\n")
      cat("[COMBO RENDER] Replaced players total projection:", replaced_total, "\n")
      
      # Use helper function to render cards
      render_combo_cards(
        lineups = lineups_sorted,
        locked_players = locked_players,
        current_total = replaced_total
      )
    })
    
    # Clear all lineup slots
    observeEvent(input$clear_all, {
      lineup_slots$QB <- NULL
      lineup_slots$RB1 <- NULL
      lineup_slots$RB2 <- NULL
      lineup_slots$WR1 <- NULL
      lineup_slots$WR2 <- NULL
      lineup_slots$WR3 <- NULL
      lineup_slots$TE <- NULL
      lineup_slots$FLEX <- NULL
      lineup_slots$DST <- NULL
      
      showNotification("Lineup cleared", type = "message", duration = 2)
    })
    
    # Autocomplete lineup
    observeEvent(input$autocomplete, {
      cat("\n=== AUTOCOMPLETE DEBUG START ===\n")
      
      req(player_data(), selected_week(), selected_slate())
      
      week_data <- player_data() %>%
        filter(week == selected_week()) %>%
        filter(slate == selected_slate())
      
      cat("Week data loaded:", nrow(week_data), "players\n")
      cat("Salary cap:", selected_salary_cap(), "\n")
      
      # Get currently filled players to LOCK (not exclude)
      filled_players <- c()
      slots <- reactiveValuesToList(lineup_slots)
      for (slot_data in slots) {
        if (!is.null(slot_data)) {
          filled_players <- c(filled_players, slot_data$player[1])
        }
      }
      
      cat("Currently filled players (will be LOCKED):", paste(filled_players, collapse = ", "), "\n")
      
      # Use FULL salary cap, but lock the filled players
      # The optimizer will include them and find the best complementary players
      cat("Using full salary cap:", selected_salary_cap(), "\n")
      
      # Call optimize_lineup with locked players (not excluded)
      optimal_lineup <- optimize_lineup(
        players = week_data,
        projection_col = "blended",
        salary_cap = selected_salary_cap(),
        locked_players = filled_players,
        excluded_players = NULL,
        debug = TRUE
      )
      
      if (is.null(optimal_lineup)) {
        cat("ERROR: No optimal lineup found\n")
        showNotification("Unable to complete lineup - try adjusting your selections or salary cap", 
                         type = "error", duration = 5)
        return()
      }
      
      cat("Optimal lineup found with", nrow(optimal_lineup), "players\n")
      
      # Clear all slots first
      lineup_slots$QB <- NULL
      lineup_slots$RB1 <- NULL
      lineup_slots$RB2 <- NULL
      lineup_slots$WR1 <- NULL
      lineup_slots$WR2 <- NULL
      lineup_slots$WR3 <- NULL
      lineup_slots$TE <- NULL
      lineup_slots$FLEX <- NULL
      lineup_slots$DST <- NULL
      
      # Fill ALL slots with optimal players
      for (i in 1:nrow(optimal_lineup)) {
        player_row <- optimal_lineup[i, ]
        pos <- player_row$position[1]
        
        cat("\nProcessing player", i, ":", player_row$player[1], "(", pos, ")\n")
        
        # Find the original player data with all fields
        full_player_data <- week_data %>%
          filter(player == player_row$player[1])
        
        if (nrow(full_player_data) == 0) next
        
        cat("  Adding", full_player_data$player[1], "to", pos, "\n")
        
        # Assign to appropriate slot
        if (pos == "QB" && is.null(lineup_slots$QB)) {
          lineup_slots$QB <- full_player_data
        } else if (pos == "RB") {
          if (is.null(lineup_slots$RB1)) {
            lineup_slots$RB1 <- full_player_data
          } else if (is.null(lineup_slots$RB2)) {
            lineup_slots$RB2 <- full_player_data
          } else if (is.null(lineup_slots$FLEX)) {
            lineup_slots$FLEX <- full_player_data
          }
        } else if (pos == "WR") {
          if (is.null(lineup_slots$WR1)) {
            lineup_slots$WR1 <- full_player_data
          } else if (is.null(lineup_slots$WR2)) {
            lineup_slots$WR2 <- full_player_data
          } else if (is.null(lineup_slots$WR3)) {
            lineup_slots$WR3 <- full_player_data
          } else if (is.null(lineup_slots$FLEX)) {
            lineup_slots$FLEX <- full_player_data
          }
        } else if (pos == "TE") {
          if (is.null(lineup_slots$TE)) {
            lineup_slots$TE <- full_player_data
          } else if (is.null(lineup_slots$FLEX)) {
            lineup_slots$FLEX <- full_player_data
          }
        } else if (pos == "DST" && is.null(lineup_slots$DST)) {
          lineup_slots$DST <- full_player_data
        }
      }
      
      cat("SUCCESS: Lineup autocompleted\n")
      cat("=== AUTOCOMPLETE DEBUG END ===\n\n")
      
      final_stats <- lineup_stats()
      showNotification(sprintf("Lineup autocompleted! Used $%.1f of $%.1f", 
                               final_stats$total_salary, selected_salary_cap()), 
                       type = "message", duration = 3)
    })
    
    # Summary cards
    output$summary_cards <- renderUI({
      stats <- lineup_stats()
      optimal <- optimal_projection()
      diff_vs_optimal <- optimal - stats$total_blended
      
      cat("[SUMMARY] Stats total_blended:", stats$total_blended, "\n")
      cat("[SUMMARY] Optimal projection:", optimal, "\n")
      cat("[SUMMARY] Difference:", diff_vs_optimal, "\n")
      
      div(class = "results-panel",
          div(class = "section-header", "Lineup Summary"),
          
          div(style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); gap: 2rem; margin-bottom: 2rem;",
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", style = "font-size: 1.3rem;", "TOTAL SALARY"),
                  div(class = "stat-value", style = "font-size: 3rem;", sprintf("$%.1f", stats$total_salary))
              ),
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", style = "font-size: 1.3rem;", "PROJECTION (BLENDED)"),
                  div(class = "stat-value", style = "font-size: 3rem; color: #ffb904;", sprintf("%.1f", stats$total_blended))
              ),
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", style = "font-size: 1.3rem;", "PROJECTION (CEILING)"),
                  div(class = "stat-value", style = "font-size: 3rem; color: #ffb904;", sprintf("%.1f", stats$total_ceiling))
              ),
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", style = "font-size: 1.3rem;", "VS OPTIMAL"),
                  div(class = "stat-value", style = sprintf("font-size: 3rem; color: %s;", if(diff_vs_optimal > 0) "#ff5052" else "#4caf50"), 
                      sprintf("%.1f", -diff_vs_optimal))
              )
          )
      )
    })
    
    # Lineup table
    output$lineup_table <- renderUI({
      
      # Get QB team for stacking highlight
      qb_team <- if (!is.null(lineup_slots$QB)) lineup_slots$QB$team[1] else NULL
      
      create_slot_row <- function(slot_name, label, player_data) {
        if (is.null(player_data)) {
          tags$tr(
            style = "border-bottom: 2px solid #e0e0e0;",
            tags$td(
              style = "padding: 1.5rem; width: 100px;",
              span(style = "font-family: 'Archivo', sans-serif; font-weight: 900; background: #000; color: #fff; padding: 0.6rem 1rem; border-radius: 4px; font-size: 1.8rem;",
                   label)
            ),
            tags$td(
              colspan = "7",
              style = "padding: 1.5rem; color: #999; font-style: italic; font-size: 1.8rem;",
              "Empty slot"
            )
          )
        } else {
          # Check if player is from same team as QB (for stacking highlight)
          is_stack <- !is.null(qb_team) && player_data$team[1] == qb_team && slot_name != "QB"
          row_bg <- if (is_stack) "background-color: #fff9e6;" else ""
          
          tags$tr(
            style = sprintf("border-bottom: 2px solid #e0e0e0; %s", row_bg),
            tags$td(
              style = "padding: 1.5rem; width: 100px;",
              span(style = "font-family: 'Archivo', sans-serif; font-weight: 900; background: #000; color: #fff; padding: 0.6rem 1rem; border-radius: 4px; font-size: 1.8rem;",
                   label)
            ),
            tags$td(
              style = "padding: 1.5rem;",
              create_headshot_html(player_data$headshot_url[1], player_data$team_bg_color[1], "small", player_data$position[1], player_data$team[1])
            ),
            tags$td(
              style = "padding: 1.5rem; font-weight: 600; font-size: 2.2rem;",
              div(player_data$player[1]),
              create_matchup_html(player_data$team[1], player_data$opponent[1], player_data$home[1])
            ),
            tags$td(
              style = "padding: 1.5rem; text-align: center; font-weight: 600; font-size: 2.2rem;",
              sprintf("$%.1f", player_data$salary[1])
            ),
            tags$td(
              style = "padding: 1.5rem; text-align: center; font-weight: 600; font-size: 2.2rem;",
              sprintf("%.1f", player_data$full[1])
            ),
            tags$td(
              style = "padding: 1.5rem; text-align: center; font-weight: 600; font-size: 2.2rem;",
              sprintf("%.1f", player_data$ceiling[1])
            ),
            tags$td(
              style = "padding: 1.5rem; text-align: center; font-weight: 600; font-size: 2.2rem; color: #ffb904;",
              sprintf("%.1f", player_data$blended[1])
            ),
            tags$td(
              style = "padding: 1.5rem; text-align: center;",
              actionButton(ns(paste0("remove_", slot_name)), 
                           icon("times"),
                           class = "btn-secondary",
                           style = "padding: 0.5rem 1rem; font-size: 1.4rem;")
            )
          )
        }
      }
      
      # Add observers for remove buttons
      lapply(c("QB", "RB1", "RB2", "WR1", "WR2", "WR3", "TE", "FLEX", "DST"), function(slot) {
        observeEvent(input[[paste0("remove_", slot)]], {
          lineup_slots[[slot]] <- NULL
        }, ignoreInit = TRUE)
      })
      
      div(class = "results-panel",
          div(class = "section-header", "Your Lineup"),
          
          # Clear All button
          div(style = "margin-bottom: 2rem;",
              actionButton(ns("clear_all"), "CLEAR ALL", 
                           class = "btn-secondary",
                           style = "width: 100%;")
          ),
          
          tags$table(
            style = "width: 100%; border-collapse: collapse; font-family: 'Public Sans', sans-serif;",
            
            tags$thead(
              tags$tr(style = "background: #000; color: #fff; font-weight: 700; text-transform: uppercase; font-size: 1.9rem;",
                      tags$th(style = "padding: 1.8rem; text-align: left; border: 1px solid #000;", "Slot"),
                      tags$th(style = "padding: 1.8rem; text-align: left; border: 1px solid #000; width: 80px;", ""),
                      tags$th(style = "padding: 1.8rem; text-align: left; border: 1px solid #000;", "Player"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 120px;", "Salary"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 120px;", "Median"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 120px;", "Ceiling"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 120px;", "Blended"),
                      tags$th(style = "padding: 1.8rem; text-align: center; border: 1px solid #000; width: 80px;", "")
              )
            ),
            
            tags$tbody(
              create_slot_row("QB", "QB", lineup_slots$QB),
              create_slot_row("RB1", "RB", lineup_slots$RB1),
              create_slot_row("RB2", "RB", lineup_slots$RB2),
              create_slot_row("WR1", "WR", lineup_slots$WR1),
              create_slot_row("WR2", "WR", lineup_slots$WR2),
              create_slot_row("WR3", "WR", lineup_slots$WR3),
              create_slot_row("TE", "TE", lineup_slots$TE),
              create_slot_row("FLEX", "FLEX", lineup_slots$FLEX),
              create_slot_row("DST", "DST", lineup_slots$DST)
            )
          )
      )
    })
  })
}