# FFPC SF Draft Board Module

draft_board_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    div(class = "control-panel",
        div(class = "control-section",
            h2(class = "section-header", "Import Rankings"),
            div(class = "control-row",
                div(class = "form-group",
                    tags$label("Select Rankings File", class = "dashed-label"),
                    fileInput(ns("rankings_file"), NULL, 
                              accept = c(".csv"))
                )
            )
        ),
        div(class = "control-section",
            h2(class = "section-header", "Draft Settings"),
            div(class = "control-row-2",
                div(class = "form-group",
                    tags$label("My Draft Spot", class = "dashed-label"),
                    numericInput(ns("draft_spot"), NULL, value = 1, min = 1, max = 12, step = 1)
                ),
                div(class = "form-group",
                    tags$label("Team Filter", class = "dashed-label"),
                    selectInput(ns("team_filter"), NULL, 
                                choices = c("All Teams" = "all"),
                                selected = "all")
                )
            )
        ),
        div(class = "control-section",
            actionButton(ns("reset_board"), "Reset Board", class = "btn-primary")
        )
    ),
    div(class = "results-panel",
        div(class = "results-header",
            h3(class = "results-title", "Draft Board"),
            div(style = "display: flex; gap: 2rem; align-items: center;",
                div(
                  span(class = "stat-label", "Current Pick: "),
                  textOutput(ns("current_pick"), inline = TRUE)
                ),
                div(
                  span(class = "stat-label", "Players Remaining: "),
                  textOutput(ns("players_remaining"), inline = TRUE)
                )
            )
        ),
        reactableOutput(ns("draft_table"))
    )
  )
}

draft_board_server <- function(id, player_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    cat("\n[DRAFT BOARD] Module initialized\n")
    
    # Store draft data
    draft_data <- reactiveVal(NULL)
    drafted_players <- reactiveVal(character(0))
    
    # Helper function to get heatmap color for % VALUE columns
    # Positive = good value (available later than expected)
    # Negative = bad value (going earlier than expected)
    get_heatmap_color <- function(pct_value) {
      if (is.na(pct_value)) return("#ffffff")
      
      # Bin into 5% increments
      bin <- floor(pct_value / 5) * 5
      
      # Diverging color scale: green (positive/good) to orange (negative/bad)
      # Positive values (falling/later = good value)
      if (bin >= 20) return("#1a5f3d")       # Dark green
      else if (bin >= 15) return("#2d7a4f")  # Medium-dark green
      else if (bin >= 10) return("#4caf50")  # Medium green
      else if (bin >= 5) return("#81c784")   # Light green
      else if (bin > 0) return("#c8e6c9")    # Very light green
      # Neutral zone
      else if (bin == 0) return("#fff9e6")   # Cream background
      # Negative values (rising/earlier = bad value)
      else if (bin >= -5) return("#ffe0b2")  # Very light orange
      else if (bin >= -10) return("#ffb74d") # Light orange
      else if (bin >= -15) return("#ff9800") # Medium orange
      else if (bin >= -20) return("#f57c00") # Medium-dark orange
      else return("#e65100")                  # Dark orange
    }
    
    # Load rankings file
    observeEvent(input$rankings_file, {
      req(input$rankings_file)
      
      cat("\n[DRAFT BOARD] Loading rankings file:", input$rankings_file$name, "\n")
      
      tryCatch({
        raw_data <- read.csv(input$rankings_file$datapath, stringsAsFactors = FALSE)
        
        cat("[DRAFT BOARD] Loaded", nrow(raw_data), "rows\n")
        
        # Map columns and calculate ADP_RANK based on ADP values
        rankings <- raw_data %>%
          arrange(ADP) %>%
          mutate(
            REMOVE = "✕",
            ADP_RANK = row_number(),
            PLAYER = Name,
            POSITION = Position,
            TEAM = Team,
            ETR_RANK = ETR_Rank
          ) %>%
          select(REMOVE, ADP_RANK, ADP, ETR_RANK, PLAYER, TEAM, POSITION)
        
        # Match with player_data for headshots
        if (!is.null(player_data())) {
          pd <- player_data()
          
          rankings$headshot_url <- sapply(rankings$PLAYER, function(name) {
            match_row <- pd[pd$player == name, ]
            if (nrow(match_row) > 0) {
              match_row$headshot_url[1]
            } else {
              "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png"
            }
          })
          
          rankings$team_bg_color <- sapply(rankings$PLAYER, function(name) {
            match_row <- pd[pd$player == name, ]
            if (nrow(match_row) > 0) {
              match_row$team_bg_color[1]
            } else {
              "#cccccc"
            }
          })
          
          matched_count <- sum(rankings$headshot_url != "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png")
          cat("[DRAFT BOARD] Matched", matched_count, "of", nrow(rankings), "players\n")
        } else {
          rankings$headshot_url <- "https://a.espncdn.com/combiner/i?img=/i/headshots/nophoto.png"
          rankings$team_bg_color <- "#cccccc"
        }
        
        rankings$drafted <- FALSE
        draft_data(rankings)
        drafted_players(character(0))
        
        # Update team filter choices
        teams <- sort(unique(rankings$TEAM[rankings$TEAM != ""]))
        
        updateSelectInput(session, "team_filter", 
                          choices = c("All Teams" = "all", setNames(teams, teams)))
        
        showNotification("Rankings loaded successfully! Click X to remove players.", type = "message", duration = 5)
        
      }, error = function(e) {
        cat("[DRAFT BOARD ERROR]", e$message, "\n")
        showNotification(paste("Error loading file:", e$message), type = "error", duration = 10)
      })
    })
    
    # Calculate pick positions for snake draft
    calculate_my_picks <- function(draft_spot, total_original, players_remaining) {
      picks <- integer(0)
      picks_light_before <- integer(0)
      picks_light_after <- integer(0)
      
      total_drafted <- total_original - players_remaining
      
      for (round in 1:20) {
        if (round %% 2 == 1) {
          pick_num <- (round - 1) * 12 + draft_spot
        } else {
          pick_num <- (round - 1) * 12 + (13 - draft_spot)
        }
        
        board_position <- pick_num - total_drafted
        
        if (board_position > 0 && board_position <= players_remaining) {
          picks <- c(picks, board_position)
          
          if (board_position - 2 > 0) picks_light_before <- c(picks_light_before, board_position - 2)
          if (board_position - 1 > 0) picks_light_before <- c(picks_light_before, board_position - 1)
          
          if (board_position + 1 <= players_remaining) picks_light_after <- c(picks_light_after, board_position + 1)
          if (board_position + 2 <= players_remaining) picks_light_after <- c(picks_light_after, board_position + 2)
        }
      }
      
      list(
        my_picks = unique(picks),
        light_before = unique(picks_light_before),
        light_after = unique(picks_light_after)
      )
    }
    
    # Output: Current pick number
    output$current_pick <- renderText({
      req(draft_data())
      data <- draft_data()
      total_original <- nrow(data)
      remaining <- sum(!data$drafted)
      current_pick <- total_original - remaining + 1
      paste0(current_pick)
    })
    
    # Output: Players remaining count
    output$players_remaining <- renderText({
      req(draft_data())
      data <- draft_data()
      remaining <- sum(!data$drafted)
      paste0(remaining)
    })
    
    # Output: Draft table
    output$draft_table <- renderReactable({
      req(draft_data())
      
      data <- draft_data()
      total_original <- nrow(data)
      available <- data[!data$drafted, ]
      
      if (nrow(available) == 0) {
        return(NULL)
      }
      
      # Calculate how many have been drafted
      total_drafted <- total_original - nrow(available)
      
      cat("\n[VALUE CALC] Total drafted:", total_drafted, "\n")
      cat("[VALUE CALC] Current pick:", total_drafted + 1, "\n")
      
      # Add dynamic calculations
      # When ACTUAL_PICK > ADP/ETR_RANK, player is available LATER = POSITIVE value (good)
      # When ACTUAL_PICK < ADP/ETR_RANK, player is going EARLIER = NEGATIVE value (bad)
      available <- available %>%
        mutate(
          BOARD_POSITION = row_number(),
          ACTUAL_PICK = BOARD_POSITION + total_drafted,
          # Positive when available later (ACTUAL > ADP), negative when going earlier (ACTUAL < ADP)
          ADP_PCT_VALUE = ((ACTUAL_PICK - ADP) / ADP) * 100,
          ETR_PCT_VALUE = ((ACTUAL_PICK - ETR_RANK) / ETR_RANK) * 100
        )
      
      # Debug first 5 rows
      if (nrow(available) >= 5) {
        cat("[VALUE CALC] First 5 players:\n")
        for (i in 1:5) {
          cat(sprintf("  %s: ADP=%.1f, ETR=%d, Board=%d, Actual=%d, ADP%%=%.1f%%, ETR%%=%.1f%%\n",
                      available$PLAYER[i], available$ADP[i], available$ETR_RANK[i], 
                      available$BOARD_POSITION[i], available$ACTUAL_PICK[i], 
                      available$ADP_PCT_VALUE[i], available$ETR_PCT_VALUE[i]))
        }
      }
      
      # Calculate pick positions
      draft_spot <- input$draft_spot
      if (is.null(draft_spot)) draft_spot <- 1
      
      pick_info <- calculate_my_picks(draft_spot, total_original, nrow(available))
      
      # Team filter
      team_filter <- input$team_filter
      if (is.null(team_filter)) team_filter <- "all"
      
      reactable(
        available,
        pagination = FALSE,
        defaultPageSize = nrow(available),
        highlight = TRUE,
        bordered = TRUE,
        defaultColDef = colDef(
          headerStyle = list(
            background = "#000",
            color = "#fff",
            fontWeight = "700",
            textTransform = "uppercase",
            fontSize = "1.2rem",
            padding = "12px"
          ),
          style = list(
            fontSize = "1.4rem",
            padding = "10px"
          )
        ),
        columns = list(
          BOARD_POSITION = colDef(show = FALSE),
          ACTUAL_PICK = colDef(show = FALSE),
          REMOVE = colDef(
            name = "",
            width = 50,
            sortable = FALSE,
            cell = function(value, index) {
              player_name <- available$PLAYER[index]
              tags$button(
                value,
                onclick = sprintf(
                  "Shiny.setInputValue('%s', '%s', {priority: 'event'});",
                  ns("remove_player"),
                  gsub("'", "\\\\'", player_name)
                ),
                style = "background: #fff; border: 2px solid #000; color: #000; font-weight: 900; font-size: 1.6rem; width: 32px; height: 32px; padding: 0; cursor: pointer; border-radius: 0; transition: all 0.15s ease;"
              )
            },
            style = function(value, index) {
              base_style <- list()
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
              }
              else if (index %in% pick_info$light_before || index %in% pick_info$light_after) {
                base_style$background <- "#fff4cc"
              }
              
              base_style
            }
          ),
          ADP_RANK = colDef(
            name = "ADP RANK",
            width = 100,
            align = "center",
            style = function(value, index) {
              base_style <- list(fontWeight = "700")
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
                base_style$fontWeight <- "900"
              }
              else if (index %in% pick_info$light_before) {
                base_style$background <- "#fff4cc"
              }
              else if (index %in% pick_info$light_after) {
                base_style$background <- "#fff4cc"
              }
              
              base_style
            }
          ),
          ADP = colDef(
            name = "ADP",
            width = 80,
            align = "center",
            format = colFormat(digits = 1),
            style = function(value, index) {
              base_style <- list()
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
                base_style$fontWeight <- "900"
              }
              else if (index %in% pick_info$light_before || index %in% pick_info$light_after) {
                base_style$background <- "#fff4cc"
              }
              
              base_style
            }
          ),
          ETR_RANK = colDef(
            name = "ETR RANK",
            width = 100,
            align = "center",
            style = function(value, index) {
              base_style <- list()
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
                base_style$fontWeight <- "900"
              }
              else if (index %in% pick_info$light_before || index %in% pick_info$light_after) {
                base_style$background <- "#fff4cc"
              }
              
              base_style
            }
          ),
          PLAYER = colDef(
            name = "PLAYER",
            minWidth = 200,
            cell = function(value, index) {
              headshot_url <- available$headshot_url[index]
              team_bg <- available$team_bg_color[index]
              
              div(
                style = "display: flex; align-items: center; gap: 12px;",
                div(
                  class = "player-headshot-container",
                  style = "width: 50px; height: 50px; margin: 0;",
                  div(
                    class = "player-headshot-bg",
                    style = sprintf("background-color: %s;", team_bg)
                  ),
                  tags$img(
                    src = headshot_url,
                    class = "player-headshot",
                    style = "width: 100%; height: 100%; border-width: 3px;"
                  )
                ),
                div(
                  style = "font-weight: 700; font-size: 1.5rem;",
                  value
                )
              )
            },
            style = function(value, index) {
              base_style <- list()
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
              }
              else if (index %in% pick_info$light_before || index %in% pick_info$light_after) {
                base_style$background <- "#fff4cc"
              }
              
              base_style
            }
          ),
          TEAM = colDef(
            name = "TEAM",
            width = 80,
            align = "center",
            style = function(value, index) {
              base_style <- list(fontWeight = "700")
              
              if (team_filter != "all" && value == team_filter) {
                base_style$background <- "#cce5ff"
              }
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
                base_style$fontWeight <- "900"
              }
              else if (index %in% pick_info$light_before || index %in% pick_info$light_after) {
                if (team_filter != "all" && value == team_filter) {
                  base_style$background <- "#cce5ff"
                } else {
                  base_style$background <- "#fff4cc"
                }
              }
              
              base_style
            }
          ),
          POSITION = colDef(
            name = "POSITION",
            width = 100,
            align = "center",
            style = function(value, index) {
              base_style <- list(fontWeight = "700")
              
              if (index %in% pick_info$my_picks) {
                base_style$background <- "#ffb904"
                base_style$fontWeight <- "900"
              }
              else if (index %in% pick_info$light_before || index %in% pick_info$light_after) {
                base_style$background <- "#fff4cc"
              }
              
              base_style
            }
          ),
          ADP_PCT_VALUE = colDef(
            name = "ADP % VALUE",
            width = 120,
            align = "center",
            format = colFormat(digits = 1, suffix = "%"),
            style = function(value, index) {
              base_style <- list(fontWeight = "700")
              
              # Apply heatmap color
              pct_val <- available$ADP_PCT_VALUE[index]
              base_style$background <- get_heatmap_color(pct_val)
              
              # Dark text for light backgrounds, light text for dark backgrounds
              if (!is.na(pct_val) && pct_val >= 10) {
                base_style$color <- "#fff"
              }
              
              base_style
            }
          ),
          ETR_PCT_VALUE = colDef(
            name = "ETR % VALUE",
            width = 120,
            align = "center",
            format = colFormat(digits = 1, suffix = "%"),
            style = function(value, index) {
              base_style <- list(fontWeight = "700")
              
              # Apply heatmap color (same as ADP % VALUE)
              pct_val <- available$ETR_PCT_VALUE[index]
              base_style$background <- get_heatmap_color(pct_val)
              
              # Dark text for light backgrounds, light text for dark backgrounds
              if (!is.na(pct_val) && pct_val >= 10) {
                base_style$color <- "#fff"
              }
              
              base_style
            }
          ),
          headshot_url = colDef(show = FALSE),
          team_bg_color = colDef(show = FALSE),
          drafted = colDef(show = FALSE)
        )
      )
    })
    
    # Remove player on click
    observeEvent(input$remove_player, {
      req(draft_data(), input$remove_player)
      
      data <- draft_data()
      player_name <- input$remove_player
      
      data$drafted[data$PLAYER == player_name] <- TRUE
      drafted_players(c(drafted_players(), player_name))
      draft_data(data)
    })
    
    # Reset board
    observeEvent(input$reset_board, {
      req(draft_data())
      
      data <- draft_data()
      data$drafted <- FALSE
      draft_data(data)
      drafted_players(character(0))
      
      showNotification("Draft board reset!", type = "message", duration = 2)
    })
  })
}