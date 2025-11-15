# Lineup Results Module

library(shiny)
library(tidyverse)

lineup_results_ui <- function(id) {
  ns <- NS(id)
  uiOutput(ns("results_ui"))
}

lineup_results_server <- function(id, lineups, salary_cap) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Reactive values for filters
    active_player_filters <- reactiveVal(character(0))  # Multiple players
    active_flex_filter <- reactiveVal(NULL)
    
    # Handle player card clicks - toggle on/off
    observeEvent(input$player_filter_click, {
      current_filters <- active_player_filters()
      clicked_player <- input$player_filter_click
      
      if (clicked_player %in% current_filters) {
        # Remove if already selected
        active_player_filters(setdiff(current_filters, clicked_player))
      } else {
        # Add to selection
        active_player_filters(c(current_filters, clicked_player))
      }
      
      # Clear flex filter when player selected
      if (length(active_player_filters()) > 0) {
        active_flex_filter(NULL)
      }
    })
    
    # Handle flex position card clicks
    observeEvent(input$flex_filter_click, {
      if (!is.null(active_flex_filter()) && active_flex_filter() == input$flex_filter_click) {
        # Toggle off if clicking the same position
        active_flex_filter(NULL)
      } else {
        active_flex_filter(input$flex_filter_click)
        active_player_filters(character(0))  # Clear player filters when flex selected
      }
    })
    
    # Handle clear filter button
    observeEvent(input$clear_filter, {
      active_player_filters(character(0))
      active_flex_filter(NULL)
    })
    
    # Filtered lineups based on active filters
    filtered_lineups <- reactive({
      req(lineups())
      
      all_lineups <- lineups()
      
      # Filter by players if any selected
      if (length(active_player_filters()) > 0) {
        all_lineups <- Filter(function(lineup) {
          # Lineup must contain ALL selected players
          all(active_player_filters() %in% lineup$player)
        }, all_lineups)
      }
      
      # Filter by flex position if active
      if (!is.null(active_flex_filter())) {
        all_lineups <- Filter(function(lineup) {
          rb_count <- sum(lineup$position == "RB")
          wr_count <- sum(lineup$position == "WR")
          te_count <- sum(lineup$position == "TE")
          
          flex_pos <- case_when(
            rb_count >= 3 ~ "RB",
            wr_count >= 4 ~ "WR",
            te_count >= 2 ~ "TE",
            TRUE ~ "Unknown"
          )
          
          flex_pos == active_flex_filter()
        }, all_lineups)
      }
      
      all_lineups
    })
    
    player_exposure <- reactive({
      req(lineups())
      all_players <- do.call(rbind, lineups())
      all_players %>%
        group_by(player, position, team, opponent, home, headshot_url, team_bg_color) %>%
        summarise(
          count = n(),
          exposure = n() / length(lineups()) * 100,
          avg_projection = mean(projection),
          salary = first(salary),
          value = first(value),
          .groups = "drop"
        ) %>%
        arrange(desc(exposure))
    })
    
    output$results_ui <- renderUI({
      req(lineups())
      
      all_projections <- sapply(lineups(), function(x) sum(x$projection))
      all_salaries <- sapply(lineups(), function(x) sum(x$salary))
      all_values <- sapply(lineups(), function(x) mean(x$value))
      
      flex_usage <- do.call(rbind, lapply(lineups(), function(lineup) {
        rb_count <- sum(lineup$position == "RB")
        wr_count <- sum(lineup$position == "WR")
        te_count <- sum(lineup$position == "TE")
        
        flex_pos <- case_when(
          rb_count >= 3 ~ "RB",
          wr_count >= 4 ~ "WR",
          te_count >= 2 ~ "TE",
          TRUE ~ "Unknown"
        )
        data.frame(flex_position = flex_pos)
      }))
      
      flex_summary <- flex_usage %>%
        group_by(flex_position) %>%
        summarise(count = n(), .groups = "drop") %>%
        mutate(pct = count / sum(count) * 100) %>%
        arrange(desc(count))
      
      tagList(
        # Summary Analysis
        div(class = "results-panel",
            div(class = "section-header", "Summary Analysis"),
            
            div(style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); gap: 2rem; margin-bottom: 2rem;",
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", style = "font-size: 1.3rem;", "AVG PROJECTION"),
                    div(class = "stat-value", style = "font-size: 3rem;", sprintf("%.1f", mean(all_projections))),
                    div(style = "font-size: 1.4rem; color: #666; margin-top: 0.5rem;",
                        sprintf("Range: %.1f - %.1f", min(all_projections), max(all_projections)))
                ),
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", style = "font-size: 1.3rem;", "AVG SALARY"),
                    div(class = "stat-value", style = "font-size: 3rem;", sprintf("$%.1f", mean(all_salaries))),
                    div(style = "font-size: 1.4rem; color: #666; margin-top: 0.5rem;",
                        sprintf("Remaining: $%.1f", salary_cap() - mean(all_salaries)))
                ),
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", style = "font-size: 1.3rem;", "AVG VALUE"),
                    div(class = "stat-value", style = "font-size: 3rem;", sprintf("%.2f", mean(all_values))),
                    div(style = "font-size: 1.4rem; color: #666; margin-top: 0.5rem;", "Pts per $1k")
                ),
                div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(class = "stat-label", style = "font-size: 1.3rem;", "UNIQUE PLAYERS"),
                    div(class = "stat-value", style = "font-size: 3rem;", nrow(player_exposure())),
                    div(style = "font-size: 1.4rem; color: #666; margin-top: 0.5rem;",
                        sprintf("%d lineups", length(lineups())))
                )
            ),
            
            div(class = "section-header", style = "font-size: 1.6rem; margin-top: 1rem;", "FLEX Position Usage"),
            div(style = "display: grid; grid-template-columns: repeat(3, 1fr); gap: 1.5rem; margin-bottom: 2rem;",
                lapply(1:nrow(flex_summary), function(i) {
                  pos <- flex_summary$flex_position[i]
                  pct <- flex_summary$pct[i]
                  count <- flex_summary$count[i]
                  is_active <- !is.null(active_flex_filter()) && active_flex_filter() == pos
                  
                  # Active (pressed) style vs normal style
                  if (is_active) {
                    div(style = "background: #ffb904; border: 3px solid #000; box-shadow: inset 4px 4px 8px rgba(0,0,0,0.2); padding: 1.5rem; text-align: center; cursor: pointer; transition: all 0.15s; transform: translateY(2px);",
                        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("flex_filter_click"), pos),
                        div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; margin-bottom: 0.5rem; text-transform: uppercase;", pos),
                        div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 3rem; color: #000; margin: 0.5rem 0;", sprintf("%.0f%%", pct)),
                        div(style = "font-size: 1.2rem; color: #666;", sprintf("%d of %d lineups", count, length(lineups())))
                    )
                  } else {
                    div(style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center; cursor: pointer; transition: all 0.15s;",
                        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("flex_filter_click"), pos),
                        onmouseover = "this.style.transform='translate(-2px, -2px)'; this.style.boxShadow='5px 5px 0 0 #000'; this.style.background='#ffb904';",
                        onmouseout = "this.style.transform='translate(0, 0)'; this.style.boxShadow='3px 3px 0 0 #000'; this.style.background='#fff';",
                        div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; margin-bottom: 0.5rem; text-transform: uppercase;", pos),
                        div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 3rem; color: #ffb904; margin: 0.5rem 0;", sprintf("%.0f%%", pct)),
                        div(style = "font-size: 1.2rem; color: #666;", sprintf("%d of %d lineups", count, length(lineups())))
                    )
                  }
                })
            ),
            
            div(class = "section-header", style = "font-size: 1.6rem; margin-top: 2rem; display: flex; justify-content: space-between; align-items: center;",
                span("Player Exposure by Position"),
                div(style = "width: 200px;",
                    selectInput(ns("position_filter"), NULL,
                                choices = c("QB", "RB", "WR", "TE", "DST"),
                                selected = "QB")
                )
            ),
            uiOutput(ns("position_exposure_ui"))
        ),
        
        # Lineups Section
        div(class = "results-panel",
            div(class = "results-header",
                div(class = "results-title", sprintf("%d Optimized Lineups", length(lineups()))),
                div(style = "display: flex; gap: 1.5rem; align-items: center;",
                    div(selectInput(ns("sort_lineups"), "Sort By",
                                    choices = c("Projection" = "projection", "Salary" = "salary", "Value" = "value"),
                                    selected = "projection")),
                    downloadButton(ns("download_lineups"), "Download CSV", class = "btn-secondary")
                )
            ),
            uiOutput(ns("sorted_lineups_ui"))
        )
      )
    })
    
    output$position_exposure_ui <- renderUI({
      req(player_exposure(), input$position_filter)
      
      position_data <- player_exposure() %>%
        filter(position == input$position_filter)
      
      num_to_show <- case_when(
        input$position_filter %in% c("QB", "TE", "DST") ~ min(12, nrow(position_data)),
        TRUE ~ min(12, nrow(position_data))
      )
      
      div(style = "margin-bottom: 1.5rem;",
          div(style = "display: grid; grid-template-columns: repeat(6, 1fr); gap: 1rem;",
              lapply(1:num_to_show, function(idx) {
                player <- position_data[idx,]
                is_active <- player$player %in% active_player_filters()
                
                # Active (pressed) style vs normal style
                if (is_active) {
                  div(style = "background: #ffb904; border: 3px solid #000; box-shadow: inset 4px 4px 8px rgba(0,0,0,0.2); padding: 1rem; text-align: center; cursor: pointer; transition: all 0.15s; transform: translateY(2px);",
                      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("player_filter_click"), player$player),
                      create_headshot_html(player$headshot_url, player$team_bg_color, "normal", player$position, player$team),
                      div(style = "font-family: 'Public Sans', sans-serif; font-weight: 700; font-size: 1.8rem; margin-bottom: 0.4rem; line-height: 1.2;", player$player),
                      create_matchup_html(player$team, player$opponent, player$home),
                      # Horizontal bar with percentage positioned based on exposure
                      div(style = "margin: 0.8rem auto 0.5rem auto; width: 85%; position: relative;",
                          div(style = "background: #fff; border: 3px solid #000; height: 28px; position: relative; overflow: visible;",
                              # Yellow/black bar fill
                              div(style = sprintf("background: #000; height: 100%%; width: %.0f%%;", player$exposure)),
                              # Percentage text - positioned based on exposure level
                              if (player$exposure >= 80) {
                                div(style = "position: absolute; top: 50%; right: 6px; transform: translateY(-50%); font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; color: #fff; z-index: 10; text-align: right;",
                                    sprintf("%.0f%%", player$exposure))
                              } else {
                                div(style = sprintf("position: absolute; top: 50%%; left: calc(%.0f%% + 6px); transform: translateY(-50%%); font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; color: #000; z-index: 10;", player$exposure),
                                    sprintf("%.0f%%", player$exposure))
                              }
                          )
                      ),
                      div(style = "font-size: 1.5rem; color: #666; margin-top: 0.5rem; line-height: 1.4;", 
                          HTML(sprintf("$%.1f &middot; %.1f &middot; %.2f", player$salary, player$avg_projection, player$value)))
                  )
                } else {
                  div(style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1rem; text-align: center; cursor: pointer; transition: all 0.15s;",
                      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("player_filter_click"), player$player),
                      onmouseover = "this.style.transform='translate(-2px, -2px)'; this.style.boxShadow='5px 5px 0 0 #000'; this.style.background='#ffb904';",
                      onmouseout = "this.style.transform='translate(0, 0)'; this.style.boxShadow='3px 3px 0 0 #000'; this.style.background='#fff';",
                      create_headshot_html(player$headshot_url, player$team_bg_color, "normal", player$position, player$team),
                      div(style = "font-family: 'Public Sans', sans-serif; font-weight: 700; font-size: 1.8rem; margin-bottom: 0.4rem; line-height: 1.2;", player$player),
                      create_matchup_html(player$team, player$opponent, player$home),
                      # Horizontal bar with percentage positioned based on exposure
                      div(style = "margin: 0.8rem auto 0.5rem auto; width: 85%; position: relative;",
                          div(style = "background: #fff; border: 3px solid #000; height: 28px; position: relative; overflow: visible;",
                              # Yellow/black bar fill
                              div(style = sprintf("background: #ffb904; height: 100%%; width: %.0f%%;", player$exposure)),
                              # Percentage text - positioned based on exposure level
                              if (player$exposure >= 80) {
                                div(style = "position: absolute; top: 50%; right: 6px; transform: translateY(-50%); font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; color: #fff; z-index: 10; text-align: right;",
                                    sprintf("%.0f%%", player$exposure))
                              } else {
                                div(style = sprintf("position: absolute; top: 50%%; left: calc(%.0f%% + 6px); transform: translateY(-50%%); font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; color: #000; z-index: 10;", player$exposure),
                                    sprintf("%.0f%%", player$exposure))
                              }
                          )
                      ),
                      div(style = "font-size: 1.5rem; color: #999; margin-top: 0.5rem; line-height: 1.4;", 
                          HTML(sprintf("$%.1f &middot; %.1f &middot; %.2f", player$salary, player$avg_projection, player$value)))
                  )
                }
              })
          )
      )
    })
    
    output$sorted_lineups_ui <- renderUI({
      req(lineups(), input$sort_lineups)
      
      display_lineups <- filtered_lineups()
      
      if (length(display_lineups) == 0) {
        return(div(style = "text-align: center; padding: 3rem; font-size: 1.6rem; color: #666;",
                   "No lineups match the current filter. Click the highlighted card again to clear the filter."))
      }
      
      lineup_metrics <- lapply(seq_along(display_lineups), function(i) {
        lineup <- display_lineups[[i]]
        list(index = i, projection = sum(lineup$projection), salary = sum(lineup$salary), value = mean(lineup$value))
      })
      
      sorted_indices <- order(sapply(lineup_metrics, function(x) x[[input$sort_lineups]]), decreasing = TRUE)
      
      # Calculate max projection for VS OPTIMAL
      max_projection <- max(sapply(lineup_metrics, function(x) x$projection))
      
      tagList(
        # Filter status
        if (length(active_player_filters()) > 0 || !is.null(active_flex_filter())) {
          div(style = "background: #ffb904; border: 3px solid #000; padding: 1rem 1.5rem; margin-bottom: 1.5rem; display: flex; justify-content: space-between; align-items: center;",
              div(style = "font-family: 'Archivo', sans-serif; font-weight: 700; font-size: 1.4rem;",
                  if (length(active_player_filters()) > 0) {
                    sprintf("Filtered by players: %s", paste(active_player_filters(), collapse = ", "))
                  } else {
                    sprintf("Filtered by FLEX position: %s", active_flex_filter())
                  }
              ),
              div(style = "display: flex; gap: 1rem; align-items: center;",
                  div(style = "font-size: 1.2rem; color: #666;",
                      sprintf("Showing %d of %d lineups", length(display_lineups), length(lineups()))),
                  actionButton(ns("clear_filter"), "Clear Filter", 
                               class = "btn-secondary",
                               style = "padding: 0.6rem 1.2rem; font-size: 1.2rem;")
              )
          )
        },
        
        # Lineup cards
        div(style = "display: grid; grid-template-columns: repeat(3, 1fr); gap: 2.5rem; margin-top: 2rem;",
            lapply(sorted_indices, function(i) {
              lineup <- display_lineups[[i]]
              
              div(style = "background: #fff; border: 4px solid #000; border-radius: 8px; box-shadow: 8px 8px 0 0 #000; padding: 2.5rem; transition: all 0.15s ease;",
                  onmouseover = "this.style.transform='translate(-3px, -3px)'; this.style.boxShadow='11px 11px 0 0 #000';",
                  onmouseout = "this.style.transform='translate(0, 0)'; this.style.boxShadow='8px 8px 0 0 #000';",
                  
                  div(style = "font-family: 'Archivo', sans-serif; font-size: 1.8rem; font-weight: 900; text-transform: uppercase; color: #000; margin-bottom: 1.5rem; padding-bottom: 1rem; border-bottom: 3px dashed #000;",
                      sprintf("LINEUP %d", i)),
                  
                  div(style = "display: grid; grid-template-columns: repeat(3, 1fr); gap: 1.5rem; margin-bottom: 2rem; padding-bottom: 1.5rem; border-bottom: 2px solid #000;",
                      div(style = "text-align: center;",
                          div(style = "font-family: 'Public Sans', sans-serif; font-size: 1.3rem; font-weight: 700; color: #666; text-transform: uppercase; margin-bottom: 0.5rem; letter-spacing: 0.5px;", "PROJ"),
                          div(style = "font-family: 'Archivo', sans-serif; font-size: 2.6rem; font-weight: 900; color: #ffb904;", sprintf("%.1f", sum(lineup$projection)))
                      ),
                      div(style = "text-align: center;",
                          div(style = "font-family: 'Public Sans', sans-serif; font-size: 1.3rem; font-weight: 700; color: #666; text-transform: uppercase; margin-bottom: 0.5rem; letter-spacing: 0.5px;", "SALARY"),
                          div(style = "font-family: 'Archivo', sans-serif; font-size: 2.6rem; font-weight: 900; color: #000;", sprintf("$%.1f", sum(lineup$salary)))
                      ),
                      div(style = "text-align: center;",
                          div(style = "font-family: 'Public Sans', sans-serif; font-size: 1.3rem; font-weight: 700; color: #666; text-transform: uppercase; margin-bottom: 0.5rem; letter-spacing: 0.5px;", "VS OPTIMAL"),
                          div(style = "font-family: 'Archivo', sans-serif; font-size: 2.6rem; font-weight: 900; color: #000;", sprintf("-%.1f", max_projection - sum(lineup$projection)))
                      )
                  ),
                  
                  tags$ul(style = "list-style: none; padding: 0; margin: 0;",
                          lapply(1:nrow(lineup), function(j) {
                            tags$li(style = "font-family: 'Public Sans', sans-serif; font-size: 1.5rem; font-weight: 600; padding: 1rem 0; border-bottom: 1px solid #e0e0e0; display: flex; align-items: center; gap: 1rem;",
                                    create_headshot_html(lineup$headshot_url[j], lineup$team_bg_color[j], "small", lineup$position[j], lineup$team[j]),
                                    span(style = "font-family: 'Archivo', sans-serif; font-size: 1.3rem; font-weight: 900; background: #000; color: #fff; padding: 0.4rem 0.8rem; border-radius: 4px; min-width: 40px; text-align: center;",
                                         lineup$position[j]),
                                    div(style = "flex: 1;",
                                        div(style = "font-weight: 600; line-height: 1.3; font-size: 1.8rem;", lineup$player[j]),
                                        create_matchup_html(lineup$team[j], lineup$opponent[j], lineup$home[j])
                                    )
                            )
                          })
                  )
              )
            })
        )
      )
    })
    
    output$download_lineups <- downloadHandler(
      filename = function() {
        sprintf("dfs_lineups_%s.csv", format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        req(lineups())
        all_lineups <- bind_rows(
          lapply(seq_along(lineups()), function(i) {
            lineups()[[i]] %>%
              mutate(lineup_num = i) %>%
              select(lineup_num, player, position, team, salary, projection, value)
          })
        )
        write_csv(all_lineups, file)
      }
    )
  })
}