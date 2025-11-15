# Optimizer Controls Module

library(shiny)
library(shinyjs)

optimizer_controls_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    useShinyjs(),
    
    # Week and Slate Selection
    div(class = "control-section",
        div(class = "section-header", "Week & Slate Selection"),
        div(class = "control-row",
            div(style = "flex: 0 0 200px;",
                numericInput(ns("selected_week"), "Game Week", 
                             value = 11, min = 1, max = 18, step = 1)
            ),
            div(style = "flex: 1;",
                tags$label("Contest Slate", class = "dashed-label"),
                selectInput(ns("contest_slate"), NULL,
                            choices = c("Main" = "main", "Late" = "late"),
                            selected = "main",
                            width = "100%")
            )
        )
    ),
    
    # Optimization Settings
    div(class = "control-section",
        style = "margin-top: 6rem;",
        div(class = "section-header", "Optimization Settings"),
        div(class = "control-row",
            div(
              tags$label("Projection Type", class = "dashed-label"),
              selectInput(ns("projection_type"), NULL,
                          choices = c("Median" = "full", 
                                      "Ceiling" = "ceiling", 
                                      "Blended" = "blended"),
                          selected = "blended",
                          width = "100%")
            ),
            div(
              numericInput(ns("num_lineups"), "Number of Lineups", 
                           value = 5, min = 1, max = 500)
            ),
            div(
              numericInput(ns("variance"), "Projection Variance (%)", 
                           value = 10, min = 0, max = 50, step = 1)
            ),
            div(
              numericInput(ns("min_unique"), "Min Unique Players", 
                           value = 3, min = 1, max = 9, step = 1)
            )
        )
    ),
    
    # Player Management - COLLAPSIBLE
    div(class = "control-section",
        style = "margin-top: 6rem; margin-bottom: 3rem;",
        div(class = "section-header", 
            style = "cursor: pointer; user-select: none; display: flex; justify-content: space-between; align-items: center;",
            onclick = sprintf("Shiny.setInputValue('%s', Math.random())", ns("toggle_player_mgmt")),
            span("Player Management"),
            tags$i(id = ns("toggle_icon"), class = "fa fa-chevron-right", 
                   style = "font-size: 1.4rem; transition: transform 0.2s;")
        ),
        div(id = ns("player_mgmt_content"),
            style = "margin-top: 1.5rem;",
            div(class = "control-row-2",
                div(
                  tags$label("Lock Players", style = "font-size: 1.4rem; font-weight: 700; text-transform: uppercase; margin-bottom: 0.8rem; display: block; text-align: center;"),
                  selectizeInput(ns("locked_players"), NULL,
                                 choices = NULL,
                                 multiple = TRUE,
                                 options = list(
                                   placeholder = "Select players to lock...",
                                   maxItems = 5
                                 ))
                ),
                div(
                  tags$label("Exclude Players", style = "font-size: 1.4rem; font-weight: 700; text-transform: uppercase; margin-bottom: 0.8rem; display: block; text-align: center;"),
                  selectizeInput(ns("excluded_players"), NULL,
                                 choices = NULL,
                                 multiple = TRUE,
                                 options = list(
                                   placeholder = "Select players to exclude...",
                                   maxItems = 10
                                 ))
                )
            )
        )
    ),
    
    # Generate Button
    div(class = "control-section",
        style = "margin-top: 2rem;",
        actionButton(ns("generate"), "Generate Lineups", 
                     class = "btn-primary",
                     icon = icon("bolt"))
    )
  )
}

optimizer_controls_server <- function(id, player_data, available_weeks) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Start with Player Management collapsed
    observe({
      shinyjs::hide("player_mgmt_content")
    })
    
    # Collapsible toggle
    observeEvent(input$toggle_player_mgmt, {
      shinyjs::toggle("player_mgmt_content", anim = TRUE, animType = "slide")
      
      # Toggle icon
      runjs(sprintf("
        var icon = document.getElementById('%s');
        if (icon.classList.contains('fa-chevron-down')) {
          icon.classList.remove('fa-chevron-down');
          icon.classList.add('fa-chevron-right');
        } else {
          icon.classList.remove('fa-chevron-right');
          icon.classList.add('fa-chevron-down');
        }
      ", ns("toggle_icon")))
    })
    
    # Update player choices - filter by selected week and slate
    observe({
      req(player_data(), input$selected_week, input$contest_slate)
      
      slate_data <- player_data() %>% 
        filter(week == input$selected_week) %>%
        filter(slate == input$contest_slate)
      
      player_choices <- slate_data %>% 
        arrange(position, desc(salary)) %>% 
        mutate(label = paste0(player, " (", position, " - $", format(salary, big.mark = ","), ")")) %>% 
        pull(label)
      
      names(player_choices) <- slate_data %>% 
        arrange(position, desc(salary)) %>% 
        pull(player)
      
      updateSelectizeInput(session, "locked_players", choices = player_choices)
      updateSelectizeInput(session, "excluded_players", choices = player_choices)
    })
    
    return(list(
      selected_week = reactive(input$selected_week),
      contest_slate = reactive(input$contest_slate),
      projection_type = reactive(input$projection_type),
      num_lineups = reactive(input$num_lineups),
      variance = reactive(input$variance),
      min_unique = reactive(input$min_unique),
      locked_players = reactive(input$locked_players %||% character(0)),
      excluded_players = reactive(input$excluded_players %||% character(0)),
      generate_trigger = reactive(input$generate)
    ))
  })
}