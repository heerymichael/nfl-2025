library(shiny)
library(tidyverse)
library(janitor)
library(reactable)
library(htmltools)
library(lpSolve)

################################################################################
# UI
################################################################################

ui <- fluidPage(
  title = "NFL DFS Optimizer",
  
  tags$head(
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Archivo:wght@700;900&display=swap"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Public+Sans:wght@400;600;700;800&display=swap"),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"),
    
    tags$style(HTML("
      /* ===== BASE STYLES ===== */
      body {
        margin: 0;
        padding: 0;
        background-color: #fff9e6;
        font-family: 'Public Sans', sans-serif;
        color: #000;
        line-height: 1.5;
      }
      
      html {
        font-size: 62.5%;
      }
      
      /* ===== APP CONTAINER ===== */
      .app-container {
        max-width: 1400px;
        margin: 0 auto;
        padding: 2rem;
      }
      
      /* ===== HEADER ===== */
      .app-header {
        text-align: center;
        padding: 3rem 0 2rem 0;
        border-bottom: 4px solid #000;
        margin-bottom: 3rem;
      }
      
      .app-title {
        font-family: 'Archivo', sans-serif;
        font-size: 4rem;
        font-weight: 900;
        letter-spacing: -0.05em;
        margin: 0;
        text-transform: uppercase;
        color: #000;
      }
      
      .app-subtitle {
        font-family: 'Public Sans', sans-serif;
        font-size: 1.6rem;
        font-weight: 600;
        margin-top: 1rem;
        color: #333;
      }
      
      /* ===== CONTROL PANEL ===== */
      .control-panel {
        background: #fff;
        border: 4px solid #000;
        border-radius: 8px;
        box-shadow: 8px 8px 0 0 #000;
        padding: 2.5rem;
        margin-bottom: 3rem;
      }
      
      .control-section {
        margin-bottom: 2.5rem;
      }
      
      .control-section:last-child {
        margin-bottom: 0;
      }
      
      .section-header {
        font-family: 'Archivo', sans-serif;
        font-size: 2rem;
        font-weight: 900;
        text-transform: uppercase;
        letter-spacing: 0.5px;
        margin: 0 0 1.5rem 0;
        padding-bottom: 1rem;
        border-bottom: 3px dashed #000;
      }
      
      .control-row {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(200px, 1fr));
        gap: 2rem;
        margin-bottom: 2rem;
      }
      
      .control-row-2 {
        display: grid;
        grid-template-columns: 1fr 1fr;
        gap: 2rem;
      }
      /* ===== FORM INPUTS ===== */
      
      /* Clean form-group wrapper */
      .form-group {
        margin-bottom: 0 !important;
      }
      
      label {
        font-family: 'Public Sans', sans-serif;
        font-size: 1.4rem;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.3px;
        color: #333;
        margin-bottom: 0.8rem;
        display: block;
      }
      
      /* Select inputs */
      .form-control:not([type='number']), .selectize-input {
        border: 3px solid #000 !important;
        box-shadow: 3px 3px 0 0 #000 !important;
        font-family: 'Public Sans', sans-serif !important;
        font-size: 1.6rem !important;
        font-weight: 600 !important;
        padding: 1.2rem 1.4rem !important;
        border-radius: 0 !important;
        background: #fff !important;
        transition: all 0.15s ease !important;
        height: 56px !important;
      }
      
      .form-control:not([type='number']):focus, .selectize-input.focus {
        outline: none !important;
        transform: translate(-1px, -1px) !important;
        box-shadow: 4px 4px 0 0 #000 !important;
        border-color: #ffb904 !important;
      }
      
      /* Numeric input special styling - dashed underline */
      input[type='number'] {
        border: none !important;
        border-bottom: 3px dashed #000 !important;
        box-shadow: none !important;
        font-family: 'Archivo', sans-serif !important;
        font-weight: 900 !important;
        font-size: 3.2rem !important;
        padding: 0.8rem 0 !important;
        border-radius: 0 !important;
        background: transparent !important;
        text-align: center !important;
        height: 56px !important;
        width: 100% !important;
        -moz-appearance: textfield !important;
      }
      
      input[type='number']:focus {
        outline: none !important;
        border-bottom: 3px dashed #ffb904 !important;
      }
      
      /* Offset spinner buttons */
      input[type='number']::-webkit-inner-spin-button,
      input[type='number']::-webkit-outer-spin-button {
        opacity: 1;
        height: 50px;
        cursor: pointer;
        position: absolute;
        right: -30px;
        width: 20px;
        margin: 0;
      }
      
      /* ===== BUTTONS ===== */
      .btn-primary {
        font-family: 'Archivo', sans-serif !important;
        font-size: 1.8rem !important;
        font-weight: 900 !important;
        text-transform: uppercase !important;
        letter-spacing: 0.5px !important;
        padding: 1.6rem 3rem !important;
        border: 4px solid #000 !important;
        background: #ffb904 !important;
        color: #000 !important;
        box-shadow: 6px 6px 0 0 #000 !important;
        border-radius: 0 !important;
        cursor: pointer !important;
        transition: all 0.15s ease !important;
        width: 100%;
        height: 56px;
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 0.8rem;
      }
      
      .btn-primary:hover {
        transform: translate(-2px, -2px) !important;
        box-shadow: 8px 8px 0 0 #000 !important;
        background: #ffb904 !important;
        color: #000 !important;
      }
      
      .btn-primary:active {
        transform: translate(6px, 6px) !important;
        box-shadow: 0 0 0 0 #000 !important;
      }
      
      .btn-primary:disabled {
        opacity: 0.5 !important;
        cursor: not-allowed !important;
        transform: none !important;
      }
      
      .btn-secondary {
        font-family: 'Public Sans', sans-serif !important;
        font-size: 1.4rem !important;
        font-weight: 700 !important;
        text-transform: uppercase !important;
        padding: 1rem 2rem !important;
        border: 3px solid #000 !important;
        background: #fff !important;
        color: #000 !important;
        box-shadow: 4px 4px 0 0 #000 !important;
        border-radius: 0 !important;
        cursor: pointer !important;
        transition: all 0.15s ease !important;
      }
      
      .btn-secondary:hover {
        transform: translate(-1px, -1px) !important;
        box-shadow: 5px 5px 0 0 #000 !important;
        background: #fff !important;
      }
      
      .btn-secondary:active {
        transform: translate(4px, 4px) !important;
        box-shadow: 0 0 0 0 #000 !important;
      }
      
      /* ===== TAB BUTTONS ===== */
      .btn-tab {
        font-family: 'Archivo', sans-serif !important;
        font-size: 1.6rem !important;
        font-weight: 900 !important;
        text-transform: uppercase !important;
        letter-spacing: 0.5px !important;
        padding: 1.2rem 2.5rem !important;
        border: none !important;
        background: #fff !important;
        color: #000 !important;
        cursor: pointer !important;
        transition: all 0.15s ease !important;
      }
      
      .btn-tab:hover {
        background: #fff9e6 !important;
      }
      
      .btn-tab.active {
        background: #ffb904 !important;
        color: #000 !important;
      }
      
      /* ===== RESULTS PANEL ===== */
      .results-panel {
        background: #fff;
        border: 4px solid #000;
        border-radius: 8px;
        box-shadow: 8px 8px 0 0 #000;
        padding: 2.5rem;
        margin-bottom: 2rem;
      }
      
      .results-header {
        display: flex;
        justify-content: space-between;
        align-items: center;
        margin-bottom: 2rem;
        padding-bottom: 1.5rem;
        border-bottom: 3px dashed #000;
        flex-wrap: wrap;
        gap: 1.5rem;
      }
      
      .results-title {
        font-family: 'Archivo', sans-serif;
        font-size: 2rem;
        font-weight: 900;
        text-transform: uppercase;
        margin: 0;
      }
      
      /* ===== LINEUP CARDS ===== */
      .lineup-grid {
        display: grid;
        grid-template-columns: repeat(auto-fill, minmax(320px, 1fr));
        gap: 2rem;
        margin-bottom: 2rem;
      }
      
      .lineup-card {
        background: #fff;
        border: 3px solid #000;
        box-shadow: 4px 4px 0 0 #000;
        padding: 1.5rem;
        transition: all 0.15s ease;
      }
      
      .lineup-card:hover {
        transform: translate(-1px, -1px);
        box-shadow: 5px 5px 0 0 #000;
      }
      
      .lineup-number {
        font-family: 'Archivo', sans-serif;
        font-size: 1.6rem;
        font-weight: 900;
        color: #ffb904;
        margin: 0 0 1rem 0;
        padding-bottom: 0.8rem;
        border-bottom: 2px solid #000;
      }
      
      .lineup-stats {
        display: flex;
        gap: 1rem;
        margin-bottom: 1rem;
      }
      
      .stat-box {
        flex: 1;
        background: #fff9e6;
        border: 2px solid #000;
        padding: 0.8rem;
        text-align: center;
      }
      
      .stat-label {
        font-size: 1rem;
        font-weight: 700;
        text-transform: uppercase;
        color: #666;
        margin-bottom: 0.3rem;
      }
      
      .stat-value {
        font-family: 'Archivo', sans-serif;
        font-size: 1.6rem;
        font-weight: 900;
        color: #000;
      }
      
      .player-list {
        list-style: none;
        padding: 0;
        margin: 0;
      }
      
      .player-item {
        padding: 0.6rem 0;
        border-bottom: 1px dashed #ddd;
        font-size: 1.3rem;
        font-weight: 600;
      }
      
      .player-item:last-child {
        border-bottom: none;
      }
      
      .position-badge {
        display: inline-block;
        width: 45px;
        font-family: 'Archivo', sans-serif;
        font-size: 1.1rem;
        font-weight: 900;
        color: #fff;
        background: #000;
        padding: 0.2rem 0.5rem;
        margin-right: 0.8rem;
        text-align: center;
      }
      
      /* ===== NOTIFICATIONS ===== */
      .shiny-notification {
        border: 3px solid #000 !important;
        box-shadow: 5px 5px 0 0 #000 !important;
        border-radius: 0 !important;
        font-family: 'Public Sans', sans-serif !important;
        font-weight: 700 !important;
        font-size: 1.4rem !important;
      }
      
      .shiny-notification-message {
        background: #ffb904 !important;
        color: #000 !important;
      }
      
      .shiny-notification-error {
        background: #ff5052 !important;
        color: #fff !important;
      }
      
      /* ===== PLAYER SELECTIZE STYLING ===== */
      .selectize-input {
        min-height: 56px !important;
        padding: 0.8rem 1.2rem !important;
      }
      
      .selectize-input.focus,
      .selectize-input.input-active {
        border-color: #ffb904 !important;
        transform: translate(-1px, -1px) !important;
        box-shadow: 4px 4px 0 0 #000 !important;
      }
      
      .selectize-dropdown {
        border: 3px solid #000 !important;
        box-shadow: 3px 3px 0 0 #000 !important;
        border-radius: 0 !important;
        margin-top: -3px !important;
      }
      
      .selectize-control.multi .selectize-input > div {
        background: #ffb904 !important;
        border: 2px solid #000 !important;
        color: #000 !important;
        font-weight: 700 !important;
        padding: 0.5rem 0.8rem !important;
        margin: 0.3rem 0.3rem 0.3rem 0 !important;
        border-radius: 0 !important;
        box-shadow: 2px 2px 0 0 #000 !important;
        font-size: 1.3rem !important;
      }
      
      .selectize-control.multi .selectize-input > div .remove {
        border-left: 2px solid #000 !important;
        padding-left: 0.5rem !important;
        margin-left: 0.5rem !important;
      }
      
      .selectize-control.multi .selectize-input > div .remove:hover {
        background: transparent !important;
        color: #000 !important;
      }
      
      /* Remove any default selectize wrapper styling */
      .selectize-control {
        margin-bottom: 0 !important;
      }
      
      /* ===== MANUAL BUILDER STYLING ===== */
      .manual-builder-grid {
        display: grid;
        gap: 2.5rem;
        margin-bottom: 2rem;
      }
      
      .manual-builder-row-2 {
        display: grid;
        grid-template-columns: 1fr 1fr;
        gap: 2rem;
      }
      
      .manual-builder-row-3 {
        display: grid;
        grid-template-columns: 1fr 1fr 1fr;
        gap: 2rem;
      }
      
      .manual-position-label {
        font-family: 'Archivo', sans-serif;
        font-size: 1.3rem;
        font-weight: 900;
        text-transform: uppercase;
        margin-bottom: 0.8rem;
        display: block;
        color: #666;
        letter-spacing: 0.5px;
      }
      
      .manual-builder .selectize-control {
        position: relative;
      }
      
      .manual-builder .selectize-input {
        border: none !important;
        border-bottom: 3px dashed #000 !important;
        box-shadow: none !important;
        border-radius: 0 !important;
        padding: 1.2rem 3rem 1.2rem 0 !important;
        min-height: 50px !important;
        height: auto !important;
        background: transparent !important;
        font-size: 1.6rem !important;
      }
      
      .manual-builder .selectize-input:after {
        content: '▼';
        position: absolute;
        right: 0.5rem;
        top: 50%;
        transform: translateY(-50%);
        font-size: 1rem;
        color: #000;
        pointer-events: none;
      }
      
      .manual-builder .selectize-input.focus,
      .manual-builder .selectize-input.input-active {
        border-bottom: 3px dashed #ffb904 !important;
        box-shadow: none !important;
        transform: none !important;
      }
      
      .manual-builder .selectize-input input {
        font-size: 1.6rem !important;
        font-weight: 600 !important;
      }
      
      .manual-builder .selectize-input .item {
        font-weight: 600 !important;
        color: #000 !important;
        background: transparent !important;
        border: none !important;
        padding: 0 !important;
        margin: 0 !important;
        font-size: 1.6rem !important;
      }
      
      .manual-builder .selectize-dropdown {
        border: 3px solid #000 !important;
        box-shadow: 4px 4px 0 0 #000 !important;
      }
      
      .selectize-control .selectize-input,
      .selectize-control.single .selectize-input {
        box-shadow: 3px 3px 0 0 #000 !important;
        border: 3px solid #000 !important;
      }
      
      /* ===== LOADING STATE ===== */
      .loading-state {
        text-align: center;
        padding: 4rem;
        font-family: 'Archivo', sans-serif;
        font-size: 2rem;
        font-weight: 900;
        color: #ffb904;
      }
      
      .loading-state i {
        font-size: 4rem;
        margin-bottom: 1rem;
        animation: spin 2s linear infinite;
      }
      
      @keyframes spin {
        from { transform: rotate(0deg); }
        to { transform: rotate(360deg); }
      }
      
      /* ===== RESPONSIVE ===== */
      @media (max-width: 768px) {
        html {
          font-size: 55%;
        }
        
        .app-title {
          font-size: 3rem;
        }
        
        .lineup-grid {
          grid-template-columns: 1fr;
        }
        
        .control-row {
          grid-template-columns: 1fr;
        }
        
        .control-row-2 {
          grid-template-columns: 1fr;
        }
      }
    "))
  ),
  
  div(class = "app-container",
      
      # Header
      div(class = "app-header",
          h1(class = "app-title", "NFL DFS Optimizer"),
          p(class = "app-subtitle", "Generate optimized lineups for FanTeam DFS")
      ),
      
      # Tab Navigation
      div(style = "margin-bottom: 3rem;",
          div(style = "display: flex; gap: 0; border: 4px solid #000; box-shadow: 6px 6px 0 0 #000; width: fit-content;",
              actionButton("tab_optimizer", "Optimizer", 
                           class = "btn-tab",
                           style = "border-radius: 0 !important; border-right: 2px solid #000 !important;"),
              actionButton("tab_validation", "Data Validation", 
                           class = "btn-tab",
                           style = "border-radius: 0 !important; border-left: 2px solid #000 !important; border-right: 2px solid #000 !important;"),
              actionButton("tab_manual", "Manual Builder", 
                           class = "btn-tab",
                           style = "border-radius: 0 !important; border-left: 2px solid #000 !important;")
          )
      ),
      
      # Optimizer Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'optimizer'",
        
        # Control Panel
        div(class = "control-panel",
            
            # Data Loading Section
            div(class = "control-section",
                div(class = "section-header", "Data Source"),
                div(class = "control-row",
                    div(
                      selectInput("contest_type", "Contest Type",
                                  choices = c("Main Slate" = "main", "Late Slate" = "late"),
                                  selected = "main")
                    ),
                    div(
                      numericInput("gameweek", "Game Week", value = 10, min = 1, max = 18)
                    ),
                    div(
                      numericInput("salary_cap", "Salary Cap", value = 125, min = 50, max = 200)
                    ),
                    div(
                      actionButton("load_data", "Load Data", 
                                   class = "btn-primary",
                                   icon = icon("download"))
                    )
                )
            ),
            
            # Optimization Settings
            div(class = "control-section",
                div(class = "section-header", "Optimization Settings"),
                div(class = "control-row",
                    div(
                      selectInput("projection_type", "Projection Type",
                                  choices = c("Median" = "full", 
                                              "Ceiling" = "ceiling", 
                                              "Blended" = "blended"),
                                  selected = "blended")
                    ),
                    div(
                      numericInput("num_lineups", "Number of Lineups", 
                                   value = 5, min = 1, max = 500)
                    ),
                    div(
                      numericInput("variance", "Projection Variance (%)", 
                                   value = 10, min = 0, max = 50, step = 1)
                    ),
                    div(
                      numericInput("min_unique", "Min Unique Players", 
                                   value = 3, min = 1, max = 9, step = 1)
                    )
                )
            ),
            
            # Player Locks
            div(class = "control-section",
                div(class = "section-header", "Player Management"),
                div(class = "control-row-2",
                    div(
                      tags$label("Lock Players", style = "font-size: 1.4rem; font-weight: 700; text-transform: uppercase; margin-bottom: 0.8rem; display: block;"),
                      selectizeInput("locked_players", NULL,
                                     choices = NULL,
                                     multiple = TRUE,
                                     options = list(
                                       placeholder = "Select players to lock...",
                                       maxItems = 5
                                     ))
                    ),
                    div(
                      tags$label("Exclude Players", style = "font-size: 1.4rem; font-weight: 700; text-transform: uppercase; margin-bottom: 0.8rem; display: block;"),
                      selectizeInput("excluded_players", NULL,
                                     choices = NULL,
                                     multiple = TRUE,
                                     options = list(
                                       placeholder = "Select players to exclude...",
                                       maxItems = 10
                                     ))
                    )
                )
            ),
            
            # Generate Button
            div(class = "control-section",
                actionButton("generate", "Generate Lineups", 
                             class = "btn-primary",
                             icon = icon("bolt"))
            )
        ),
        
        # Results
        uiOutput("results_ui")
      ), # End conditionalPanel for optimizer
      
      # Data Validation Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'validation'",
        
        div(class = "control-panel",
            div(class = "section-header", "Data Validation"),
            div(class = "control-row",
                div(
                  selectInput("val_contest_type", "Contest Type",
                              choices = c("Main Slate" = "main", "Late Slate" = "late"),
                              selected = "main")
                ),
                div(
                  numericInput("val_gameweek", "Game Week", value = 10, min = 1, max = 18)
                ),
                div(
                  numericInput("min_projection", "Min Projection", value = 3, min = 0, max = 20, step = 0.5)
                ),
                div(
                  actionButton("validate_data", "Validate Data", 
                               class = "btn-primary",
                               icon = icon("check-circle"))
                )
            )
        ),
        
        uiOutput("validation_results_ui")
      ), # End conditionalPanel for validation
      
      # Manual Builder Tab Content
      conditionalPanel(
        condition = "output.current_tab == 'manual'",
        
        uiOutput("manual_builder_ui")
      ) # End conditionalPanel for manual builder
  )
)

################################################################################
# SERVER
################################################################################

server <- function(input, output, session) {
  
  rv <- reactiveValues(
    player_data = NULL,
    lineups = NULL,
    salary_cap = 125,
    player_exposure = NULL,
    current_tab = "optimizer",
    validation_data = NULL,
    missing_players = NULL,
    slate_teams = NULL
  )
  
  # Tab switching
  observeEvent(input$tab_optimizer, {
    rv$current_tab <- "optimizer"
  })
  
  observeEvent(input$tab_validation, {
    rv$current_tab <- "validation"
  })
  
  observeEvent(input$tab_manual, {
    rv$current_tab <- "manual"
  })
  
  output$current_tab <- reactive({
    rv$current_tab
  })
  outputOptions(output, "current_tab", suspendWhenHidden = FALSE)
  
  # Load data from local files
  observeEvent(input$load_data, {
    req(input$gameweek, input$contest_type)
    
    tryCatch({
      # Load projections
      proj_file <- paste0("projections/week_", input$gameweek, "_projections.csv")
      
      projections <- read_csv(proj_file, show_col_types = FALSE) %>% 
        clean_names()
      
      projections_full <- projections %>% 
        select(player, team, pos, full_ppr_proj, dk_ceiling) %>% 
        rename(ceiling = dk_ceiling,
               position = pos,
               full = full_ppr_proj) %>% 
        filter(position != "K") %>%  # Remove kickers
        mutate(team = case_when(
          team == "LA" ~ "LAR",
          TRUE ~ team
        )) %>% 
        mutate(player = case_when(
          player == "LA DST" ~ "LAR DST",
          TRUE ~ player
        ))
      
      # Load salaries based on contest type
      if(input$contest_type == "main") {
        salary_file <- paste0("fanteam_salaries/week_", input$gameweek, "_main.csv")
      } else {
        salary_file <- paste0("fanteam_salaries/week_", input$gameweek, "_fumble.csv")
      }
      
      # Use the input salary cap
      rv$salary_cap <- input$salary_cap
      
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
          player == "J.J. McCarthy" ~ "JJ McCarthy",
          TRUE ~ player
        ))
      
      # Join and create final dataset
      rv$player_data <- left_join(salaries, projections_full, 
                                  by = c("player", "team", "position")) %>% 
        mutate(blended = (full + ceiling) / 2) %>% 
        mutate(value = blended / salary) %>% 
        filter(!is.na(full))
      
      # Update player choices for lock/exclude
      player_choices <- rv$player_data %>% 
        arrange(position, desc(salary)) %>% 
        mutate(label = paste0(player, " (", position, " - $", format(salary, big.mark = ","), ")")) %>% 
        pull(label)
      
      names(player_choices) <- rv$player_data %>% 
        arrange(position, desc(salary)) %>% 
        pull(player)
      
      updateSelectizeInput(session, "locked_players", choices = player_choices)
      updateSelectizeInput(session, "excluded_players", choices = player_choices)
      
      showNotification(
        sprintf("✓ Loaded %d players for Week %d", nrow(rv$player_data), input$gameweek),
        type = "message",
        duration = 3
      )
      
    }, error = function(e) {
      showNotification(
        paste("Error loading data:", e$message),
        type = "error",
        duration = 10
      )
    })
  })
  
  # Generate lineups
  observeEvent(input$generate, {
    req(rv$player_data)
    
    showNotification("Generating optimized lineups...", 
                     type = "message", duration = NULL, id = "gen_notif")
    
    tryCatch({
      # Determine projection column
      proj_col <- input$projection_type
      
      # Get locked and excluded players
      locked <- input$locked_players %||% character(0)
      excluded <- input$excluded_players %||% character(0)
      
      # Generate lineups with variance
      rv$lineups <- generate_lineups(
        players = rv$player_data,
        num_lineups = input$num_lineups,
        projection_col = proj_col,
        salary_cap = rv$salary_cap,
        variance_pct = input$variance,
        min_unique = input$min_unique,
        locked_players = locked,
        excluded_players = excluded
      )
      
      # Calculate player exposure
      all_players <- do.call(rbind, rv$lineups)
      rv$player_exposure <- all_players %>%
        group_by(player, position) %>%
        summarise(
          count = n(),
          exposure = n() / length(rv$lineups) * 100,
          avg_projection = mean(projection),
          .groups = "drop"
        ) %>%
        arrange(desc(exposure))
      
      removeNotification("gen_notif")
      showNotification(
        sprintf("✓ Generated %d lineups", length(rv$lineups)),
        type = "message",
        duration = 3
      )
      
    }, error = function(e) {
      removeNotification("gen_notif")
      showNotification(
        paste("Error generating lineups:", e$message),
        type = "error",
        duration = 10
      )
    })
  })
  
  # Render results
  output$results_ui <- renderUI({
    req(rv$lineups)
    
    # Calculate summary statistics
    all_projections <- sapply(rv$lineups, function(x) sum(x$projection))
    all_salaries <- sapply(rv$lineups, function(x) sum(x$salary))
    all_values <- sapply(rv$lineups, function(x) mean(x$value))
    
    # Calculate FLEX position usage
    flex_usage <- do.call(rbind, lapply(rv$lineups, function(lineup) {
      # FLEX is the 3rd RB, 4th WR, or 2nd TE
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
      # Summary Analysis Box
      div(class = "results-panel",
          div(class = "section-header", "Summary Analysis"),
          
          div(style = "display: grid; grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); gap: 2rem; margin-bottom: 2rem;",
              # Projection stats
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", "AVG PROJECTION"),
                  div(class = "stat-value", style = "font-size: 2.4rem;", sprintf("%.1f", mean(all_projections))),
                  div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                      sprintf("Range: %.1f - %.1f", min(all_projections), max(all_projections)))
              ),
              # Salary stats
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", "AVG SALARY"),
                  div(class = "stat-value", style = "font-size: 2.4rem;", sprintf("$%.0f", mean(all_salaries))),
                  div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                      sprintf("Remaining: $%.0f", rv$salary_cap - mean(all_salaries)))
              ),
              # Value stats
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", "AVG VALUE"),
                  div(class = "stat-value", style = "font-size: 2.4rem;", sprintf("%.2f", mean(all_values))),
                  div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                      "Pts per $1k")
              ),
              # Unique players
              div(class = "stat-box", style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                  div(class = "stat-label", "UNIQUE PLAYERS"),
                  div(class = "stat-value", style = "font-size: 2.4rem;", nrow(rv$player_exposure)),
                  div(style = "font-size: 1.2rem; color: #666; margin-top: 0.5rem;",
                      sprintf("%d lineups", length(rv$lineups)))
              )
          ),
          
          # FLEX Position Usage
          div(class = "section-header", style = "font-size: 1.6rem; margin-top: 1rem;", "FLEX Position Usage"),
          div(style = "display: grid; grid-template-columns: repeat(3, 1fr); gap: 2rem; margin-bottom: 2rem;",
              lapply(1:nrow(flex_summary), function(i) {
                pos <- flex_summary$flex_position[i]
                pct <- flex_summary$pct[i]
                count <- flex_summary$count[i]
                
                div(style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1.5rem; text-align: center;",
                    div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 1.6rem; margin-bottom: 0.5rem; text-transform: uppercase;",
                        pos),
                    div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 3rem; color: #ffb904; margin: 0.5rem 0;",
                        sprintf("%.0f%%", pct)),
                    div(style = "font-size: 1.2rem; color: #666;",
                        sprintf("%d of %d lineups", count, length(rv$lineups)))
                )
              })
          ),
          
          # Player Exposure by Position with Dropdown
          div(class = "section-header", style = "font-size: 1.6rem; margin-top: 2rem; display: flex; justify-content: space-between; align-items: center;",
              span("Player Exposure by Position"),
              div(style = "width: 200px;",
                  selectInput("position_filter", NULL,
                              choices = c("QB", "RB", "WR", "TE", "DST"),
                              selected = "QB")
              )
          ),
          
          uiOutput("position_exposure_ui")
      ),
      
      # Lineups Section
      div(class = "results-panel",
          div(class = "results-header",
              div(class = "results-title", 
                  sprintf("%d Optimized Lineups", length(rv$lineups))),
              div(style = "display: flex; gap: 1.5rem; align-items: center;",
                  div(
                    selectInput("sort_lineups", "Sort By",
                                choices = c("Projection" = "projection",
                                            "Salary" = "salary", 
                                            "Value" = "value"),
                                selected = "projection")
                  ),
                  downloadButton("download_lineups", "Download CSV", 
                                 class = "btn-secondary")
              )
          ),
          
          uiOutput("sorted_lineups_ui")
      )
    )
  })
  
  # Render position-specific exposure
  output$position_exposure_ui <- renderUI({
    req(rv$player_exposure, input$position_filter)
    
    position_data <- rv$player_exposure %>%
      filter(position == input$position_filter)
    
    # Determine how many to show
    num_to_show <- case_when(
      input$position_filter %in% c("QB", "TE", "DST") ~ min(5, nrow(position_data)),
      TRUE ~ min(8, nrow(position_data))
    )
    
    div(style = "margin-bottom: 1.5rem;",
        div(style = "display: grid; grid-template-columns: repeat(auto-fill, minmax(140px, 1fr)); gap: 1rem;",
            lapply(1:num_to_show, function(idx) {
              player <- position_data[idx,]
              div(style = "background: #fff; border: 3px solid #000; box-shadow: 3px 3px 0 0 #000; padding: 1rem; text-align: center; transition: all 0.15s;",
                  div(style = "font-family: 'Public Sans', sans-serif; font-weight: 700; font-size: 1.3rem; margin-bottom: 0.5rem; line-height: 1.2;",
                      player$player),
                  div(style = "font-family: 'Archivo', sans-serif; font-weight: 900; font-size: 2rem; color: #ffb904;",
                      sprintf("%.0f%%", player$exposure)),
                  div(style = "font-size: 1.1rem; color: #999; margin-top: 0.3rem;",
                      sprintf("%.1f pts", player$avg_projection))
              )
            })
        )
    )
  })
  
  # Render sorted lineups
  output$sorted_lineups_ui <- renderUI({
    req(rv$lineups, input$sort_lineups)
    
    # Calculate sort metric for each lineup
    lineup_metrics <- lapply(seq_along(rv$lineups), function(i) {
      lineup <- rv$lineups[[i]]
      list(
        index = i,
        projection = sum(lineup$projection),
        salary = sum(lineup$salary),
        value = mean(lineup$value)
      )
    })
    
    # Sort by selected metric
    sort_metric <- input$sort_lineups
    sorted_indices <- order(sapply(lineup_metrics, function(x) x[[sort_metric]]), decreasing = TRUE)
    
    div(class = "lineup-grid",
        lapply(sorted_indices, function(i) {
          lineup <- rv$lineups[[i]]
          
          div(class = "lineup-card",
              div(class = "lineup-number", sprintf("LINEUP %d", i)),
              
              div(class = "lineup-stats",
                  div(class = "stat-box",
                      div(class = "stat-label", "Projection"),
                      div(class = "stat-value", sprintf("%.1f", sum(lineup$projection)))
                  ),
                  div(class = "stat-box",
                      div(class = "stat-label", "Salary"),
                      div(class = "stat-value", sprintf("$%.0f", sum(lineup$salary)))
                  ),
                  div(class = "stat-box",
                      div(class = "stat-label", "Value"),
                      div(class = "stat-value", sprintf("%.2f", mean(lineup$value)))
                  )
              ),
              
              tags$ul(class = "player-list",
                      lapply(1:nrow(lineup), function(j) {
                        tags$li(class = "player-item",
                                span(class = "position-badge", lineup$position[j]),
                                lineup$player[j]
                        )
                      })
              )
          )
        })
    )
  })
  
  # Download handler
  output$download_lineups <- downloadHandler(
    filename = function() {
      sprintf("dfs_lineups_week%d_%s.csv", 
              input$gameweek, format(Sys.Date(), "%Y%m%d"))
    },
    content = function(file) {
      req(rv$lineups)
      
      # Combine all lineups
      all_lineups <- bind_rows(
        lapply(seq_along(rv$lineups), function(i) {
          rv$lineups[[i]] %>%
            mutate(lineup_num = i) %>%
            select(lineup_num, player, position, team, salary, projection, value)
        })
      )
      
      write_csv(all_lineups, file)
    }
  )
  
  # Data Validation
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
        select(player, team, pos, full_ppr_proj, dk_ceiling) %>% 
        rename(ceiling = dk_ceiling,
               position = pos,
               full = full_ppr_proj) %>% 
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
      
      # Debug: print slate teams
      print("Slate teams from FanTeam:")
      print(slate_teams)
      
      # Debug: print projection teams before filtering
      print("All teams in projections:")
      print(unique(projections_full$team))
      
      # Filter projections to only include teams in the slate
      projections_slate <- projections_full %>% 
        filter(team %in% slate_teams)
      
      # Debug: print teams after filtering
      print("Teams in projections after filtering:")
      print(unique(projections_slate$team))
      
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
  })
  
  # Render validation results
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
                downloadButton("download_missing", "Download CSV", class = "btn-secondary")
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
  
  # Manual Builder UI
  output$manual_builder_ui <- renderUI({
    req(rv$player_data)
    
    # Get QB choices
    qb_players <- rv$player_data %>% filter(position == "QB")
    qb_choices <- setNames(qb_players$player,
                           paste0(qb_players$player, " - $", format(qb_players$salary, big.mark = ","),
                                  " (", round(qb_players$blended, 1), " pts)"))
    
    # Get RB choices
    rb_players <- rv$player_data %>% filter(position == "RB")
    rb_choices <- setNames(rb_players$player,
                           paste0(rb_players$player, " - $", format(rb_players$salary, big.mark = ","),
                                  " (", round(rb_players$blended, 1), " pts)"))
    
    # Get WR choices
    wr_players <- rv$player_data %>% filter(position == "WR")
    wr_choices <- setNames(wr_players$player,
                           paste0(wr_players$player, " - $", format(wr_players$salary, big.mark = ","),
                                  " (", round(wr_players$blended, 1), " pts)"))
    
    # Get TE choices
    te_players <- rv$player_data %>% filter(position == "TE")
    te_choices <- setNames(te_players$player,
                           paste0(te_players$player, " - $", format(te_players$salary, big.mark = ","),
                                  " (", round(te_players$blended, 1), " pts)"))
    
    # Get DST choices
    dst_players <- rv$player_data %>% filter(position == "DST")
    dst_choices <- setNames(dst_players$player,
                            paste0(dst_players$player, " - $", format(dst_players$salary, big.mark = ","),
                                   " (", round(dst_players$blended, 1), " pts)"))
    
    # Get FLEX choices (RB/WR/TE)
    flex_players <- rv$player_data %>% filter(position %in% c("RB", "WR", "TE"))
    flex_choices <- setNames(flex_players$player,
                             paste0(flex_players$player, " (", flex_players$position, ") - $", 
                                    format(flex_players$salary, big.mark = ","),
                                    " (", round(flex_players$blended, 1), " pts)"))
    
    tagList(
      div(class = "control-panel manual-builder",
          div(class = "section-header", "Build Your Lineup"),
          p(style = "font-size: 1.4rem; margin-bottom: 2.5rem; color: #666;",
            "Select 9 players to build your own lineup and compare it to the optimal lineup."),
          
          div(class = "manual-builder-grid",
              # QB and DST
              div(class = "manual-builder-row-2",
                  div(
                    tags$label(class = "manual-position-label", "QB"),
                    selectizeInput("manual_qb", NULL, choices = c("Select QB..." = "", qb_choices), 
                                   options = list(placeholder = "Select QB..."))
                  ),
                  div(
                    tags$label(class = "manual-position-label", "DST"),
                    selectizeInput("manual_dst", NULL, choices = c("Select DST..." = "", dst_choices), 
                                   options = list(placeholder = "Select DST..."))
                  )
              ),
              
              # RB1 and RB2
              div(class = "manual-builder-row-2",
                  div(
                    tags$label(class = "manual-position-label", "RB1"),
                    selectizeInput("manual_rb1", NULL, choices = c("Select RB..." = "", rb_choices), 
                                   options = list(placeholder = "Select RB..."))
                  ),
                  div(
                    tags$label(class = "manual-position-label", "RB2"),
                    selectizeInput("manual_rb2", NULL, choices = c("Select RB..." = "", rb_choices), 
                                   options = list(placeholder = "Select RB..."))
                  )
              ),
              
              # WR1, WR2, WR3
              div(class = "manual-builder-row-3",
                  div(
                    tags$label(class = "manual-position-label", "WR1"),
                    selectizeInput("manual_wr1", NULL, choices = c("Select WR..." = "", wr_choices), 
                                   options = list(placeholder = "Select WR..."))
                  ),
                  div(
                    tags$label(class = "manual-position-label", "WR2"),
                    selectizeInput("manual_wr2", NULL, choices = c("Select WR..." = "", wr_choices), 
                                   options = list(placeholder = "Select WR..."))
                  ),
                  div(
                    tags$label(class = "manual-position-label", "WR3"),
                    selectizeInput("manual_wr3", NULL, choices = c("Select WR..." = "", wr_choices), 
                                   options = list(placeholder = "Select WR..."))
                  )
              ),
              
              # TE and FLEX
              div(class = "manual-builder-row-2",
                  div(
                    tags$label(class = "manual-position-label", "TE"),
                    selectizeInput("manual_te", NULL, choices = c("Select TE..." = "", te_choices), 
                                   options = list(placeholder = "Select TE..."))
                  ),
                  div(
                    tags$label(class = "manual-position-label", "FLEX (RB/WR/TE)"),
                    selectizeInput("manual_flex", NULL, choices = c("Select FLEX..." = "", flex_choices), 
                                   options = list(placeholder = "Select FLEX..."))
                  )
              )
          ),
          
          actionButton("analyze_manual", "Analyze My Lineup", class = "btn-primary", icon = icon("chart-line"))
      ),
      
      uiOutput("manual_analysis_ui")
    )
  })
  
  # Analyze manual lineup
  observeEvent(input$analyze_manual, {
    selected <- c(input$manual_qb, input$manual_rb1, input$manual_rb2,
                  input$manual_wr1, input$manual_wr2, input$manual_wr3,
                  input$manual_te, input$manual_flex, input$manual_dst)
    
    selected <- selected[selected != "" & !is.null(selected)]
    
    if (length(selected) < 9) {
      showNotification("Please select all 9 players", type = "warning", duration = 3)
      return()
    }
    
    if (length(selected) != length(unique(selected))) {
      showNotification("Each player can only be selected once", type = "error", duration = 3)
      return()
    }
    
    rv$manual_lineup <- rv$player_data %>% filter(player %in% selected)
    
    # Generate optimal for comparison
    rv$optimal_comparison <- optimize_lineup(
      players = rv$player_data,
      projection_col = "blended",
      salary_cap = rv$salary_cap,
      locked_players = NULL,
      excluded_players = NULL
    )
  })
  
  # Manual analysis output
  output$manual_analysis_ui <- renderUI({
    req(rv$manual_lineup, rv$optimal_comparison)
    
    manual_salary <- sum(rv$manual_lineup$salary)
    manual_proj <- sum(rv$manual_lineup$blended)
    optimal_proj <- sum(rv$optimal_comparison$projection)
    diff <- manual_proj - optimal_proj
    diff_pct <- (diff / optimal_proj) * 100
    
    alert_color <- if (diff >= 0) "#4caf50" else if (diff >= -5) "#ff9800" else "#f44336"
    
    alert_message <- if (diff >= 0) {
      "🏆 Excellent! Your lineup beats the optimizer!"
    } else if (diff >= -2) {
      "✓ Very close to optimal!"
    } else if (diff >= -5) {
      "⚠ Good, but could be improved"
    } else {
      "❌ Significantly below optimal"
    }
    
    div(class = "results-panel",
        div(style = paste0("padding: 2rem; background: ", alert_color, "20; border: 3px solid ", alert_color, "; margin-bottom: 2rem;"),
            div(style = "font-family: 'Archivo', sans-serif; font-size: 1.8rem; font-weight: 900; margin-bottom: 1rem;",
                alert_message),
            div(style = "font-size: 1.4rem;",
                sprintf("Your lineup: %.1f pts | Optimal: %.1f pts | Difference: %.1f pts (%.1f%%)",
                        manual_proj, optimal_proj, diff, diff_pct))
        ),
        
        div(style = "display: grid; grid-template-columns: 1fr 1fr; gap: 2rem;",
            div(
              div(class = "section-header", "Your Lineup"),
              div(style = "background: #fff9e6; padding: 1rem; margin-bottom: 1rem;",
                  div(style = "font-size: 1.4rem; font-weight: 700;",
                      sprintf("Salary: $%s | Projection: %.1f pts", 
                              format(manual_salary, big.mark = ","), manual_proj))),
              tags$table(style = "width: 100%; border-collapse: collapse;",
                         lapply(1:nrow(rv$manual_lineup), function(i) {
                           p <- rv$manual_lineup[i,]
                           tags$tr(style = "border-bottom: 1px solid #eee;",
                                   tags$td(style = "padding: 0.8rem; font-weight: 600;", p$player),
                                   tags$td(style = "padding: 0.8rem;", p$position),
                                   tags$td(style = "padding: 0.8rem; text-align: right;", 
                                           sprintf("$%s", format(p$salary, big.mark = ","))),
                                   tags$td(style = "padding: 0.8rem; text-align: right; color: #ffb904; font-weight: 700;",
                                           sprintf("%.1f", p$blended)))
                         }))
            ),
            div(
              div(class = "section-header", "Optimal Lineup"),
              div(style = "background: #fff9e6; padding: 1rem; margin-bottom: 1rem;",
                  div(style = "font-size: 1.4rem; font-weight: 700;",
                      sprintf("Salary: $%s | Projection: %.1f pts",
                              format(sum(rv$optimal_comparison$salary), big.mark = ","), optimal_proj))),
              tags$table(style = "width: 100%; border-collapse: collapse;",
                         lapply(1:nrow(rv$optimal_comparison), function(i) {
                           p <- rv$optimal_comparison[i,]
                           is_shared <- p$player %in% rv$manual_lineup$player
                           bg <- if (is_shared) "background: #e8f5e9;" else ""
                           tags$tr(style = paste0("border-bottom: 1px solid #eee;", bg),
                                   tags$td(style = "padding: 0.8rem; font-weight: 600;",
                                           tagList(
                                             p$player,
                                             if (is_shared) span(style = "color: #4caf50; margin-left: 0.5rem;", "✓")
                                           )),
                                   tags$td(style = "padding: 0.8rem;", p$position),
                                   tags$td(style = "padding: 0.8rem; text-align: right;",
                                           sprintf("$%s", format(p$salary, big.mark = ","))),
                                   tags$td(style = "padding: 0.8rem; text-align: right; color: #ffb904; font-weight: 700;",
                                           sprintf("%.1f", p$projection)))
                         }))
            )
        )
    )
  })
}

################################################################################
# HELPER FUNCTIONS
################################################################################

# Generate multiple optimized lineups with variance
generate_lineups <- function(players, num_lineups, projection_col, 
                             salary_cap, variance_pct = 10, min_unique = 3,
                             locked_players = NULL, excluded_players = NULL) {
  
  lineups <- list()
  lineup_signatures <- character(0)  # Track unique lineups
  
  # Only use user-specified excluded players
  all_excluded <- excluded_players %||% character(0)
  
  # Create a copy of players with base projections
  players_base <- players %>%
    mutate(base_projection = .data[[projection_col]])
  
  attempts <- 0
  max_attempts <- num_lineups * 50  # Allow many attempts to find unique lineups
  
  while (length(lineups) < num_lineups && attempts < max_attempts) {
    attempts <- attempts + 1
    
    # Apply variance to projections for this lineup
    set.seed(1000 + attempts)  # Different seed for each attempt
    
    players_varied <- players_base %>%
      mutate(
        variance_multiplier = 1 + runif(n(), 
                                        min = -variance_pct/100, 
                                        max = variance_pct/100),
        varied_projection = base_projection * variance_multiplier
      )
    
    # Generate one lineup with varied projections
    lineup <- optimize_lineup(
      players = players_varied,
      projection_col = "varied_projection",
      salary_cap = salary_cap,
      locked_players = locked_players,
      excluded_players = all_excluded
    )
    
    if (is.null(lineup)) {
      next  # Skip this attempt, try again
    }
    
    # Create a unique signature for this lineup (sorted player names)
    lineup_signature <- paste(sort(lineup$player), collapse = "|")
    
    # Check if this is a duplicate
    if (lineup_signature %in% lineup_signatures) {
      next  # Skip duplicate, try again with different variance
    }
    
    # Check minimum unique players constraint
    if (length(lineups) > 0 && min_unique > 0) {
      # Compare with most recent lineup
      last_lineup <- lineups[[length(lineups)]]
      shared_players <- sum(lineup$player %in% last_lineup$player)
      unique_players <- 9 - shared_players
      
      if (unique_players < min_unique) {
        next  # Not enough unique players, try again
      }
    }
    
    # Store the lineup with base projection (not varied)
    lineup <- lineup %>%
      select(-varied_projection, -variance_multiplier, -base_projection) %>%
      mutate(projection = players_base[[projection_col]][match(player, players_base$player)])
    
    # Accept this lineup
    lineups[[length(lineups) + 1]] <- lineup
    lineup_signatures <- c(lineup_signatures, lineup_signature)
  }
  
  if (length(lineups) < num_lineups) {
    warning(sprintf("Only generated %d of %d requested lineups (try increasing variance or reducing min_unique)", 
                    length(lineups), num_lineups))
  }
  
  lineups
}

# Optimize a single lineup using linear programming
optimize_lineup <- function(players, projection_col, salary_cap,
                            locked_players = NULL, excluded_players = NULL) {
  
  # Filter available players
  available <- players
  
  if (!is.null(excluded_players) && length(excluded_players) > 0) {
    available <- available %>% filter(!(player %in% excluded_players))
  }
  
  n <- nrow(available)
  
  if (n == 0) {
    return(NULL)
  }
  
  # Objective: maximize projections
  objective <- available[[projection_col]]
  
  # Position constraints
  constraint_matrix <- rbind(
    # QB = 1
    as.numeric(available$position == "QB"),
    # RB >= 2
    as.numeric(available$position == "RB"),
    # WR >= 3
    as.numeric(available$position == "WR"),
    # TE >= 1
    as.numeric(available$position == "TE"),
    # DST = 1
    as.numeric(available$position == "DST"),
    # FLEX (RB + WR + TE) >= 6 (includes regular positions)
    as.numeric(available$position %in% c("RB", "WR", "TE")),
    # Total roster = 9
    rep(1, n),
    # Salary <= cap
    available$salary
  )
  
  constraint_dirs <- c("==", ">=", ">=", ">=", "==", ">=", "==", "<=")
  constraint_rhs <- c(1, 2, 3, 1, 1, 6, 9, salary_cap)
  
  # Add locked player constraints
  if (!is.null(locked_players) && length(locked_players) > 0) {
    for (player in locked_players) {
      if (player %in% available$player) {
        constraint_matrix <- rbind(
          constraint_matrix,
          as.numeric(available$player == player)
        )
        constraint_dirs <- c(constraint_dirs, "==")
        constraint_rhs <- c(constraint_rhs, 1)
      }
    }
  }
  
  # Solve
  solution <- lp(
    direction = "max",
    objective.in = objective,
    const.mat = constraint_matrix,
    const.dir = constraint_dirs,
    const.rhs = constraint_rhs,
    all.bin = TRUE
  )
  
  if (solution$status != 0) {
    return(NULL)
  }
  
  # Extract lineup
  lineup <- available[solution$solution == 1, ] %>%
    mutate(
      projection = .data[[projection_col]],
      value = projection / salary
    ) %>%
    select(player, position, team, salary, projection, value, 
           any_of(c("varied_projection", "variance_multiplier", "base_projection"))) %>%
    arrange(match(position, c("QB", "RB", "WR", "TE", "DST")))
  
  lineup
}

# Null coalescing operator
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

################################################################################
# RUN APP
################################################################################

shinyApp(ui = ui, server = server)