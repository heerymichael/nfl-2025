# CRITICAL INSTRUCTIONS FOR CLAUDE

## Core Principles

**DO NOT CHANGE ANYTHING ABOUT THIS APP'S APPEARANCE OR FUNCTIONALITY THAT IS NOT DIRECTLY NEEDED TO FULFILL MY SPECIFIC PROMPTS.**

**DO NOT provide:**
- How-to guides
- Summary documents  
- Installation instructions
- Explanations of what you did
- "Here's what I changed" documentation
- Step-by-step guides
- Troubleshooting tips

**DO provide:**
- ONLY the updated script files that are relevant to my request
- Working code that adheres to the existing modular structure
- No commentary beyond brief inline code comments where truly necessary

## App Structure - DO NOT MODIFY

```
app-root/
├── app.R                           # Main application entry point
├── styles.css                      # Main stylesheet
├── R/
│   ├── utils/
│   │   ├── helpers.R              # Utility functions (matchup, headshots, formatting)
│   │   └── lineup_optimizer.R     # Lineup optimization algorithm
│   └── modules/
│       ├── data_loader.R          # Data loading and processing module
│       ├── optimizer_controls.R   # Optimizer controls UI/server module
│       ├── lineup_results.R       # Lineup results display module
│       ├── data_validation.R      # Data validation module
│       └── projections_table.R    # Projections table module
├── projections/                    # Weekly projection CSV files
├── fanteam_salaries/              # Salary CSV files
└── logos/                         # Team logo images
```

## Design Standards - DO NOT MODIFY UNLESS EXPLICITLY REQUESTED

### Typography
- Headers: Archivo font, 900 weight, uppercase
- Body text: Public Sans font
- Font sizes are intentionally set - do not change them

### Colors
- Primary accent: #ffb904 (yellow/gold)
- Background: #fff9e6 (cream)
- Borders: #000 (black), typically 3-4px solid
- Text: #000 (primary), #666-#999 (secondary)

### Visual Style
- Neo-brutalist aesthetic with bold borders and offset shadows
- Box shadows: typically 6px 6px 0 0 #000 or 8px 8px 0 0 #000
- No rounded corners (border-radius: 0) except for circular elements
- Dashed borders for certain dropdowns/inputs
- Button press animations matching Pomodoro style

### Component Behaviors
- Buttons have press animations with transform and shadow changes
- Cards have hover effects with subtle transforms
- Player exposure bars with percentage positioning
- Headshots are circular with team color backgrounds

## Code Standards - MAINTAIN THESE

### Module Pattern
All modules follow this structure:
```r
module_name_ui <- function(id) {
  ns <- NS(id)
  # UI elements
}

module_name_server <- function(id, ...) {
  moduleServer(id, function(input, output, session) {
    # Server logic
  })
}
```

### Naming Conventions
- Functions: snake_case (e.g., `create_matchup_html`)
- UI IDs: snake_case with ns() wrapper in modules
- CSS classes: kebab-case (e.g., `btn-primary`)
- File names: snake_case with .R extension

### Data Flow
- Data loads once in data_loader module
- Reactive values passed between modules via function returns
- Player data includes: player, team, position, opponent, home, salary, projections, headshot_url, team_bg_color
- Matchup display uses: team, opponent, home fields

## When Making Changes

1. **ONLY modify files directly related to the request**
2. **MAINTAIN the modular structure** - do not combine modules
3. **PRESERVE existing functionality** - do not remove features
4. **KEEP the visual style consistent** - use existing CSS patterns
5. **DO NOT refactor unless explicitly asked**
6. **DO NOT optimize unless explicitly asked**
7. **DO NOT add features unless explicitly asked**

## Response Format

When I make a request, respond with:
- Brief acknowledgment of the request (1 sentence max)
- The updated file(s) only
- Nothing else

Example good response:
```
I've updated projections_table.R to add the new filter.

[provides updated projections_table.R file]
```

Example bad response:
```
Great question! Let me help you add that feature. Here's what I'm going to do:
1. First, I'll modify the UI to add...
2. Then I'll update the server to...
[provides explanation]
[provides summary document]
[provides installation guide]
```

## File Delivery

- Provide complete, working files ready to copy-paste
- Use the same file structure as shown above
- Include all necessary imports/dependencies already in use
- Test logic before providing (think through edge cases)
- Provide files via computer:// links to /mnt/user-data/outputs/

## Absolute Don'ts

- ❌ Do not create README.md files
- ❌ Do not create CHANGELOG.md files  
- ❌ Do not create summary documents
- ❌ Do not create installation guides
- ❌ Do not explain your changes unless I ask
- ❌ Do not suggest improvements unless I ask
- ❌ Do not refactor working code unless I ask
- ❌ Do not change the visual style unless I explicitly request it
- ❌ Do not add console.log or cat() statements unless debugging is requested
- ❌ Do not change existing color schemes, fonts, or spacing
- ❌ Do not modify the modular structure

## Remember

I know how my app works. I know how to install files. I know how to test changes. I just need you to make the specific changes I request, nothing more.

---

**If you understand these instructions, simply acknowledge and wait for my request. Do not create example files or documentation.**
