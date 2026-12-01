#libraries
library(shiny)
library(readxl)
library(tidyverse)
library(ggplot2)

#datasets & functions
source("Scouting Reports Functions.R")
teams <- read_excel("College Teams Info.xlsx")
p4_pbp <- readRDS("p4_pbp.rds")
p4_pbp <- clean_play_type(p4_pbp)

ui <- navbarPage(
  title = "CFB Scouting Reports",
  
  tags$head(
    tags$style(HTML("
    body {
      background-color: #f7f7f7;
    }

    .container-fluid {
      max-width: 1500px;
    }

    h2 {
      font-weight: 800;
      margin-bottom: 8px;
    }

    h3 {
      font-weight: 750;
      margin-top: 20px;
      margin-bottom: 12px;
    }

    h4 {
      font-weight: 700;
      margin-top: 4px;
      margin-bottom: 10px;
    }

    .chart-card, .table-card {
      background: white;
      border: 1px solid #e0e0e0;
      border-radius: 10px;
      padding: 14px;
      margin-bottom: 14px;
      box-shadow: 0 1px 4px rgba(0,0,0,0.06);
    }

    table {
      width: 100%;
      font-size: 13px;
    }

    th {
      font-weight: 800;
      white-space: nowrap;
    }

    td {
      vertical-align: middle;
    }

    .table-card {
      overflow-x: auto;
    }
  "))
  ), 
  # =====================================================
  # OFFENSE
  # =====================================================
  tabPanel(
    title = "Offense",
    
    sidebarLayout(
      
      sidebarPanel(
        h3("Team"),
        
        selectInput(
          inputId = "off_team",
          label = "Choose Team:",
          choices = teams$`Full Team Name`,
          selected = "UCLA Bruins"),
        
        radioButtons(
          inputId = "off_type",
          label = "Choose Plots:",
          choices = c("Overview", "Passing", "Rushing"),
          selected = "Overview")
      ),
      
      
      mainPanel(
        # =================================================
        # OFFENSIVE OVERVIEW
        # =================================================
        conditionalPanel(
          condition = "input.off_type == 'Overview'",
          
          div(align = "center", h2(textOutput("overview_title")), h4(textOutput("overview_stats"))),
          br(),
          
          fluidRow(
            column(6, plotOutput("run_pass_pie", height = "400px")),
            column(6, plotOutput("yards_per_plot", height = "400px"))
          ),
          
          fluidRow(
            column(6, plotOutput("basic_personnel_plot", height = "400px")),
            column(6, plotOutput("formation_plot", height = "400px"))
          ),
          
          hr(),
          h4("Down & Distance Summary"),
          tableOutput("down_distance_table")
        ),
        
        # =================================================
        # OFFENSIVE PASSING
        # =================================================
        conditionalPanel(
          condition = "input.off_type == 'Passing'",
          
          div(align = "center", h2(textOutput("passing_title")), h4(textOutput("passing_stats"))),
          br(),
          
          fluidRow(
            column(width = 7, div(class = "chart-card", plotOutput("passing_heatmap", height = "520px"))),
            column(width = 5, div(class = "table-card", h4("Route Tree Stats"), tableOutput("route_summary_table")))
          ),
          
          hr(),
          h3("Offensive Passing Coverage Summary"),
          div(class = "table-card", tableOutput("coverage_performance")),
          
          hr(),
          h3("Pass Protection"),
          fluidRow(
            column(width = 6, div(class = "table-card", h4("Sacks By Down and Distance"),tableOutput("sacks_down_distance"))),
            column(width = 6, div(class = "table-card", h4("Blitzes"), tableOutput("blitz_protections"))),
            column(width = 12, div(class = "chart-card", plotOutput("pass_protection_heatmap", height = "420px")))
          )
        ),
        
        
        # =================================================
        # OFFENSIVE RUSHING
        # =================================================
        conditionalPanel(
          condition = "input.off_type == 'Rushing'",
          
          div(align = "center", h2(textOutput("rushing_title")), h4(textOutput("rushing_stats"))),
          br(),
          
          fluidRow(
            column(width = 6, div(class = "chart-card", plotOutput("run_concept_success_plot", height = "400px"))),
            column(width = 6, div(class = "chart-card", plotOutput("yards_contact_plot", height = "400px")))
          ),
          fluidRow(
            column(width = 12, div(class = "chart-card", plotOutput("run_direction_plot", height = "400px"))),
            column(width = 12, div(class = "table-card", h4("Run Perfomance vs Defensive Fronts"), tableOutput("run_vs_fronts")))
          )
        )
      )
      
    )
  ),
  
  
  # =====================================================
  # DEFENSE
  # =====================================================
  tabPanel(
    title = "Defense",
    
    sidebarLayout(
      
      sidebarPanel(
        h3("Team"),
        
        selectInput(
          inputId = "def_team",
          label = "Choose Team:",
          choices = teams$`Full Team Name`,
          selected = "UCLA Bruins"),
        
        radioButtons(
          inputId = "def_type",
          label = "Choose Plots:",
          choices = c("Overview", "Passing", "Rushing"),
          selected = "Overview")
      ),
      
      
      mainPanel(
        
        # =================================================
        # DEFENSIVE OVERVIEW
        # =================================================
        conditionalPanel(
          condition = "input.def_type == 'Overview'",
          
          div(align = "center", h2(textOutput("overview_def_title")), h4(textOutput("overview_def_stats"))),
          br(),
          
          fluidRow(
            column(6, plotOutput("d_package_plot", height = "400px")),
            column(6, plotOutput("def_run_pass_pie_chart", height = "400px"))
          ),
          
          fluidRow(
            column(6, plotOutput("def_yards_per_barplot", height = "400px"))
          ),
          
          hr(),
          h4("Down & Distance Summary"),
          tableOutput("down_distance_def_chart")
        ),
        
        # =================================================
        # DEFENSIVE PASSING
        # =================================================
        conditionalPanel(
          condition = "input.def_type == 'Passing'",
          
          div(align = "center", h2(textOutput("passing_def_title")), h4(textOutput("passing_def_stats"))),
          br(),
          
          fluidRow(
            column(width = 7, div(class = "chart-card", plotOutput("passing_def_heatmap", height = "520px"))),
            column(width = 5, div(class = "table-card", h4("Route Tree Stats"),tableOutput("def_route_summary_table")))
          ),
          
          hr(),
          h3("Coverage"),
          fluidRow(
            column(6, div(h4("Usage")), tableOutput("man_vs_zone_use")),
            column(6, div(h4("Performance")), tableOutput("def_coverage_performance"))
          ),
          
          hr(),
          h3("Pass Rush"),
          
          fluidRow(
            column(width = 6, div(class = "table-card", h4("Sacks By Down and Distance"),tableOutput("def_sacks_down_distance"))),
            column(width = 6, div(class = "table-card", h4("Blitzes"), tableOutput("def_blitz_protections"))),
            column(width = 12, div(class = "chart-card", plotOutput("def_pass_protection_heatmap", height = "420px")))
          )
        ),
        
        
        # =================================================
        # DEFENSIVE RUSHING
        # =================================================
        conditionalPanel(
          condition = "input.def_type == 'Rushing'",
          
          div(align = "center", h2(textOutput("rushing_def_title")), h4(textOutput("rushing_def_stats"))),
          br(),
          
          fluidRow(
            column(width = 6, div(class = "chart-card", plotOutput("run_def_concept_success_plot", height = "400px"))),
            column(width = 6, div(class = "chart-card", plotOutput("def_yards_contact_plot", height = "400px")))
          ),
          fluidRow(
            column(width = 12, div(class = "chart-card", plotOutput("run_def_direction_plot", height = "400px"))),
            column(width = 12, div(class = "table-card", h4("Run Perfomance vs Defensive Fronts"), tableOutput("run_vs_fronts_def")))
          )
        )
        
      )
      
    )
    
  )
)



server <- function(input, output) {
  
  # =====================================================
  # OFFENSE DATA
  # =====================================================
  
  selected_team_abbrev <- reactive({
    teams |>
      filter(`Full Team Name` == input$off_team) |>
      pull(`PFF Abbreviation`) |>
      first()
  })
  
  ## Offensive Plays
  
  offensive_plays <- reactive({
    req(selected_team_abbrev())
    
    offensive_plays_subset(p4_pbp, selected_team_abbrev())
  })
  
  ## Passing Plays
  
  passing_off_plays <- reactive({
    req(selected_team_abbrev())
    
    passing_off_subset(p4_pbp, selected_team_abbrev())
  })
  
  ## Rushing Plays
  
  rushing_off_plays <- reactive({
    req(selected_team_abbrev())
    
    rushing_off_subset(p4_pbp, selected_team_abbrev())
  })
  
  
  # =====================================================
  # OFFENSIVE OVERVIEW
  # =====================================================
  
  output$overview_title <- renderText({
    paste(input$off_team, ": Offensive Overview")
  })
  
  ## Basic Offense Stats
  
  output$overview_stats <- renderText({
    
    stats <- offense_stats_summary(p4_pbp, selected_team_abbrev() )
    
    paste0(
      stats$games, " games played / ",
      stats$points_per_game, " pts/g / ",
      stats$yards_per_game, " yds/g / ",
      stats$pass_yards_per_game, " pass yds/g / ",
      stats$rush_yards_per_game, " rush yds/g")
  })
  
  ## Run vs Pass Pie Chart 
  
  output$run_pass_pie <- renderPlot({
    
    validate(
      need(nrow(offensive_plays()) > 0, "No offensive plays found for this team.")
    )
    
    run_pass_pie_chart(
      selected_plays = offensive_plays(),
      plot_title = paste(input$off_team, "Run vs Pass Usage")
    )
    
  })
  
  ## Yards Per Barplot
  
  output$yards_per_plot <- renderPlot({
    
    validate(
      need(nrow(offensive_plays()) > 0, "No offensive plays found for this team.")
    )
    
    yards_per_barplot(
      selected_plays = offensive_plays(),
      plot_title = paste(input$off_team, "Yards Per Play")
    )
  })
  
  ## Personnel Plot 
  output$basic_personnel_plot <- renderPlot({
    
    validate(
      need(nrow(offensive_plays()) > 0, "No offensive plays found for this team.")
    )
    
    basic_personnel_plot(selected_plays = offensive_plays()
    )
  })
  
  ## Formation Plot 
  
  output$formation_plot <- renderPlot({
    
    validate(
      need(nrow(offensive_plays()) > 0, "No offensive plays found for this team.")
    )
    
    formation_plot(offensive_plays = offensive_plays())
  })
  
  ## Down & Distance Table 
  
  output$down_distance_table <- renderTable({
    down_distance_off_chart(offensive_plays())
  })
  
  
  # =====================================================
  # OFFENSIVE PASSING
  # =====================================================
  
  output$passing_title <- renderText({
    paste(input$off_team, ": Passing Offense Overview")
  })
  
  
  ## Passing Stats 
  
  output$passing_stats <- renderText({
    
    stats <- passing_stats_summary(passing_off_plays())
    
    paste0(
      stats$completions, " completions / ",
      stats$attempts, " attempts / ",
      stats$completion_percentage, " comp % / ",
      stats$yards, " pass yds / ",
      stats$ypa, " ypa / ", 
      stats$tds, " tds / ",
      stats$interceptions, " int / ",
      stats$success_rate, " success rate / ",
      stats$epa_per_play, " epa/play")
  })
  
  ## Passing Heatmap
  
  output$passing_heatmap <- renderPlot({
    
    validate(
      need(nrow(passing_off_plays()) > 0, "No passing plays found for this team.")
    )
    
    passing_heatmap(passing_off = passing_off_plays())
  })
  
  ## Route Tree
  
  output$route_summary_table <- renderTable({
    
    validate(
      need(nrow(passing_off_plays()) > 0, "No passing plays found for this team.")
    )
    
    route_summary_table(passing_plays = passing_off_plays())
  })
  
  ## Cover Performance Table 
  
  output$coverage_performance <- renderTable({
    coverage_performance(passing_off_plays())
  })
  
  ## Sacks Down & Distance
  
  output$sacks_down_distance <- renderTable({
    sacks_down_distance(passing_off_plays())
  })
  
  ## Blitzes
  
  output$blitz_protections <- renderTable({
    blitz_protections(passing_off_plays())
  })
  
  ## Protection Heatmap
  output$pass_protection_heatmap <- renderPlot({
    
    validate(
      need(nrow(passing_off_plays()) > 0, "No passing plays found for this team.")
    )
    
    pressure_source_rate_heatmap(passing_plays = passing_off_plays())
  })
  
  
  # =====================================================
  # OFFENSIVE RUSHING
  # =====================================================
  
  output$rushing_title <- renderText({
    paste(input$off_team, ": Rushing Offense Overview")
  })
  ## Rushing Stats
  
  output$rushing_stats <- renderText({
    
    stats <- rushing_stats_summary(rushing_off_plays())
    
    paste0(
      stats$attempts, " attempts / ",
      stats$yards, " yds / ",
      stats$ypc, " ypc / ", 
      stats$tds, " tds / ",
      stats$fumbles_lost, " fumbles / ",
      stats$success_rate, " success rate / ",
      stats$epa_per_play, " epa/play")
  })
  
  ## Run Concept Success Plot 
  output$run_concept_success_plot <- renderPlot({
    
    validate(
      need(nrow(rushing_off_plays()) > 0, "No rushing plays found for this team.")
    )
    
    run_concept_success_plot(rushing_plays = rushing_off_plays())
  })
  
  ## Yards Contact 
  
  output$yards_contact_plot <- renderPlot({
    
    validate(
      need(nrow(rushing_off_plays()) > 0, "No rushing plays found for this team.")
    )
    
    yards_contact_plot(rushing_plays = rushing_off_plays())
  })
  
  ## Run Direction 
  
  output$run_direction_plot <- renderPlot({
    
    validate(
      need(nrow(rushing_off_plays()) > 0, "No rushing plays found for this team.")
    )
    
    run_direction_plot(rushing_off = rushing_off_plays())
  })
  
  ### Run vs Fronts 
  
  output$run_vs_fronts <- renderTable({
    run_vs_fronts(rushing_off_plays())
  })
  
  # =====================================================
  # DEFENSE DATA
  # =====================================================
  
  selected_def_team_abbrev <- reactive({
    teams |>
      filter(`Full Team Name` == input$def_team) |>
      pull(`PFF Abbreviation`) |>
      first()
  })
  
  ## Defensive Plays 
  
  defensive_plays <- reactive({
    req(selected_def_team_abbrev())
    
    defensive_plays_subset(p4_pbp, selected_def_team_abbrev())
  })
  
  ## Passing Plays
  
  passing_def_plays <- reactive({
    req(selected_def_team_abbrev())
    
    passing_def_subset(p4_pbp, selected_def_team_abbrev())
  })
  
  ## Rushing Plays 
  
  rushing_def_plays <- reactive({
    req(selected_def_team_abbrev())
    
    rushing_def_subset(p4_pbp, selected_def_team_abbrev())
  })
  
  
  # =====================================================
  # DEFENSIVE OVERVIEW
  # =====================================================
  
  output$overview_def_title <- renderText({
    paste(input$def_team, ": Defensive Overview")
  })
  
  ## Defense Stats
  output$overview_def_stats <- renderText({
    
    stats <- defense_stats_summary(p4_pbp, selected_def_team_abbrev())
    
    paste0(
      stats$games, " games played / ",
      stats$points_allowed_per_game, " pts/g / ",
      stats$yards_allowed_per_game, " yds/g / ",
      stats$pass_yards_allowed_per_game, " pass yds/g / ",
      stats$rush_yards_allowed_per_game, " rush yds/g"
    )
  })
  
  ## Defensive Package
  
  output$d_package_plot <- renderPlot({
    
    validate(
      need(nrow(defensive_plays()) > 0, "No Defensive Plays")
    )
    
    d_package_plot(defensive_plays = defensive_plays())
  })
  
  
  ## Run Pass Pie Chart 
  output$def_run_pass_pie_chart <- renderPlot({
    
    validate(
      need(nrow(defensive_plays()) > 0, "No Defensive Plays")
    )
    
    run_pass_pie_chart(selected_plays = defensive_plays(), plot_title = "Run vs Pass Faced")
  })
  
  ## Yards Per Barplot
  
  output$def_yards_per_barplot <- renderPlot({
    
    validate(
      need(nrow(defensive_plays()) > 0, "No Defensive Plays")
    )
    
    yards_per_barplot(selected_plays = defensive_plays(), plot_title = "Defensive Yards Allowed Per Play")
  })
  
  ## Down & Distance Chart
  
  output$down_distance_def_chart <- renderTable({
    
    validate(
      need(nrow(defensive_plays()) > 0, "No Defensive Plays")
    )
    
    down_distance_def_chart(defensive_plays())
  })
  
  
  # =====================================================
  # DEFENSIVE PASSING
  # =====================================================
  
  output$passing_def_title <- renderText({
    paste(input$def_team, ": Passing Defense Overview")
  })
  ## Stats 
  output$passing_def_stats <- renderText({
    
    stats <- passing_stats_summary(passing_def_plays())
    
    paste0(
      stats$completions, " completions / ",
      stats$attempts, " attempts / ",
      stats$completion_percentage, " comp % / ",
      stats$yards, " pass yds / ",
      stats$ypa, " ypa / ", 
      stats$tds, " tds / ",
      stats$interceptions, " int / ",
      stats$success_rate, " success rate / ",
      stats$epa_per_play, " epa/play")
  })
  
  ## Heat Map
  
  output$passing_def_heatmap <- renderPlot({
    
    validate(
      need(nrow(passing_def_plays()) > 0, "No passing plays found for this team.")
    )
    
    passing_heatmap(passing_off = passing_def_plays(), offense_defense = "Defense")
  })
  
  ## Route Tree
  
  output$def_route_summary_table <- renderTable({
    
    validate(
      need(nrow(passing_def_plays()) > 0, "No passing plays found for this team.")
    )
    
    route_summary_table(passing_plays = passing_def_plays())
  })
  
  ## Man vs Zone Chart 
  
  output$man_vs_zone_use <- renderTable({
    man_vs_zone_use(passing_def_plays())
  })
  
  ## Coverage Performance Chart 
  
  output$def_coverage_performance <- renderTable({
    coverage_performance(passing_def_plays())
  })
  
  ## Sacks Down & Distance
  
  output$def_sacks_down_distance <- renderTable({
    sacks_down_distance(passing_def_plays())
  })
  
  ## Blitzes
  
  output$def_blitz_protections <- renderTable({
    blitz_protections(passing_def_plays())
  })
  
  ## Protection Heatmap
  output$def_pass_protection_heatmap <- renderPlot({
    
    validate(
      need(nrow(passing_off_plays()) > 0, "No passing plays found for this team.")
    )
    
    pressure_source_rate_heatmap(passing_plays = passing_def_plays())
  })
  
  
  # =====================================================
  # DEFENSIVE RUSHING
  # =====================================================
  
  output$rushing_def_title <- renderText({
    paste(input$def_team, ": Rushing Defense Overview")
  })
  
  ## Stats 
  output$rushing_def_stats <- renderText({
    
    stats <- rushing_stats_summary(rushing_off_plays())
    
    paste0(
      stats$attempts, " attempts / ",
      stats$yards, " yds / ",
      stats$ypc, " ypc / ", 
      stats$tds, " tds / ",
      stats$fumbles_lost, " fumbles / ",
      stats$success_rate, " success rate / ",
      stats$epa_per_play, " epa/play")
  })
  
  ## Run Success Plot 
  
  output$run_def_concept_success_plot <- renderPlot({
    
    validate(
      need(nrow(rushing_def_plays()) > 0, "No rushing plays found for this team.")
    )
    
    run_concept_success_plot(rushing_plays = rushing_def_plays())
  })
  
  
  ## Yards Contact 
  
  output$def_yards_contact_plot <- renderPlot({
    
    validate(
      need(nrow(rushing_def_plays()) > 0, "No rushing plays found for this team.")
    )
    
    yards_contact_plot(rushing_plays = rushing_def_plays())
  })
  
  ## Run Direction 
  
  output$run_def_direction_plot <- renderPlot({
    
    validate(
      need(nrow(rushing_def_plays()) > 0, "No rushing plays found for this team.")
    )
    
    run_direction_plot(rushing_off = rushing_def_plays())
  })
  
  ### Run vs Fronts 
  
  output$run_vs_fronts_def <- renderTable({
    run_vs_fronts(rushing_def_plays())
  })
}

shinyApp(
  ui = ui,
  server = server
)
