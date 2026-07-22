library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

data <- read.csv("C:/Users/zachn/Downloads/premierleague.csv")
player_list <- sort(unique(data$Name))
club_list   <- c("All Clubs", sort(unique(data$Club)))
pos_list    <- c("All Positions", sort(unique(data$Position)))


navbarPage(
  title = "Premier League Analytics Hub",
  
  # Page 1
  tabPanel(
    title = "General Overview",
    fluidPage(
      h2("League Trends & Benchmarks"),
      
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId = "general_club",
            label = "Filter by Club:",
            choices = club_list,
            selected = "All Clubs"
          ),
          selectInput(
            inputId = "general_pos",
            label = "Filter by Position:",
            choices = pos_list,
            selected = "All Positions"
          )
        ),
        mainPanel(
          plotOutput("leagueScatterPlot"),
          br(),
          plotOutput("topFoulersPlot"),
          br(),
          plotOutput("ageDistributionPlot")
        )
      )
    )
  ),
  

  # Page 2

  tabPanel(
    title = "Player Scorecard",
    fluidPage(
      h2("Individual Player Analysis"),
      
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId = "selected_player",
            label = "Choose a Player:",
            choices = player_list
          ),
          br(),
          strong("Position:"), textOutput("player_position"),
          br(),
          strong("Apperances:"), textOutput("player_appearances"),
          br(),
          strong("Nationality:"), textOutput("player_nationality"),
          br(),
          strong("Age:"), textOutput("player_age"),
          br(),
          strong("Club:"), textOutput("player_club")
        ),
        mainPanel(
          plotOutput("playerPlot1"),
          br(),
          plotOutput("playerPlot2")
        )
      )
    )
  )
)

