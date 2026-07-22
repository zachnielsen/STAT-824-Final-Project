library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

data <- read.csv("C:/Users/zachn/Downloads/premierleague.csv")
player_list <- sort(unique(data$Name))
club_list   <- c("All Clubs", sort(unique(data$Club)))
pos_list    <- c("All Positions", sort(unique(data$Position)))

function(input, output, session) {
  
  # Create All clubs and All Positions Options
  filtered_league_data <- reactive({
    df_temp <- data
    if (input$general_club != "All Clubs") {
      df_temp <- df_temp %>% filter(Club == input$general_club)
    }
    if (input$general_pos != "All Positions") {
      df_temp <- df_temp %>% filter(Position == input$general_pos)
    }
    df_temp
  })
  
  # Assists vs Goals by Position
  output$leagueScatterPlot <- renderPlot({
    ggplot(filtered_league_data(), aes(x = Assists, y = Goals, color = Position)) +
      geom_point(size = 4) +
      geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
      labs(
        title = "Assists vs Goals By Position",
        x = "Total Season Assists",
        y = "Total Season Goals"
      ) +
      theme_minimal()
  })
  
  # Top 10 Foulers
  output$topFoulersPlot <- renderPlot({
    top_10 <- filtered_league_data() %>%
      slice_max(order_by = Fouls, n = 10)
    
    ggplot(top_10, aes(x = reorder(Name, Fouls), y = Fouls, fill = Club)) +
      geom_col() +
      labs(
        title = "Top 10 Foul Commiters",
        x = "",
        y = "Fouls Committed"
      ) +
      theme_minimal()
  })
  
  # Age distribution
  output$ageDistributionPlot <- renderPlot({
    plot_data <- filtered_league_data()
    mean_age <- mean(plot_data$Age, na.rm = TRUE)
    ggplot(plot_data, aes(x = Age)) +
      geom_density(fill = "grey", alpha = 0.5, color = "darkblue", linewidth = 1) +
      geom_vline(aes(xintercept = mean_age), color = "red", linetype = "dashed", linewidth = 1) +
      labs(
        title = "Age Breakdown",
        x = "Player Age (Years)",
        y = "Density"
      ) +
      theme_minimal()
  })
  
  # Page 2

  # Add information about player in the select box
  player_df <- reactive({
    data %>% filter(Name == input$selected_player)
  })
  output$player_position <- renderText({
    player_df()$Position
  })
  output$player_appearances <- renderText({
    player_df()$Appearances
  })
  output$player_nationality <- renderText({
    player_df()$Nationality
  })
  output$player_age <- renderText({
    player_df()$Age
  })
  output$player_club <- renderText({
    player_df()$Club
  })
  
  # First plot on each page (changes per position)
  output$playerPlot1 <- renderPlot({
    pos <- player_df()$Position
    
    if(pos == "Goalkeeper") {
      gkData <- data %>% filter(Position == pos)
      ggplot(gkData, aes(x = Goal.Kicks, y = Accurate.long.balls)) +
        geom_point(color = 'grey', size = 2) +
        geom_point(data = player_df(), color = 'blue', size = 4) + 
        geom_text(data = player_df(), aes(label = Name)) +
        labs(
          title = "Goalkeeper Goal Kick Accuracy",
          x = "Total Goal Kicks", 
          y = 'Accurate Long Balls') +
        theme_minimal()
    } else if (pos == 'Defender') {
      defData <- data %>% filter(Position == pos)
      ggplot(defData, aes(x = Duels.lost, y = Duels.won)) +
        geom_point(color='grey', size = 2) +
        geom_point(data = player_df(), color = 'blue', size = 4) +
        geom_text(data = player_df(), aes(label = Name)) +
        labs(
          title = "Defender Duels Lost vs Duels Won",
          x = "Total Duels Lost",
          y = "Total Duels Won") +
        theme_minimal()
    } else if (pos == "Midfielder") {
      midData <- data %>% filter(Position == pos)
      ggplot(midData, aes(x = Big.chances.created, y = Assists)) +
        geom_point(color = 'grey', size = 2) +
        geom_point(data = player_df(), color = 'blue', size = 4) +
        geom_text(data = player_df(), aes(label = Name)) +
        labs(
          title = 'Assists vs Big Chances Created',
          x = 'Big Chances Created', 
          y = "Assists") +
        theme_minimal()
    } else if (pos == 'Forward') {
      forwardData <- data %>% filter(Position == pos)
      ggplot(forwardData, aes(x = Shots.on.target, y = Goals)) +
        geom_point(color='grey', size = 2) +
        geom_point(data = player_df(), color = 'blue', size = 4) +
        geom_text(data = player_df(), aes(label = Name)) +
        labs(
          title = 'Goals Scored vs Shots on Target',
          x = 'Shots on Target', 
          y = 'Goals Scored') +
        theme_minimal()
    }
  })
  
  # Second plot per page (changes per position)
  output$playerPlot2 <- renderPlot({
    pos <- player_df()$Position
    
      if (pos == "Forward") {
        plot_df <- data %>%
          filter(Position == "Forward") %>%
          mutate(
            is_selected = (Name == input$selected_player),
            player_label = ifelse(is_selected, paste(Name, ":", Goals), "")
          )
        ggplot(plot_df, aes(x = reorder(Name, Goals), y = Goals, fill = is_selected)) +
          geom_col(width = 1) +
          scale_fill_manual(values = c("TRUE" = 'red', "FALSE" = "lightgrey")) +
          scale_x_discrete(labels = NULL) +
          geom_text(aes(label = player_label), size = 4) +
          labs(
            title = "Goals Scored Leaderboard",
            x = "All Forwards (Sorted)",
            y = "Total Season Goals") +
          theme_minimal()
      } else if (pos == "Midfielder") {
        plot_df <- data %>%
          filter(Position == "Midfielder") %>%
          mutate(
            is_selected = (Name == input$selected_player),
            player_label = ifelse(is_selected, paste(Name, ":", Big.chances.created), "")
          )
        ggplot(plot_df, aes(x = reorder(Name, Big.chances.created), y = Big.chances.created, fill = is_selected)) +
          geom_col(width = 1) +
          scale_fill_manual(values = c("TRUE" = 'red', "FALSE" = "lightgrey")) +
          scale_x_discrete(labels = NULL) +
          geom_text(aes(label = player_label), size = 4) +
          labs(
            title = "Big Chances Created Leaderboard",
            x = "All Midfielders (Sorted)",
            y = "Total Key Passes") +
          theme_minimal()
      } else if (pos == "Defender") {
        plot_df <- data %>%
          filter(Position == "Defender") %>%
          mutate(
            is_selected = (Name == input$selected_player),
            player_label = ifelse(is_selected, paste(Name, ":", Clearances), "")
          )
        ggplot(plot_df, aes(x = reorder(Name, Clearances), y = Clearances, fill = is_selected)) +
          geom_col(width = 1) +
          scale_fill_manual(values = c("TRUE" = 'red', "FALSE" = "lightgrey")) +
          scale_x_discrete(labels = NULL) +
          geom_text(aes(label = player_label), size = 4) +
          labs(
            title = "Clearances Leaderboard",
            x = "All Defenders (Sorted)", 
            y = "Total Season Clearances") + 
          theme_minimal()
      } else if (pos == "Goalkeeper") {
        plot_df <- data %>%
          filter(Position == "Goalkeeper") %>%
          mutate(
            is_selected = (Name == input$selected_player),
            player_label = ifelse(is_selected, paste(Name, ":", Saves), "")
          )
        ggplot(plot_df, aes(x = reorder(Name, Saves), y = Saves, fill = is_selected)) +
          geom_col(width = 1) +
          scale_fill_manual(values = c("TRUE" = 'red', "FALSE" = "lightgrey")) +
          scale_x_discrete(labels = NULL) +
          geom_text(aes(label = player_label), size = 4) +
          labs(
            title = "Saves Leaderboard",
            x = "All Goalkeepers (Sorted)", 
            y = "Total Season Saves") +
          theme_minimal()
      }
      
    })
    
}
