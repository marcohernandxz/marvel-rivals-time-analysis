
library(shiny)
library(tidyverse)
library(lubridate)

# Setup data
rivals_data <- read_csv("rivals.csv", na = c("", "null"))

data_w_tod <- rivals_data |>
  mutate(
    datetime = mdy_hm(datetime),
    hour = hour(datetime),
    time_of_day = case_when(
      hour >= 6 & hour < 12 ~ "Morning",
      hour >= 12 & hour < 18 ~ "Afternoon",
      hour >= 18 & hour < 24 ~ "Evening",
      hour >= 0 & hour < 6 ~ "Night"
    )
  )

# UI
ui <- fluidPage(
  
  titlePanel("Best Time of Day for Rank Progression in Marvel Rivals"),
  
  sidebarLayout(
    
    sidebarPanel(
      selectInput(
        "time_of_day",
        "Select Time of Day:",
        choices = c("All", "Morning", "Afternoon", "Evening", "Night")
      )
    ),
    
    mainPanel(
      h3("Win Percentage by Time of Day"),
      plotOutput("win_plot"),
      
      h3("Competitive Rank-Up Percentage"),
      plotOutput("rankup_plot"),
      
      h3("Win Summary"),
      tableOutput("win_table"),
      
      h3("Rank-Up Summary"),
      tableOutput("rankup_table")
    )
  )
)

# server
server <- function(input, output) {
  

  filtered_data <- reactive({
    
    if (input$time_of_day == "All") {
      data_w_tod
    } else {
      data_w_tod |>
        filter(time_of_day == input$time_of_day)
    }
    
  })
  
  # Win percentage chart
  output$win_plot <- renderPlot({
    
    filtered_data() |>
      group_by(time_of_day) |>
      summarize(win_rate = mean(won, na.rm = TRUE) * 100) |>
      ggplot(aes(x = time_of_day, y = win_rate, fill = time_of_day)) +
      geom_col() +
      labs(
        title = "Win Percentage by Time of Day",
        x = "Time of Day",
        y = "Win %"
      ) +
      theme_minimal()
    
  })
  
  # Rank-up percentage chart
  output$rankup_plot <- renderPlot({
    
    filtered_data() |>
      filter(competitive == TRUE) |>
      group_by(time_of_day) |>
      summarize(
        rankup_rate = mean(rank_up, na.rm = TRUE) * 100
      ) |>
      ggplot(aes(x = time_of_day, y = rankup_rate, fill = time_of_day)) +
      geom_col() +
      labs(
        title = "Competitive Rank-Up Percentage by Time of Day",
        x = "Time of Day",
        y = "Rank-Up %"
      ) +
      theme_minimal()
    
  })
  
  # Overall win table
  output$win_table <- renderTable({
    
    filtered_data() |>
      group_by(time_of_day) |>
      summarize(
        win_percent = round(mean(won, na.rm = TRUE) * 100, 2),
        n_games = n()
      ) |>
      rename(
        `Win %` = win_percent,
        `All Games` = n_games,
        `Time of Day` = time_of_day
      )
    
  })
  
  # Competitive rank-up table
  output$rankup_table <- renderTable({
    
    filtered_data() |>
      filter(competitive == TRUE) |>
      group_by(time_of_day) |>
      summarize(
        rankup_percent = round(mean(rank_up, na.rm = TRUE) * 100, 2),
        n_comp_games = n()
      ) |>
      rename(
        `Rank-Up %` = rankup_percent,
        `Competitive Games` = n_comp_games,
        `Time of Day` = time_of_day
      )
    
  })
  
}

shinyApp(ui, server)
