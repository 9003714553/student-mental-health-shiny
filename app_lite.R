  # Load required libraries
library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
# library(tidytext) # Missing
# library(prophet) # Missing
# library(wordcloud) # Missing
library(RColorBrewer)
# library(plotly) # Missing
# library(DT) # Missing

# --- Simulation Setup (Global) ---
set.seed(123)
n_sim <- 5000

# Base posts lexicon
base_posts <- data.frame(
  text = c(
    "feeling so much exam pressure this semester",
    "anxiety is unbearable, can't sleep",
    "feeling very lonely and isolated on campus",
    "failed my test, feeling like a failure",
    "overwhelmed with assignments and deadlines",
    "just a normal day, nothing special",
    "grateful for my friends, great support system",
    "counseling services really helped me",
    "passed my exams! so relieved and happy",
    "feeling hopeful about the future"
  ),
  base_score = c(-0.8, -0.9, -0.7, -0.8, -0.6, 0.0, 0.6, 0.7, 0.8, 0.5)
)

# Simulate Data
simulated_data <- data.frame(
  Post_ID = 1:n_sim,
  Date = sample(seq(as.Date('2014-01-01'), as.Date('2025-10-31'), by = "day"), n_sim, replace = TRUE),
  Region = sample(c("North India", "South India", "East India", "West India"), n_sim, replace = TRUE)
) %>%
  bind_cols(base_posts[sample(nrow(base_posts), n_sim, replace = TRUE), ]) %>%
  mutate(
    trend_effect = (as.numeric(Date) - as.numeric(as.Date('2014-01-01'))) / 365 * -0.02,
    covid_effect = ifelse(Date > '2020-03-01' & Date < '2021-09-01', -0.25, 0),
    Sentiment_Score = base_score + trend_effect + covid_effect + rnorm(n_sim, 0, 0.1),
    Sentiment_Score = pmax(-1, pmin(1, Sentiment_Score))
  )

# --- UI Definition ---
ui <- dashboardPage(
  dashboardHeader(title = "Student Mental Health"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard"))
      # menuItem("Forecasting", tabName = "forecasting", icon = icon("chart-line")),
      # menuItem("NLP Analysis", tabName = "nlp", icon = icon("comments")),
      # menuItem("Raw Data", tabName = "data", icon = icon("table"))
    ),
    hr(),
    h5("Filters", style = "margin-left:15px;"),
    dateRangeInput("date_range", "Date Range:",
                   start = min(simulated_data$Date),
                   end = max(simulated_data$Date)),
    selectInput("region_filter", "Select Region:",
                choices = c("All", unique(simulated_data$Region)),
                selected = "All")
  ),
  
  dashboardBody(
    tabItems(
      # --- Tab 1: Dashboard ---
      tabItem(tabName = "dashboard",
              fluidRow(
                valueBoxOutput("total_posts_box"),
                valueBoxOutput("avg_sentiment_box"),
                valueBoxOutput("lowest_sentiment_box")
              ),
              fluidRow(
                box(width = 8, title = "Sentiment Trend Over Time", status = "primary", solidHeader = TRUE,
                    plotOutput("trend_plot")), # Changed to plotOutput
                box(width = 4, title = "Regional Breakdown", status = "info", solidHeader = TRUE,
                    plotOutput("region_plot")) # Changed to plotOutput
              )
      )
    )
  )
)

# --- Server Logic ---
server <- function(input, output) {
  
  # Reactive Content: Filter data based on UI inputs
  filtered_data <- reactive({
    data <- simulated_data
    
    # Filter by Date
    data <- data %>%
      filter(Date >= input$date_range[1] & Date <= input$date_range[2])
    
    # Filter by Region
    if (input$region_filter != "All") {
      data <- data %>% filter(Region == input$region_filter)
    }
    
    data
  })
  
  # --- valueBoxes ---
  output$total_posts_box <- renderValueBox({
    valueBox(
      nrow(filtered_data()), "Total Posts", icon = icon("list"),
      color = "blue"
    )
  })
  
  output$avg_sentiment_box <- renderValueBox({
    avg_scr <- mean(filtered_data()$Sentiment_Score, na.rm = TRUE)
    color <- ifelse(avg_scr > 0, "green", "red")
    valueBox(
      round(avg_scr, 2), "Avg Sentiment", icon = icon("heart"),
      color = color
    )
  })
  
  output$lowest_sentiment_box <- renderValueBox({
    # Identify the date with the lowest daily average in the selection
    daily_min <- filtered_data() %>%
      group_by(Date) %>%
      summarise(daily_avg = mean(Sentiment_Score)) %>%
      arrange(daily_avg) %>%
      slice(1)
    
    valueBox(
      as.character(daily_min$Date), "Worst Day", icon = icon("calendar-minus"),
      color = "maroon"
    )
  })
  
  # --- Plots: Dashboard ---
  output$trend_plot <- renderPlot({ # Changed to renderPlot
    # Aggregate by month for cleaner plotting if Range is large
    trend_df <- filtered_data() %>%
      mutate(MonthVal = as.Date(format(Date, "%Y-%m-01"))) %>%
      group_by(MonthVal) %>%
      summarise(Avg_Score = mean(Sentiment_Score))
    
    ggplot(trend_df, aes(x = MonthVal, y = Avg_Score)) +
      geom_line(color = "#3c8dbc", size = 1) +
      geom_smooth(method = "loess", color = "red", se = FALSE, size = 0.5) +
      labs(x = "Date", y = "Average Sentiment") +
      theme_minimal()
    
    # ggplotly(p) # Disabled
  })
  
  output$region_plot <- renderPlot({ # Changed to renderPlot
    # If filtered to one region, this shows just that bar. 
    # If "All", shows comparison.
    reg_df <- filtered_data() %>%
      group_by(Region) %>%
      summarise(Score = mean(Sentiment_Score))
    
    ggplot(reg_df, aes(x = Region, y = Score, fill = Region)) +
      geom_col() +
      coord_flip() +
      theme_minimal() +
      guides(fill = "none") # Changed from FALSE to "none" for ggplot2 compatibility if needed, or just FALSE
    
    # ggplotly(p)
  })
}

# Run the Application
shinyApp(ui = ui, server = server, options = list(port = 8080, launch.browser = TRUE))
