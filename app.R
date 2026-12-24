# Load required libraries
library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(tidytext)
library(prophet)
library(wordcloud)
library(RColorBrewer)
library(plotly)
library(DT)
library(topicmodels)
library(tm)
library(rmarkdown)
library(stringr)
source("utils.R")

# Auto-confirm lexicon download license in non-interactive environment
options(textdata_confirm_license = TRUE)

# Helper function for dark theme ggplot
ggplot_dark_theme <- function() {
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background = element_rect(fill = "transparent", color = NA),
    legend.background = element_rect(fill = "transparent", color = NA),
    text = element_text(color = "#cbd5e1"),
    axis.text = element_text(color = "#cbd5e1"),
    axis.title = element_text(color = "#f1f5f9"),
    panel.grid.major = element_line(color = "#1e293b"),
    panel.grid.minor = element_line(color = "#0f172a"),
    strip.text = element_text(color = "#f1f5f9")
  )
}

# Helper function to style plotly plots for dark background
style_plotly_dark <- function(py_obj) {
  py_obj %>% 
    layout(
      plot_bgcolor  = "rgba(0, 0, 0, 0)",
      paper_bgcolor = "rgba(0, 0, 0, 0)",
      font = list(color = '#cbd5e1')
    )
}

# --- Simulation Setup (Global) ---
set.seed(123)
n_sim <- 5000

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
my_theme <- bs_theme(
  version = 5,
  bootswatch = "litera", 
  primary = "#8B5CF6",
  secondary = "#E74C3C",
  success = "#10B981",
  info = "#06B6D4",
  base_font = font_google("Inter"),
  heading_font = font_google("Inter")
)

ui <- page_navbar(
  title = "Student Mental Health Insights",
  theme = my_theme,
  header = tags$head(
    tags$style(HTML("
      /* Premium Dark & Glassmorphism Theme Overrides */
      body {
        background: linear-gradient(135deg, #0b0f19 0%, #111827 100%) !important;
        color: #e2e8f0 !important;
        font-family: 'Inter', sans-serif !important;
      }
      .navbar {
        background: rgba(11, 15, 25, 0.85) !important;
        backdrop-filter: blur(12px) !important;
        -webkit-backdrop-filter: blur(12px) !important;
        border-bottom: 1px solid rgba(255, 255, 255, 0.08) !important;
      }
      .navbar-brand {
        color: #8b5cf6 !important;
        font-weight: 700 !important;
        text-shadow: 0 0 15px rgba(139, 92, 246, 0.3);
      }
      .nav-link {
        color: #94a3b8 !important;
        font-weight: 500 !important;
        transition: all 0.3s ease !important;
      }
      .nav-link:hover, .nav-link.active {
        color: #a855f7 !important;
        text-shadow: 0 0 10px rgba(168, 85, 247, 0.4);
      }
      .sidebar {
        background: rgba(15, 23, 42, 0.75) !important;
        border-right: 1px solid rgba(255, 255, 255, 0.08) !important;
        backdrop-filter: blur(12px) !important;
      }
      .sidebar-title {
        color: #f1f5f9 !important;
        font-weight: 700 !important;
      }
      .card {
        background: rgba(22, 28, 45, 0.45) !important;
        backdrop-filter: blur(16px) !important;
        -webkit-backdrop-filter: blur(16px) !important;
        border: 1px solid rgba(255, 255, 255, 0.08) !important;
        border-radius: 16px !important;
        box-shadow: 0 8px 32px 0 rgba(0, 0, 0, 0.25) !important;
        transition: transform 0.3s ease, box-shadow 0.3s ease, border-color 0.3s ease !important;
      }
      .card:hover {
        transform: translateY(-4px);
        box-shadow: 0 12px 40px 0 rgba(139, 92, 246, 0.15) !important;
        border-color: rgba(139, 92, 246, 0.3) !important;
      }
      .card-header {
        background: transparent !important;
        border-bottom: 1px solid rgba(255, 255, 255, 0.08) !important;
        color: #f1f5f9 !important;
        font-weight: 600 !important;
      }
      .bslib-value-box {
        border: none !important;
        transition: transform 0.3s ease, box-shadow 0.3s ease !important;
      }
      .bslib-value-box:hover {
        transform: translateY(-2px) scale(1.02);
      }
      .bg-primary {
        background: linear-gradient(135deg, #4f46e5 0%, #8b5cf6 100%) !important;
      }
      .bg-info {
        background: linear-gradient(135deg, #0891b2 0%, #06b6d4 100%) !important;
      }
      .bg-danger {
        background: linear-gradient(135deg, #be123c 0%, #fb7185 100%) !important;
      }
      .form-control, .form-select, .selectize-input {
        background: rgba(15, 23, 42, 0.8) !important;
        border: 1px solid rgba(255, 255, 255, 0.1) !important;
        color: #f1f5f9 !important;
        border-radius: 8px !important;
      }
      .form-control:focus, .form-select:focus, .selectize-input.focus {
        border-color: #8b5cf6 !important;
        box-shadow: 0 0 0 2px rgba(139, 92, 246, 0.25) !important;
      }
      .btn-primary {
        background: linear-gradient(135deg, #8b5cf6 0%, #6366f1 100%) !important;
        border: none !important;
        font-weight: 600 !important;
        border-radius: 8px !important;
        transition: all 0.3s ease !important;
      }
      .btn-primary:hover {
        transform: translateY(-2px);
        box-shadow: 0 4px 12px rgba(139, 92, 246, 0.35) !important;
        filter: brightness(1.1);
      }
      .btn-success {
        background: linear-gradient(135deg, #10b981 0%, #059669 100%) !important;
        border: none !important;
        font-weight: 600 !important;
        border-radius: 8px !important;
        transition: all 0.3s ease !important;
      }
      .btn-success:hover {
        transform: translateY(-2px);
        box-shadow: 0 4px 12px rgba(16, 185, 129, 0.35) !important;
        filter: brightness(1.1);
      }
      .accordion-item {
        background: rgba(15, 23, 42, 0.45) !important;
        border: 1px solid rgba(255, 255, 255, 0.08) !important;
        border-radius: 12px !important;
        margin-bottom: 8px;
        overflow: hidden;
      }
      .accordion-button {
        background: transparent !important;
        color: #f1f5f9 !important;
        font-weight: 600 !important;
      }
      .accordion-button:not(.collapsed) {
        color: #a855f7 !important;
        box-shadow: none !important;
      }
      .accordion-body {
        background: transparent !important;
        color: #cbd5e1 !important;
      }
      /* DataTables Dark Styling */
      .dataTables_wrapper, .dataTables_info, .dataTables_length, .dataTables_filter, .dataTables_paginate {
        color: #cbd5e1 !important;
      }
      table.dataTable {
        background-color: transparent !important;
      }
      table.dataTable tbody tr {
        background-color: rgba(22, 28, 45, 0.3) !important;
        color: #cbd5e1 !important;
      }
      table.dataTable tbody tr:hover {
        background-color: rgba(139, 92, 246, 0.1) !important;
      }
      table.dataTable thead th {
        border-bottom: 1px solid rgba(255, 255, 255, 0.12) !important;
        color: #f1f5f9 !important;
        background-color: rgba(15, 23, 42, 0.6) !important;
      }
      .page-link {
        background-color: rgba(22, 28, 45, 0.6) !important;
        border-color: rgba(255, 255, 255, 0.1) !important;
        color: #cbd5e1 !important;
      }
      .page-item.active .page-link {
        background-color: #8b5cf6 !important;
        border-color: #8b5cf6 !important;
      }
      .page-item.disabled .page-link {
        background-color: rgba(22, 28, 45, 0.3) !important;
        color: #64748b !important;
      }
      .modal-content {
        background: #0f172a !important;
        border: 1px solid rgba(255, 255, 255, 0.12) !important;
        color: #f1f5f9 !important;
        border-radius: 16px !important;
      }
    "))
  ),
  sidebar = sidebar(
    title = "Controls & Filters",
    
    # Real Data Upload
    accordion(
      accordion_panel("Data Source", icon = icon("database"),
        radioButtons("data_source", "Select Source:", choices = c("Simulated Data", "Upload CSV")),
        conditionalPanel(
          condition = "input.data_source == 'Upload CSV'",
          fileInput("user_file", "Upload your CSV data", accept = c(".csv")),
          helpText("Expected columns: 'Date' (YYYY-MM-DD), 'Region', 'text'. Optional: 'Sentiment_Score'")
        )
      )
    ),
    
    hr(),
    
    # Filters
    accordion(
      accordion_panel("Filters", icon = icon("filter"),
        uiOutput("dynamic_date_range"),
        uiOutput("dynamic_region_filter")
      )
    ),
    
    hr(),
    
    # Reporting
    accordion(
      accordion_panel("Reporting", icon = icon("file-pdf"),
        downloadButton("download_report", "Generate Analytical Report", class = "btn-primary w-100")
      )
    )
  ),
  
  # Tab 1
  nav_panel(title = "Dashboard", icon = icon("chart-pie"),
    layout_columns(
      fill = FALSE,
      value_box(title = "Total Posts", value = textOutput("total_posts_val"), icon = icon("hashtag"), theme = "primary"),
      value_box(title = "Avg Sentiment", value = textOutput("avg_sentiment_val"), icon = icon("heart-pulse"), theme = "info"),
      value_box(title = "Worst Day", value = textOutput("worst_day_val"), icon = icon("calendar-xmark"), theme = "danger")
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(card_header("Sentiment Trend Over Time"), plotlyOutput("trend_plot", height = "400px")),
      card(card_header("Regional Breakdown"), plotlyOutput("region_plot", height = "400px"))
    )
  ),
  
  # Tab 2
  nav_panel(title = "Forecasting", icon = icon("chart-line"),
    card(
      card_header("Prophet Time-Series Forecast"),
      p("Predicting future sentiment scores using the Prophet forecasting model."),
      plotOutput("prophet_plot", height = "450px")
    ),
    card(
      card_header("Trend Components"),
      plotOutput("prophet_components", height = "450px")
    )
  ),
  
  # Tab 3
  nav_panel(title = "NLP Analysis & LDA", icon = icon("brain"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Word Cloud"), plotOutput("wordcloud_plot", height = "350px")),
      card(card_header("Emotion Analysis (NRC)"), plotlyOutput("emotion_plot", height = "350px"))
    ),
    card(
      card_header(
        "Topic Modeling (Latent Dirichlet Allocation)",
        tooltip(icon("info-circle"), "Discovers hidden thematic topics across all posts")
      ),
      plotOutput("lda_plot", height = "400px")
    )
  ),
  
  # Tab 4
  nav_panel(title = "Student Check-In", icon = icon("user-doctor"),
    card(
      card_header("How are you feeling?", class = "bg-primary text-white"),
       p("Write a paragraph describing your current mental state (sad, happy, angry, etc.)"),
       textAreaInput("student_text", "Your Journal Entry:", placeholder = "Today I feel...", height = "150px", width = "100%"),
       actionButton("analyze_btn", "Analyze Mental Health", class = "btn-success mt-2", icon = icon("stethoscope"))
    ),
    layout_columns(
      card(card_header("Emotion Profile"), plotlyOutput("student_emotion_plot", height = "300px")),
      card(card_header("Insights & Assessment"), htmlOutput("student_risk_assessment"))
    ),
    layout_columns(
      card(card_header("Root Cause Analysis (Stressors)"), verbatimTextOutput("stressor_report")),
      uiOutput("compare_box_ui")
    )
  ),
  
  # Tab 5
  nav_panel(title = "Raw Data", icon = icon("table"),
    card(card_header("Current Dataset View"), DTOutput("raw_table"))
  )
)

# --- Server Logic ---
server <- function(input, output, session) {
  
  # 1. Reactive Data Source
  raw_data <- reactive({
    if (input$data_source == "Simulated Data") {
      return(simulated_data)
    } else {
      req(input$user_file)
      tryCatch({
        df <- read.csv(input$user_file$datapath, stringsAsFactors = FALSE)
        
        # Basic validation and type coercion
        if(!"Date" %in% names(df)) df$Date <- Sys.Date() # fallback
        df$Date <- as.Date(df$Date)
        
        if(!"Region" %in% names(df)) df$Region <- "Unknown"
        if(!"text" %in% names(df)) df$text <- "No text provided"
        else df$text <- anonymize_text(df$text)
        
        # If no sentiment score, estimate very roughly using Bing Lexicon
        if(!"Sentiment_Score" %in% names(df)) {
          df$temp_id <- 1:nrow(df)
          bing <- get_sentiments("bing")
          
          sentiment_calc <- tibble(temp_id = df$temp_id, text = df$text) %>%
            unnest_tokens(word, text) %>%
            inner_join(bing, by = "word") %>%
            count(temp_id, sentiment) %>%
            tidyr::pivot_wider(names_from = sentiment, values_from = n, values_fill = 0)
          
          if(!"positive" %in% names(sentiment_calc)) sentiment_calc$positive <- 0
          if(!"negative" %in% names(sentiment_calc)) sentiment_calc$negative <- 0
          
          sentiment_calc <- sentiment_calc %>%
            mutate(estimated_score = (positive - negative) / max(1, positive + negative))
          
          df <- df %>%
            left_join(sentiment_calc, by = "temp_id") %>%
            mutate(Sentiment_Score = ifelse(is.na(estimated_score), 0, estimated_score)) %>%
            select(-temp_id, -estimated_score)
        }
        
        return(df)
      }, error = function(e) {
        showNotification(paste("Error reading CSV:", e$message), type = "error")
        return(simulated_data) # fallback
      })
    }
  })
  
  # 2. Dynamic UI Filters
  output$dynamic_date_range <- renderUI({
    df <- raw_data()
    dateRangeInput("date_range", "Date Range:", start = min(df$Date, na.rm=T), end = max(df$Date, na.rm=T))
  })
  
  output$dynamic_region_filter <- renderUI({
    df <- raw_data()
    selectInput("region_filter", "Select Region:", choices = c("All", unique(df$Region)), selected = "All")
  })
  
  # 3. Filtered Data Reactive
  filtered_data <- reactive({
    df <- raw_data()
    req(input$date_range)
    
    df <- df %>% filter(Date >= input$date_range[1] & Date <= input$date_range[2])
    
    if (!is.null(input$region_filter) && input$region_filter != "All") {
      df <- df %>% filter(Region == input$region_filter)
    }
    
    df
  })
  
  # --- valueBoxes ---
  output$total_posts_val <- renderText({
    scales::comma(nrow(filtered_data()))
  })
  
  output$avg_sentiment_val <- renderText({
    round(mean(filtered_data()$Sentiment_Score, na.rm = TRUE), 2)
  })
  
  output$worst_day_val <- renderText({
    df <- filtered_data()
    req(nrow(df) > 0)
    res <- df %>% group_by(Date) %>% summarise(d_avg = mean(Sentiment_Score, na.rm=T)) %>% arrange(d_avg) %>% slice(1)
    as.character(res$Date)
  })
  
  # --- Plots: Dashboard ---
  output$trend_plot <- renderPlotly({
    df <- filtered_data()
    req(nrow(df) > 0)
    
    trend_df <- df %>%
      mutate(MonthVal = as.Date(format(Date, "%Y-%m-01"))) %>%
      group_by(MonthVal) %>%
      summarise(Avg_Score = mean(Sentiment_Score, na.rm=TRUE)) %>%
      filter(!is.na(MonthVal))
      
    p <- ggplot(trend_df, aes(x = MonthVal, y = Avg_Score)) +
      geom_line(color = "#8B5CF6", linewidth = 1) +
      geom_smooth(method = "loess", color = "#EC4899", se = FALSE, linewidth = 0.5) +
      labs(x = "Date", y = "Average Sentiment") +
      ggplot_dark_theme()
      
    # Add source to link the graph to the click event
    ggplotly(p, source = "sentiment_trend") %>% 
      event_register("plotly_click") %>%
      style_plotly_dark()
  })
  
  # --- Modal Dialog for Plot Click ---
  observeEvent(event_data("plotly_click", source = "sentiment_trend"), {
    click_info <- event_data("plotly_click", source = "sentiment_trend")
    req(click_info)
    
    # In ggplotly, Date x-axis is usually converted to days since 1970
    clicked_date <- as.Date(click_info$x, origin = "1970-01-01")
    
    day_data <- filtered_data() %>% 
      filter(Date == clicked_date)
    
    showModal(modalDialog(
      title = paste("Insights for:", clicked_date),
      size = "l",
      easyClose = TRUE,
      fade = TRUE,
      
      h5("Anonymized Journal Entries & Posts"),
      hr(),
      DTOutput("modal_text_table"),
      
      footer = modalButton("Close")
    ))
    
    output$modal_text_table <- renderDT({
      datatable(
        day_data %>% select(Submission = text),
        options = list(pageLength = 5, dom = 'tp', scrollX = TRUE),
        rownames = FALSE
      )
    })
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  output$region_plot <- renderPlotly({
    df <- filtered_data()
    req(nrow(df) > 0)
    
    reg_df <- df %>%
      group_by(Region) %>%
      summarise(Score = mean(Sentiment_Score, na.rm=TRUE))
      
    p <- ggplot(reg_df, aes(x = Region, y = Score, fill = Region)) +
      geom_col() + coord_flip() + guides(fill = "none") +
      scale_fill_brewer(palette = "Set2") +
      ggplot_dark_theme()
      
    ggplotly(p) %>% style_plotly_dark()
  })
  
  # --- Plots: Forecasting (Prophet) ---
  prophet_model <- reactive({
    df <- filtered_data()
    req(nrow(df) > 20) # Need enough data
    
    df_prophet <- df %>% group_by(ds = Date) %>% summarise(y = mean(Sentiment_Score, na.rm=T)) %>% filter(!is.na(ds))
    validate(need(nrow(df_prophet) > 20, "Not enough distinct dates for forecasting."))
     
    m <- prophet(df_prophet, yearly.seasonality = TRUE, weekly.seasonality = TRUE, daily.seasonality = FALSE)
    return(m)
  })
  
  output$prophet_plot <- renderPlot({
    req(prophet_model())
    m <- prophet_model()
    future <- make_future_dataframe(m, periods = 365)
    forecast <- predict(m, future)
    plot(m, forecast) + ggtitle("Predicted Sentiment") + ggplot_dark_theme()
  })
  
  output$prophet_components <- renderPlot({
    req(prophet_model())
    m <- prophet_model()
    future <- make_future_dataframe(m, periods = 365)
    forecast <- predict(m, future)
    prophet_plot_components(m, forecast) + ggplot_dark_theme()
  })
  
  # --- Plots: NLP & LDA ---
  cleaned_tokens_reactive <- reactive({
    df <- filtered_data()
    req(nrow(df) > 0)
    df %>%
      unnest_tokens(word, text) %>%
      anti_join(stop_words, by="word") %>%
      anti_join(tibble(word = c("semester", "campus", "feeling", "day", "im", "dont")), by="word")
  })
  
  output$wordcloud_plot <- renderPlot({
    tokens <- cleaned_tokens_reactive()
    req(nrow(tokens) > 0)
    word_counts <- tokens %>% count(word, sort = TRUE)
    par(bg = "transparent")
    wordcloud(words = word_counts$word, freq = word_counts$n, min.freq = 2, max.words = 80, random.order = FALSE, colors = brewer.pal(8, "Purples"))
  })
  
  output$emotion_plot <- renderPlotly({
    tokens <- cleaned_tokens_reactive()
    nrc <- get_sentiments("nrc")
    req(nrow(tokens) > 0)
    
    emo_counts <- tokens %>%
      inner_join(nrc, by = "word") %>%
      filter(sentiment %in% c("anger", "fear", "joy", "sadness", "trust", "anticipation")) %>%
      count(sentiment)
      
    p <- ggplot(emo_counts, aes(x = reorder(sentiment, n), y = n, fill = sentiment)) +
      geom_col() + coord_flip() + labs(x = "Emotion", y = "Count") + guides(fill="none") +
      scale_fill_brewer(palette = "Pastel1") +
      ggplot_dark_theme()
    ggplotly(p) %>% style_plotly_dark()
  })
  
  # Latent Dirichlet Allocation (Topic Modeling)
  output$lda_plot <- renderPlot({
    df <- filtered_data()
    req(nrow(df) > 50) 
    if (nrow(df) > 2000) df <- df[sample(1:nrow(df), 2000), ]
    
    corpus <- Corpus(VectorSource(df$text))
    corpus <- tm_map(corpus, content_transformer(tolower))
    corpus <- tm_map(corpus, removePunctuation)
    corpus <- tm_map(corpus, removeNumbers)
    corpus <- tm_map(corpus, removeWords, c(stopwords("english"), "feeling", "campus", "semester", "im"))
    
    dtm <- DocumentTermMatrix(corpus)
    rowTotals <- apply(dtm , 1, sum) 
    dtm <- dtm[rowTotals> 0, ]
    validate(need(nrow(dtm) > 10, "Not enough valid text left after filtering stopwords for Topic Modeling."))
    
    k <- 4
    lda_model <- LDA(dtm, k = k, control = list(seed = 1234))
    
    topics <- tidy(lda_model, matrix = "beta")
    top_terms <- topics %>%
      group_by(topic) %>%
      slice_max(beta, n = 5) %>%
      ungroup() %>%
      arrange(topic, -beta)
      
    ggplot(top_terms, aes(x = beta, y = reorder_within(term, beta, topic), fill = factor(topic))) +
      geom_col(show.legend = FALSE) +
      facet_wrap(~ topic, scales = "free_y") +
      scale_y_reordered() +
      labs(x = "Beta (Probability)", y = "Term", title = "Top Terms per LDA Topic") +
      scale_fill_brewer(palette = "Set2") +
      ggplot_dark_theme()
  })
  
  # --- Table ---
  output$raw_table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # --- Student Check-In Analysis ---
  student_analysis <- eventReactive(input$analyze_btn, {
    req(input$student_text)
    txt_df <- tibble(text = input$student_text) %>% unnest_tokens(word, text)
    nrc <- get_sentiments("nrc")
    txt_df %>% inner_join(nrc, by = "word") %>%
      filter(sentiment %in% c("anger", "joy", "sadness", "fear", "disgust")) %>%
      count(sentiment)
  })
  
  output$student_emotion_plot <- renderPlotly({
    data <- student_analysis()
    validate(need(nrow(data) > 0, "No emotional keywords detected."))
    p <- ggplot(data, aes(x = reorder(sentiment, n), y = n, fill = sentiment)) + 
      geom_col() + coord_flip() + guides(fill="none") + scale_fill_brewer(palette="Set1") +
      ggplot_dark_theme()
    ggplotly(p) %>% style_plotly_dark()
  })
  
  output$student_risk_assessment <- renderUI({
    data <- student_analysis()
    validate(need(nrow(data) > 0, "Enter text to see analysis."))
    get_score <- function(s) { val <- data %>% filter(sentiment == s) %>% pull(n); if(length(val)==0) 0 else val }
    sad <- get_score("sadness")
    joy <- get_score("joy")
    anger <- get_score("anger")
    
    msg <- paste0("Sadness: ", sad, " | Joy: ", joy, " | Anger: ", anger, "<br><br>")
    
    if (sad > joy && sad > 2) {
      suggestion <- "<div class='alert alert-danger'><b>Attention:</b> High levels of sadness detected. Consider speaking to a counselor.</div>"
    } else if (anger > 3) {
      suggestion <- "<div class='alert alert-warning'><b>Note:</b> Significant anger detected.</div>"
    } else {
      suggestion <- "<div class='alert alert-info'><b>Neutral/Balanced:</b> Coping well.</div>"
    }
    HTML(paste0(msg, suggestion))
  })
  
  output$stressor_report <- renderPrint({
    req(input$student_text)
    txt <- tolower(input$student_text)
    stressors <- character()
    if (grepl("exam|test|fail|grade|study|deadline", txt)) stressors <- c(stressors, "ACADEMIC PRESSURE")
    if (grepl("lonely|friend|relationship|alone", txt)) stressors <- c(stressors, "SOCIAL ISOLATION")
    if (grepl("sleep|tired|sick|exhausted", txt)) stressors <- c(stressors, "PHYSICAL HEALTH")
    if (length(stressors) == 0) cat("No specific stress triggers detected.") else cat("DETECTED STRESSORS:\n", paste("-", stressors, collapse = "\n"))
  })
  
  output$compare_box_ui <- renderUI({
    req(input$student_text)
    text_df <- tibble(text = input$student_text) %>% unnest_tokens(word, text)
    nrc <- get_sentiments("nrc")
    stud_sent <- text_df %>% inner_join(nrc, by = "word") %>% filter(sentiment %in% c("positive", "negative")) %>% count(sentiment) %>% tidyr::pivot_wider(names_from = sentiment, values_from = n, values_fill = 0)
    if(!"positive" %in% names(stud_sent)) stud_sent$positive <- 0
    if(!"negative" %in% names(stud_sent)) stud_sent$negative <- 0
    
    my_score <- stud_sent$positive - stud_sent$negative
    
    v_color <- "primary"
    v_icon <- icon("scale-balanced")
    v_title <- "Average"
    if(my_score < -2) { v_color <- "danger"; v_icon <- icon("arrow-trend-down"); v_title <- "Below Average" }
    if(my_score > 2) { v_color <- "success"; v_icon <- icon("arrow-trend-up"); v_title <- "Above Average" }
    
    return(value_box(title = v_title, value = paste("Score:", my_score), theme = v_color, icon = v_icon))
  })
  
  # --- Report Generation ---
  output$download_report <- downloadHandler(
    filename = function() {
      paste("Mental_Health_Report_", Sys.Date(), ".html", sep = "")
    },
    content = function(file) {
      id <- showNotification("Generating report...", duration = NULL, type = "message")
      on.exit(removeNotification(id), add = TRUE)
      
      tempReport <- file.path(tempdir(), "report.Rmd")
      file.copy("report.Rmd", tempReport, overwrite = TRUE)
      
      params <- list(
        data = filtered_data(),
        date_start = as.character(input$date_range[1]),
        date_end = as.character(input$date_range[2]),
        region = input$region_filter
      )
      
      rmarkdown::render(tempReport, output_file = file,
        params = params,
        envir = new.env(parent = globalenv())
      )
    }
  )
}

# Run the Application
shinyApp(ui = ui, server = server, options = list(port = 8080, launch.browser = TRUE))
