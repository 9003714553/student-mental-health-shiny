---
title: Student Mental Health Insights
emoji: 🧠
colorFrom: blue
colorTo: indigo
sdk: docker
pinned: false
---

# Student Mental Health Analysis Dashboard

This project contains an interactive **R Shiny Web Application** that simulates and analyzes student mental health trends over a decade (2014-2025).

## Features

-   **Interactive Dashboard:** View real-time metrics on student sentiment.
-   **Dynamic Filtering:** Filter analysis by **Date Range** (e.g., Pre-COVID vs. Post-COVID) and **Region**.
-   **Time-Series Forecasting:** Uses Facebook's **Prophet** model to predict future sentiment trends (365 days ahead).
-   **NLP Analysis:** Visualizes text data using **Word Clouds** and **NRC Emotion Analysis**.
-   **Raw Data Explorer:** Searchable and sortable data table of the simulated student posts.

## Files

-   `app.R`: The main Shiny application file containing UI and Server logic.
-   `# --- 1.r`: The original static analysis script.

## How to Run

1.  Open `app.R` in RStudio.
2.  Install the required libraries if you haven't already:
    ```r
    install.packages(c("shiny", "shinydashboard", "dplyr", "ggplot2", "tidytext", "prophet", "wordcloud", "RColorBrewer", "plotly", "DT"))
    ```
3.  Click the **"Run App"** button (or run `shiny::runApp('app.R')` in the console).

## Methodology

-   **Simulation:** Generates 5,000 synthetic posts with base sentiment scores, tweaked by regional factors and temporal events (e.g., COVID-19 shock).
-   **Forecasting:** Decomposes trends into yearly and weekly seasonality to predict future well-being.
