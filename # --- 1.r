# --- 1. Load Required Libraries ---
library(dplyr)        # Data manipulation
library(ggplot2)      # Visualization
library(tidytext)     # For Natural Language Processing (NLP)
library(prophet)      # For time-series forecasting
library(wordcloud)    # For visualizing text data
library(RColorBrewer) # For wordcloud colors

# --- 2. Simulation Setup ---
set.seed(123) # For reproducible results
n <- 5000

# Create a "lexicon" of sample posts and base sentiment scores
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

# --- 3. Simulate 5,000 Data Points ---
simulated_data <- data.frame(
  Post_ID = 1:n,
  Date = sample(seq(as.Date('2014-01-01'), as.Date('2025-10-31'), by = "day"), n, replace = TRUE),
  Region = sample(c("North India", "South India", "East India", "West India"), n, replace = TRUE)
) %>%
  # Randomly pick from our base posts
  bind_cols(base_posts[sample(nrow(base_posts), n, replace = TRUE), ]) %>%
  # Add a long-term trend and a "COVID" shock
  mutate(
    # 1. A slight, steady downward trend over the 11 years
    trend_effect = (as.numeric(Date) - as.numeric(as.Date('2014-01-01'))) / 365 * -0.02,
    # 2. A sharp dip for the main COVID-19 period (2020-2021)
    covid_effect = ifelse(Date > '2020-03-01' & Date < '2021-09-01', -0.25, 0),
    # 3. Final score = base + trends + random noise
    Sentiment_Score = base_score + trend_effect + covid_effect + rnorm(n, 0, 0.1),
    # Clamp score between -1 and 1
    Sentiment_Score = pmax(-1, pmin(1, Sentiment_Score))
  )

print("--- Simulated Data Summary (First 6 Rows) ---")
print(head(simulated_data))
cat("\n")

# --- 4. Prophet Time-Series Model ---
print("--- Running Prophet Time-Series Model... ---")
# Prophet requires columns 'ds' (date) and 'y' (value)
prophet_data <- simulated_data %>%
  group_by(ds = as.Date(Date)) %>%
  summarise(y = mean(Sentiment_Score))

# Fit the model. We'll look for yearly and weekly patterns.
m <- prophet(prophet_data,
             yearly.seasonality = TRUE,
             weekly.seasonality = TRUE,
             daily.seasonality = FALSE)

# Create a future dataframe to forecast 1 year out
future <- make_future_dataframe(m, periods = 365)
forecast <- predict(m, future)

# Plot 1: The main forecast
print("--- Generating Prophet Forecast Plot ---")
# This plot might open in a separate "Plots" window in RStudio
plot(m, forecast) +
  labs(title = "Prophet Forecast: Avg. Student Sentiment (2014-2026)",
       x = "Year", y = "Sentiment Score")

# Plot 2: The component breakdown (VERY insightful)
# This shows the long-term trend vs. seasonal patterns
print("--- Generating Prophet Trend Components Plot ---")
prophet_plot_components(m, forecast)

# --- 5. NLP Text Analysis ---
# 1. Tokenize (split posts into words)
tokens <- simulated_data %>%
  unnest_tokens(word, text)

# 2. Remove "stop words" (common words like 'a', 'the', 'is')
data(stop_words)
cleaned_tokens <- tokens %>%
  anti_join(stop_words)

# 3. Add custom stop words (words we don't care about)
custom_stop_words <- tibble(word = c("semester", "campus", "feeling", "day"))
cleaned_tokens <- cleaned_tokens %>%
  anti_join(custom_stop_words)

# Analysis 4a: Word Cloud
print("--- Generating NLP Word Cloud ---")
word_counts <- cleaned_tokens %>%
  count(word, sort = TRUE)

wordcloud(words = word_counts$word, freq = word_counts$n,
          min.freq = 2, max.words = 100,
          random.order = FALSE,
          colors = brewer.pal(8, "Dark2"))

# Analysis 4b: Emotion Analysis (using NRC lexicon)
print("--- Generating Emotion Analysis Plot ---")
# Note: get_sentiments() comes from the 'tidytext' package
nrc_emotions <- get_sentiments("nrc")

emotion_analysis <- cleaned_tokens %>%
  inner_join(nrc_emotions, by = "word") %>%
  # Filter for key mental health emotions
  filter(sentiment %in% c("anger", "fear", "joy", "sadness", "trust", "anticipation")) %>%
  count(sentiment, sort = TRUE)

emotion_plot <- ggplot(emotion_analysis, aes(x = reorder(sentiment, n), y = n, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  labs(title = "Key Emotions Detected in Posts",
       x = "Emotion", y = "Word Count") +
  theme_minimal()
print(emotion_plot)

# ---- Step 6: Regional Breakdown Analysis (India) ----
print("--- Generating Regional Sentiment Plot ---")
regional_summary <- simulated_data %>%
  group_by(Region) %>%
  summarise(
    Avg_Sentiment = mean(Sentiment_Score),
    Post_Count = n()
  )

print(regional_summary)

regional_plot <- ggplot(regional_summary, aes(x = reorder(Region, Avg_Sentiment),
                                            y = Avg_Sentiment,
                                            fill = Region)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(Avg_Sentiment, 2)), vjust = 1.5, color = "white") +
  labs(title = "Average Sentiment Score by Region (Simulated)",
       x = "Region in India",
       y = "Average Sentiment Score") +
  theme_minimal()
print(regional_plot)

# NOTE: The incorrect runApp() lines have been removed.
# This script runs from top to bottom and produces plots and console output.