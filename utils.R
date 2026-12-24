library(dplyr)
library(stringr)

# Function to scrub PII from text data
anonymize_text <- function(text_column) {
  
  # 1. Redact Emails
  # Matches standard email formats (e.g., student@university.edu)
  email_regex <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}"
  text_column <- str_replace_all(text_column, email_regex, "[REDACTED_EMAIL]")
  
  # 2. Redact Phone Numbers
  # Matches generic 10-digit numbers and Indian +91 formats
  phone_regex <- "(?:\\+91[-.\\s]?)?[6-9]\\d{9}|\\b\\d{10}\\b"
  text_column <- str_replace_all(text_column, phone_regex, "[REDACTED_PHONE]")
  
  # 3. Redact Student IDs
  # Example: Matches "STU" followed by 5 to 6 digits (e.g., STU12345)
  # Modify this regex to match your specific university ID format
  id_regex <- "\\bSTU\\d{5,6}\\b"
  text_column <- str_replace_all(text_column, id_regex, "[REDACTED_ID]")
  
  return(text_column)
}
