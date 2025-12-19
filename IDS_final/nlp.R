

# Install required packages if not already installed
# install.packages(c("tidyverse", "textstem", "tm", "tokenizers", "SnowballC"))

# Load libraries
library(tidyverse)
library(textstem)
library(tm)
library(tokenizers)
library(SnowballC)

# Load your CSV file
data <- read.csv("C:/Users/amits/Desktop/goal_news_all_pages.csv", stringsAsFactors = FALSE)  # Replace with actual filename

# Total rows
total <- nrow(data)

# Prepare empty columns for results
data$Cleaned <- NA
data$Tokens <- vector("list", total)
data$Lemmas <- vector("list", total)
data$Stems <- vector("list", total)

# === Define Cleaning Function ===

clean_text <- function(text) {
  text <- tolower(text)                         # Convert to lowercase
  text <- gsub("[^a-z\\s]", " ", text)          # Remove punctuation/numbers, keep space
  text <- stripWhitespace(text)                 # Remove extra whitespaces
  return(text)
}

# === Main Processing Loop ===

for (i in 1:total) {
  title <- data$Title[i]
  
  cleaned <- clean_text(title)
  tokens <- unlist(tokenize_words(cleaned))
  tokens <- setdiff(tokens, stopwords("en"))           # Remove stop words
  lemmas <- lemmatize_words(tokens)
  stems <- wordStem(tokens, language = "en")
  
  # Save results
  data$Cleaned[i] <- cleaned
  data$Tokens[[i]] <- tokens
  data$Lemmas[[i]] <- lemmas
  data$Stems[[i]] <- stems
  
  # Show progress
  cat(sprintf("%d is processed in %d\n", i, total))
}

# === Prepare Output Data ===

output <- data.frame(
  Title = data$Title,
  Date = data$Date,
  Cleaned = data$Cleaned,
  Tokens = sapply(data$Tokens, function(x) paste(x, collapse = " ")),
  Lemmas = sapply(data$Lemmas, function(x) paste(x, collapse = " ")),
  Stems = sapply(data$Stems, function(x) paste(x, collapse = " "))
)

# Save to CSV
write.csv(output, file = "C:/Users/YourUsername/Documents/processed_output.csv", row.names = FALSE)
cat("✅ Processed data saved to 'processed_output.csv'\n")
