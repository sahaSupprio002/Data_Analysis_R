# Load necessary libraries
library(readr)

# Read your CSV file
data <- read_csv("C:/Users/amits/Downloads/processed_news_data.csv")

# View the first few rows
head(data)

library(tm)
library(SnowballC)

corpus <- Corpus(VectorSource(data$lemmatized_tokens))

dtm <- DocumentTermMatrix(corpus)
# Remove sparse terms
dtm <- removeSparseTerms(dtm, 0.99)
