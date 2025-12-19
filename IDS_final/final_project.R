# Load necessary libraries
library(tm)
library(topicmodels)
library(slam)
library(Matrix)
library(tidytext)
library(tidyverse)
library(reshape2)

# Load data
news_data <- read.csv("C:/Users/amits/Downloads/processed_news_data 5.csv", stringsAsFactors = FALSE)

# Create corpus from filtered_tokens
corpus <- VCorpus(VectorSource(news_data$filtered_tokens))

# Create Document-Term Matrix
dtm <- DocumentTermMatrix(corpus)

# Remove sparse terms (keep terms in at least 1% of documents)
dtm <- removeSparseTerms(dtm, 0.99)

# Remove empty documents
row_totals <- slam::row_sums(dtm)
dtm_nonzero <- dtm[row_totals > 0, ]
dtm_mat <- as.matrix(dtm_nonzero)

# UMass Coherence Function
calculate_umass <- function(topic_word_probs, dtm_mat, top_n = 10) {
  epsilon <- 1e-12
  num_topics <- nrow(topic_word_probs)
  coherence_scores <- numeric(num_topics)
  
  for (k in 1:num_topics) {
    top_terms <- order(topic_word_probs[k, ], decreasing = TRUE)[1:top_n]
    score <- 0
    for (i in 2:top_n) {
      for (j in 1:(i - 1)) {
        docs_wi <- which(dtm_mat[, top_terms[i]] > 0)
        docs_wj <- which(dtm_mat[, top_terms[j]] > 0)
        D_wi_wj <- length(intersect(docs_wi, docs_wj))
        D_wj <- length(docs_wj)
        score <- score + log((D_wi_wj + 1) / (D_wj + epsilon))
      }
    }
    coherence_scores[k] <- score
  }
  return(mean(coherence_scores))
}

# --- Final LDA model with best parameters ---
best_k <- 10
best_alpha <- 0.02
best_eta <- 0.1

cat("Training final LDA model with best hyperparameters...\n")

best_lda <- LDA(dtm_nonzero, k = best_k, method = "Gibbs",
                control = list(seed = 1234,
                               alpha = best_alpha,
                               delta = best_eta,
                               iter = 3000,
                               burnin = 1000,
                               thin = 100))

topic_word_probs <- topicmodels::posterior(best_lda)$terms
best_coherence <- calculate_umass(topic_word_probs, dtm_mat, top_n = 10)
cat("Final model UMass coherence:", best_coherence, "\n")


# Perplexity
log_likelihood <- logLik(best_lda)
total_words <- sum(slam::row_sums(dtm_nonzero))
perplexity_value <- exp(-log_likelihood / total_words)
cat("Perplexity:", perplexity_value, "\n")


top_terms <- terms(best_lda, 15)
print(top_terms)

gamma_matrix <- topicmodels::posterior(best_lda)$topics

hist(apply(gamma_matrix, 1, max),
     breaks = 20, col = "steelblue",
     main = "Max Topic Probability per Document (Gamma)",
     xlab = "Probability")

gamma_df <- as.data.frame(gamma_matrix)
colnames(gamma_df) <- paste0("Topic_", 1:ncol(gamma_df))
gamma_df$Document_ID <- rownames(gamma_df)
head(gamma_df, 5)
