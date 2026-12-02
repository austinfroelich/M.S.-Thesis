# setwd("~/Downloads/M.S. Thesis")
setwd("~/Downloads")
source("Hotels.R")
library(dplyr)
library(tidytext)
library(tidyr)
library(glmnet)
library(Matrix)
N = 12147

# create dataset for analysis

italy_pos_reviews = data.frame(id = 1:37207,
                               text = italy_hotels$Positive_Review)

# form tfidf matrix

italy_tfidf = italy_pos_reviews %>%
  unnest_tokens(word, text) %>% # flattens into tokens
  anti_join(stop_words, by = "word") %>% # filters stop words
  count(id, word) %>%
  bind_tf_idf(word, id, n) %>%
  cast_sparse(id, word, tf_idf)

# identify missing IDs and top words

missing_ids = setdiff(
  as.character(italy_pos_reviews$id),
  rownames(italy_tfidf)
)

length(missing_ids)

# setting up regression

X = italy_tfidf
word_freq = colSums(X > 0)
top_words = names(sort(word_freq, decreasing = TRUE))[1:N]
X = X[, top_words, drop = FALSE]

y = italy_hotels$Reviewer_Score[
  as.integer(rownames(X))
]

model_ols = glmnet(
  x = X,
  y = y,
  alpha = 0,
  lambda = 0,
  family = "gaussian"
)

model_ridge = cv.glmnet(
  x = X,
  y = y,
  alpha = 0,
  family = "gaussian"
)

model_lasso = cv.glmnet(
  x = X,
  y = y,
  alpha = 1
)

model_elastic = cv.glmnet(
  x = X,
  y = y,
  alpha = 0.5,
  family = "gaussian"
)


# test TFIDF matrix

# create dataset for analysis

france_pos_reviews = data.frame(id = 1:59546,
                               text = france_hotels$Positive_Review)

# form tfidf matrix

france_tfidf = france_pos_reviews %>%
  unnest_tokens(word, text) %>% # flattens into tokens
  anti_join(stop_words, by = "word") %>% # filters stop words
  count(id, word) %>%
  bind_tf_idf(word, id, n) %>%
  cast_sparse(id, word, tf_idf)

# identify missing IDs and top words

missing_ids = setdiff(
  as.character(france_pos_reviews$id),
  rownames(france_tfidf)
)

top_words = colnames(X)
X_test = france_tfidf
missing_words = setdiff(top_words, colnames(X_test))

X_test = cbind(X_test,
               0, Matrix(
                 0, nrow = nrow(X_test),
                 ncol = length(missing_words),
                 sparse = TRUE,
                 dimnames = list(rownames(X_test), missing_words)
               ))


X_test = X_test[, top_words, drop = FALSE]
y_test = france_hotels$Reviewer_Score[
  as.integer(rownames(X_test))
]

# predictions

ols_preds = as.numeric(
  predict(model_ols, newx = X_test, s = 0)
)

ridge_preds = as.numeric(
  predict(model_ridge, newx = X_test, s = "lambda.min")
)

lasso_preds = as.numeric(
  predict(model_lasso, newx = X_test, s = "lambda.min")
)

elastic_preds = as.numeric(
  predict(model_elastic, newx = X_test, s = "lambda.min")
)

sqrt(mean((y_test - ols_preds)^2))
sqrt(mean((y_test - ridge_preds)^2))
sqrt(mean((y_test - lasso_preds)^2))
sqrt(mean((y_test - elastic_preds)^2))



