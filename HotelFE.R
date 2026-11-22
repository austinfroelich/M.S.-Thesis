library(dplyr)
library(tidytext)
library(tidyr)
library(glmnet)


reviews = data.frame(
  id = 1:3,
  text = c("The hotel had a beautiful pool",
            "The hotel had a dirty pool",
            "The hotel had a beautiful room"))


tfidf_mat = reviews %>%
  unnest_tokens(word, text) %>% # flattens into tokens
  anti_join(stop_words, by = "word") %>% # filters stop words
  count(id, word) %>%
  bind_tf_idf(word, id, n) %>%
  cast_sparse(id, word, tf_idf)

View(tfidf_mat)















predictors = c("Total_Number_of_Reviews", "Average_Score", 
               "Review_Total_Negative_Word_Counts", 
               "Review_Total_Positive_Word_Counts")

formula = reformulate(predictors, response = "Reviewer_Score")
X_austria = model.matrix(formula, data = austria_hotels)
X_france = model.matrix(formula, data = france_hotels)

aus_lm = lm(formula, data = austria_hotels)
aus_reg_lm = glmnet(X_austria, austria_hotels$Reviewer_Score,
                    alpha = 0, lambda = 1)

france_lm_preds = predict(aus_lm, newdata = france_hotels)
france_reglm_preds = predict(aus_reg_lm, newx = X_france)

print(sqrt(sum((france_lm_preds-france_hotels$Reviewer_Score)^2)))
print(sqrt(sum((france_reglm_preds-france_hotels$Reviewer_Score)^2)))
