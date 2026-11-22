source("Hotels.R")

set.seed(1717)


# Actual Data (Reviews) ----

avg_cors = c()

pairs = combn(unique(hotels$country), 2)
iters = 100

for(k in 1:15){
  
pair = pairs[, k]
cors = c()

country_1 = pair[1]
country_2 = pair[2]

scores_1 = hotels$Reviewer_Score[hotels$country == country_1]
scores_2 = hotels$Reviewer_Score[hotels$country == country_2]

for(i in 1:iters){
  
# random indices

idxs_1 = sample(sum(hotels$country == country_1), 1000)
idxs_2 = sample(sum(hotels$country == country_2), 1000)

# extracting data

scores_samp_1 = scores_1[idxs_1]
scores_samp_2 = scores_2[idxs_2]

cors = c(cors, cor(scores_samp_1, scores_samp_2))
}

avg_cors = c(avg_cors, mean(cors))

}


# Actual Data (Positive) ----
set.seed(1717)
avg_cors_pos = c()

pairs = combn(unique(hotels$country), 2)
iters = 100

for(k in 1:15){
  
  pair = pairs[, k]
  cors = c()
  
  country_1 = pair[1]
  country_2 = pair[2]
  
  scores_1 = hotels$Review_Total_Positive_Word_Counts[hotels$country == country_1]
  scores_2 = hotels$Review_Total_Positive_Word_Counts[hotels$country == country_2]
  
  for(i in 1:iters){
    
    # random indices
    
    idxs_1 = sample(sum(hotels$country == country_1), 1000)
    idxs_2 = sample(sum(hotels$country == country_2), 1000)
    
    # extracting data
    
    scores_samp_1 = scores_1[idxs_1]
    scores_samp_2 = scores_2[idxs_2]
    
    cors = c(cors, cor(scores_samp_1, scores_samp_2))
  }
  
  avg_cors_pos = c(avg_cors_pos, mean(cors))
  
}


# Actual Data (t.test) ----
set.seed(1717)
avg_cors_neg = c()

pairs = combn(unique(hotels$country), 2)
iters = 100

for(k in 1:15){
  
  pair = pairs[, k]
  cors = c()
  
  country_1 = pair[1]
  country_2 = pair[2]
  
  scores_1 = hotels$Review_Total_Negative_Word_Counts[hotels$country == country_1]
  scores_2 = hotels$Review_Total_Negative_Word_Counts[hotels$country == country_2]
  
  for(i in 1:iters){
    
    # random indices
    
    idxs_1 = sample(sum(hotels$country == country_1), 1000)
    idxs_2 = sample(sum(hotels$country == country_2), 1000)
    
    # extracting data
    
    scores_samp_1 = scores_1[idxs_1]
    scores_samp_2 = scores_2[idxs_2]
    
    cors = c(cors, cor(scores_samp_1, scores_samp_2))
  }
  
  avg_cors_neg = c(avg_cors_neg, mean(cors))
  
}


pvals = c()

pairs = combn(unique(hotels$country), 2)
iters = 100

for(k in 1:15){
  
  pair = pairs[, k]
  
  country_1 = pair[1]
  country_2 = pair[2]
  
  scores_1 = hotels$Reviewer_Score[hotels$country == country_1]
  scores_2 = hotels$Reviewer_Score[hotels$country == country_2]
  
  
  
  pvals = c(pvals, t.test(scores_1, scores_2)$p.value)
  
}