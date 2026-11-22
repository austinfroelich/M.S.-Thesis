source("Hotels.R")
library(glmnet)

idxs = sample(512470, 1000)


X = model.matrix(Reviewer_Score ~ Average_Score + 
             Reviewer_Nationality + 
             Review_Total_Negative_Word_Counts +
             Review_Total_Positive_Word_Counts +
             Total_Number_of_Reviews_Reviewer_Has_Given, data = hotels[idxs,])

y = hotels[idxs,]$Reviewer_Score

model = glmnet(X, y, alpha = 1)
