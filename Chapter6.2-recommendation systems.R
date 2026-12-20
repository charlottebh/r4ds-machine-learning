#Chapter 6.2 - recommendation systems

library(dslabs)
library(tidyverse)
library(dplyr)
data("movielens")

movielens %>% as_tibble()
movielens %>%
  summarize(n_users = n_distinct(userId),
            n_movies = n_distinct(movieId))

#We create train set and test set that is required 
#to assess the accuracy of the models we implement. 
#Here we use semi_join() function to ensure that 
#we don’t include users and movies in the test set 
#that do not appear in the training set. 
#The code used for the purpose is as follows:

library(caret)
set.seed(755)
test_index <- createDataPartition(y = movielens$rating, times = 1,
                                  p = 0.2, list = FALSE)
train_set <- movielens[-test_index,]
test_set <- movielens[test_index,]

test_set <- test_set %>% 
  semi_join(train_set, by = "movieId") %>%
  semi_join(train_set, by = "userId")

#Building the Recommendation System
RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}

mu_hat <- mean(train_set$rating)
mu_hat

naive_rmse <- RMSE(test_set$rating, mu_hat)
naive_rmse #1.05

#any number other than that mu_hat would result into a higher RMSE
predictions <- rep(2.5, nrow(test_set))
RMSE(test_set$rating, predictions) #1.49

#use least squares to estimate the bi in the following way:
fit <- lm(rating ~ as.factor(userId), data=movielens)
#but the above code is not recommended
#use the following instead:
mu_hat <- mean(train_set$rating)
movie_avgs <- train_set %>%
  group_by(movieId)%>%
  summarize(b_i = mean(rating - mu_hat))

predicted_ratings <- mu_hat + test_set %>% 
    left_join(movie_avgs, by = 'movieId')%>%
    pull(b_i)
model_1_rmse <- RMSE(predicted_ratings, test_set$rating)
model_1_rmse #0.989

#We use the following code to compute the average rating
#for user u for those that have rated 100 or more movies
#and to plot the same.
train_set %>% 
  group_by(userId) %>% 
  summarize(b_u = mean(rating), n=n()) %>% 
  filter(n >=100) %>%
  ggplot(aes(b_u)) + 
  geom_histogram(bins = 30, color = "black")

#don't recommend running the following code:
lm(rating ~ as.factor(movieId) + as.factor(userId))

#Instead, we compute an approximationg by computing 
# mu_hat and b_i hat and estimating b_u hat as the 
# average of Y_u_i hat - mu_hat - b_i hat
user_avgs <- train_set %>%
  left_join(movie_avgs, by='movieId')%>%
  group_by(userId)%>%
  summarize(b_u = mean(rating - mu_hat - b_i))

#construct predictors and see how much the RMSE improves
predicted_ratings <- test_set %>%
  left_join(movie_avgs, by = 'movieId') %>%
  left_join(user_avgs, by = 'userId') %>%
  mutate(pred = mu_hat + b_i + b_u) %>%
  pull(pred)
model_2_rmse <- RMSE(predicted_ratings, test_set$rating)
model_2_rmse #0.905









