#Chapter 6.2 - recommendation systems

library(dslabs)
library(tidyverse)
data("movieslens")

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










