#Chapter 6.3 Regularization
library(tidyverse)
library(dslabs)
data(movielens)

set.seed(2006)
indexes <- split(1:nrow(movielens), movielens$userId)
test_ind <- sapply(indexes, function(ind) sample(ind, ceiling(length(ind)*.2))) |>
  unlist(use.names = TRUE) |> sort()
test_set <- movielens[test_ind,]
train_set <- movielens[-test_ind,]

test_set <- test_set |> 
  semi_join(train_set, by = "movieId")
train_set <- train_set |> 
  semi_join(test_set, by = "movieId")

y <- select(train_set, movieId, userId, rating) |>
  pivot_wider(names_from = movieId, values_from = rating) 
rnames <- y$userId
y <- as.matrix(y[,-1])
rownames(y) <- rnames

movie_map <- train_set |> select(movieId, title) |> distinct(movieId, .keep_all = TRUE)

movie_map

RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}


mu <- mean(y, na.rm = TRUE)
mu

test_set %>%
  left_join(movie_avgs, by = 'movieId')%>%
  mutate(residual = rating - (mu + b_i)) %>%
  arrange(desc(abs(residual))) %>%
  select(title, residual)%>%
  slice(1:10)%>% pull(title)

#look at the top 10 worst and best movies based on b_i hat. 
movie_titles <- movielens %>%
  select(movieId, title)%>%
  distinct()

movie_avgs %>% left_join(movie_titles, by = "movieId")%>%
  arrange(desc(b_i))%>%
  select(title, b_i)%>%
  slice(1:10)%>%
  pull(title)

movie_avgs %>% left_join(movie_titles, by = "movieId")%>%
  arrange(b_i)%>%
  select(title, b_i)%>%
  slice(1:10)%>%
  pull(title)


b_i <- colMeans(y - mu, na.rm = TRUE)
fit_movies <- data.frame(movieId = as.integer(colnames(y)), 
                         mu = mu, b_i = b_i)
left_join(test_set, fit_movies, by = "movieId") |> 
  mutate(pred = mu + b_i) |> 
  summarize(rmse = RMSE(rating, pred))

b_u <- rowMeans(sweep(y - mu, 2, b_i), na.rm = TRUE)
fit_users <- data.frame(userId = as.integer(rownames(y)), b_u = b_u)

left_join(test_set, fit_movies, by = "movieId") |> 
  left_join(fit_users, by = "userId") |> 
  mutate(pred = mu + b_i + b_u) |> 
  summarize(rmse = RMSE(rating, pred))

#These are all obscure movies. It's important to look at 
#how often these movies are rated 
train_set %>% count(movieId)%>%
  left_join(movie_avgs)%>%
  left_join(movie_titles, by="movieId")%>%
  arrange(desc(b_i))%>%
  slice(1:10)%>%
  pull(title,n)

train_set %>% count(movieId)%>%
  left_join(movie_avgs)%>%
  left_join(movie_titles, by = "movieId")%>%
  arrange(b_i)%>%
  slice(1:10)%>%
  pull(title, n)
  
#Regularization permits us to penalize large estimates 
#that are formed using small sample sizes. 
#It has commonalities with the Bayesian approach that shrunk predictions.


n <- colSums(!is.na(y))
fit_movies$n <- n
best <- fit_movies %>%
  left_join(movie_map, by = "movieId")%>%
  mutate(average_rating = mu + b_i)%>%
  filter(average_rating == 5 & n>1)

test_set %>%
  group_by(movieId)%>%
  summarize(test_set_average_rating = mean(rating))%>%
  right_join(best, by="movieId")%>%
  select(title, average_rating, n, test_set_average_rating)



#regularization
lambdas <- seq(0, 10, 0.1)
sums <- colSums(y - mu_hat, na.rm=TRUE)
rmses <- sapply(lambdas, function(lambda){
  b_i <- sums/(n+lambda)
  fit_movies$b_i <- b_i
  left_join(test_set, fit_movies, by="movieId")%>%
    mutate(pred = mu_hat +b_i) %>%
    summarize(rmse = RMSE(rating, pred))%>%
    pull(rmse)
})
#select the value that minimizes the RMSE:
qplot(lambdas, rmses, geom = "line")
lambda <- lambdas[which.min(rmses)]
lambda #3.3


#Once we select a  λ we can compute the regularized estimates and add to our table of estimates:
fit_movies$b_i_reg <- colSums(y-mu, na.rm=TRUE)/(n+lambda)
str(fit_movies)
fit_movies %>%
  ggplot(aes(b_i, b_i_reg))+
  geom_point()+
  geom_abline()

fit_movies$average_rating <- mu+fit_movies$b_i_reg

#look at the best 10 movies based on the penalized estimates:
train_set %>% count(movieId)%>%
  left_join(fit_movies)%>%
  left_join(movie_titles, by = "movieId")%>%
  arrange(desc(b_i_reg))%>%
  slice(1:10)

test_set %>%
  group_by(movieId)%>%
  summarize(test_set_average_rating = mean(rating))%>%
  right_join(fit_movies, by="movieId")%>%
  left_join(movie_titles, by = "movieId")%>%
  select(title, average_rating, n, test_set_average_rating)%>%
  arrange(desc(average_rating))%>%
  slice(1:10)


fit_users$b_u <- rowMeans(sweep(y - mu, 2, b_i), na.rm = TRUE)
left_join(test_set, fit_movies, by = "movieId") |> 
  left_join(fit_users, by = "userId") |> 
  mutate(pred = mu + b_i_reg + b_u) |> 
  summarize(rmse = RMSE(rating, pred))







