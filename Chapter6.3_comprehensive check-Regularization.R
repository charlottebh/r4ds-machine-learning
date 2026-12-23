#Chapter 6.3 comprehension check
options(digits=7)

#simulate the number of students in each school:
set.seed(1986)
n <- round(2^rnorm(1000, 8, 1))

#assign the true quality of each school that is completely independent from size
set.seed(1)
mu <- round(80 + 2*rt(1000, 5)) #rt(size, degree of freedom) is t-distribution.
range(mu)
schools <- data.frame(
  id = paste("PS", 1:1000),
  size = n,
  quality = mu,
  rank = rank(-mu)
)
schools %>% top_n(10, quality)%>%
  arrange(rank)

#Now let's have the students in the school take a test. 
#There is random variability in test taking, so we will 
#simulate the test scores as normally distributed 
#with the average determined by the school quality 
#with a standard deviation of 30 percentage points. 
#This code will simulate the test scores:

scores <- sapply(1:nrow(schools), function(i){
  scores <- rnorm(schools$size[i], schools$quality[i], 30)
  scores # generate a score for every student in each school
})

schools <- schools %>%
  mutate(score = sapply(scores, mean)) #mean score for each school
schools
#Q2
dat <- schools %>%
  arrange(desc(score)) %>%
  top_n(10, score)%>%
  select(id, size, score) %>%
  summarize(median_top_10 = median(size))

schools %>%
  summarize(median_size = median(size))
#recommended code for Q2:
median(schools$size)
schools %>% top_n(10, score) %>% .$size %>% median()

#Q3
schools %>% top_n(-10, score)%>% .$size %>% median()

#Q4 
top_qual <- schools %>% top_n(10, quality) %>% .$quality
top_qual
schools %>% 
  mutate(se = sd(score)/sqrt(size)) %>%
  ggplot(aes(size,score, size = quality %in% top_qual, col = quality %in% top_qual, 
             ymin = score - 2*se, ymax = score + 2*se))+
  geom_point()+
  scale_size_manual(values = c(1, 3), guide = "none")+
  geom_errorbar()

#corrected code:
schools %>% ggplot(aes(size, score)) +
  geom_point(alpha = 0.5) +
  geom_point(data = filter(schools, rank<=10), col = 2)


#Q5 - use regularization to pick the best schools
#regularization shrinks deviations from the average towards 0.
#first, define the overall average for all schools:
#the following is incorrect:
overall <- mean(sapply(scores, mean))
alpha <- 25
schools %>% 
  mutate(abv_avg = (score - overall)/(size+alpha),
         score_reg = score + abv_avg)%>%
  top_n(10, score_reg)%>%
  arrange(desc(score_reg))

#recommended code:
alpha <- 25
score_reg <- sapply(scores, function(x)  overall + sum(x-overall)/(length(x)+alpha))
schools %>% mutate(score_reg = score_reg) %>%
  top_n(10, score_reg) %>% arrange(desc(score_reg))


#Q6 find alpha that minimizes the RMSE
RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}

alphas <- seq(10, 250, 1)

str(score_reg)
rmse <- sapply(alphas, function(alpha){
  score_reg <- sapply(scores, function(x)  overall + sum(x-overall)/(length(x)+alpha))
  RMSE(schools$quality, score_reg)
})

graphics.off()
plot(alphas, rmse)
alphas[which.min(rmse)]
  
#Q7
alpha <- 135
schools %>% 
  mutate(score_reg_f = 
           sapply(scores, function(x)  overall + sum(x-overall)/(length(x)+alpha))
  ) %>%
  top_n(10, score_reg_f)%>%
  arrange(desc(score_reg_f))

#alternative code:
alpha <- alphas[which.min(rmse)]  
score_reg <- sapply(scores, function(x)
  overall+sum(x-overall)/(length(x)+alpha))
schools %>% mutate(score_reg = score_reg) %>%
  top_n(10, score_reg) %>% arrange(desc(score_reg))

#Q8.
#A common mistake made when using regularization 
#is shrinking values towards 0 that are not centered 
#around 0. For example, if we don't subtract the overall 
#average before shrinking, we actually obtain a very similar 
#result. Confirm this by re-running the code from the 
#exercise in Q6 but without removing the overall mean.

alphas <- seq(10, 250, 1)

rmse <- sapply(alphas, function(alpha){
  score_reg <- sapply(scores, function(x)  sum(x)/(length(x)+alpha))
  RMSE(schools$quality, score_reg)
})

graphics.off()
plot(alphas, rmse)
alphas[which.min(rmse)]









