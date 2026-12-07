#Part 1
library(dslabs)
library(dplyr)
library(lubridate)
library(tidyverse)
data("reported_heights")

dat <- mutate(reported_heights, date_time = ymd_hms(time_stamp))%>%
                filter(date_time >= make_date(2016,01,25)
                       & date_time < make_date(2016,02,1)) %>%
                mutate(type = ifelse(day(date_time) == 25 & hour(date_time)==8 & 
                                       between(minute(date_time), 15, 30), 
                                     "inclass", "online")) %>%
                select(sex, type)
y <- factor(dat$sex, c("Female", "Male"))
x <- dat$type
dat %>% filter(type == "inclass") %>% 
  summarize(mean(sex == "Female"))
dat %>% filter(type == "online") %>% 
  summarize(mean(sex == "Female"))

library(caret)
str(dat$sex)
dat$sex <- factor(dat$sex)
levels(dat$sex)
y_hat <- ifelse(dat$type == "inclass", "Female", "Male")%>%
    factor(levels = levels(dat$sex))
y_hat
accuracy <- mean(y_hat == dat$sex)
accuracy

confusionMatrix(data = y_hat, reference = dat$sex)

#Part 2. iris dataset
library(caret)
data(iris)
iris <- iris[-which(iris$Species == 'setosa'), ]
y <- iris$Species
class(y)
head(y)

head(iris)
set.seed(76)
test_index <- createDataPartition(y, times = 1, p = 0.5, list=FALSE)
test <- iris[test_index,]
train <- iris[-test_index,]

str(train$Species)
#train$Species =factor(levels=c("versicolor" ,"virginica"))
head(train)
cutoffs = seq(min(train$Sepal.Length), max(train$Sepal.Length), 0.1)
cutoffs
iris_cutoff <- map_df(cutoffs, function(x){
  y_hat <- ifelse(train$Sepal.Length > x, "virginica","versicolor")%>%
    factor(levels=levels(train$Species))
  list(
  method = "Sepal_length",
  mean(y_hat == train$Species)
  )
})

features <- c("Sepal.Length","Sepal.Width","Petal.Length","Petal.Width")
for (m in features ) {
      cutoffs = seq(min(train[[m]]), max(train[[m]]), 0.1)
      cutoffs
      iris_cutoff <- map_df(cutoffs, function(x){
        y_hat <- ifelse(train[[m]] > x, "virginica","versicolor")%>%
          factor(levels=levels(train$Species))
      df <- data.frame(method = m,
             cutoff = x,
             accuracy = mean(y_hat == train$Species)
             ) 
      })
      result <- iris_cutoff %>% group_by(method) %>% filter(accuracy == max(accuracy))
      print(result)
}

#best cutoff = 1.5 or 1.6, Petal.Width, accuracy = 0.96
# 2nd best = 4.6, Petal.Length, accuracy = 0.92

y_hat <- ifelse(test$Petal.Width > 1.5, "virginica","versicolor")%>%
  factor(levels = levels(train$Species))

accuracy <- mean(y_hat == test$Species)
accuracy



#Q11
plot(iris, pch=21, bg=iris$Species)
plot(iris[1:4], pch=21, bg=iris$Species)

y_hat <- ifelse(test$Petal.Width > 1.5 & test$Petal.Length >4.6, "virginica","versicolor")%>%
  factor(levels = levels(train$Species))

overall_accuracy <- mean(y_hat == test$Species)
overall_accuracy



#####################################
#Chapter2.2 comprehensive check

p(disease|test +) = p(test+|disease)*p(disease)/(sens*prevl + (1-spe)*(1-prevl))
0.85*0.02/(0.95*0.02+(1-0.9)*(1-0.02))


set.seed(1) 
disease <- sample(c(0,1), size=1e6, replace=TRUE, prob=c(0.98,0.02))
test <- rep(NA, 1e6)
test[disease==0] <- sample(c(0,1), size=sum(disease==0), replace=TRUE, prob=c(0.90,0.10))
test[disease==1] <- sample(c(0,1), size=sum(disease==1), replace=TRUE, prob=c(0.15, 0.85))
test
mean(test == 1)
p(disease|test -) = p(test - | disease)*p(disease)/((1-prev)*sepc+prev*(1-sens))

NPV <- 1- ((1-0.85)*0.02/((1-0.02)*0.9+0.02*(1-0.85)))

p(disease|test +) =p(test +|disease)*prev/(prev*sens+(1-prev)*(1-sens))
PPV <- 0.85*0.02/(0.02*0.85+0.98*0.1)

PPV/0.02

##################################
#2.2 Part 2 
#Q6
library(dslabs)
data("heights")
head(heights)
p(male|height=x) = p(height=x|male)*p(male)/p(height=x)

heights %>%
  mutate(height = round(height)) %>%
  group_by(height) %>%
  summarize(p = mean(sex =="Male"))%>%
  qplot(height, p, data =.)

ps <- seq(0,1,0.1)
heights %>%
  mutate(g=cut(height, quantile(height, ps), include.lowest=TRUE))%>%
  group_by(g)%>%
  summarize(p = mean(sex =="Male"), height = mean(height))%>%
  qplot(height, p, data = .)

#Q8
Sigma <- 9*matrix(c(1, 0.5, 0.5, 1), 2,2)
dat <- MASS::mvrnorm(n = 10000, c(69,69), Sigma)%>%
    data.frame() %>% setNames(c("x","y"))
head(dat)
plot(dat)

ps <- seq(0,1,0.1)
dat %>%
  mutate(g = cut(x, quantile(x, ps), include.lowest = TRUE)) %>%
  group_by(g) %>%
  summarize(y = mean(y), x = mean(x)) %>%
  qplot(x, y, data = .)
































