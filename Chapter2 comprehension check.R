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





























