#comprehension check 3.1 - LR
library(tidyverse)
library(caret)

#Step1 simulating a dataset

#Property	Variable x	Variable y
#Sample Size
#\(100\)	\(100\)
#Mean (\(\mu \))
#\(69\)	\(69\)
#Variance (\(\sigma ^{2}\))
#\(9\)	\(9\)
#Standard Deviation (\(\sigma \))
#\(3\)	\(3\)
#Correlation (\(r\))
#\(0.5\) (with y)	\(0.5\) (with x)

#Q1
set.seed(1)
n <- 100
Sigma <- 9*matrix(c(1.0, 0.5, 0.5, 1.0), 2, 2)
dat <- MASS::mvrnorm(n = 100, c(69,69), Sigma) %>%
  data.frame() %>% setNames(c("x","y"))

#We will build 100 linear models using the data above 
#and calculate the mean and standard deviation of the combined models.
#First, set the seed to 1 again. 
#Then, within a replicate() loop, 
#(1) partition the dataset into test and training sets with p = 0.5 
  #and using dat$y to generate your indices, 
#(2) train a linear model predicting y from x, 
#(3) generate predictions on the test set, and 
#(4) calculate the RMSE of that model. 
#Then, report the mean and standard deviation (SD) of the RMSEs from all 100 models.


set.seed(1)
dat2 <- replicate(n,{
  test_index <- createDataPartition(dat$y, times = 1, p= 0.5, list=FALSE) 
  test_set <- dat[test_index,] 
  train_set <- dat[-test_index,] 
  fit <- train_set %>% lm(y ~x , data = .)
  y_hat <- predict(fit, newdata= test_set)
  RMSE = sqrt(mean((test_set$y - y_hat)^2))
  RMSE
})
    
mean(dat2)
sd(dat2)


#Q2
library(glue)

cal <- function(n){
    Sigma <- 9*matrix(c(1.0, 0.5, 0.5, 1.0), 2, 2)
    dat <- MASS::mvrnorm(n, c(69,69), Sigma) %>%
    data.frame() %>% setNames(c("x","y"))
  
    dat4 <- replicate(100,{
      test_index <- createDataPartition(dat$y, times = 1, p= 0.5, list=FALSE) 
      test_set <- dat[test_index,] 
      train_set <- dat[-test_index,] 
      fit <- train_set %>% lm(y ~x , data = .)
      y_hat <- predict(fit, newdata= test_set)
      RMSE = sqrt(mean((test_set$y - y_hat)^2))
      RMSE
    })
    mean =mean(dat4)
    sd =sd(dat4)
    print(glue("n ={n}, mean = {mean}, sd = {sd}") )
  }

n <- c(100, 500, 1000, 5000, 10000)    
set.seed(1)
sapply(n, cal)


#Q3
set.seed(1)
n <- 100
Sigma <- 9*matrix(c(1.0, 0.95, 0.95, 1.0), 2, 2)
dat <- MASS::mvrnorm(n = 100, c(69, 69), Sigma) %>%
  data.frame() %>% setNames(c("x", "y"))

set.seed(1)
dat2 <- replicate(n,{
  test_index <- createDataPartition(dat$y, times = 1, p= 0.5, list=FALSE) 
  test_set <- dat[test_index,] 
  train_set <- dat[-test_index,] 
  fit <- train_set %>% lm(y ~x , data = .)
  y_hat <- predict(fit, newdata= test_set)
  RMSE = sqrt(mean((test_set$y - y_hat)^2))
  RMSE
})

mean(dat2)
sd(dat2)

#Q6
set.seed(1)
Sigma <- matrix(c(1.0, 0.75, 0.75, 0.75, 1.0, 0.25, 0.75, 0.25, 1.0), 3, 3)
dat <- MASS::mvrnorm(n = 100, c(0, 0, 0), Sigma) %>%
  data.frame() %>% setNames(c("y", "x_1", "x_2"))
cor(dat) # x_1 and x_2 are independent

set.seed(1)
test_index <- createDataPartition(dat$y, times = 1, p= 0.5, list=FALSE) 
test_set <- dat[test_index,] 
train_set <- dat[-test_index,] 
fit <- train_set %>% lm(y ~x_1 + x_2 , data = .)
y_hat <- predict(fit, newdata= test_set)
RMSE = sqrt(mean((test_set$y - y_hat)^2))
RMSE

#Q8
#Repeat the exercise from Q6 but now create an example in which x_1 and x_2 are highly correlated.
set.seed(1)
Sigma <- matrix(c(1.0, 0.75, 0.75, 0.75, 1.0, 0.95, 0.75, 0.95, 1.0), 3, 3)
dat <- MASS::mvrnorm(n = 100, c(0, 0, 0), Sigma) %>%
  data.frame() %>% setNames(c("y", "x_1", "x_2"))
cor(dat) # x_1 and x_2 are highly correlated

set.seed(1)
test_index <- createDataPartition(dat$y, times = 1, p= 0.5, list=FALSE) 
test_set <- dat[test_index,] 
train_set <- dat[-test_index,] 
fit <- train_set %>% lm(y ~x_1+ x_2  , data = .)
y_hat <- predict(fit, newdata= test_set)
RMSE = sqrt(mean((test_set$y - y_hat)^2))
RMSE















